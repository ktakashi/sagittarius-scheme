;;; -*- mode:scheme; coding:utf-8 -*-
;;;
;;; util/concurrent/supervisor.scm - Generic lifecycle supervision
;;;
;;;   Copyright (c) 2026  Takashi Kato  <ktakashi@ymail.com>
;;;
;;;   Redistribution and use in source and binary forms, with or without
;;;   modification, are permitted provided that the following conditions
;;;   are met:
;;;
;;;   1. Redistributions of source code must retain the above copyright
;;;      notice, this list of conditions and the following disclaimer.
;;;
;;;   2. Redistributions in binary form must reproduce the above copyright
;;;      notice, this list of conditions and the following disclaimer in the
;;;      documentation and/or other materials provided with the distribution.
;;;
;;;   THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
;;;   "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
;;;   LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
;;;   A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
;;;   OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
;;;   SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED
;;;   TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR
;;;   PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF
;;;   LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING
;;;   NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
;;;   SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.

#!nounbound
(library (util concurrent supervisor)
    (export (rename (child-spec <child-spec>) (supervisor <supervisor>))
            make-child-spec child-spec? child-spec-id child-spec-factory
            child-spec-restart-policy child-spec-shutdown child-spec-metadata
            make-supervisor supervisor? supervisor-start! supervisor-shutdown!
            supervisor-running? supervisor-children supervisor-child-ref
            supervisor-child-status supervisor-restart-child! supervisor-stop-child!
            &supervisor-shutdown-error make-supervisor-shutdown-error
            supervisor-shutdown-error? supervisor-shutdown-error-failures

	    *supervisor-error-reporter*
	    )
    (import (rnrs)
            (sagittarius)
            (sagittarius threads)
	    (srfi :39 parameters)
            (util concurrent lifecycle)
            (util concurrent shared-queue))

(define-condition-type &supervisor-shutdown-error &error
  make-supervisor-shutdown-error supervisor-shutdown-error?
  (failures supervisor-shutdown-error-failures))

(define-record-type (child-spec %make-child-spec child-spec?)
  (opaque #t)
  (fields id factory restart-policy shutdown metadata))

(define-record-type (supervised-child make-supervised-child supervised-child?)
  (fields spec
          (mutable state child-state child-state-set!)
          (mutable lifecycle child-lifecycle child-lifecycle-set!)
          (mutable watch child-watch child-watch-set!)
          (mutable generation child-generation child-generation-set!)
          (mutable token child-token child-token-set!)
          (mutable enabled child-enabled child-enabled-set!)
          (mutable kind child-kind child-kind-set!)
          (mutable outcome child-outcome child-outcome-set!)
          (mutable reason child-reason child-reason-set!)
          (mutable exception child-exception child-exception-set!)
          (mutable result child-result child-result-set!)
          (mutable forced child-forced child-forced-set!)
          (mutable shutdown-error child-shutdown-error child-shutdown-error-set!)))

(define-record-type (supervisor %make-supervisor supervisor?)
  (opaque #t)
  (fields id
          (immutable children supervisor-child-records)
          strategy max-restarts restart-window event-handler error-reporter
          lock operation-lock seen
          (mutable state)
          (mutable controls)
          (mutable worker)
          (mutable events)
          (mutable dispatcher)
          (mutable restarts)
          (mutable restart-enabled)
          (mutable pending)
          (mutable pending-queued)
          (mutable shutdown-requested)
          (mutable closed)
          (mutable failure)
          (mutable restart-error)))

(define-record-type command (fields kind action reply))
(define-record-type response (fields failed exception value))
(define (success-response value) (make-response #f #f value))
(define (failure-response exception) (make-response #t exception #f))

(define stop-events (gensym "supervisor-events-stop-"))
(define timeout-marker (gensym "supervisor-timeout-"))

(define (make-child-spec id (factory procedure?)
                         :key (restart-policy 'permanent)
                              ((shutdown (and exact? integer?)) 5000)
			      (metadata #f))
  (unless (memq restart-policy '(permanent transient temporary))
    (assertion-violation 'make-child-spec "invalid restart policy" restart-policy))
  (when (negative? shutdown)
    (assertion-violation 'make-child-spec
                         "shutdown must be nonnegative integer milliseconds"
                         shutdown))
  (%make-child-spec id factory restart-policy shutdown metadata))

(define (default-error-reporter . args))
(define *supervisor-error-reporter* (make-parameter default-error-reporter))

(define (make-supervisor (children list?)
                         :key (strategy 'one-for-one) 
			      ((max-restarts (or #f (and exact? integer?))) 5)
                              (restart-window 60) (event-handler #f)
                              ((error-reporter procedure?)
                               (*supervisor-error-reporter*)))
  (unless (memq strategy '(one-for-one one-for-all rest-for-one))
    (assertion-violation 'make-supervisor "invalid restart strategy" strategy))
  (when (and max-restarts (negative? max-restarts))
    (assertion-violation 'make-supervisor
                         "max-restarts must be a nonnegative exact integer"
                         max-restarts))
  (unless (and (real? restart-window) (finite? restart-window)
               (positive? restart-window))
    (assertion-violation 'make-supervisor
                         "restart-window must be finite positive seconds"
                         restart-window))
  (unless (or (not event-handler) (procedure? event-handler))
    (assertion-violation 'make-supervisor
                         "event-handler must be a procedure or #f" event-handler))
  (let loop ((children children) (ids '()))
    (unless (null? children)
      (unless (child-spec? (car children))
        (assertion-violation 'make-supervisor "child specification required"
                             (car children)))
      (let ((id (child-spec-id (car children))))
        (when (member id ids)
          (assertion-violation 'make-supervisor "duplicate child ID" id))
        (loop (cdr children) (cons id ids)))))
  (%make-supervisor
   (gensym "supervisor-")
   (map (lambda (spec)
          (make-supervised-child spec 'stopped #f #f 0 (gensym) #t
                                 'initial #f #f #f #f #f #f))
        children)
   strategy max-restarts
   (* (exact restart-window) 1000000) event-handler error-reporter
   (make-mutex) (make-mutex) (make-weak-eq-hashtable :weakness 'key)
   'stopped #f #f #f #f '() #t '() #f #f #f #f #f))

(define (active? supervisor)
  (memq (supervisor-state supervisor) '(starting running)))

(define (lookup-child who supervisor id)
  (or (find (lambda (child)
              (equal? id (child-spec-id (supervised-child-spec child))))
            (supervisor-child-records supervisor))
      (assertion-violation who "unknown child ID" id)))

(define (child-snapshot supervisor child)
  (let ((spec (supervised-child-spec child))
        (error (child-shutdown-error child)))
    `((id . ,(child-spec-id spec))
      (state . ,(child-state child))
      (lifecycle . ,(child-lifecycle child))
      (generation . ,(child-generation child))
      (restart-policy . ,(child-spec-restart-policy spec))
      (shutdown . ,(child-spec-shutdown spec))
      (metadata . ,(child-spec-metadata spec))
      (outcome . ,(child-outcome child))
      (exit-reason . ,(child-reason child))
      (exception . ,(child-exception child))
      (result . ,(child-result child))
      (forced? . ,(child-forced child))
      (shutdown-failed? . ,(and error #t))
      (shutdown-error . ,(and error (response-exception error)))
      (restart-enabled? . ,(supervisor-restart-enabled supervisor))
      (restart-error . ,(supervisor-restart-error supervisor)))))

(define (supervisor-running? (supervisor supervisor?))
  (with-lock (supervisor-lock supervisor) (and (active? supervisor) #t)))
(define (supervisor-children (supervisor supervisor?))
  (with-lock (supervisor-lock supervisor)
    (map (lambda (child) (child-snapshot supervisor child))
         (supervisor-child-records supervisor))))
(define (supervisor-child-status (supervisor supervisor?) id)
  (with-lock (supervisor-lock supervisor)
    (child-snapshot supervisor (lookup-child 'supervisor-child-status supervisor id))))
(define (supervisor-child-ref (supervisor supervisor?) id)
  (with-lock (supervisor-lock supervisor)
    (child-lifecycle (lookup-child 'supervisor-child-ref supervisor id))))

(define (emit! supervisor events type child
               :optional (reason (and child (child-reason child)))
                         (exception (and child (child-exception child)))
                         (forced (and child (child-forced child))))
  (when events
    (shared-queue-put!
     events
     `((type . ,type) (supervisor-id . ,(supervisor-id supervisor))
       (child-id . ,(and child (child-spec-id (supervised-child-spec child))))
       (generation . ,(and child (child-generation child)))
       (timestamp . ,(monotonic-microsecond))
       (exit-reason . ,reason) (exception . ,exception)
       (outcome . ,(and child (child-outcome child)))
       (result . ,(and child (child-result child)))
       (forced? . ,(and forced #t))
       (metadata . ,(and child (child-spec-metadata (supervised-child-spec child))))))))

(define (dispatch-events supervisor events)
  (let loop ()
    (let ((event (shared-queue-get! events)))
      (unless (eq? event stop-events)
        (let ((context
               (cons `(action . event-handler)
                     (cons `(supervisor . ,supervisor)
                           (map (lambda (entry) (cons (car entry) (cdr entry)))
                                event)))))
          (guard (e (else
                     ((supervisor-error-reporter supervisor)
                      'supervisor-event-handler e context)))
            ((supervisor-event-handler supervisor) event)))
        (loop)))))

(define (report-shutdown-errors! supervisor who failures)
  (for-each
   (lambda (failure)
     (let ((context
            (with-lock (supervisor-lock supervisor)
              (append
               `((action . shutdown)
                 (supervisor . ,supervisor)
                 (supervisor-id . ,(supervisor-id supervisor))
                 (child-id . ,(car failure)))
               (child-snapshot
                supervisor (lookup-child who supervisor (car failure)))))))
       ((supervisor-error-reporter supervisor) who (cdr failure) context)))
   failures))

(define (enqueue! controls action)
  (shared-queue-put! controls (make-command 'internal action #f)))

(define (restart-policy-applies? child reason)
  (case (child-spec-restart-policy (supervised-child-spec child))
    ((permanent) #t)
    ((transient) (and (memq reason '(exception killed start-failed)) #t))
    (else #f)))

(define (reserve-restart! supervisor count record?)
  (if (not (supervisor-restart-enabled supervisor))
      (values #f #f)
      (let* ((now (monotonic-microsecond))
             (recent (filter (lambda (timestamp)
                               (< (- now timestamp)
                                  (supervisor-restart-window supervisor)))
                             (supervisor-restarts supervisor))))
        (supervisor-restarts-set! supervisor recent)
        (if (> (+ (length recent) count) (supervisor-max-restarts supervisor))
            (begin
              (supervisor-restart-enabled-set! supervisor #f)
              (values #f #t))
            (begin
              (when record?
                (supervisor-restarts-set! supervisor (cons now recent)))
              (values #t #f))))))

(define (schedule-restart! supervisor controls events child token)
  (supervisor-pending-set! supervisor
                           (cons (cons child token) (supervisor-pending supervisor)))
  (unless (supervisor-pending-queued supervisor)
    (supervisor-pending-queued-set! supervisor #t)
    (enqueue! controls (lambda () (restart-pending! supervisor controls events)))))

(define (watch-child! supervisor controls events child lifecycle generation token)
  (let ((watch
         (lifecycle-watch!
          lifecycle
          (lambda (lifecycle outcome)
            (enqueue! controls
                      (lambda ()
                        (child-ended! supervisor controls events child lifecycle
                                      generation token outcome)))))))
    (with-lock (supervisor-lock supervisor) (child-watch-set! child watch))))

(define (store-outcome! child outcome reason forced?)
  (child-outcome-set! child outcome)
  (child-reason-set! child reason)
  (child-exception-set! child (lifecycle-outcome-exception outcome))
  (child-result-set! child (lifecycle-outcome-result outcome))
  (child-forced-set! child forced?))

(define (child-ended! supervisor controls events child lifecycle generation token
                      outcome)
  (let-values
      (((accepted? watch restart?)
        (with-lock (supervisor-lock supervisor)
          (if (and (eq? token (child-token child))
                   (= generation (child-generation child))
                   (eq? lifecycle (child-lifecycle child))
                   ;; Keep ownership until the queued shutdown retires the child.
                   (or (not (eq? (supervisor-state supervisor) 'shutting-down))
                       (supervisor-shutdown-requested supervisor)))
              (let* ((reason (lifecycle-outcome-reason outcome))
                     (watch (child-watch child))
                     (restart? (and (active? supervisor) (child-enabled child)
                                    (supervisor-restart-enabled supervisor)
                                    (restart-policy-applies? child reason))))
                (child-lifecycle-set! child #f)
                (child-watch-set! child #f)
                (store-outcome! child outcome reason #f)
                (child-state-set! child
                                  (cond (restart? 'restarting)
                                        ((memq reason '(normal shutdown)) 'stopped)
                                        (else 'failed)))
                (values #t watch restart?))
              (values #f #f #f)))))
    (when accepted?
      (when watch (lifecycle-unwatch! lifecycle watch))
      (emit! supervisor events
             (cond ((and (eq? (child-reason child) 'start-failed)
                         (not (eq? (child-kind child) 'initial)))
                    'child-restart-failed)
                   ((memq (child-reason child) '(normal shutdown)) 'child-exited)
                   (else 'child-failed))
             child)
      (when restart?
        (schedule-restart! supervisor controls events child token))
      (close-if-finished! supervisor events))))

(define (factory-failed! supervisor controls events child exception)
  (let ((retry?
         (with-lock (supervisor-lock supervisor)
           (child-outcome-set! child #f)
           (child-reason-set! child 'start-failed)
           (child-exception-set! child exception)
           (child-result-set! child #f)
           (child-forced-set! child #f)
           (let ((retry? (and (active? supervisor) (child-enabled child)
                              (supervisor-restart-enabled supervisor)
                              (restart-policy-applies? child 'start-failed))))
             (child-state-set! child (if retry? 'restarting 'failed))
             retry?))))
    (emit! supervisor events
           (if (eq? (child-kind child) 'initial) 'child-failed 'child-restart-failed)
           child)
    (when retry?
      (schedule-restart! supervisor controls events child (child-token child)))))

(define (invoke-factory supervisor child)
  (guard (e (else (failure-response e)))
    (let ((lifecycle ((child-spec-factory (supervised-child-spec child)))))
      (unless (lifecycle? lifecycle)
        (assertion-violation 'supervisor-start! "factory did not return a lifecycle"
                             (child-spec-id (supervised-child-spec child)) lifecycle))
      (let ((state (lifecycle-state lifecycle)))
        (unless (memq state '(new running terminated))
          (raise
           (condition
            (make-lifecycle-state-error 'start state)
            (make-who-condition 'supervisor-start!)
            (make-message-condition
             "factory returned an execution whose startup or shutdown is in progress")))))
      (let ((key (lifecycle-execution-key lifecycle)))
        (when (weak-hashtable-ref (supervisor-seen supervisor) key #f)
          (assertion-violation 'supervisor-start! "factory reused a component execution"
                               (child-spec-id (supervised-child-spec child)) key))
        (weak-hashtable-set! (supervisor-seen supervisor) key #t))
      (success-response lifecycle))))

(define (start-child! supervisor controls events child kind)
  (let-values
      (((admitted? exceeded?)
        (with-lock (supervisor-lock supervisor)
          (if (and (active? supervisor) (child-enabled child))
              (let-values (((admitted? exceeded?)
                            (if (eq? kind 'initial)
                                (values #t #f)
                                (reserve-restart! supervisor 1 #t))))
                (when admitted?
                  (child-token-set! child (gensym "child-start-"))
                  (child-kind-set! child kind)
                  (child-shutdown-error-set! child #f)
                  (child-state-set! child
                                    (if (eq? kind 'initial) 'starting 'restarting)))
                (unless admitted? (child-state-set! child 'failed))
                (values admitted? exceeded?))
              (values #f #f)))))
    (when exceeded? (emit! supervisor events 'restart-limit-exceeded child))
    (when admitted?
      (emit! supervisor events
             (if (eq? kind 'initial) 'child-starting 'child-restarting) child)
      (let ((result (invoke-factory supervisor child)))
        (if (response-failed result)
            (factory-failed! supervisor controls events child (response-exception result))
            (let* ((lifecycle (response-value result))
                   (token (child-token child))
                   (generation
                    (with-lock (supervisor-lock supervisor)
                      (child-generation-set! child (+ (child-generation child) 1))
                      (child-lifecycle-set! child lifecycle)
                      (unless (active? supervisor) (child-state-set! child 'stopping))
                      (child-generation child))))
              (watch-child! supervisor controls events child lifecycle generation token)
              (when (with-lock (supervisor-lock supervisor) (active? supervisor))
                (let ((started
                       (guard (e (else (failure-response e)))
                         (when (eq? (lifecycle-state lifecycle) 'new)
                           (lifecycle-start! lifecycle))
                         (success-response #t))))
                  (let ((outcome (lifecycle-outcome lifecycle)))
                    (if (and outcome (eq? (lifecycle-outcome-reason outcome) 'start-failed))
                        (child-ended! supervisor controls events child lifecycle
                                      generation token outcome)
                        (begin
                          (when (response-failed started)
                            (raise (response-exception started)))
                          (with-lock (supervisor-lock supervisor)
                            (child-state-set! child 'running))
                          (emit! supervisor events 'child-started child))))))))))))

(define (shutdown-lifecycle lifecycle milliseconds)
  (guard (e ((lifecycle-unsupported-operation? e) #f))
    (lifecycle-terminate! lifecycle))
  (let ((outcome (lifecycle-wait lifecycle :timeout milliseconds)))
    (if outcome
        (values outcome #f)
        (begin
          (lifecycle-kill! lifecycle)
          (let ((outcome
                 (lifecycle-wait lifecycle :timeout (max 1000 milliseconds))))
            (unless outcome
              (raise
               (condition (make-lifecycle-error 'kill)
                          (make-message-condition
                           "forceful termination did not complete within the timeout"))))
            (values outcome (eq? (lifecycle-outcome-reason outcome) 'killed)))))))

(define (retire-child! supervisor events child disable?)
  (let-values
      (((lifecycle old-watch token generation)
        (with-lock (supervisor-lock supervisor)
          (when disable? (child-enabled-set! child #f))
          (child-token-set! child (gensym "child-retire-"))
          (child-state-set! child (if (child-lifecycle child) 'stopping 'stopped))
          (let ((watch (child-watch child)))
            (child-watch-set! child #f)
            (values (child-lifecycle child) watch (child-token child)
                    (child-generation child))))))
    (when lifecycle
      (when old-watch (lifecycle-unwatch! lifecycle old-watch))
      (when (and (supervisor-worker supervisor) (not (supervisor-failure supervisor)))
        (watch-child! supervisor (supervisor-controls supervisor) events
                      child lifecycle generation token))
      (emit! supervisor events 'child-stopping child 'shutdown #f #f)
      (guard (e (else
                 (with-lock (supervisor-lock supervisor)
                   (child-state-set! child 'failed)
                   (child-shutdown-error-set! child (failure-response e)))
                 (emit! supervisor events 'child-shutdown-failed child 'exception e)
                 (raise e)))
        (let-values (((outcome forced?)
                      (shutdown-lifecycle
                       lifecycle (child-spec-shutdown (supervised-child-spec child)))))
          (let ((watch
                 (with-lock (supervisor-lock supervisor)
                   (let ((watch (child-watch child)))
                     (child-watch-set! child #f)
                     (child-lifecycle-set! child #f)
                     (child-state-set! child 'stopped)
                     (child-shutdown-error-set! child #f)
                     (store-outcome! child outcome 'shutdown forced?)
                     watch))))
            (when watch (lifecycle-unwatch! lifecycle watch)))
          (emit! supervisor events 'child-stopped child))))))

(define (retire-children! supervisor events children disable?)
  (fold-left
   (lambda (errors child)
     (guard (e (else
                (cons (cons (child-spec-id (supervised-child-spec child)) e) errors)))
       (retire-child! supervisor events child disable?)
       errors))
   '() (reverse children)))

(define (shutdown-error failures)
  (condition (make-supervisor-shutdown-error (reverse failures))
             (make-who-condition 'supervisor-shutdown!)
             (make-message-condition "one or more children could not be shut down")))

(define (restart-group! supervisor controls events members triggers)
  (let ((targets
         (filter (lambda (child)
                   (not (eq? (child-spec-restart-policy (supervised-child-spec child))
                             'temporary)))
                 members)))
    (let-values
        (((admitted? exceeded?)
          (with-lock (supervisor-lock supervisor)
            (reserve-restart! supervisor (length targets) #f))))
      (unless admitted?
        (with-lock (supervisor-lock supervisor)
          (for-each (lambda (child) (child-state-set! child 'failed)) triggers)))
      (when exceeded?
        (emit! supervisor events 'restart-limit-exceeded (car triggers)))
      (when admitted?
        (let ((failures (retire-children! supervisor events members #f)))
          (if (null? failures)
              (for-each (lambda (child)
                          (start-child! supervisor controls events child 'automatic))
                        targets)
              (let ((error (shutdown-error failures)))
                (with-lock (supervisor-lock supervisor)
                  (supervisor-restart-enabled-set! supervisor #f)
                  (supervisor-restart-error-set! supervisor error)
                  (for-each (lambda (child)
                              (unless (child-lifecycle child)
                                (child-state-set! child 'failed)))
                            targets))
                (emit! supervisor events 'supervisor-restart-failed #f
                       'exception error))))))))

(define (restart-pending! supervisor controls events)
  (let* ((pending (supervisor-pending supervisor))
         (ordered (supervisor-child-records supervisor)))
    (supervisor-pending-set! supervisor '())
    (supervisor-pending-queued-set! supervisor #f)
    (let ((triggers
           (filter
            (lambda (child)
              (let ((entry (assq child pending)))
                (and entry (child-enabled child)
                     (eq? (cdr entry) (child-token child)))))
            ordered)))
      (when (and (pair? triggers)
                 (with-lock (supervisor-lock supervisor) (active? supervisor)))
        (if (eq? (supervisor-strategy supervisor) 'one-for-one)
            (for-each (lambda (child)
                        (restart-group! supervisor controls events
                                        (list child) (list child)))
                      triggers)
            (let ((group (if (eq? (supervisor-strategy supervisor) 'one-for-all)
                             ordered (memq (car triggers) ordered))))
              (restart-group! supervisor controls events
                              (filter child-enabled group) triggers)))))))

(define (close-if-finished! supervisor events)
  (when (with-lock (supervisor-lock supervisor)
          (and (supervisor-shutdown-requested supervisor)
               (not (supervisor-closed supervisor))
               (for-all (lambda (child) (not (child-lifecycle child)))
                        (supervisor-child-records supervisor))
               (begin (supervisor-closed-set! supervisor #t) #t)))
    (emit! supervisor events 'supervisor-shutdown #f 'shutdown #f)
    (when events (shared-queue-put! events stop-events))))

(define (drain-commands! supervisor controls failure)
  (let loop ()
    (let ((command (shared-queue-get! controls 0 #f)))
      (when command
        (when (command-reply command)
          (shared-queue-put!
           (command-reply command)
           (cond (failure failure)
                 ((eq? (command-kind command) 'shutdown) (success-response supervisor))
                 (else
                  (failure-response
                   (condition (make-assertion-violation)
                              (make-message-condition "supervisor has stopped")))))))
        (loop)))))

(define (controller-failed! supervisor controls events exception)
  (with-lock (supervisor-lock supervisor)
    (supervisor-state-set! supervisor 'failed)
    (supervisor-failure-set! supervisor (failure-response exception))
    (supervisor-restart-enabled-set! supervisor #f))
  (emit! supervisor events 'supervisor-failed #f 'exception exception)
  (let ((failures
         (retire-children! supervisor events (supervisor-child-records supervisor) #t)))
    (for-each
     (lambda (child)
       (let ((watch (child-watch child)) (lifecycle (child-lifecycle child)))
         (when watch
           (lifecycle-unwatch! lifecycle watch)
           (with-lock (supervisor-lock supervisor) (child-watch-set! child #f)))))
     (supervisor-child-records supervisor))
    (drain-commands! supervisor controls (failure-response exception))
    failures))

(define (run-controller supervisor controls events ready)
  (let ((ready? #f))
    (guard (e (else
               (let ((failures (controller-failed! supervisor controls events e)))
                 (dynamic-wind
                     (lambda () #t)
                     (lambda ()
                       (report-shutdown-errors! supervisor 'supervisor-controller
                                                failures))
                     (lambda ()
                       (unless ready?
                         (shared-queue-put! ready (failure-response e))))))
               (raise e)))
      (emit! supervisor events 'supervisor-starting #f)
      (for-each (lambda (child)
                  (start-child! supervisor controls events child 'initial))
                (supervisor-child-records supervisor))
      (let ((started?
             (with-lock (supervisor-lock supervisor)
               (when (eq? (supervisor-state supervisor) 'starting)
                 (supervisor-state-set! supervisor 'running))
               (active? supervisor))))
        (when started? (emit! supervisor events 'supervisor-started #f)))
      (set! ready? #t)
      (shared-queue-put! ready (success-response supervisor))
      (let loop ()
        (unless (supervisor-closed supervisor)
          (let* ((command (shared-queue-get! controls))
                 (reply (command-reply command)))
            (if reply
                (shared-queue-put!
                 reply
                 (guard (e (else (failure-response e)))
                   (success-response ((command-action command)))))
                ((command-action command)))
            (loop))))
      (drain-commands! supervisor controls #f))))

(define (check-controller-caller who supervisor)
  (when (eq? (current-thread) (supervisor-worker supervisor))
    (assertion-violation who "control operations cannot be called by a child callback"
                         supervisor)))

(define (finish-events! supervisor)
  (let ((dispatcher (supervisor-dispatcher supervisor)))
    (when dispatcher
      (shared-queue-put! (supervisor-events supervisor) stop-events)
      (unless (eq? dispatcher (current-thread))
        (when (eq? (thread-join! dispatcher 0.1 timeout-marker) timeout-marker)
          (thread-terminate! dispatcher)
          (guard (e ((terminated-thread-exception? e) #t))
            (thread-join! dispatcher)))))))

(define (finish-run! supervisor)
  (let ((result
         (guard (e (else (failure-response e)))
           (thread-join! (supervisor-worker supervisor))
           (success-response supervisor))))
    (dynamic-wind
        (lambda () #t)
        (lambda () (finish-events! supervisor))
        (lambda ()
          (with-lock (supervisor-lock supervisor)
            (supervisor-controls-set! supervisor #f)
            (supervisor-worker-set! supervisor #f)
            (supervisor-events-set! supervisor #f)
            (supervisor-dispatcher-set! supervisor #f)
            (supervisor-state-set! supervisor 'stopped))))
    (when (response-failed result)
      (let ((exception (response-exception result)))
        (raise (if (uncaught-exception? exception)
                   (uncaught-exception-reason exception) exception))))))

(define (supervisor-start! (supervisor supervisor?))
  (check-controller-caller 'supervisor-start! supervisor)
  (with-lock (supervisor-operation-lock supervisor)
    (case (with-lock (supervisor-lock supervisor) (supervisor-state supervisor))
      ((starting running) supervisor)
      ((stopped)
       (unless (for-all (lambda (child) (not (child-lifecycle child)))
                        (supervisor-child-records supervisor))
         (assertion-violation 'supervisor-start! "previous children still need shutdown"))
       (let* ((controls (make-shared-queue))
              (events (and (supervisor-event-handler supervisor) (make-shared-queue)))
              (ready (make-shared-queue))
              (worker
               (make-thread (lambda () (run-controller supervisor controls events ready))
                            (supervisor-id supervisor)))
              (dispatcher
               (and events
                    (make-thread (lambda () (dispatch-events supervisor events))
                                 (gensym "supervisor-events-")))))
         (with-lock (supervisor-lock supervisor)
           (supervisor-controls-set! supervisor controls)
           (supervisor-events-set! supervisor events)
           (supervisor-worker-set! supervisor worker)
           (supervisor-dispatcher-set! supervisor dispatcher)
           (supervisor-restarts-set! supervisor '())
           (supervisor-restart-enabled-set! supervisor #t)
           (supervisor-pending-set! supervisor '())
           (supervisor-pending-queued-set! supervisor #f)
           (supervisor-shutdown-requested-set! supervisor #f)
           (supervisor-closed-set! supervisor #f)
           (supervisor-failure-set! supervisor #f)
           (supervisor-restart-error-set! supervisor #f)
           (supervisor-state-set! supervisor 'starting)
           (for-each (lambda (child)
                       (child-enabled-set! child #t)
                       (child-token-set! child (gensym "child-cycle-"))
                       (child-state-set! child 'starting))
                     (supervisor-child-records supervisor)))
         (when dispatcher (thread-start! dispatcher))
         (thread-start! worker)
         (let ((result (shared-queue-get! ready)))
           (when (response-failed result) (finish-run! supervisor)))
         supervisor))
      (else
       (assertion-violation 'supervisor-start! "supervisor is shutting down or failed"
                            supervisor)))))

(define (supervisor-shutdown! (supervisor supervisor?))
  (check-controller-caller 'supervisor-shutdown! supervisor)
  (with-lock (supervisor-lock supervisor)
    (when (active? supervisor) (supervisor-state-set! supervisor 'shutting-down)))
  (with-lock (supervisor-operation-lock supervisor)
    (cond ((not (supervisor-worker supervisor))
           (let ((failures (retire-children! supervisor #f
                                            (supervisor-child-records supervisor) #t)))
             (unless (null? failures) (raise (shutdown-error failures)))))
          ((or (supervisor-closed supervisor) (supervisor-failure supervisor))
           (let ((failures
                  (if (supervisor-failure supervisor)
                      (retire-children! supervisor (supervisor-events supervisor)
                                        (supervisor-child-records supervisor) #t)
                      '())))
             (dynamic-wind
                 (lambda () #t)
                 (lambda ()
                   (report-shutdown-errors! supervisor 'supervisor-shutdown! failures))
                 (lambda () (finish-run! supervisor)))))
          (else
           (let* ((reply (make-shared-queue))
                  (queued?
                   (with-lock (supervisor-lock supervisor)
                     (if (or (supervisor-closed supervisor)
                             (supervisor-failure supervisor))
                         #f
                         (begin
                           (supervisor-state-set! supervisor 'shutting-down)
                           (shared-queue-put!
                            (supervisor-controls supervisor)
                            (make-command
                             'shutdown
                             (lambda ()
                               (unless (supervisor-shutdown-requested supervisor)
                                 (supervisor-shutdown-requested-set! supervisor #t)
                                 (emit! supervisor (supervisor-events supervisor)
                                        'supervisor-shutting-down #f 'shutdown #f))
                               (let ((failures
                                      (retire-children!
                                       supervisor (supervisor-events supervisor)
                                       (supervisor-child-records supervisor) #t)))
                                 (close-if-finished! supervisor
                                                     (supervisor-events supervisor))
                                 (unless (null? failures)
                                   (raise (shutdown-error failures))))
                               supervisor)
                             reply))
                           #t)))))
             (let ((result (if queued? (shared-queue-get! reply)
                               (success-response supervisor))))
               (when (or (supervisor-closed supervisor)
                         (supervisor-failure supervisor))
                 (finish-run! supervisor))
               (when (response-failed result) (raise (response-exception result))))))))
  supervisor)

(define (run-command! who supervisor action)
  (check-controller-caller who supervisor)
  (with-lock (supervisor-operation-lock supervisor)
    (let ((reply (make-shared-queue)))
      (with-lock (supervisor-lock supervisor)
        (unless (eq? (supervisor-state supervisor) 'running)
          (assertion-violation who "supervisor is not running" supervisor))
        (shared-queue-put! (supervisor-controls supervisor)
                           (make-command 'manual action reply)))
      (let ((result (shared-queue-get! reply)))
        (if (response-failed result)
            (raise (response-exception result)) (response-value result))))))

(define (supervisor-stop-child! (supervisor supervisor?) id)
  (run-command!
   'supervisor-stop-child! supervisor
   (lambda ()
     (let ((child (lookup-child 'supervisor-stop-child! supervisor id)))
       (retire-child! supervisor (supervisor-events supervisor) child #t)
       (with-lock (supervisor-lock supervisor) (child-snapshot supervisor child))))))

(define (supervisor-restart-child! (supervisor supervisor?) id)
  (run-command!
   'supervisor-restart-child! supervisor
   (lambda ()
     (let ((child (lookup-child 'supervisor-restart-child! supervisor id)))
       (let-values
           (((admitted? exceeded?)
             (with-lock (supervisor-lock supervisor)
               (unless (active? supervisor)
                 (assertion-violation 'supervisor-restart-child!
                                      "supervisor is shutting down"))
               (reserve-restart! supervisor 1 #f))))
         (when exceeded?
           (emit! supervisor (supervisor-events supervisor) 'restart-limit-exceeded child))
         (unless admitted?
           (assertion-violation 'supervisor-restart-child! "restart intensity exceeded" id))
         (retire-child! supervisor (supervisor-events supervisor) child #t)
         (with-lock (supervisor-lock supervisor) (child-enabled-set! child #t))
         (start-child! supervisor (supervisor-controls supervisor)
                       (supervisor-events supervisor) child 'manual)
         (with-lock (supervisor-lock supervisor)
           (child-snapshot supervisor child)))))))
)
