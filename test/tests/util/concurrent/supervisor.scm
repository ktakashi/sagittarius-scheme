;;; -*- mode:scheme; coding:utf-8 -*-
;;;
;;; util/concurrent/supervisor.scm - Component-independent supervision tests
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

(import (rnrs)
        (rnrs mutable-pairs)
        (sagittarius)
        (sagittarius threads)
        (util concurrent lifecycle)
        (util concurrent supervisor)
        (util concurrent shared-queue)
        (test concurrent component)
        (srfi :64 testing))

(test-begin "Generic supervision")

(define (field snapshot key) (cdr (assq key snapshot)))

(define (await-event events type id)
  (let ((deadline (+ (monotonic-microsecond) 2000000)))
    (let loop ()
      (let* ((remaining (- deadline (monotonic-microsecond)))
             (event (and (positive? remaining)
                         (shared-queue-get! events (/ remaining 1000000.0) #f))))
        (unless event (error 'await-event "supervision event timed out" type id))
        (if (and (eq? type (field event 'type))
                 (equal? id (field event 'child-id)))
            event
            (loop))))))

(define (await-generations supervisor events generations)
  (let ((deadline (+ (monotonic-microsecond) 2000000)))
    (let loop ()
      (if (let ((children (supervisor-children supervisor)))
            (and (equal? generations
                         (map (lambda (child) (field child 'generation)) children))
                 (for-all (lambda (child)
                            (and (eq? (field child 'state) 'running)
                                 (eq? (lifecycle-state (field child 'lifecycle))
                                      'running)))
                          children)))
          #t
          (let ((remaining (- deadline (monotonic-microsecond))))
            (unless (and (positive? remaining)
                         (shared-queue-get! events (/ remaining 1000000.0) #f))
              (error 'await-generations "replacement generation timed out"))
            (loop))))))

(define (with-supervisor supervisor proc)
  (dynamic-wind
      (lambda () (supervisor-start! supervisor))
      (lambda () (proc supervisor))
      (lambda () (supervisor-shutdown! supervisor))))

(define (make-models ids strategy)
  (let ((components (make-eqv-hashtable))
        (calls (make-eqv-hashtable))
        (events (make-shared-queue))
        (lock (make-mutex)))
    (values
     (make-supervisor
      (map (lambda (id)
             (make-child-spec
              id
              (lambda ()
                (let ((component (make-component)))
                  (with-lock lock
                    (hashtable-set! components id component)
                    (hashtable-set! calls id (+ (hashtable-ref calls id 0) 1)))
                  (component-lifecycle component)))
              :shutdown 0))
           ids)
      :strategy strategy
      :event-handler (lambda (event) (shared-queue-put! events event)))
     (lambda (id) (with-lock lock (hashtable-ref components id #f)))
     (lambda (id) (with-lock lock (hashtable-ref calls id 0)))
     events)))

(test-group "Generic specifications and detached inspection"
  (test-error "child factory must be a procedure" assertion-violation?
              (make-child-spec 'worker #f))
  (test-error "duplicate IDs" assertion-violation?
              (make-supervisor
               (list (make-child-spec "same" (lambda () #f))
                     (make-child-spec (string-copy "same") (lambda () #f)))))
  (for-each
   (lambda (options)
     (test-error "invalid supervisor options"
                 (apply make-supervisor '() options)))
   '((:strategy invalid) (:max-restarts -1) (:restart-window 0)
     (:restart-window +inf.0) (:unknown #t)))
  (let-values (((supervisor component calls events) (make-models '(0) 'one-for-one)))
    (with-supervisor
     supervisor
     (lambda (supervisor)
       (let ((snapshot (supervisor-child-status supervisor 0)))
         (test-eq "generic reference is a lifecycle"
                  (component-lifecycle (component 0))
                  (supervisor-child-ref supervisor 0))
         (set-cdr! (assq 'state snapshot) 'corrupted)
         (test-equal "snapshot mutation cannot change supervision"
                     'running (field (supervisor-child-status supervisor 0) 'state))
         (test-error "unknown IDs are rejected" assertion-violation?
                     (supervisor-child-ref supervisor 'unknown)))))))

(test-group "All policies use generic outcomes"
  (for-each
   (lambda (policy)
     (for-each
      (lambda (reason)
        (let ((component #f) (calls 0) (events (make-shared-queue)))
          (let ((supervisor
                 (make-supervisor
                  (list (make-child-spec
                         'worker
                         (lambda ()
                           (set! calls (+ calls 1))
                           (set! component (make-component))
                           (component-lifecycle component))
                         :restart-policy policy :shutdown 0))
                  :event-handler (lambda (event) (shared-queue-put! events event)))))
            (with-supervisor
             supervisor
             (lambda (supervisor)
               (await-event events 'supervisor-started #f)
               (let ((original (component-lifecycle component)))
                 (component-finish! component reason)
                 (await-event events
                              (if (memq reason '(normal shutdown))
                                  'child-exited 'child-failed)
                              'worker)
                 (if (or (eq? policy 'permanent)
                         (and (eq? policy 'transient)
                              (memq reason '(exception killed))))
                     (begin
                       (await-event events 'child-started 'worker)
                       (test-equal "policy starts one replacement" 2 calls)
                       (test-assert "replacement is a new lifecycle"
                                    (not (eq? original
                                              (supervisor-child-ref
                                               supervisor 'worker)))))
                     (begin
                       (test-equal "policy suppresses automatic replacement" 1 calls)
                       (test-equal "terminated children have no active reference"
                                   #f (supervisor-child-ref supervisor 'worker))))))))))
      '(normal shutdown exception killed)))
   '(permanent transient temporary)))

(test-group "Ordered supervision strategies"
  (for-each
   (lambda (strategy generations)
     (let-values (((supervisor component calls events)
                   (make-models '(0 1 2) strategy)))
       (with-supervisor
        supervisor
        (lambda (supervisor)
          (await-event events 'supervisor-started #f)
          (component-finish! (component 1) 'exception)
          (await-generations supervisor events generations)
          (test-equal "strategy replaces the defined ordered group"
                      generations
                      (map (lambda (child) (field child 'generation))
                           (supervisor-children supervisor)))
          (test-equal "one factory call per replacement" generations
                      (map calls '(0 1 2)))))))
   '(one-for-one one-for-all rest-for-one)
   '((1 2 1) (2 2 2) (1 2 2)))
  (let ((components (make-eq-hashtable))
        (events (make-shared-queue)))
    (let ((supervisor
           (make-supervisor
            (map (lambda (id policy)
                   (make-child-spec
                    id
                    (lambda ()
                      (let ((component (make-component)))
                        (hashtable-set! components id component)
                        (component-lifecycle component)))
                    :restart-policy policy :shutdown 0))
                 '(failed temporary manual)
                 '(permanent temporary permanent))
            :strategy 'one-for-all
            :event-handler (lambda (event) (shared-queue-put! events event)))))
      (with-supervisor
       supervisor
       (lambda (supervisor)
         (await-event events 'supervisor-started #f)
         (supervisor-stop-child! supervisor 'manual)
         (component-finish! (hashtable-ref components 'failed #f) 'exception)
         (await-event events 'child-started 'failed)
         (test-equal "temporary members are stopped, never automatically recreated"
                     '(stopped 1 #f)
                     (map (lambda (key)
                            (field (supervisor-child-status supervisor 'temporary) key))
                          '(state generation lifecycle)))
         (test-equal "manual stop survives group recovery" '(stopped 1)
                     (map (lambda (key)
                            (field (supervisor-child-status supervisor 'manual) key))
                          '(state generation))))))))

(test-group "Startup failures, intensity, and execution identity"
  (let ((components (make-eqv-hashtable)) (events (make-shared-queue)))
    (let ((supervisor
           (make-supervisor
            (map (lambda (id)
                   (make-child-spec
                    id (lambda ()
                         (let ((component (make-component)))
                           (hashtable-set! components id component)
                           (component-lifecycle component)))
                    :shutdown 0))
                 '(0 1 2))
            :strategy 'one-for-all :max-restarts 2
            :event-handler (lambda (event) (shared-queue-put! events event)))))
      (with-supervisor
       supervisor
       (lambda (supervisor)
         (await-event events 'supervisor-started #f)
         (let ((first (supervisor-child-ref supervisor 0))
               (last (supervisor-child-ref supervisor 2)))
           (component-finish! (hashtable-ref components 1 #f) 'exception)
           (await-event events 'restart-limit-exceeded 1)
           (test-eq "group admission preserves preceding live siblings on exhaustion"
                    first (supervisor-child-ref supervisor 0))
           (test-eq "group admission preserves following live siblings on exhaustion"
                    last (supervisor-child-ref supervisor 2)))))))
  (for-each
   (lambda (valid-lifecycle?)
     (let ((calls 0) (events (make-shared-queue)))
       (let ((supervisor
              (make-supervisor
               (list (make-child-spec
                      'worker
                      (lambda ()
                        (set! calls (+ calls 1))
                        (if valid-lifecycle?
                            (component-lifecycle
                             (make-component
                              :start-action
                              (lambda (lifecycle) (error 'startup "failure"))))
                            'invalid))))
               :max-restarts 2
               :event-handler (lambda (event) (shared-queue-put! events event)))))
         (with-supervisor
          supervisor
          (lambda (supervisor)
            (await-event events 'restart-limit-exceeded 'worker)
            (test-equal "every failed restart attempt consumes budget" 3 calls)
            (test-equal "generation counts accepted lifecycle instances"
                        (if valid-lifecycle? 3 0)
                        (field (supervisor-child-status supervisor 'worker)
                               'generation))
            (test-equal "startup failure is classified" 'start-failed
                        (field (supervisor-child-status supervisor 'worker)
                               'exit-reason)))))))
   '(#f #t))
  (let ((key (gensym)) (component #f) (events (make-shared-queue)))
    (let ((supervisor
           (make-supervisor
            (list (make-child-spec
                   'worker
                   (lambda ()
                     (set! component (make-component :execution-key key))
                     (component-lifecycle component))))
            :max-restarts 1
            :event-handler (lambda (event) (shared-queue-put! events event)))))
      (with-supervisor
       supervisor
       (lambda (supervisor)
         (await-event events 'supervisor-started #f)
         (component-finish! component 'exception)
         (let ((failed (await-event events 'child-restart-failed 'worker)))
           (test-assert "new wrapper cannot reuse an old component execution"
                        (assertion-violation? (field failed 'exception))))
         (await-event events 'restart-limit-exceeded 'worker)
         (test-equal "rejected execution cannot advance generation" 1
                     (field (supervisor-child-status supervisor 'worker)
                            'generation)))))))

(test-group "Capability-aware shutdown"
  (let ((report #f))
    (let* ((lifecycle
            (make-lifecycle (lambda () #t)
                            (lambda (callback) (set! report callback) #f)
                            :terminate (lambda () #t)))
           (supervisor
            (make-supervisor
             (list (make-child-spec 'worker (lambda () lifecycle)
                                    :restart-policy 'temporary :shutdown 0)))))
      (lifecycle-start! lifecycle)
      (lifecycle-terminate! lifecycle)
      (with-supervisor
       supervisor
       (lambda (supervisor)
         (test-assert "factories cannot supply a partially stopped execution"
                      (lifecycle-state-error?
                       (field (supervisor-child-status supervisor 'worker)
                              'exception)))))
      (report 'shutdown)))
  (let* ((component (make-component :graceful? #f))
         (supervisor
          (make-supervisor
           (list (make-child-spec 'worker (lambda () (component-lifecycle component))
                                  :shutdown 20)))))
    (supervisor-start! supervisor)
    (supervisor-shutdown! supervisor)
    (test-equal "unsupported grace falls back to force" 1
                (component-kill-count component))
    (test-equal "physical outcome is preserved" 'killed
                (lifecycle-outcome-reason
                 (field (supervisor-child-status supervisor 'worker) 'outcome)))
    (test-equal "supervised shutdown remains expected" 'shutdown
                (field (supervisor-child-status supervisor 'worker) 'exit-reason)))
  (let* ((component (make-component :graceful? #f :forceful? #f))
         (lifecycle (component-lifecycle component))
         (supervisor
          (make-supervisor
           (list (make-child-spec 'worker (lambda () lifecycle) :shutdown 0)))))
    (supervisor-start! supervisor)
    (test-error "unavailable force is not reported as successful shutdown"
                supervisor-shutdown-error?
                (supervisor-shutdown! supervisor))
    (test-assert "incomplete shutdown is not running"
                 (not (supervisor-running? supervisor)))
    (test-eq "unfinished execution remains available for recovery" lifecycle
             (supervisor-child-ref supervisor 'worker))
    (component-finish! component 'normal)
    (supervisor-shutdown! supervisor)
    (test-equal "shutdown can be completed after external recovery" #f
                (supervisor-child-ref supervisor 'worker)))
  (let ((report #f))
    (let* ((lifecycle
            (make-lifecycle (lambda () #t)
                            (lambda (callback) (set! report callback) #f)
                            :kill (lambda () #t)))
           (supervisor
            (make-supervisor
             (list (make-child-spec 'worker (lambda () lifecycle) :shutdown 0)))))
      (supervisor-start! supervisor)
      (let ((before (monotonic-microsecond)))
        (test-error "a non-completing kill request is a bounded shutdown failure"
                    supervisor-shutdown-error?
                    (supervisor-shutdown! supervisor))
        (test-assert "force completion wait respects its deadline"
                     (<= 1000000 (- (monotonic-microsecond) before) 2000000)))
      (report 'normal)
      (supervisor-shutdown! supervisor))))

(test-group "Group retirement and startup ordering"
  (let ((components (make-eqv-hashtable))
        (events (make-shared-queue))
        (lock (make-mutex))
        (starts '())
        (stops '()))
    (let ((supervisor
           (make-supervisor
            (map
             (lambda (id)
               (make-child-spec
                id
                (lambda ()
                  (let ((component
                         (make-component
                          :start-action
                          (lambda (lifecycle)
                            (with-lock lock (set! starts (cons id starts))))
                          :finish-action
                          (lambda (component started?)
                            (with-lock lock (set! stops (cons id stops)))))))
                    (hashtable-set! components id component)
                    (component-lifecycle component)))
                :shutdown 0))
             '(0 1 2))
            :strategy 'one-for-all
            :event-handler (lambda (event) (shared-queue-put! events event)))))
      (with-supervisor
       supervisor
       (lambda (supervisor)
         (with-lock lock (set! starts '()))
         (component-finish! (hashtable-ref components 1 #f) 'exception)
         (await-generations supervisor events '(2 2 2))
         (test-equal "retire live group members in reverse specification order"
                     '(1 2 0) (with-lock lock (reverse stops)))
         (test-equal "start replacements in specification order"
                     '(0 1 2) (with-lock lock (reverse starts))))))))

(test-group "Coalesced simultaneous group failures"
  (for-each
   (lambda (strategy expected)
     (let ((components (make-eqv-hashtable))
           (calls (make-eqv-hashtable))
           (lock (make-mutex))
           (events (make-shared-queue))
           (entered (make-shared-queue))
           (release (make-shared-queue)))
       (let ((supervisor
              (make-supervisor
               (map
                (lambda (id)
                  (make-child-spec
                   id
                   (lambda ()
                     (let* ((count
                             (with-lock lock
                               (let ((count (+ (hashtable-ref calls id 0) 1)))
                                 (hashtable-set! calls id count) count)))
                            (component
                             (make-component
                              :start-action
                              (lambda (lifecycle)
                                (when (and (= id 0) (= count 2))
                                  (shared-queue-put! entered #t)
                                  (shared-queue-get! release))))))
                       (with-lock lock (hashtable-set! components id component))
                       (component-lifecycle component)))
                   :shutdown 0))
                '(0 1 2 3))
               :strategy strategy :max-restarts 20
               :event-handler (lambda (event) (shared-queue-put! events event)))))
         (with-supervisor
          supervisor
          (lambda (supervisor)
            (let ((manual
                   (thread-start!
                    (make-thread (lambda () (supervisor-restart-child! supervisor 0))))))
              (shared-queue-get! entered 2)
              (for-each
               (lambda (id)
                 (component-finish!
                  (with-lock lock (hashtable-ref components id #f)) 'exception))
               '(1 2 3))
              (shared-queue-put! release #t)
              (thread-join! manual 2)
              (await-generations supervisor events expected)
              (test-equal "overlapping failures produce only one restart wave"
                          expected
                          (map (lambda (id)
                                 (with-lock lock (hashtable-ref calls id 0)))
                               '(0 1 2 3)))))))))
   '(one-for-all rest-for-one)
   '((3 2 2 2) (2 2 2 2))))

(test-group "Configurable error reporting"
  (test-error "reporter must be a procedure" assertion-violation?
              (make-supervisor '() :error-reporter #f))
  (let ((reports (make-shared-queue))
        (events (make-shared-queue))
        (exception (condition (make-error) (make-message-condition "event failed"))))
    (let ((supervisor
           (parameterize
               ((*supervisor-error-reporter*
                 (lambda (who exception context)
                   (shared-queue-put! reports (list who exception context)))))
             (make-supervisor
            (list (make-child-spec
                   'reporting-worker
                   (lambda () (component-lifecycle (make-component)))
                   :restart-policy 'temporary :metadata 'worker-metadata))
            :event-handler
            (lambda (event)
              (if (eq? (field event 'type) 'child-started)
                  (begin
                    (set-cdr! (assq 'child-id event) 'corrupted)
                    (raise exception))
                  (shared-queue-put! events event)))))))
      (with-supervisor
       supervisor
       (lambda (supervisor)
         (let* ((failure (shared-queue-get! reports 2))
                (context (caddr failure)))
           (test-eq "event failure identifies the operation"
                    'supervisor-event-handler (car failure))
           (test-eq "event failure preserves the original condition components"
                    (car (simple-conditions exception))
                    (car (simple-conditions (cadr failure))))
           (test-equal "event failure preserves the condition message" "event failed"
                       (condition-message (cadr failure)))
           (test-eq "event failure identifies the supervisor" supervisor
                    (field context 'supervisor))
           (test-eq "event failure identifies the action" 'event-handler
                    (field context 'action))
           (test-eq "event failure retains identity despite callback mutation"
                    'reporting-worker (field context 'child-id))
           (test-equal "event failure identifies the generation" 1
                       (field context 'generation))
           (test-eq "event failure retains application metadata" 'worker-metadata
                    (field context 'metadata)))
         (await-event events 'supervisor-started #f)
         (test-assert "reporting does not stall supervision"
                      (supervisor-running? supervisor))))))
  (let ((reports (make-shared-queue))
        (events (make-shared-queue))
        (trigger #f)
        (recover #f)
        (attempts 0)
        (controller-error (make-error))
        (shutdown-failure (make-i/o-error)))
    (let ((supervisor
           (make-supervisor
            (list
             (make-child-spec
              'blocked
              (lambda ()
                (make-lifecycle
                 (lambda () #t)
                 (lambda (report) (set! recover report) #f)
                 :terminate (lambda () (raise shutdown-failure)))))
             (make-child-spec
              'crashing
              (lambda ()
                (let ((report #f))
                  (set! attempts (+ attempts 1))
                  (make-lifecycle
                   (lambda ()
                     (when (> attempts 1)
                       (report 'normal)
                       (raise controller-error)))
                   (lambda (callback)
                     (set! report callback)
                     (set! trigger callback)
                     #f)
                   :terminate (lambda () (report 'shutdown)))))
              :shutdown 0))
            :event-handler (lambda (event) (shared-queue-put! events event))
            :error-reporter
            (lambda (who exception context)
              (shared-queue-put! reports (list who exception context))))))
      (dynamic-wind
          (lambda () (supervisor-start! supervisor))
          (lambda ()
            (trigger 'exception)
            (await-event events 'supervisor-failed #f)
            (let* ((failure (shared-queue-get! reports 2))
                   (context (caddr failure)))
              (test-eq "controller cleanup uses the configured reporter"
                       'supervisor-controller (car failure))
              (test-eq "secondary shutdown condition is preserved" shutdown-failure
                       (cadr failure))
              (test-eq "secondary report identifies the child" 'blocked
                       (field context 'child-id))
              (test-equal "secondary report identifies the generation" 1
                          (field context 'generation))
              (test-eq "secondary report identifies the action" 'shutdown
                       (field context 'action))
              (test-eq "secondary report permits execution inspection"
                       (supervisor-child-ref supervisor 'blocked)
                       (field context 'lifecycle)))
            (test-error "shutdown still surfaces the original controller failure"
                        error? (supervisor-shutdown! supervisor))
            (let ((failure (shared-queue-get! reports 2)))
              (test-eq "shutdown retry uses the configured reporter"
                       'supervisor-shutdown! (car failure))
              (test-eq "retry preserves the secondary condition" shutdown-failure
                       (cadr failure))))
          (lambda ()
            (recover 'normal)
            (supervisor-shutdown! supervisor))))))

(test-end)
