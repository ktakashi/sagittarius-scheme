;;; -*- mode:scheme; coding:utf-8 -*-
;;;
;;; util/concurrent/actor.scm - Actor lifecycle and supervision tests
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
        (util concurrent actor)
        (util concurrent lifecycle)
        (util concurrent shared-queue)
        (only (srfi :1 lists) iota)
        (srfi :64 testing))

(test-begin "Actor lifecycle and supervision")

(define-condition-type &worker-failure &error
  make-worker-failure worker-failure?
  (source worker-failure-source))

(define failure
  (condition (make-worker-failure 'worker)
             (make-message-condition "supervised worker failed")))

(define (reported-failure? exception)
  (and (worker-failure? exception)
       (eq? (worker-failure-source exception) 'worker)
       (message-condition? exception)
       (string=? (condition-message exception) (condition-message failure))))

(define (field snapshot key) (cdr (assq key snapshot)))

(define (make-worker)
  (make-shared-queue-channel-actor
   (lambda (input output)
     (let loop ()
       (case (input)
         ((normal) 'done)
         ((crash) (raise failure))
         ((ping) (output 'pong) (loop))
         (else (loop)))))
   #f))

(define (await-event events type id)
  (let ((deadline (+ (monotonic-microsecond) 2000000)))
    (let loop ()
      (let* ((remaining (- deadline (monotonic-microsecond)))
             (event (and (positive? remaining)
                         (shared-queue-get! events
                                            (/ remaining 1000000.0) #f))))
        (unless event
          (assertion-violation 'await-event "lifecycle event timed out" type id))
        (if (and (eq? type (field event 'type))
                 (equal? id (field event 'child-id)))
            event
            (loop))))))

(define (await-generations supervisor events generation)
  (let ((deadline (+ (monotonic-microsecond) 2000000)))
    (let loop ()
      (if (for-all (lambda (child)
                     (and (eq? (field child 'state) 'running)
                          (= (field child 'generation) generation)))
                   (actor-supervisor-children supervisor))
          #t
          (let ((remaining (- deadline (monotonic-microsecond))))
            (unless (and (positive? remaining)
                         (shared-queue-get! events
                                            (/ remaining 1000000.0) #f))
              (assertion-violation 'await-generations
                                   "child generation timed out" generation))
            (loop))))))

(define (call-with-running-supervisor supervisor proc)
  (dynamic-wind
      (lambda () (actor-supervisor-start! supervisor))
      (lambda () (proc supervisor))
      (lambda () (actor-supervisor-shutdown! supervisor))))

(define (terminated? actor)
  (guard (e ((terminated-thread-exception? e) #t))
    (actor-wait! actor 0 'timeout)
    #f))

(test-group "Lifecycle reporter integration"
  (let* ((reports (make-shared-queue))
         (actor (make-worker))
         (lifecycle
          (parameterize
              ((*lifecycle-error-reporter*
                (lambda (who exception context)
                  (shared-queue-put! reports (list who exception context)))))
            (make-actor-lifecycle actor))))
    (lifecycle-watch! lifecycle (lambda (lifecycle outcome) (raise failure)))
    (lifecycle-kill! lifecycle)
    (let* ((report (shared-queue-get! reports 2))
           (context (caddr report)))
      (test-eq "actor adapters capture the lifecycle reporter at construction"
               'lifecycle-watch! (car report))
      (test-assert "actor watcher failures preserve the original condition"
                   (reported-failure? (cadr report)))
      (test-eq "actor watcher diagnostics identify the lifecycle"
               lifecycle (field context 'lifecycle))
      (test-eq "actor watcher diagnostics identify the action"
               'watch (field context 'action)))))

(test-group "Argument validation and snapshots"
  (test-error "child positional arguments" assertion-violation?
              (make-actor-child-spec 'worker))
  (test-error "supervisor positional argument" assertion-violation?
              (make-actor-supervisor))
  (test-error "start must be a procedure" assertion-violation?
              (make-actor-child-spec 'worker #f))
  (for-each
   (lambda (options)
     (test-error (format "invalid child options ~a" options) condition?
                 (apply make-actor-child-spec 'worker make-worker options)))
   '((:restart-policy invalid)
     (:unknown #t)
     (:shutdown)
     (shutdown 1)
     (:shutdown -1)
     (:shutdown #f)
     (:shutdown 1.5)
     (:shutdown +inf.0)))
  (for-each
   (lambda (options)
     (test-error "invalid supervisor options" condition?
                 (apply make-actor-supervisor '() options)))
   '((:strategy invalid)
     (:unknown #t)
     (:max-restarts)
     (:max-restarts -1)
     (:max-restarts 1.0)
     (:restart-window 0)
     (:restart-window -1)
     (:restart-window +inf.0)
     (:restart-window +nan.0)
     (:event-handler #t)))
  (test-error "children must be a proper list" assertion-violation?
              (make-actor-supervisor #f))
  (test-error "children must be specifications" assertion-violation?
              (make-actor-supervisor '(worker)))
  (test-error "duplicate child IDs" assertion-violation?
              (make-actor-supervisor
               (list (make-actor-child-spec "same" make-worker)
                     (make-actor-child-spec (string-copy "same") make-worker))))
  (let* ((specs (list (make-actor-child-spec 'worker make-worker)))
         (supervisor (make-actor-supervisor specs))
         (snapshot (actor-supervisor-child-status supervisor 'worker)))
    (test-equal "default restart policy" 'permanent
                (field snapshot 'restart-policy))
    (test-equal "default bounded shutdown" 5000 (field snapshot 'shutdown))
    (test-equal "not started" '(stopped 0 #f)
                (map (lambda (key) (field snapshot key))
                     '(state generation actor)))
    (set-car! specs (make-actor-child-spec 'replacement make-worker))
    (set-cdr! (assq 'state snapshot) 'corrupted)
    (test-equal "detached status snapshot" 'stopped
                (field (actor-supervisor-child-status supervisor 'worker) 'state))
    (test-equal "ordered child specifications are copied" '(worker)
                (map (lambda (child) (field child 'id))
                     (actor-supervisor-children supervisor)))
    (test-error "unknown child lookup" assertion-violation?
                (actor-supervisor-child-ref supervisor 'unknown))
    (test-error "unknown child status" assertion-violation?
                (actor-supervisor-child-status supervisor 'unknown))
    (test-error "manual control requires a running supervisor"
                assertion-violation?
                (actor-supervisor-stop-child! supervisor 'worker))))

(test-group "Restart policies and exit classification"
  (for-each
   (lambda (policy)
     (for-each
      (lambda (reason)
        (let* ((events (make-shared-queue))
               (calls 0)
               (supervisor
                (make-actor-supervisor
                 (list (make-actor-child-spec
                        'worker
                        (lambda () (set! calls (+ calls 1)) (make-worker))
                        :restart-policy policy :shutdown 0))
                 :event-handler (lambda (event)
                                  (shared-queue-put! events event)))))
          (call-with-running-supervisor
           supervisor
           (lambda (supervisor)
             (let ((original (actor-supervisor-child-ref supervisor 'worker)))
               (if (eq? reason 'killed)
                   (actor-terminate! original)
                   (actor-send-message! original
                                        (if (eq? reason 'normal)
                                            'normal 'crash)))
               (let ((exit (await-event events
                                        (if (eq? reason 'normal)
                                            'child-exited 'child-failed)
                                        'worker)))
                 (test-equal "classified exit" reason (field exit 'exit-reason))
                 (when (eq? reason 'exception)
                   (test-assert "original exception components are preserved"
                                (reported-failure? (field exit 'exception)))))
               (if (or (eq? policy 'permanent)
                       (and (eq? policy 'transient)
                            (not (eq? reason 'normal))))
                   (let ((started (await-event events 'child-started 'worker)))
                     (test-equal "successful replacement generation" 2
                                 (field started 'generation))
                     (test-assert "replacement is a fresh actor"
                                  (not (eq? original
                                            (actor-supervisor-child-ref
                                             supervisor 'worker))))
                     (test-equal "only one replacement" 2 calls))
                   (let ((status (actor-supervisor-child-status supervisor 'worker)))
                     (test-equal "no automatic replacement" 1 calls)
                     (test-equal "non-restarting child state"
                                 (if (eq? reason 'normal) 'stopped 'failed)
                                 (field status 'state))
                     (test-equal "no active actor after exit" #f
                                 (actor-supervisor-child-ref supervisor 'worker)))))))))
      '(normal exception killed)))
   '(permanent transient temporary)))

(test-group "Initialization failures and fresh instances"
  (let* ((events (make-shared-queue))
         (first? #t)
         (supervisor
          (make-actor-supervisor
           (list (make-actor-child-spec
                  'worker
                  (lambda ()
                    (let ((actor (make-worker)))
                      (when first?
                        (set! first? #f)
                        (actor-start! actor)
                        (actor-terminate! actor))
                      actor))
                  :restart-policy 'transient :shutdown 0))
           :event-handler (lambda (event) (shared-queue-put! events event)))))
    (call-with-running-supervisor
     supervisor
     (lambda (supervisor)
       (test-equal "termination before the factory returns is killed"
                   'killed
                   (field (await-event events 'child-failed 'worker) 'exit-reason))
       (test-equal "transient child recovers from early termination" 2
                   (field (await-event events 'child-started 'worker)
                          'generation)))))
  (let* ((events (make-shared-queue))
         (supervisor
          (make-actor-supervisor
           (list (make-actor-child-spec
                  'worker
                  (lambda ()
                    (let ((actor (make-worker)))
                      (actor-start! actor)
                      (actor-send-message! actor 'normal)
                      (actor-wait! actor)
                      (actor-terminate! actor)
                      actor))
                  :restart-policy 'transient :shutdown 0))
           :event-handler (lambda (event) (shared-queue-put! events event)))))
    (call-with-running-supervisor
     supervisor
     (lambda (supervisor)
       (test-equal "redundant termination cannot change a completed exit"
                   'normal
                   (field (await-event events 'child-exited 'worker) 'exit-reason))
       (test-equal "completed transient child is not restarted" 1
                   (field (actor-supervisor-child-status supervisor 'worker)
                          'generation)))))
  (for-each
   (lambda (invalid?)
     (let* ((events (make-shared-queue))
            (calls 0)
            (supervisor
             (make-actor-supervisor
              (list (make-actor-child-spec
                     'worker
                     (lambda ()
                       (set! calls (+ calls 1))
                       (if (= calls 1)
                           (if invalid? 'not-an-actor (raise failure))
                           (make-worker)))
                     :shutdown 0))
              :event-handler (lambda (event)
                               (shared-queue-put! events event)))))
       (call-with-running-supervisor
        supervisor
        (lambda (supervisor)
          (let ((failed (await-event events 'child-failed 'worker)))
            (test-equal "startup failure classification" 'start-failed
                        (field failed 'exit-reason))
            (test-equal "failed start does not increment generation" 0
                        (field failed 'generation))
            (test-assert "startup failure has a condition"
                         (condition? (field failed 'exception))))
          (test-equal "recovered first generation" 1
                      (field (await-event events 'child-started 'worker)
                             'generation))
          (test-equal "start thunk was invoked again" 2 calls)))))
   '(#f #t))
  (let* ((events (make-shared-queue))
         (supervisor
          (make-actor-supervisor
           (list (make-actor-child-spec 'worker (lambda () (raise #f))
                                  :restart-policy 'temporary))
           :event-handler (lambda (event) (shared-queue-put! events event)))))
    (call-with-running-supervisor
     supervisor
     (lambda (supervisor)
       (let ((failed (await-event events 'child-failed 'worker)))
         (test-equal "non-condition startup failure is classified"
                     'start-failed (field failed 'exit-reason))
         (test-equal "arbitrary raised values are preserved" #f
                     (field failed 'exception))
         (test-assert "raising #f does not crash the controller"
                      (actor-supervisor-running? supervisor))))))
  (let* ((events (make-shared-queue))
         (calls 0)
         (supervisor
          (make-actor-supervisor
           (list (make-actor-child-spec
                  'worker (lambda () (set! calls (+ calls 1)) (raise failure))))
           :max-restarts 2
           :event-handler (lambda (event) (shared-queue-put! events event)))))
    (call-with-running-supervisor
     supervisor
     (lambda (supervisor)
       (let ((limit (await-event events 'restart-limit-exceeded 'worker)))
         (test-equal "failed retries consume restart budget" 3 calls)
         (test-equal "unsuccessful retries retain generation" 0
                     (field limit 'generation))
         (test-assert "limit retains the last exception"
                      (reported-failure? (field limit 'exception)))
         (test-equal "exhausted child is failed" 'failed
                     (field (actor-supervisor-child-status supervisor 'worker) 'state))
         (test-assert "limit does not stop the supervisor control loop"
                      (actor-supervisor-running? supervisor))))))
  (let* ((events (make-shared-queue))
         (cached (make-worker))
         (supervisor
          (make-actor-supervisor
           (list (make-actor-child-spec 'worker (lambda () cached) :shutdown 0))
           :max-restarts 1
           :event-handler (lambda (event) (shared-queue-put! events event)))))
    (call-with-running-supervisor
     supervisor
     (lambda (supervisor)
       (actor-send-message! cached 'crash)
       (let ((failed (await-event events 'child-restart-failed 'worker)))
         (test-equal "reused actor is an initialization failure"
                     'start-failed (field failed 'exit-reason))
         (test-assert "reused actor has a diagnostic condition"
                      (assertion-violation? (field failed 'exception))))
       (await-event events 'restart-limit-exceeded 'worker)
       (test-equal "reuse cannot increment generation" 1
                   (field (actor-supervisor-child-status supervisor 'worker)
                          'generation)))))
  (let* ((calls 0)
         (events (make-shared-queue))
         (supervisor
          (make-actor-supervisor
           (list (make-actor-child-spec
                  'worker (lambda () (set! calls (+ calls 1)) (raise failure))
                  :restart-policy 'temporary))
           :event-handler (lambda (event) (shared-queue-put! events event)))))
    (call-with-running-supervisor
     supervisor
     (lambda (supervisor)
       (await-event events 'child-failed 'worker)
       (test-equal "temporary startup failure is not retried" 1 calls)
       (test-equal "failed startup has no actor" #f
                   (actor-supervisor-child-ref supervisor 'worker))))))

(test-group "One-for-one and restart windows"
  (let* ((events (make-shared-queue))
         (supervisor
          (make-actor-supervisor
           (map (lambda (id) (make-actor-child-spec id make-worker :shutdown 0))
                '(first second third))
           :event-handler (lambda (event) (shared-queue-put! events event)))))
    (call-with-running-supervisor
     supervisor
     (lambda (supervisor)
       (let ((first (actor-supervisor-child-ref supervisor 'first))
             (third (actor-supervisor-child-ref supervisor 'third)))
         (await-event events 'supervisor-started #f)
         (actor-send-message! (actor-supervisor-child-ref supervisor 'second) 'crash)
         (await-event events 'child-started 'second)
         (test-eq "preceding sibling is unchanged"
                  first (actor-supervisor-child-ref supervisor 'first))
         (test-eq "following sibling is unchanged"
                  third (actor-supervisor-child-ref supervisor 'third))
         (test-equal "ordered generations" '(1 2 1)
                     (map (lambda (child) (field child 'generation))
                          (actor-supervisor-children supervisor)))))))
  (let* ((events (make-shared-queue))
         (supervisor
          (make-actor-supervisor
           (list (make-actor-child-spec 'worker make-worker :shutdown 0))
           :max-restarts 1 :restart-window 0.03
           :event-handler (lambda (event) (shared-queue-put! events event)))))
    (call-with-running-supervisor
     supervisor
     (lambda (supervisor)
       (actor-send-message! (actor-supervisor-child-ref supervisor 'worker) 'crash)
       (let ((restart (await-event events 'child-restarting 'worker)))
         (await-event events 'child-started 'worker)
         (let ((deadline (+ (field restart 'timestamp) 31000)))
           (let wait-for-window ()
             (let ((remaining (- deadline (monotonic-microsecond))))
               (when (positive? remaining)
                 (thread-sleep! (/ remaining 1000000.0))
                 (wait-for-window))))))
       (actor-send-message! (actor-supervisor-child-ref supervisor 'worker) 'crash)
       (test-equal "expired restarts no longer consume the budget" 3
                   (field (await-event events 'child-started 'worker)
                          'generation)))))
  (let* ((events (make-shared-queue))
         (calls 0)
         (supervisor
          (make-actor-supervisor
           (map (lambda (id)
                  (make-actor-child-spec id
                                   (lambda ()
                                     (set! calls (+ calls 1))
                                     (make-worker))
                                   :shutdown 0))
                '(first second third))
           :max-restarts 1
           :event-handler (lambda (event) (shared-queue-put! events event)))))
    (call-with-running-supervisor
     supervisor
     (lambda (supervisor)
       (await-event events 'supervisor-started #f)
       (for-each (lambda (child)
                   (actor-send-message! (field child 'actor) 'crash))
                 (actor-supervisor-children supervisor))
       (let wait-for-limit ()
         (let ((event (shared-queue-get! events 2 #f)))
           (unless event (error 'wait-for-limit "restart limit timed out"))
           (unless (eq? (field event 'type) 'restart-limit-exceeded)
             (wait-for-limit))))
       (for-each (lambda (id) (actor-supervisor-stop-child! supervisor id))
                 '(first second third))
       (test-equal "simultaneous failures share one restart budget" 4 calls)))))

(test-group "Manual control and stale lifecycle reports"
  (let* ((events (make-shared-queue))
         (calls 0)
         (supervisor
          (make-actor-supervisor
           (list (make-actor-child-spec
                  'worker (lambda () (set! calls (+ calls 1)) (make-worker))
                  :shutdown 0))
           :event-handler (lambda (event) (shared-queue-put! events event)))))
    (call-with-running-supervisor
     supervisor
     (lambda (supervisor)
       (let* ((original (actor-supervisor-child-ref supervisor 'worker))
              (restart (actor-supervisor-restart-child! supervisor 'worker)))
         (test-equal "manual restart generation" 2 (field restart 'generation))
         (test-assert "manual restart retires the old actor" (terminated? original))
         (test-equal "manual stop state" 'stopped
                     (field (actor-supervisor-stop-child! supervisor 'worker) 'state))
         (let collect ((restarting 0) (unexpected 0))
           (let* ((event (shared-queue-get! events 2 #f))
                  (type (and event (field event 'type))))
             (unless event (error 'collect "manual lifecycle events timed out"))
             (if (and (eq? type 'child-stopped)
                      (= (field event 'generation) 2))
                 (begin
                   (test-equal "no stale-generation restart" 1 restarting)
                   (test-equal "no stale-generation failure event" 0 unexpected))
                 (collect (+ restarting (if (eq? type 'child-restarting) 1 0))
                          (+ unexpected
                             (if (memq type '(child-exited child-failed)) 1 0))))))
         (test-equal "stale reports cannot create another instance" 2 calls)
         (test-equal "manual restart reenables a stopped child" 3
                     (field (actor-supervisor-restart-child! supervisor 'worker)
                            'generation))))))
  (let ((supervisor
         (make-actor-supervisor
          (list (make-actor-child-spec 'worker make-worker :shutdown 0))
          :max-restarts 0)))
    (call-with-running-supervisor
     supervisor
     (lambda (supervisor)
       (let ((original (actor-supervisor-child-ref supervisor 'worker)))
         (test-error "manual restarts cannot bypass intensity"
                     assertion-violation?
                     (actor-supervisor-restart-child! supervisor 'worker))
         (test-eq "rejected manual restart preserves the active child"
                  original (actor-supervisor-child-ref supervisor 'worker))))))
  (let ((supervisor
         (make-actor-supervisor
          (list (make-actor-child-spec 'worker make-worker
                                 :restart-policy 'temporary :shutdown 200))
          :max-restarts 1 :restart-window 0.1)))
    (call-with-running-supervisor
     supervisor
     (lambda (supervisor)
       (actor-supervisor-restart-child! supervisor 'worker)
       (let ((actor (actor-supervisor-child-ref supervisor 'worker)))
         (actor-send-message! actor 'normal)
         (actor-wait! actor 2))
       (test-error "manual intensity is measured at restart, not before shutdown"
                   assertion-violation?
                   (actor-supervisor-restart-child! supervisor 'worker))))))

(test-group "Bounded shutdown and shutdown races"
  (let* ((events (make-shared-queue))
         (supervisor
          (make-actor-supervisor
           (list (make-actor-child-spec 'worker make-worker :shutdown 100))
           :event-handler (lambda (event) (shared-queue-put! events event)))))
    (actor-supervisor-start! supervisor)
    (let ((actor (actor-supervisor-child-ref supervisor 'worker)))
      (actor-send-message! actor 'normal)
      (actor-supervisor-shutdown! supervisor)
      (test-equal "graceful completion is not force terminated" 'finished
                  (actor-state actor))
      (let ((stopped (await-event events 'child-stopped 'worker)))
        (test-equal "expected shutdown reason" 'shutdown
                    (field stopped 'exit-reason))
        (test-equal "graceful shutdown flag" #f (field stopped 'forced?)))))
  (let* ((events (make-shared-queue))
         (calls 0)
         (supervisor
          (make-actor-supervisor
           (list (make-actor-child-spec
                  'worker (lambda () (set! calls (+ calls 1)) (make-worker))
                  :shutdown 40))
           :event-handler (lambda (event) (shared-queue-put! events event)))))
    (actor-supervisor-start! supervisor)
    (let ((actor (actor-supervisor-child-ref supervisor 'worker))
          (before (monotonic-microsecond)))
      (actor-supervisor-shutdown! supervisor)
      (let ((elapsed (- (monotonic-microsecond) before)))
        (test-assert "grace period was applied" (>= elapsed 40000))
        (test-assert "shutdown is bounded" (< elapsed 600000)))
      (test-assert "overdue child is force terminated" (terminated? actor))
      (test-equal "shutdown does not restart permanent children" 1 calls)
      (test-equal "forced termination is still expected shutdown" 'shutdown
                  (field (actor-supervisor-child-status supervisor 'worker)
                         'exit-reason))
      (test-equal "forced shutdown event" #t
                  (field (await-event events 'child-stopped 'worker) 'forced?))))
  (let* ((events (make-shared-queue))
         (calls 0)
         (supervisor
          (make-actor-supervisor
           (list (make-actor-child-spec
                  'worker (lambda () (set! calls (+ calls 1)) (make-worker))
                  :shutdown 1000))
           :event-handler (lambda (event) (shared-queue-put! events event)))))
    (actor-supervisor-start! supervisor)
    (let* ((actor (actor-supervisor-child-ref supervisor 'worker))
           (shutdown (thread-start!
                      (make-thread (lambda ()
                                     (actor-supervisor-shutdown! supervisor))))))
      (await-event events 'supervisor-shutting-down #f)
      (actor-send-message! actor 'crash)
      (thread-join! shutdown 2)
      (test-equal "failure during shutdown does not restart" 1 calls)
      (test-assert "racing exception remains available"
                   (reported-failure?
                    (field (actor-supervisor-child-status supervisor 'worker)
                           'exception)))))
  (let* ((entered (make-shared-queue))
         (release (make-shared-queue))
         (supervisor
          (make-actor-supervisor
           (list (make-actor-child-spec
                  'worker
                  (lambda ()
                    (shared-queue-put! entered #t)
                    (shared-queue-get! release)
                    (make-worker))
                  :shutdown 0))))
         (starter (thread-start!
                   (make-thread (lambda () (actor-supervisor-start! supervisor))))))
    (shared-queue-get! entered 2)
    (let ((shutdown (thread-start!
                     (make-thread (lambda ()
                                    (actor-supervisor-shutdown! supervisor)))))
          (deadline (+ (monotonic-microsecond) 2000000)))
      (let wait-for-shutdown ()
        (when (actor-supervisor-running? supervisor)
          (when (>= (monotonic-microsecond) deadline)
            (error 'wait-for-shutdown "shutdown flag timed out"))
          (thread-yield!)
          (wait-for-shutdown)))
      (shared-queue-put! release #t)
      (thread-join! starter 2)
      (thread-join! shutdown 2)
      (test-equal "in-flight startup is retired on shutdown" #f
                  (actor-supervisor-child-ref supervisor 'worker)))))

(test-group "Event isolation and monotonic event timestamps"
  (let* ((events (make-shared-queue))
         (errors (open-output-string))
         (supervisor
          (make-actor-supervisor
           (list (make-actor-child-spec 'worker make-worker :shutdown 0
                                  :metadata 'application-data))
           :error-reporter
           (lambda (who exception context)
             (write (list who exception context) errors))
           :event-handler
           (lambda (event)
             (shared-queue-put! events event)
             (when (eq? (field event 'type) 'child-failed)
               (error 'event-handler "callback failed"))))))
    (parameterize ((current-error-port errors))
      (call-with-running-supervisor
       supervisor
       (lambda (supervisor)
         (let* ((before (monotonic-microsecond))
                (actor (actor-supervisor-child-ref supervisor 'worker)))
           (await-event events 'supervisor-started #f)
           (actor-send-message! actor 'crash)
           (let* ((failed (await-event events 'child-failed 'worker))
                  (started (await-event events 'child-started 'worker)))
             (test-assert "event callback exception does not stop restart"
                          (actor-supervisor-running? supervisor))
             (test-assert "event timestamps use the native monotonic clock"
                          (<= before (field failed 'timestamp)
                              (monotonic-microsecond)))
             (test-assert "event timestamps are exact microseconds"
                          (and (integer? (field failed 'timestamp))
                               (exact? (field failed 'timestamp))))
             (test-equal "events identify the same supervisor"
                         (field failed 'supervisor-id)
                         (field started 'supervisor-id))
             (test-equal "event generation identifies the failed instance" 1
                         (field failed 'generation))
             (test-equal "event metadata" 'application-data
                         (field failed 'metadata))
             (test-assert "handler failure is logged"
                          (positive? (string-length
                                      (get-output-string errors))))))))))
  (let* ((blocked (make-shared-queue))
         (created (make-shared-queue))
         (never (make-shared-queue))
         (supervisor
          (make-actor-supervisor
           (list (make-actor-child-spec
                  'worker
                  (lambda ()
                    (let ((actor (make-worker)))
                      (shared-queue-put! created actor)
                      actor))
                  :shutdown 0))
           :event-handler
           (lambda (event)
             (when (eq? (field event 'type) 'supervisor-starting)
               (shared-queue-put! blocked (current-thread))
               (shared-queue-get! never))))))
    (actor-supervisor-start! supervisor)
    (let ((dispatcher (shared-queue-get! blocked 2))
          (original (shared-queue-get! created 2)))
      (actor-send-message! original 'crash)
      (let ((replacement (shared-queue-get! created 2)))
        (test-assert "slow callback does not block replacement creation"
                     (and (actor? replacement) (not (eq? original replacement))))
        (actor-send-message! replacement 'ping)
        (test-equal "replacement processes application messages" 'pong
                    (actor-receive-message! replacement 2 'timeout)))
      (let ((before (monotonic-microsecond)))
        (actor-supervisor-shutdown! supervisor)
        (test-assert "slow callback cannot block shutdown"
                     (< (- (monotonic-microsecond) before) 600000)))
      (test-assert "blocked event dispatcher does not leak"
                   (guard (e ((terminated-thread-exception? e) #t))
                     (thread-join! dispatcher 0 'timeout)
                     #f)))))

(test-group "Repeated cycles, concurrent snapshots, and crash stress"
  (let ((supervisor (make-actor-supervisor '())))
    (do ((cycle 0 (+ cycle 1))) ((= cycle 5))
      (actor-supervisor-start! supervisor)
      (test-assert "empty supervisor runs" (actor-supervisor-running? supervisor))
      (actor-supervisor-shutdown! supervisor)
      (test-assert "empty supervisor stops"
                   (not (actor-supervisor-running? supervisor)))))
  (let ((supervisor
         (make-actor-supervisor
          (list (make-actor-child-spec 'worker make-worker :shutdown 0)))))
    (do ((generation 1 (+ generation 1))) ((> generation 5))
      (actor-supervisor-start! supervisor)
      (let ((actor (actor-supervisor-child-ref supervisor 'worker)))
        (test-equal "generation persists across supervisor cycles" generation
                    (field (actor-supervisor-child-status supervisor 'worker)
                           'generation))
        (actor-supervisor-shutdown! supervisor)
        (test-assert "cycle leaves no live child thread" (terminated? actor)))))
  (let* ((events (make-shared-queue))
         (results (make-shared-queue))
         (lock (make-mutex))
         (active (make-eqv-hashtable))
         (maximum (make-eqv-hashtable))
         (supervisor
          (make-actor-supervisor
           (map
            (lambda (id)
              (make-actor-child-spec
               id
               (lambda ()
                 (make-shared-queue-channel-actor
                  (lambda (input output)
                    (dynamic-wind
                        (lambda ()
                          (with-locking-mutex lock
                            (lambda ()
                              (let ((count (+ (hashtable-ref active id 0) 1)))
                                (hashtable-set! active id count)
                                (hashtable-set!
                                 maximum id
                                 (max count (hashtable-ref maximum id 0)))))))
                        (lambda () (input) (raise failure))
                        (lambda ()
                          (with-locking-mutex lock
                            (lambda ()
                              (hashtable-set! active id
                                              (- (hashtable-ref active id 0)
                                                 1)))))))
                  #f))
               :shutdown 0))
            (iota 4))
           :max-restarts 32
           :event-handler (lambda (event) (shared-queue-put! events event)))))
    (call-with-running-supervisor
     supervisor
     (lambda (supervisor)
       (let ((readers
              (map
               (lambda (ignored)
                 (thread-start!
                  (make-thread
                   (lambda ()
                     (shared-queue-put!
                      results
                      (let loop ((remaining 200))
                        (or (zero? remaining)
                            (and
                             (for-all
                              (lambda (child)
                                (if (eq? (field child 'state) 'running)
                                    (and (actor? (field child 'actor))
                                         (positive? (field child 'generation)))
                                    (or (not (field child 'actor))
                                        (and (actor? (field child 'actor))
                                             (positive? (field child 'generation))))))
                              (actor-supervisor-children supervisor))
                             (loop (- remaining 1))))))))))
               (iota 3))))
         (do ((generation 2 (+ generation 1))) ((> generation 5))
           (for-each (lambda (child)
                       (actor-send-message! (field child 'actor) 'crash))
                     (actor-supervisor-children supervisor))
           (await-generations supervisor events generation))
         (for-each (lambda (reader) (thread-join! reader 2)) readers)
         (test-assert "concurrent queries see consistent snapshots"
                      (for-all (lambda (ignored)
                                 (shared-queue-get! results 2 #f))
                               readers))
         (test-assert "at most one active instance per child"
                      (for-all (lambda (id)
                                 (= (hashtable-ref maximum id 0) 1))
                               (iota 4))))))))

(test-group "Direct actor lifecycle adaptation"
  (test-error "adapter requires an actor" assertion-violation?
              (make-actor-lifecycle #f))
  (let* ((actor (make-worker))
         (lifecycle (make-actor-lifecycle actor))
         (notifications (make-shared-queue)))
    (test-assert "actor adapters are generic lifecycles" (lifecycle? lifecycle))
    (test-equal "deferred actor produces a new lifecycle" 'new
                (lifecycle-state lifecycle))
    (lifecycle-watch!
     lifecycle
     (lambda (lifecycle outcome)
       (shared-queue-put! notifications (cons (current-thread) outcome))))
    (lifecycle-start! lifecycle)
    (actor-send-message! actor 'ping)
    (test-equal "adaptation preserves native messaging" 'pong
                (actor-receive-message! actor 2 'timeout))
    (test-error "actors do not pretend to support generic graceful termination"
                lifecycle-unsupported-operation?
                (lifecycle-terminate! lifecycle))
    (actor-send-message! actor 'normal)
    (let* ((outcome (lifecycle-wait lifecycle :timeout 2000))
           (notification (shared-queue-get! notifications 2)))
      (test-equal "native completion maps to normal" 'normal
                  (lifecycle-outcome-reason outcome))
      (test-eq "native completion notifies lifecycle watchers" outcome
               (cdr notification))
      (thread-join! (car notification) 2)
      (test-eq "repeated adapter waits return the same outcome" outcome
               (lifecycle-wait lifecycle))))
  (let* ((actor (make-worker))
         (lifecycle (make-actor-lifecycle actor)))
    (lifecycle-start! lifecycle)
    (actor-send-message! actor 'crash)
    (let ((outcome (lifecycle-wait lifecycle :timeout 2000)))
      (test-equal "native failure maps to exception" 'exception
                  (lifecycle-outcome-reason outcome))
      (test-assert "native failure condition is preserved"
                   (reported-failure? (lifecycle-outcome-exception outcome)))))
  (for-each
   (lambda (start?)
     (let* ((actor (make-worker))
            (lifecycle (make-actor-lifecycle actor)))
       (when start? (lifecycle-start! lifecycle))
       (lifecycle-kill! lifecycle)
       (test-equal "forceful stop works before and after startup" 'killed
                   (lifecycle-outcome-reason
                    (lifecycle-wait lifecycle :timeout 2000)))
       (test-equal "forceful adapter stop uses the native runtime" 'terminated
                   (actor-state actor))))
   '(#f #t))
  (let ((actor (make-worker)))
    (actor-terminate! actor)
    (let* ((lifecycle (make-actor-lifecycle actor))
           (outcome (lifecycle-wait lifecycle :timeout 2000)))
      (test-eq "adopting an actor killed before startup preserves its outcome"
               'killed (lifecycle-outcome-reason outcome))
      (test-eq "late observation cannot replace a killed outcome with normal"
               outcome (lifecycle-wait lifecycle :timeout 0))))
  (let* ((actor (make-shared-queue-channel-actor (lambda (input output) (input))))
         (lifecycle (make-actor-lifecycle actor)))
    (test-equal "already-running actors can be adopted" 'running
                (lifecycle-state lifecycle))
    (test-error "adopted executions cannot start again" lifecycle-state-error?
                (lifecycle-start! lifecycle))
    (lifecycle-kill! lifecycle))
  (let* ((actor (make-worker))
         (lifecycle (make-actor-lifecycle actor)))
    (actor-start! actor)
    (test-error "external startup is a defined adapter startup failure"
                lifecycle-state-error?
                (lifecycle-start! lifecycle))
    (test-equal "failed adapter startup publishes start-failed" 'start-failed
                (lifecycle-outcome-reason (lifecycle-wait lifecycle)))
    (test-assert "invalid adaptation cannot kill an externally started actor"
                 (actor-running? actor))
    (actor-terminate! actor)))

(test-group "Actor strategies delegate to generic supervision"
  (for-each
   (lambda (strategy generations)
     (let* ((events (make-shared-queue))
            (supervisor
             (make-actor-supervisor
              (map (lambda (id) (make-actor-child-spec id make-worker :shutdown 0))
                   '(0 1 2))
              :strategy strategy :max-restarts 10
              :event-handler (lambda (event) (shared-queue-put! events event)))))
       (call-with-running-supervisor
        supervisor
        (lambda (supervisor)
          (await-event events 'supervisor-started #f)
          (actor-send-message! (actor-supervisor-child-ref supervisor 1) 'crash)
          (let ((deadline (+ (monotonic-microsecond) 2000000)))
            (let loop ()
              (let ((children (actor-supervisor-children supervisor)))
                (unless (and (equal? generations
                                    (map (lambda (child) (field child 'generation))
                                         children))
                             (for-all (lambda (child)
                                        (eq? (field child 'state) 'running))
                                      children))
                  (let ((remaining (- deadline (monotonic-microsecond))))
                    (unless (and (positive? remaining)
                                 (shared-queue-get! events (/ remaining 1000000.0) #f))
                      (error 'actor-strategy "strategy recovery timed out"))
                    (loop))))))
          (test-equal "actor strategy generations match the generic engine"
                      generations
                      (map (lambda (child) (field child 'generation))
                           (actor-supervisor-children supervisor)))))))
   '(one-for-one one-for-all rest-for-one)
   '((1 2 1) (2 2 2) (1 2 2))))

(test-end)
