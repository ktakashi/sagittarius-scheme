;;; -*- mode:scheme; coding:utf-8 -*-
;;;
;;; util/concurrent/lifecycle.scm - Generic lifecycle tests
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
        (sagittarius)
        (sagittarius threads)
        (util concurrent lifecycle)
        (util concurrent shared-queue)
        (test concurrent component)
        (only (srfi :13) string-contains)
        (srfi :64 testing))

(test-begin "Generic lifecycle")

(define-condition-type &startup-error &error make-startup-error startup-error?
  (data startup-error-data))
(define startup-error (make-startup-error 'original-data))

(test-group "Construction and validation"
  (test-error "required adapter callbacks" assertion-violation?
              (make-lifecycle (lambda () #t)))
  (for-each
   (lambda (options)
     (test-error "invalid adapter options"
                 (apply make-lifecycle (lambda () #t) (lambda (report) #f)
                        options)))
   '((:terminate #t) (:kill #t) (:started? 1) (:execution-key #f)
     (:unknown #t) (:kill)))
  (let ((lifecycle (component-lifecycle (make-component))))
    (for-each
     (lambda (options)
       (test-error "invalid wait options"
                   (apply lifecycle-wait lifecycle options)))
     '((:timeout -1) (:timeout 0.5) (:timeout +inf.0)
       (:unknown #t) (:timeout)))
    (test-assert "lifecycle records are opaque" (not (record? lifecycle)))))

(test-group "State, outcome, and replay"
  (let* ((notifications (make-shared-queue))
         (component
          (make-component
           :start-action
           (lambda (lifecycle)
             (test-equal "startup is observable" 'starting
                         (lifecycle-state lifecycle))
             (test-error "termination during startup is a defined state error"
                         lifecycle-state-error?
                         (lifecycle-terminate! lifecycle)))))
         (lifecycle (component-lifecycle component))
         (before (monotonic-microsecond)))
    (lifecycle-watch! lifecycle
                      (lambda (lifecycle outcome)
                        (shared-queue-put! notifications
                                           (cons (lifecycle-state lifecycle)
                                                 outcome))))
    (test-equal "initial state" 'new (lifecycle-state lifecycle))
    (lifecycle-start! lifecycle)
    (test-equal "running state" 'running (lifecycle-state lifecycle))
    (test-equal "nonblocking wait times out" #f
                (lifecycle-wait lifecycle :timeout 0))
    (test-equal "timeout does not change state" 'running
                (lifecycle-state lifecycle))
    (test-error "double startup" lifecycle-state-error?
                (lifecycle-start! lifecycle))
    (component-finish! component 'normal :result 42)
    (let* ((outcome (lifecycle-wait lifecycle :timeout 0))
           (notification (shared-queue-get! notifications 2)))
      (test-equal "normal termination state" 'terminated
                  (lifecycle-state lifecycle))
      (test-equal "normal outcome" 'normal (lifecycle-outcome-reason outcome))
      (test-equal "component result" 42 (lifecycle-outcome-result outcome))
      (test-assert "outcomes are opaque" (not (record? outcome)))
      (test-assert "completion timestamp is monotonic"
                   (<= before (lifecycle-outcome-timestamp outcome)
                       (monotonic-microsecond)))
      (test-eq "wait and inspection publish the same object" outcome
               (lifecycle-outcome lifecycle))
      (test-eq "repeated waits return the same outcome" outcome
               (lifecycle-wait lifecycle))
      (test-equal "callbacks see terminal state without holding the lock"
                  'terminated (car notification))
      (test-eq "callback receives the immutable outcome" outcome (cdr notification))
      (lifecycle-watch! lifecycle
                        (lambda (lifecycle completed)
                          (shared-queue-put! notifications completed)))
      (test-eq "late watcher replays the existing outcome" outcome
               (shared-queue-get! notifications 2))
      (lifecycle-terminate! lifecycle)
      (lifecycle-kill! lifecycle)
      (test-eq "termination cannot overwrite the outcome" outcome
               (lifecycle-outcome lifecycle))
      (test-error "terminated instances cannot restart" lifecycle-state-error?
                  (lifecycle-start! lifecycle)))))

(test-group "Capabilities and failure outcomes"
  (let* ((component
          (make-component
           :finish-action
           (lambda (component started?)
             (test-equal "graceful request is observable" 'stopping
                         (lifecycle-state (component-lifecycle component))))))
         (lifecycle (component-lifecycle component)))
    (lifecycle-start! lifecycle)
    (lifecycle-terminate! lifecycle)
    (lifecycle-terminate! lifecycle)
    (test-equal "graceful outcome" 'shutdown
                (lifecycle-outcome-reason (lifecycle-wait lifecycle)))
    (test-equal "termination is idempotent" 1 (component-terminate-count component)))
  (let* ((component (make-component))
         (lifecycle (component-lifecycle component)))
    (lifecycle-start! lifecycle)
    (lifecycle-kill! lifecycle)
    (test-equal "forceful outcome" 'killed
                (lifecycle-outcome-reason (lifecycle-wait lifecycle)))
    (test-equal "forceful request occurs once" 1 (component-kill-count component)))
  (let* ((component (make-component :graceful? #f :forceful? #f))
         (lifecycle (component-lifecycle component)))
    (lifecycle-start! lifecycle)
    (test-error "unsupported graceful termination"
                lifecycle-unsupported-operation?
                (lifecycle-terminate! lifecycle))
    (test-error "unsupported forceful termination"
                lifecycle-unsupported-operation?
                (lifecycle-kill! lifecycle))
    (test-equal "unsupported requests do not pretend to stop" 'running
                (lifecycle-state lifecycle))
    (test-equal "bounded wait does not terminate a component" #f
                (lifecycle-wait lifecycle :timeout 5))
    (component-finish! component 'normal))
  (let* ((component (make-component
                     :start-action (lambda (lifecycle) (raise startup-error))))
         (lifecycle (component-lifecycle component)))
    (test-error "startup exception is surfaced" startup-error?
                (lifecycle-start! lifecycle))
    (let ((outcome (lifecycle-wait lifecycle)))
      (test-equal "startup failure outcome" 'start-failed
                  (lifecycle-outcome-reason outcome))
      (test-assert "startup condition data is preserved"
                   (and (startup-error? (lifecycle-outcome-exception outcome))
                        (eq? (startup-error-data
                              (lifecycle-outcome-exception outcome))
                             'original-data)))))
  (let* ((component (make-component))
         (lifecycle (component-lifecycle component)))
    (lifecycle-start! lifecycle)
    (component-finish! component 'exception :exception startup-error)
    (test-eq "reported exception is preserved" startup-error
             (lifecycle-outcome-exception (lifecycle-wait lifecycle))))
  (let ((report #f))
    (let ((lifecycle
           (make-lifecycle
            (lambda () #t)
            (lambda (callback) (set! report callback) #f)
            :terminate (lambda () (raise startup-error)))))
      (lifecycle-start! lifecycle)
      (test-error "failed termination requests surface the original condition"
                  startup-error? (lifecycle-terminate! lifecycle))
      (test-equal "failed requests do not pretend to terminate" 'running
                  (lifecycle-state lifecycle))
      (test-equal "failed requests cannot publish a fictitious outcome" #f
                  (lifecycle-outcome lifecycle))
      (report 'normal))))

(test-group "Watch cancellation and callback isolation"
  (let-values (((errors e) (open-string-output-port)))
    (define (log-error . args) (put-string errors "error"))
    (parameterize ((*lifecycle-error-reporter* log-error))
      (let* ((component (make-component))
             (lifecycle (component-lifecycle component))
             (entered (make-shared-queue))
             (release (make-shared-queue))
             (called? #f))
	(lifecycle-watch! lifecycle
			  (lambda (lifecycle outcome)
                            (shared-queue-put! entered #t)
                            (shared-queue-get! release)))
	(let ((token (lifecycle-watch! lifecycle
                                       (lambda (lifecycle outcome) (set! called? #t)))))
	  (lifecycle-start! lifecycle)
	  (let ((finisher (thread-start!
			   (make-thread
                            (lambda () (component-finish! component 'normal))))))
            (shared-queue-get! entered 2)
            (test-assert "cancel a notification that has not begun"
			 (lifecycle-unwatch! lifecycle token))
            (test-assert "waiters do not depend on callbacks finishing"
			 (lifecycle-outcome? (lifecycle-wait lifecycle :timeout 0)))
            (shared-queue-put! release #t)
            (thread-join! finisher 2)
            (test-assert "cancelled callback is not invoked" (not called?)))))
      (let* ((component (make-component))
             (lifecycle (component-lifecycle component))
             (called? #f))
	(lifecycle-watch! lifecycle (lambda (lifecycle outcome) (raise #f)))
	(lifecycle-watch! lifecycle
			  (lambda (lifecycle outcome) (set! called? #t)))
	(lifecycle-start! lifecycle)
	(component-finish! component 'normal)
	(test-assert "a failing watcher cannot suppress later notifications" called?)
	(test-assert "watcher errors are logged"
                     (positive? (string-length (get-output-string errors))))))))

(test-group "Concurrent publication, registration, and waiters"
  (let ((report #f)
        (cleanup-count 0)
        (notifications (make-shared-queue)))
    (let ((lifecycle
           (make-lifecycle
            (lambda () #t)
            (lambda (callback)
              (set! report callback)
              (lambda () (set! cleanup-count (+ cleanup-count 1)))))))
      (lifecycle-start! lifecycle)
      (lifecycle-watch! lifecycle
                        (lambda (lifecycle outcome)
                          (shared-queue-put! notifications outcome)))
      (let* ((waiters
              (map (lambda (ignored)
                     (thread-start!
                      (make-thread
                       (lambda () (lifecycle-wait lifecycle :timeout 2000)))))
                   '(1 2 3)))
             (publishers
              (map (lambda (reason)
                     (thread-start! (make-thread (lambda () (report reason)))))
                   '(normal killed))))
        (let ((results (map (lambda (thread) (thread-join! thread 2)) publishers))
              (outcome (lifecycle-wait lifecycle :timeout 2000)))
          (test-equal "only one publisher succeeds" 1
                      (length (filter values results)))
          (test-assert "all waiters receive the same object"
                       (for-all (lambda (thread)
                                  (eq? outcome (thread-join! thread 2)))
                                waiters))
          (test-eq "one completion notification" outcome
                   (shared-queue-get! notifications 2))
          (test-equal "observer registration is cleaned once" 1 cleanup-count)
          (test-assert "no duplicate notification"
                       (shared-queue-empty? notifications))))))
  (do ((iteration 0 (+ iteration 1))) ((= iteration 20))
    (let* ((component (make-component))
           (lifecycle (component-lifecycle component))
           (notifications (make-shared-queue))
           (register
            (thread-start!
             (make-thread
              (lambda ()
                (lifecycle-watch!
                 lifecycle
                 (lambda (lifecycle outcome)
                   (shared-queue-put! notifications outcome))))))))
      (lifecycle-start! lifecycle)
      (component-finish! component 'normal)
      (thread-join! register 2)
      (test-eq "racing registration receives completion exactly once"
               (lifecycle-outcome lifecycle)
               (shared-queue-get! notifications 2))
      (test-assert "registration race does not duplicate callbacks"
                   (shared-queue-empty? notifications)))))

(test-group "Configurable error reporting"
  (test-error "invalid default reporter is rejected at construction"
              assertion-violation?
              (parameterize ((*lifecycle-error-reporter* #f))
                (make-lifecycle (lambda () #t) (lambda (report) #f))))
  (let ((reports (make-shared-queue)))
    (let* ((component
            (parameterize
                ((*lifecycle-error-reporter*
                  (lambda (who exception context)
                    (shared-queue-put! reports exception))))
              (make-component)))
           (lifecycle (component-lifecycle component)))
      (lifecycle-watch! lifecycle (lambda (lifecycle outcome) (raise startup-error)))
      (lifecycle-start! lifecycle)
      (component-finish! component 'normal)
      (test-eq "derived adapters capture the reporter at construction"
	       startup-error
               (shared-queue-get! reports 2))))
  (let ((output (open-output-string))
        (errors (open-output-string))
        (report #f))
    (let ((lifecycle
           (make-lifecycle
            (lambda () #t)
            (lambda (callback)
              (set! report callback)
              (callback 'normal)
              (lambda () (raise startup-error)))
            :execution-key 'port-worker
            :error-reporter
            (lambda (who exception context)
              (write (list who context) output)
              (if (condition? exception)
                  (display (describe-condition exception) output)
                  (write exception output))))))
      (parameterize ((current-error-port errors)) (lifecycle-start! lifecycle))
      (lifecycle-watch! lifecycle (lambda (lifecycle outcome) (raise #f)))
      (let ((text (get-output-string output)))
        (for-each
         (lambda (fragment)
           (test-assert "port diagnostics include operation, identity, and error"
                        (string-contains text fragment)))
         '("lifecycle-cleanup" "port-worker" "startup-error"
           "original-data" "lifecycle-watch!" "#f")))
      (test-equal "configured reporting does not write to the error port" ""
                  (get-output-string errors))
      (test-assert "replayed completion still publishes its outcome"
                   (lifecycle-outcome? (lifecycle-outcome lifecycle)))))
  (test-error "reporter must be a procedure" assertion-violation?
              (make-lifecycle (lambda () #t) (lambda (report) #f)
                              :error-reporter #f))
  (let ((report #f)
        (reports (make-shared-queue))
        (called? #f))
    (let ((lifecycle
           (make-lifecycle
            (lambda () #t)
            (lambda (callback)
              (set! report callback)
              (lambda () (raise startup-error)))
            :execution-key 'reporting-worker
            :error-reporter
            (lambda (who exception context)
              (shared-queue-put! reports (list who exception context))))))
      (lifecycle-watch! lifecycle (lambda (lifecycle outcome) (raise #f)))
      (lifecycle-watch! lifecycle (lambda (lifecycle outcome) (set! called? #t)))
      (lifecycle-start! lifecycle)
      (let ((finisher (thread-start! (make-thread (lambda () (report 'normal))))))
        (thread-join! finisher 2))
      (let* ((watch-error (shared-queue-get! reports 2))
             (cleanup-error (shared-queue-get! reports 2))
             (context (caddr watch-error)))
        (test-assert "custom reporting preserves later notifications" called?)
        (test-equal "watcher reporting identifies the operation"
                    'lifecycle-watch! (car watch-error))
        (test-eq "even a non-condition raised value is preserved" #f
                 (cadr watch-error))
        (test-eq "report identifies the lifecycle" lifecycle
                 (cdr (assq 'lifecycle context)))
        (test-eq "report identifies the execution" 'reporting-worker
                 (cdr (assq 'execution-key context)))
        (test-eq "report identifies the action" 'watch
                 (cdr (assq 'action context)))
        (test-eq "cleanup reporting preserves the condition" startup-error
                 (cadr cleanup-error))
        (test-eq "cleanup reporting identifies the action" 'cleanup
                 (cdr (assq 'action (caddr cleanup-error)))))
      (lifecycle-watch! lifecycle (lambda (lifecycle outcome) (raise startup-error)))
      (let ((late-error (shared-queue-get! reports 2)))
        (test-eq "late watcher uses the same reporter" startup-error
                 (cadr late-error)))
      (test-assert "every error is reported exactly once"
                   (shared-queue-empty? reports))))
  (let ((report #f) (called? #f) (cleaned? #f))
    (let ((lifecycle
           (make-lifecycle
            (lambda () #t)
            (lambda (callback)
              (set! report callback)
              (lambda () (set! cleaned? #t)))
            :error-reporter (lambda (who exception context) (raise startup-error)))))
      (lifecycle-watch! lifecycle (lambda (lifecycle outcome) (raise #f)))
      (lifecycle-watch! lifecycle (lambda (lifecycle outcome) (set! called? #t)))
      (lifecycle-start! lifecycle)
      (test-error "reporter failures are not swallowed" startup-error?
                  (report 'normal))
      (test-assert "reporter failure does not skip notifications or cleanup"
                   (and called? cleaned?))
      (test-eq "reporter failure cannot overwrite completion" 'normal
               (lifecycle-outcome-reason (lifecycle-outcome lifecycle))))))

(test-end)
