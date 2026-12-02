;;; -*- mode:scheme; coding:utf-8 -*-
;;;
;;; util/concurrent/lifecycle.scm - Single-execution component lifecycle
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
(library (util concurrent lifecycle)
    (export (rename (managed-lifecycle <lifecycle>)
                    (execution-outcome <lifecycle-outcome>))
            make-lifecycle lifecycle? lifecycle-start! lifecycle-adopt!
            lifecycle-wait lifecycle-terminate! lifecycle-kill!
            lifecycle-state lifecycle-outcome lifecycle-watch! lifecycle-unwatch!
            lifecycle-execution-key
            lifecycle-outcome? lifecycle-outcome-reason
            lifecycle-outcome-exception lifecycle-outcome-result
            lifecycle-outcome-timestamp
            &lifecycle-error make-lifecycle-error lifecycle-error?
            lifecycle-error-operation
            &lifecycle-state-error make-lifecycle-state-error lifecycle-state-error?
            lifecycle-state-error-state
            &lifecycle-unsupported-operation make-lifecycle-unsupported-operation
            lifecycle-unsupported-operation?

	    *lifecycle-error-reporter*
	    )
    (import (rnrs)
            (sagittarius)
            (sagittarius parameters)
            (sagittarius threads)
	    (srfi :39 parameters))

(define-condition-type &lifecycle-error &error
  make-lifecycle-error lifecycle-error?
  (operation lifecycle-error-operation))
(define-condition-type &lifecycle-state-error &lifecycle-error
  make-lifecycle-state-error lifecycle-state-error?
  (state lifecycle-state-error-state))
(define-condition-type &lifecycle-unsupported-operation &lifecycle-error
  make-lifecycle-unsupported-operation lifecycle-unsupported-operation?)

(define-record-type (execution-outcome %make-outcome lifecycle-outcome?)
  (opaque #t)
  (fields (immutable reason lifecycle-outcome-reason)
          (immutable exception lifecycle-outcome-exception)
          (immutable result lifecycle-outcome-result)
          (immutable timestamp lifecycle-outcome-timestamp)))

(define-record-type (managed-lifecycle %make-lifecycle lifecycle?)
  (opaque #t)
  (fields (immutable start lifecycle-starter)
          (immutable observe lifecycle-observer)
          (immutable terminate lifecycle-terminator)
          (immutable kill lifecycle-killer)
          (immutable execution-key lifecycle-execution-key)
          (immutable error-reporter lifecycle-error-reporter)
          (immutable lock lifecycle-lock)
          (immutable operation-lock lifecycle-operation-lock)
          (immutable waiter lifecycle-waiter)
          (mutable state %lifecycle-state %lifecycle-state-set!)
          (mutable outcome %lifecycle-outcome %lifecycle-outcome-set!)
          (mutable watchers lifecycle-watchers lifecycle-watchers-set!)
          (mutable observing lifecycle-observing? lifecycle-observing-set!)
          (mutable cleanup lifecycle-cleanup lifecycle-cleanup-set!)
          (mutable notifying lifecycle-notifying? lifecycle-notifying-set!)
          (mutable terminate-requested terminate-requested? terminate-requested-set!)
          (mutable kill-requested kill-requested? kill-requested-set!))
  (protocol
   (lambda (p)
     (lambda (start observe terminate kill key error-reporter)
       (unless (and (procedure? start) (procedure? observe))
         (assertion-violation 'make-lifecycle "start and observe callbacks required"))
       (unless (and (or (not terminate) (procedure? terminate))
                    (or (not kill) (procedure? kill)))
         (assertion-violation 'make-lifecycle
                              "termination callbacks must be procedures or #f"))
       (unless key
         (assertion-violation 'make-lifecycle "execution-key must not be #f"))
       (p start observe terminate kill key error-reporter
          (make-mutex) (make-mutex) (make-condition-variable)
          'new #f '() #f #f #f #f #f)))))

(define-record-type lifecycle-watch
  (opaque #t)
  (fields owner (mutable callback) (mutable state)))

;; default do nothing
(define (default-error-reporter . args))
(define *lifecycle-error-reporter* (make-parameter default-error-reporter))

(define (make-lifecycle (start procedure?) (observe procedure?)
                        :key (terminate #f) (kill #f)
                             (execution-key (gensym "execution-"))
                             (started? #f)
                             ((error-reporter procedure?)
			      (*lifecycle-error-reporter*)))
  (let ((lifecycle (%make-lifecycle start observe terminate kill
				    execution-key error-reporter)))
    (unless (boolean? started?)
      (assertion-violation 'make-lifecycle "started? must be a boolean" started?))
    (when started? (lifecycle-adopt! lifecycle))
    lifecycle))

(define (lifecycle-state (lifecycle lifecycle?))
  (with-lock (lifecycle-lock lifecycle) (%lifecycle-state lifecycle)))
(define (lifecycle-outcome (lifecycle lifecycle?))
  (with-lock (lifecycle-lock lifecycle) (%lifecycle-outcome lifecycle)))

(define (state-error who operation state)
  (raise (condition (make-lifecycle-state-error operation state)
                    (make-who-condition who)
                    (make-message-condition "invalid lifecycle state"))))

(define (report-lifecycle-error! lifecycle who action exception)
  ((lifecycle-error-reporter lifecycle)
   who exception
   `((action . ,action)
     (lifecycle . ,lifecycle)
     (execution-key . ,(lifecycle-execution-key lifecycle))
     (outcome . ,(lifecycle-outcome lifecycle)))))

(define (run-cleanup! lifecycle cleanup)
  (when cleanup
    (guard (e (else
               (report-lifecycle-error! lifecycle 'lifecycle-cleanup 'cleanup e)))
      (cleanup))))

(define (notify-watch! lifecycle token outcome)
  (let ((callback
         (with-lock (lifecycle-lock lifecycle)
           (and (eq? (lifecycle-watch-state token) 'queued)
                (begin
                  (lifecycle-watch-state-set! token 'running)
                  (lifecycle-watch-callback token))))))
    (if callback
        (dynamic-wind
            (lambda () #t)
            (lambda ()
              (guard (e (else (values #t e)))
                (callback lifecycle outcome)
                (values #f #f)))
            (lambda ()
              (with-lock (lifecycle-lock lifecycle)
                (lifecycle-watch-state-set! token 'done)
                (lifecycle-watch-callback-set! token #f))))
        (values #f #f))))

(define (complete! lifecycle reason :key (exception #f) (result #f))
  (unless (memq reason '(normal exception shutdown killed start-failed))
    (assertion-violation 'lifecycle-completion "invalid termination reason" reason))
  (let-values
      (((first? outcome watchers)
        (with-lock (lifecycle-lock lifecycle)
          (if (%lifecycle-outcome lifecycle)
              (values #f (%lifecycle-outcome lifecycle) '())
              (let ((outcome
                     (%make-outcome reason exception result
                                    (monotonic-microsecond)))
                    (watchers (reverse (lifecycle-watchers lifecycle))))
                (%lifecycle-state-set! lifecycle 'terminated)
                (%lifecycle-outcome-set! lifecycle outcome)
                (lifecycle-watchers-set! lifecycle '())
                (lifecycle-notifying-set! lifecycle #t)
                (for-each (lambda (token)
                            (lifecycle-watch-state-set! token 'queued))
                          watchers)
                (condition-variable-broadcast! (lifecycle-waiter lifecycle))
                (values #t outcome watchers))))))
    (when first?
      (dynamic-wind
          (lambda () #t)
          (lambda ()
            (let loop ((watchers watchers) (errors '()))
              (if (null? watchers)
                  (for-each
                   (lambda (exception)
                     (report-lifecycle-error! lifecycle 'lifecycle-watch!
                                              'watch exception))
                   (reverse errors))
                  (let-values (((failed? exception)
                                (notify-watch! lifecycle (car watchers) outcome)))
                    (loop (cdr watchers)
                          (if failed? (cons exception errors) errors))))))
          (lambda ()
            (run-cleanup!
             lifecycle
             (with-lock (lifecycle-lock lifecycle)
               (lifecycle-notifying-set! lifecycle #f)
               (let ((cleanup (lifecycle-cleanup lifecycle)))
                 (lifecycle-cleanup-set! lifecycle #f)
                 cleanup))))))
    first?))

(define (observe! lifecycle)
  (unless (lifecycle-observing? lifecycle)
    (lifecycle-observing-set! lifecycle #t)
    (let ((cleanup
           ((lifecycle-observer lifecycle)
            (lambda (reason . options)
              (apply complete! lifecycle reason options)))))
      (unless (or (not cleanup) (procedure? cleanup))
        (assertion-violation 'make-lifecycle
                             "observe must return a cleanup procedure or #f"
                             cleanup))
      (when (with-lock (lifecycle-lock lifecycle)
              (if (and (%lifecycle-outcome lifecycle)
                       (not (lifecycle-notifying? lifecycle)))
                  #t
                  (begin (lifecycle-cleanup-set! lifecycle cleanup) #f)))
        (run-cleanup! lifecycle cleanup)))))

(define (activate! lifecycle start?)
  (define who (if start? 'lifecycle-start! 'lifecycle-adopt!))
  (define operation (if start? 'start 'adopt))
  (with-lock (lifecycle-lock lifecycle)
    (unless (eq? (%lifecycle-state lifecycle) 'new)
      (state-error who operation (%lifecycle-state lifecycle))))
  (with-lock (lifecycle-operation-lock lifecycle)
    (with-lock (lifecycle-lock lifecycle)
      (unless (eq? (%lifecycle-state lifecycle) 'new)
        (state-error who operation (%lifecycle-state lifecycle)))
      (%lifecycle-state-set! lifecycle 'starting))
    (guard (e (else
               (complete! lifecycle 'start-failed :exception e)
               (raise e)))
      (observe! lifecycle)
      (when (and start? (not (lifecycle-outcome lifecycle)))
        ((lifecycle-starter lifecycle)))
      (with-lock (lifecycle-lock lifecycle)
        (when (eq? (%lifecycle-state lifecycle) 'starting)
          (%lifecycle-state-set! lifecycle 'running)))))
  lifecycle)

(define (lifecycle-start! (lifecycle lifecycle?)) (activate! lifecycle #t))
(define (lifecycle-adopt! (lifecycle lifecycle?)) (activate! lifecycle #f))

(define (lifecycle-wait (lifecycle lifecycle?)
			:key ((timeout (or #f (and exact? integer?))) #f))
  (when (and timeout (negative? timeout))
    (assertion-violation 'lifecycle-wait
			 "timeout must be #f or non-negative exact integer"
			 timeout))
  (let ((deadline (and timeout (+ (monotonic-microsecond) (* timeout 1000)))))
    (with-lock (lifecycle-lock lifecycle)
      (let loop ()
        (if (%lifecycle-outcome lifecycle)
            (%lifecycle-outcome lifecycle)
            (let ((remaining (and deadline (- deadline (monotonic-microsecond)))))
              (if (and remaining (<= remaining 0))
                  #f
                  (begin
                    (mutex-unlock! (lifecycle-lock lifecycle)
                                   (lifecycle-waiter lifecycle)
                                   (and remaining (/ remaining 1000000.0)))
                    (mutex-lock! (lifecycle-lock lifecycle))
                    (loop)))))))))

(define (request-stop! lifecycle force?)
  (define who (if force? 'lifecycle-kill! 'lifecycle-terminate!))
  (define operation (if force? 'kill 'terminate))
  (let ((state (lifecycle-state lifecycle)))
    (when (eq? state 'starting) (state-error who operation state))
    (unless (eq? state 'terminated)
      (with-lock (lifecycle-operation-lock lifecycle)
        (let-values
            (((action initial)
              (with-lock (lifecycle-lock lifecycle)
                (let ((state (%lifecycle-state lifecycle))
                      (action (if force? (lifecycle-killer lifecycle)
                                  (lifecycle-terminator lifecycle))))
                  (cond ((eq? state 'terminated) (values #f state))
                        ((eq? state 'starting) (state-error who operation state))
                        ((not action)
                         (raise
                          (condition (make-lifecycle-unsupported-operation operation)
                                     (make-who-condition who)
                                     (make-message-condition
                                      "lifecycle operation is not supported"))))
                        ((or (kill-requested? lifecycle)
                             (and (not force?) (terminate-requested? lifecycle)))
                         (values #f state))
                        (else
                         (if force?
                             (kill-requested-set! lifecycle #t)
                             (terminate-requested-set! lifecycle #t))
                         (%lifecycle-state-set! lifecycle 'stopping)
                         (values action state)))))))
          (when action
            (guard (e (else
                       (let ((cleanup
                              (with-lock (lifecycle-lock lifecycle)
                                (unless (%lifecycle-outcome lifecycle)
                                  (if force?
                                      (kill-requested-set! lifecycle #f)
                                      (terminate-requested-set! lifecycle #f))
                                  (%lifecycle-state-set! lifecycle initial))
                                (and (eq? initial 'new)
                                     (not (%lifecycle-outcome lifecycle))
                                     (let ((cleanup (lifecycle-cleanup lifecycle)))
                                       (lifecycle-observing-set! lifecycle #f)
                                       (lifecycle-cleanup-set! lifecycle #f)
                                       cleanup)))))
                         (run-cleanup! lifecycle cleanup))
                       (raise e)))
              (observe! lifecycle)
              (unless (lifecycle-outcome lifecycle) (action))))))))
  lifecycle)

(define (lifecycle-terminate! (lifecycle lifecycle?)) (request-stop! lifecycle #f))
(define (lifecycle-kill! (lifecycle lifecycle?)) (request-stop! lifecycle #t))

(define (lifecycle-watch! (lifecycle lifecycle?) (callback procedure?))
  (let* ((token (make-lifecycle-watch (make-weak-box lifecycle) callback 'registered))
         (outcome
          (with-lock (lifecycle-lock lifecycle)
            (if (%lifecycle-outcome lifecycle)
                (begin
                  (lifecycle-watch-state-set! token 'queued)
                  (%lifecycle-outcome lifecycle))
                (begin
                  (lifecycle-watchers-set!
                   lifecycle (cons token (lifecycle-watchers lifecycle)))
                  #f)))))
    (when outcome
      (let-values (((failed? exception) (notify-watch! lifecycle token outcome)))
        (when failed?
          (report-lifecycle-error! lifecycle 'lifecycle-watch! 'watch exception))))
    token))

(define (lifecycle-unwatch! (lifecycle lifecycle?) (token lifecycle-watch?))
  (unless (eq? lifecycle (weak-box-ref (lifecycle-watch-owner token) #f))
    (assertion-violation 'lifecycle-unwatch! "watch token belongs to another lifecycle"))
  (with-lock (lifecycle-lock lifecycle)
    (if (memq (lifecycle-watch-state token) '(registered queued))
        (begin
          (lifecycle-watch-state-set! token 'cancelled)
          (lifecycle-watch-callback-set! token #f)
          (lifecycle-watchers-set! lifecycle
                                  (remq token (lifecycle-watchers lifecycle)))
          #t)
        #f)))
)
