;;; -*- mode:scheme; coding:utf-8 -*-
;;;
;;; mixed-supervision.scm - Generic supervision of actor and manual components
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
        (util concurrent actor)
        (util concurrent lifecycle)
        (util concurrent supervisor))

(define worker #f)
(define finish-custom #f)
(define event-channel (call-with-values make-shared-queue-channel cons))
(define receive-event (car event-channel))
(define send-event (cdr event-channel))

(define (await-actor-restart)
  (let loop ()
    (let ((event (receive-event 2 #f)))
      (unless event (error 'supervisor "restart event timed out"))
      (unless (and (eq? (cdr (assq 'type event)) 'child-started)
                   (eq? (cdr (assq 'child-id event)) 'actor)
                   (= (cdr (assq 'generation event)) 2))
        (loop)))))

(define supervisor
  (make-supervisor
   (list
    (make-actor-child-spec
     'actor
     (lambda ()
       (set! worker
             (make-shared-queue-channel-actor
              (lambda (input output) (input) (error 'worker "simulated failure"))
              #f))
       worker)
     :shutdown 0)
    (make-child-spec
     'custom
     (lambda ()
       (make-lifecycle
        (lambda () #t)
        (lambda (report)
          (set! finish-custom report)
          (lambda ()
            (when (eq? finish-custom report) (set! finish-custom #f))))
        :terminate (lambda () (finish-custom 'shutdown))
        :kill (lambda () (finish-custom 'killed))))
     :restart-policy 'temporary :shutdown 0))
   :max-restarts 1 :event-handler send-event))

(dynamic-wind
    (lambda () (supervisor-start! supervisor))
    (lambda ()
      (let ((custom (supervisor-child-ref supervisor 'custom)))
        (actor-send-message! worker 'crash)
        (await-actor-restart)
        (unless (eq? custom (supervisor-child-ref supervisor 'custom))
          (error 'supervisor "one-for-one replaced an unrelated component"))
        (display "Actor restarted; custom lifecycle unchanged.")
        (newline)
        (finish-custom 'normal :result 'complete)
        (display "Custom component result: ")
        (display (lifecycle-outcome-result
                  (lifecycle-wait custom :timeout 5000)))
        (newline)))
    (lambda () (supervisor-shutdown! supervisor)))
