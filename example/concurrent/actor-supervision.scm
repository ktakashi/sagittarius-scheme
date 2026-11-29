;;; -*- mode:scheme; coding:utf-8 -*-
;;;
;;; actor-supervision.scm - Worker recovery and restart-limit exhaustion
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

(import (rnrs) (util concurrent actor))

(define event-channel (call-with-values make-shared-queue-channel cons))
(define receive-event (car event-channel))
(define send-event (cdr event-channel))

(define (await-event type)
  (let loop ()
    (let ((event (receive-event 2 #f)))
      (unless event (error 'await-event "lifecycle event timed out" type))
      (if (eq? (cdr (assq 'type event)) type) event (loop)))))

(define supervisor
  (make-actor-supervisor
   (list
    (make-actor-child-spec
     'worker
     (lambda ()
       (make-shared-queue-channel-actor
        (lambda (input output)
          (let loop ()
            (case (input)
              ((crash) (error 'worker "simulated worker failure"))
              ((ping) (output 'pong) (loop))
              (else (loop)))))
        #f))
     :shutdown 0))
   :max-restarts 1
   :event-handler send-event))

(dynamic-wind
    (lambda () (actor-supervisor-start! supervisor))
    (lambda ()
      (await-event 'supervisor-started)
      (actor-send-message! (actor-supervisor-child-ref supervisor 'worker) 'crash)
      (let ((started (await-event 'child-started)))
        (display "Replacement generation: ")
        (display (cdr (assq 'generation started)))
        (newline))
      (let ((worker (actor-supervisor-child-ref supervisor 'worker)))
        (actor-send-message! worker 'ping)
        (let ((reply (actor-receive-message! worker 2 #f)))
          (unless (eq? reply 'pong) (error 'worker "reply timed out" reply))
          (display "Reply from replacement: ")
          (display reply)
          (newline))
        (actor-send-message! worker 'crash))
      (await-event 'restart-limit-exceeded)
      (when (actor-supervisor-child-ref supervisor 'worker)
        (error 'supervisor "worker remained active after restart exhaustion"))
      (display "Restart limit exceeded; no active worker.")
      (newline))
    (lambda () (actor-supervisor-shutdown! supervisor)))
