;;; -*- mode:scheme; coding:utf-8 -*-
;;;
;;; actor-lifecycle.scm - Direct lifecycle management without supervision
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

(import (rnrs) (util concurrent actor) (util concurrent lifecycle))

(define worker
  (make-shared-queue-channel-actor
   (lambda (input output)
     (let loop ()
       (case (input)
         ((ping) (output 'pong) (loop))
         ((finish) #t)
         (else (loop)))))
   #f))

(define lifecycle (make-actor-lifecycle worker))
(define outcome-channel (call-with-values make-shared-queue-channel cons))
(define receive-outcome (car outcome-channel))
(define send-outcome (cdr outcome-channel))

(lifecycle-watch! lifecycle
                  (lambda (lifecycle outcome) (send-outcome outcome)))
(display "Initial lifecycle state: ")
(display (lifecycle-state lifecycle))
(newline)
(lifecycle-start! lifecycle)
(actor-send-message! worker 'ping)
(unless (eq? (actor-receive-message! worker 2 #f) 'pong)
  (error 'worker "reply timed out"))
(guard (e ((lifecycle-unsupported-operation? e)
           (display "Graceful actor termination is unsupported.")
           (newline)))
  (lifecycle-terminate! lifecycle))
(actor-send-message! worker 'finish)
(let ((outcome (lifecycle-wait lifecycle :timeout 5000)))
  (unless (and outcome (eq? outcome (receive-outcome 2 #f)))
    (error 'lifecycle "completion notification timed out"))
  (display "Outcome: ")
  (display (lifecycle-outcome-reason outcome))
  (newline))
