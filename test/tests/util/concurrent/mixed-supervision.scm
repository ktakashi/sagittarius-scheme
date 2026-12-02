;;; -*- mode:scheme; coding:utf-8 -*-
;;;
;;; util/concurrent/mixed-supervision.scm - Supervision across component models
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
        (util concurrent actor)
        (util concurrent lifecycle)
        (util concurrent supervisor)
        (util concurrent shared-queue)
        (test concurrent component)
        (srfi :64 testing))

(test-begin "Mixed component supervision")

(define (field snapshot key) (cdr (assq key snapshot)))
(define (await-generations supervisor events generations)
  (let ((deadline (+ (monotonic-microsecond) 2000000)))
    (let loop ()
      (let ((children (supervisor-children supervisor)))
        (unless (and (equal? generations
                            (map (lambda (child) (field child 'generation)) children))
                     (for-all (lambda (child) (eq? (field child 'state) 'running))
                              children))
          (let ((remaining (- deadline (monotonic-microsecond))))
            (unless (and (positive? remaining)
                         (shared-queue-get! events (/ remaining 1000000.0) #f))
              (error 'mixed-supervision "mixed recovery timed out"))
            (loop)))))))

(for-each
 (lambda (strategy)
   (for-each
    (lambda (failed-id)
      (let* ((actor #f)
             (component #f)
             (events (make-shared-queue))
             (actor-spec
              (make-actor-child-spec
               'actor
               (lambda ()
                 (set! actor
                       (make-shared-queue-channel-actor
                        (lambda (input output)
                          (input) (error 'actor "mixed actor failure"))
                        #f))
                 actor)
               :shutdown 0))
             (supervisor
              (make-supervisor
               (list actor-spec
                     (make-child-spec
                      'component
                      (lambda ()
                        (set! component (make-component))
                        (component-lifecycle component))
                      :shutdown 0))
               :strategy strategy :max-restarts 10
               :event-handler (lambda (event) (shared-queue-put! events event)))))
        (test-assert "actor specifications are generic child specifications"
                     (child-spec? actor-spec))
        (dynamic-wind
            (lambda () (supervisor-start! supervisor))
            (lambda ()
              (let ((old-actor (supervisor-child-ref supervisor 'actor))
                    (old-component (supervisor-child-ref supervisor 'component)))
                (if (eq? failed-id 'actor)
                    (actor-send-message! actor 'crash)
                    (component-finish! component 'exception))
                (let ((generations
                       (cond ((eq? strategy 'one-for-all) '(2 2))
                             ((and (eq? strategy 'rest-for-one)
                                   (eq? failed-id 'actor)) '(2 2))
                             ((eq? failed-id 'actor) '(2 1))
                             (else '(1 2)))))
                  (await-generations supervisor events generations)
                  (test-equal "strategy is independent of component model"
                              generations
                              (map (lambda (child) (field child 'generation))
                                   (supervisor-children supervisor)))
                  (when (= (car generations) 1)
                    (test-eq "unrelated actor lifecycle is preserved" old-actor
                             (supervisor-child-ref supervisor 'actor)))
                  (when (= (cadr generations) 1)
                    (test-eq "unrelated custom lifecycle is preserved" old-component
                             (supervisor-child-ref supervisor 'component))))))
            (lambda () (supervisor-shutdown! supervisor)))))
    '(actor component)))
 '(one-for-one one-for-all rest-for-one))

(test-end)
