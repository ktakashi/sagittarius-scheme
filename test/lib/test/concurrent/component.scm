;;; -*- mode:scheme; coding:utf-8 -*-
;;;
;;; test/concurrent/component.scm - Controllable lifecycle test component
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
(library (test concurrent component)
    (export make-component component-lifecycle component-finish!
            component-start-count component-terminate-count component-kill-count)
    (import (rnrs)
            (sagittarius)
            (sagittarius threads)
            (util concurrent internal)
            (util concurrent lifecycle))

(define-record-type (component %make-component component?)
  (fields lifecycle lock finish-action
          (mutable callback)
          (mutable completion)
          (mutable finishing)
          (mutable started)
          (mutable starts)
          (mutable terminates)
          (mutable kills)))

(define (component-finish! (component component?) reason . options)
  (let-values
      (((first? started?)
        (with-lock (component-lock component)
          (if (or (component-completion component) (component-finishing component))
              (values #f #f)
              (begin
                (component-finishing-set! component #t)
                (values #t (component-started component)))))))
    (when first?
      (when (component-finish-action component)
        ((component-finish-action component) component started?))
      (let ((callback
             (with-lock (component-lock component)
               (component-completion-set! component (cons reason options))
               (component-started-set! component #f)
               (component-callback component))))
        (when callback (apply callback reason options))))
    first?))

(define (make-component :key (start-action #f) (finish-action #f)
                            (graceful? #t) (forceful? #t)
                            (execution-key (gensym "test-execution-")))
  (let* ((component #f)
         (lifecycle
          (make-lifecycle
           (lambda ()
             (with-lock (component-lock component)
               (component-starts-set! component (+ (component-starts component) 1)))
             (when start-action (start-action (component-lifecycle component)))
             (with-lock (component-lock component)
               (unless (component-completion component)
                 (component-started-set! component #t))))
           (lambda (callback)
             (let ((completed
                    (with-lock (component-lock component)
                      (component-callback-set! component callback)
                      (component-completion component))))
               (when completed (apply callback completed)))
             (lambda ()
               (with-lock (component-lock component)
                 (when (eq? callback (component-callback component))
                   (component-callback-set! component #f)))))
           :terminate
           (and graceful?
                (lambda ()
                  (with-lock (component-lock component)
                    (component-terminates-set!
                     component (+ (component-terminates component) 1)))
                  (component-finish! component 'shutdown)))
           :kill
           (and forceful?
                (lambda ()
                  (with-lock (component-lock component)
                    (component-kills-set! component (+ (component-kills component) 1)))
                  (component-finish! component 'killed)))
           :execution-key execution-key)))
    (set! component
          (%make-component lifecycle (make-mutex) finish-action
                           #f #f #f #f 0 0 0))
    component))

(define (component-start-count component)
  (with-lock (component-lock component) (component-starts component)))
(define (component-terminate-count component)
  (with-lock (component-lock component) (component-terminates component)))
(define (component-kill-count component)
  (with-lock (component-lock component) (component-kills component)))
)
