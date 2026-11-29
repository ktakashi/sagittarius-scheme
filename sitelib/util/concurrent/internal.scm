;;; -*- mode:scheme; coding:utf-8 -*-
;;;
;;; util/concurrent/internal.scm - Internal lifecycle and supervision helpers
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
;;;   LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
;;;   DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
;;;   THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
;;;   (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
;;;   OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.

#!nounbound
(library (util concurrent internal)
    (export with-lock parse-options milliseconds?)
    (import (rnrs) (sagittarius) (sagittarius threads))

(define-syntax with-lock
  (syntax-rules ()
    ((_ mutex body ...)
     (with-locking-mutex mutex (lambda () body ...)))))

(define (milliseconds? value)
  (and (integer? value) (exact? value) (>= value 0)))

(define (parse-options who options defaults)
  (let loop ((options options) (seen '()) (result defaults))
    (cond ((null? options) result)
          ((or (not (keyword? (car options))) (null? (cdr options)))
           (assertion-violation who "expected :keyword value" options))
          ((not (assq (car options) defaults))
           (assertion-violation who "unknown keyword" (car options)))
          ((memq (car options) seen)
           (assertion-violation who "duplicate keyword" (car options)))
          (else
           (loop (cddr options) (cons (car options) seen)
                 (cons (cons (car options) (cadr options)) result))))))
)
