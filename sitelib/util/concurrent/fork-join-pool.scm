;;; -*- mode:scheme; coding:utf-8; -*-
;;;
;;; util/concurrent/fork-join-pool.scm - Fork join pool
;;;  
;;;   Copyright (c) 2023  Takashi Kato  <ktakashi@ymail.com>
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
;;;  

#!nounbound
(library (util concurrent fork-join-pool)
    (export make-fork-join-pool fork-join-pool?
	    (rename (fork-join-pool <fork-join-pool>)
		    (fork-join-pool-thread-count-export
		     fork-join-pool-thread-count)
		    (fork-join-pool-idle-count-export
		     fork-join-pool-idle-count))
	    fork-join-pool-max-threads
	    fork-join-pool-push-task!
	    fork-join-pool-wait-all!
	    fork-join-pool-shutdown!
	    fork-join-pool-available?

	    fork-join-pool-parameters-builder from ;; for convenience
	    fork-join-pool-parameters?
	    fork-join-pool-parameters-max-threads
	    fork-join-pool-parameters-keep-alive
	    fork-join-pool-parameters-thread-name-prefix
	    )
    (import (rnrs)
	    (sagittarius)		;; for cpu-count
	    (record builder)
	    (srfi :1 lists)
	    (srfi :18 multithreading)
	    (only (sagittarius threads) with-locking-mutex)
	    (srfi :19 time)
	    (srfi :27 random-bits)
	    (srfi :39 parameters)
	    (srfi :117 list-queues)
	    (srfi :133 vectors)
	    (util concurrent atomic)
	    (util concurrent notifier)
	    (util duration)
	    (util vector))

;; Fork join pool.
;; 
;; (util concurrent thread-pool) provides thread pool of 
;; fixed number of threads. This library provides a bit more flexible
;; pool and (hopefully) better scheduling.
;; 
;; Disclaimer.
;; I'm not sure if my implementation is actually a fork join pool, but
;; at least it doest work stealing and spawns new threads if needed.

;; maybe we want to use other implementation in the future
;; like lock free queue
(define-record-type worker-queue
  (fields notifier
	  pool				;; #f means root queue
	  queue
	  shutdown)
  (protocol (lambda (p)
	      (lambda (pool)
		(p (make-event)
		   pool
		   (make-lock-free-queue)
		   (make-atomic #f))))))
(define (worker-queue-pop! wq timeout val) 
  (lock-free-queue-pop! (worker-queue-queue wq) val))
(define (worker-queue-put! wq v)
  (lock-free-queue-push! (worker-queue-queue wq) v))
(define (worker-queue-empty? wq)
  (lock-free-queue-empty? (worker-queue-queue wq)))
(define (worker-queue-size wq) (lock-free-queue-size (worker-queue-queue wq)))
(define (worker-queue-notify! wq)
  (event-set-event! (worker-queue-notifier wq)))
(define (worker-queue-wait! wq . opts)
  (apply event-receive! (worker-queue-notifier wq) opts))
(define (worker-queue-shutdown! wq)
  (atomic-store! (worker-queue-shutdown wq) #t)
  (worker-queue-notify! wq))
(define (worker-queue-shutdown? wq)
  (atomic-load (worker-queue-shutdown wq)))

(define (random-integers)
  (let ((s (make-random-source)))
    (random-source-randomize! s)
    (random-source-make-integers s)))
;; thread local value on worker thread
(define *current-worker* (make-parameter #f))
(define *current-random* (make-parameter (random-integers)))

(define (1+ v) (and v (+ v 1)))
(define (1- v) (and v (- v 1)))

(define ((make-worker-thread-run pool wq))
  (*current-worker* (cons pool wq))
  (*current-random* (random-integers))
  (dynamic-wind
      (lambda () (fork-join-pool-register-worker pool wq))
      (lambda () (fork-join-pool-run-worker pool wq))
      (lambda () (fork-join-pool-deregister-worker pool wq))))

(define-record-type worker-thread
  (fields thread
	  pool
	  queue)
  (protocol (lambda (p)
	      (lambda (pool n)
		(define prefix (or (fork-join-pool-thread-prefix pool)
				   "fork-join-pool-"))
		(let* ((wq (make-worker-queue pool))
		       (run (make-worker-thread-run pool wq)))
		  (p (make-thread run
		      (string-append prefix "worker-thread-" (number->string n)))
		     pool wq))))))
(define (worker-thread-start! wh)
  (thread-start! (worker-thread-thread wh))
  wh)
(define (worker-thread-queue-push! wh v)
  (worker-queue-put! (worker-thread-queue wh) v))
(define (worker-thread-queue-pop! wh timeout val)
  (worker-queue-pop! (worker-thread-queue wh) timeout val))
(define (worker-thread-name wh) (thread-name (worker-thread-thread wh)))

(define-record-type fork-join-pool-parameters
  (fields max-threads
	  keep-alive
	  thread-name-prefix))
(define-syntax fork-join-pool-parameters-builder
  (make-record-builder fork-join-pool-parameters
   ((max-threads (cpu-count))
    (keep-alive (duration:of-millis 60000)) ;; default 1 min
    )))

(define *default-parameter* (fork-join-pool-parameters-builder))

(define-record-type fork-join-pool
  (fields max-threads		  ;; # of max worker thread
	  worker-queue
	  (mutable worker-queues) ;; registered worker queues
	  thread-count		  ;; # of worker threads
	  idle-count		  ;; # of idle threads
	  parameter
	  lock
	  (mutable pending)
	  completed)
  (protocol (lambda (p)
	      (lambda ((n (or integer? fork-join-pool-parameters?)))
		(define parameter
		  (cond ((integer? n)
			 (fork-join-pool-parameters-builder
			  (from *default-parameter*)
			  (max-threads n)))
			((fork-join-pool-parameters? n) n)))
		(p (fork-join-pool-parameters-max-threads parameter)
		   (make-worker-queue #f)
		   (make-vector 32 #f)
		   (make-atomic-fixnum 0)
		   (make-atomic-fixnum 0)
		   parameter
		   (make-mutex)
		   0
		   (make-condition-variable))))))

(define (fork-join-pool-keep-alive pool)
  (fork-join-pool-parameters-keep-alive (fork-join-pool-parameter pool)))
(define (fork-join-pool-thread-prefix pool)
  (fork-join-pool-parameters-thread-name-prefix (fork-join-pool-parameter pool)))
(define (fork-join-pool-thread-count-export pool)
  (atomic-load (fork-join-pool-thread-count pool)))
(define (fork-join-pool-idle-count-export pool)
  (atomic-load (fork-join-pool-idle-count pool)))

(define (fork-join-pool-thread-count-inc! pool)
  (atomic-fixnum-inc! (fork-join-pool-thread-count pool)))
(define (fork-join-pool-thread-count-dec! pool)
  (atomic-fixnum-dec! (fork-join-pool-thread-count pool)))
(define (fork-join-pool-idle-count-inc! pool)
  (atomic-fixnum-inc! (fork-join-pool-idle-count pool)))
(define (fork-join-pool-idle-count-dec! pool)
  (atomic-fixnum-dec! (fork-join-pool-idle-count pool)))

(define (fork-join-pool-push-task! pool task)
  (define lock (fork-join-pool-lock pool))
  (define (tracked-task)
    (dynamic-wind
      (lambda () #f)
      task
      (lambda ()
	(with-locking-mutex lock
	  (lambda ()
	    (fork-join-pool-pending-set! pool (- (fork-join-pool-pending pool) 1))
	    (when (zero? (fork-join-pool-pending pool))
	      (condition-variable-broadcast! (fork-join-pool-completed pool))))))))
  (define (push-task! task)
    (worker-queue-put! (fork-join-pool-worker-queue pool) task)
    (fork-join-pool-signal-work! pool))
  (unless (procedure? task)
    (assertion-violation 'fork-join-pool-push-task! "Task must be a procedure"
			 task))
  (with-locking-mutex lock
    (lambda ()
      (unless (fork-join-pool-available? pool)
	(assertion-violation 'fork-join-pool-push-task!
			     "The pool is shutdown" pool))
      (fork-join-pool-pending-set! pool (+ (fork-join-pool-pending pool) 1))
      (cond ((*current-worker*) =>
	     (lambda (worker)
	       (let ((worker-pool (car worker))
		     (wq (cdr worker)))
		 (if (eq? pool worker-pool)
		     (worker-queue-put! wq tracked-task)
		     (push-task! tracked-task)))))
	    (else (push-task! tracked-task))))))

(define (fork-join-pool-signal-work! pool)
  (define max-threads (fork-join-pool-max-threads pool))
  (if (and (zero? (fork-join-pool-idle-count-export pool))
	   (< (fork-join-pool-thread-count-export pool) max-threads))
      (fork-join-pool-create-worker pool)
      (fork-join-pool-notify-idling-workers pool)))

(define (fork-join-pool-create-worker pool)
  (let ((wt (make-worker-thread pool (fork-join-pool-thread-count-export pool))))
    (worker-thread-start! wt)
    (fork-join-pool-thread-count-inc! pool)
    pool))

(define (fork-join-pool-notify-idling-workers pool)
  (define queues
    (filter values (vector->list (fork-join-pool-worker-queues pool))))
  (map worker-queue-notify! queues))

;; worker thread procedures
(define (fork-join-pool-register-worker pool wq)
  (define lock (fork-join-pool-lock pool))
  (define (grow-queue! pool queue)
    (define new (make-vector (* (vector-length queue) 2) #f))
    (vector-copy! new 0 queue)
    (fork-join-pool-worker-queues-set! pool new)
    new)
  (define (search! pool queues)
    (let loop ((i 0))
    (cond ((= i (vector-length queues))
	   (search! pool (grow-queue! pool queues)))
	  ((not (vector-ref queues i))
	   (vector-set! queues i wq))
	  (else (loop (+ i 1))))))
  (mutex-lock! lock)
  (search! pool (fork-join-pool-worker-queues pool))
  (when (worker-queue-shutdown? (fork-join-pool-worker-queue pool))
    (worker-queue-shutdown! wq))
  (mutex-unlock! lock))

(define (fork-join-pool-deregister-worker pool wq)
  (define lock (fork-join-pool-lock pool))
  (define (search! pool queues)
    (let loop ((i 0))
    (cond ((= i (vector-length queues)) #f)
	  ((eq? (vector-ref queues i) wq)
	   ;; TODO shrink...
	   (vector-set! queues i #f))
	  (else (loop (+ i 1))))))
  (mutex-lock! lock)
  (search! pool (fork-join-pool-worker-queues pool))
  (mutex-unlock! lock)
  (fork-join-pool-thread-count-dec! pool))

(define (fork-join-pool-run-worker pool wq)
  ;; TODO parameterise the numbers here,
  ;; i.e. tries, best-size and ratio (in split-work)
  (define (random-queue wq)
    (define queues (fork-join-pool-worker-queues pool))
    (define len (vector-length queues))
    (let loop ((tries 3) (best-queue #f) (best-size 1))
      (if (zero? tries)
	  best-queue
	  (let* ((idx ((*current-random*) len))
		 (e (vector-ref queues idx)))
	    (if (and e (not (eq? wq e)) (> (worker-queue-size e) best-size))
		(loop (- tries 1) e (worker-queue-size e))
		(loop (- tries 1) best-queue best-size))))))
  (define (split-work wq)
    (define size (worker-queue-size wq))
    (and (> size 1)
	 (let ((half (div size 2)))
	   (let loop ((n half) (tasks '()))
	     (if (zero? n)
		 (reverse! tasks)
		 (let ((task (worker-queue-pop! wq 0 #f)))
		   (loop (- n 1) (if task (cons task tasks) tasks))))))))
  (define (steal-worker-queue wq)
    (cond ((random-queue wq) =>
	   (lambda (victim) 
	     (let ((stolen (split-work victim)))
	       (and (not (null? stolen))
		    (for-each (lambda (t) (worker-queue-put! wq t)) (cdr stolen))
		    (car stolen)))))
	  (else #f)))
  (define (run-task task root-wq wq)
    (when task
      (task)
      (run-task (or (worker-queue-pop! wq 0 #f)
		    (worker-queue-pop! root-wq 0 #f)
		    (steal-worker-queue wq))
		root-wq
		wq)))
  (define (->timeout pool) 
    (add-duration (current-time) (fork-join-pool-keep-alive pool)))
  (let ((queue (fork-join-pool-worker-queue pool)))
    (run-task (worker-queue-pop! queue 0 #f) queue wq))
  (fork-join-pool-idle-count-inc! pool)
  (cond ((and (worker-queue-wait! wq (->timeout pool))
	      (not (worker-queue-shutdown? wq)))
	 (fork-join-pool-idle-count-dec! pool)
	 (fork-join-pool-run-worker pool wq))
	(else (fork-join-pool-idle-count-dec! pool))))
  
;; Includes tasks between dequeue and completion, and nested submissions.
(define (fork-join-pool-wait-all! pool . maybe-timeout)
  (define (get-timeout v)
    (cond ((integer? v) (add-duration (current-time) (duration:of-millis v)))
	  ((time? v) v)
	  (else #f)))
  (define timeout (and (not (null? maybe-timeout))
		       (get-timeout (car maybe-timeout))))
  (define lock (fork-join-pool-lock pool))
  (let loop ()
    (mutex-lock! lock)
    (cond ((zero? (fork-join-pool-pending pool))
	   (mutex-unlock! lock)
	   #t)
	  ((and timeout (time<=? timeout (current-time)))
	   (mutex-unlock! lock)
	   #f)
	  (else
	   (mutex-unlock! lock (fork-join-pool-completed pool) timeout)
	   (loop)))))

(define (fork-join-pool-shutdown! pool)
  (with-locking-mutex (fork-join-pool-lock pool)
    (lambda ()
      (worker-queue-shutdown! (fork-join-pool-worker-queue pool))
      (for-each worker-queue-shutdown!
		(filter values (vector->list (fork-join-pool-worker-queues pool)))))))

(define (fork-join-pool-available? pool)
  (not (worker-queue-shutdown? (fork-join-pool-worker-queue pool))))
)
