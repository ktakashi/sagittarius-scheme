;;; -*- mode: scheme; coding: utf-8 -*-
;;;
;;; util/concurrent/actor.scm - Actor
;;;  
;;;   Copyright (c) 2017  Takashi Kato  <ktakashi@ymail.com>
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
(library (util concurrent actor)
    (export actor? (rename actor <actor>) make-actor
	    actor-send-message!
	    actor-receive-message!
	    actor-running?
	    actor-wait!
	    actor-terminate!
	    actor-state
	    actor-start!
	    actor-interrupt!
	    
	    make-shared-queue-channel-actor
	    make-shared-priority-queue-channel-actor

	    make-shared-queue-channel
	    make-shared-priority-queue-channel

	    *actor-thread-name-factory*
	    make-actor-lifecycle
	    make-actor-child-spec
	    make-actor-supervisor actor-supervisor?
	    (rename (actor-supervisor <actor-supervisor>))
	    actor-supervisor-start! actor-supervisor-shutdown!
	    actor-supervisor-running? actor-supervisor-children
	    actor-supervisor-child-ref actor-supervisor-child-status
	    actor-supervisor-restart-child! actor-supervisor-stop-child!
	    )
    (import (rnrs)
	    (sagittarius threads) ;; need thread-interrrupt!
	    (sagittarius)
	    (srfi :39 parameters)
	    (util concurrent shared-queue)
	    (prefix (util concurrent lifecycle) lifecycle:)
	    (prefix (util concurrent supervisor) supervision:))

(define *actor-thread-name-factory* 
  (make-parameter (lambda () (gensym "actor-thread-"))))
;; base actor record
;; actor has 2 channels to receive/send messages
(define-record-type (actor make-actor actor?)
  (fields (mutable state) thread receiver sender)
  (protocol
   (lambda (p)
     (lambda (task make-receiver make-sender . maybe-start?)
       ;; default start (for backward compatibility...
       (define start? (or (null? maybe-start?) (car maybe-start?)))
       (let-values (((receiver/actor sender/client) (make-receiver))
		    ((receiver/client sender/actor) (make-sender)))
	 (let* ((t (make-thread
		    (lambda ()
		      (define actor (thread-specific (current-thread)))
		      (guard (e (else (actor-state-set! actor 'error)
				      (raise e)))
			(task receiver/client sender/client)
			(actor-state-set! actor 'finished)))
		    ((*actor-thread-name-factory*))))
		(actor (p 'created t receiver/actor sender/actor)))
	   (thread-specific-set! t actor)
	   (if start?
	       (actor-start! actor)
	       actor)))))))

(define (make-shared-queue-channel . opt)
  (define sq (apply make-shared-queue opt))
  (define (receiver . opt) (apply shared-queue-get! sq opt))
  (define (sender v . opt) (apply shared-queue-put! sq v opt))
  (values receiver sender))

(define (make-shared-priority-queue-channel compare . opt)
  (define sq (apply make-shared-priority-queue compare opt))
  (define (receiver . opt) (apply shared-priority-queue-get! sq opt))
  (define (sender v . opt) (apply shared-priority-queue-put! sq v opt))
  (values receiver sender))

(define (actor-start! actor)
  (when (eq? 'created (actor-state actor))
    (thread-start! (actor-thread actor))
    (actor-state-set! actor 'running))
  actor)

(define (actor-interrupt! actor)
  ;; if the actor already stopped, thread-interrrupt! signals an error
  (guard (e (else #t))
    (and (actor-running? actor)
	 (thread-interrupt! (actor-thread actor)))))

(define (actor-running? actor) (eq? (actor-state actor) 'running))

(define (actor-send-message! actor message . opt)
  (apply (actor-sender actor) message opt))

(define (actor-receive-message! actor . opt)
  (apply (actor-receiver actor) opt))

;; need this?
(define (actor-wait! actor . timeout)
  (apply thread-join! (actor-thread actor) timeout))
(define (actor-terminate! actor)
  (thread-terminate! (actor-thread actor))
  (actor-state-set! actor 'terminated))

;; common actors
(define (make-shared-queue-channel-actor task . opt)
  (apply make-actor task make-shared-queue-channel make-shared-queue-channel
	 opt))

(define (make-shared-priority-queue-channel-actor task compare . opt)
  (define (make-channel) (make-shared-priority-queue-channel compare))
  (apply make-actor task make-channel make-channel opt))

(define actor-execution-keys (make-weak-eq-hashtable :weakness 'key))
(define actor-execution-lock (make-mutex))
(define actor-lifecycle-timeout (gensym "actor-lifecycle-timeout-"))

(define (actor-execution-key actor)
  (with-lock actor-execution-lock
    (or (weak-hashtable-ref actor-execution-keys actor #f)
        (let ((key (gensym "actor-execution-")))
          (weak-hashtable-set! actor-execution-keys actor key)
          key))))

(define (actor-exit (actor actor?) timeout)
  (guard (e ((terminated-thread-exception? e) (values #t 'killed #f))
            ((uncaught-exception? e)
             (values #t 'exception (uncaught-exception-reason e))))
    (if (eq? (actor-wait! actor timeout actor-lifecycle-timeout)
             actor-lifecycle-timeout)
        (values #f #f #f)
        (values #t 'normal #f))))

(define-record-type (actor-lifecycle %make-actor-lifecycle actor-lifecycle?)
  (parent lifecycle:<lifecycle>)
  (opaque #t)
  (fields actor)
  (protocol
   (lambda (p)
     (lambda (actor)
       (let ((report #f))
         (define (start)
           (unless (eq? (actor-state actor) 'created)
             (raise
              (condition
               (lifecycle:make-lifecycle-state-error
                'start (if (actor-running? actor) 'running 'terminated))
               (make-who-condition 'make-actor-lifecycle)
               (make-message-condition "underlying actor has already started"))))
           (actor-start! actor))
         (define (observe callback)
           (set! report callback)
           (let* ((lock (make-mutex))
                  (phase 'waiting)
                  (monitor
                   (make-thread
                    (lambda ()
                      (let-values (((done? reason exception) (actor-exit actor #f)))
                        (when (with-lock lock
                                (and (eq? phase 'waiting)
                                     (begin (set! phase 'notifying) #t)))
                          (dynamic-wind
                              (lambda () #t)
                              (lambda () (callback reason :exception exception))
                              (lambda () (with-lock lock (set! phase 'done)))))))
                    (gensym "actor-lifecycle-monitor-"))))
             (thread-start! monitor)
             (lambda ()
               (when (with-lock lock
                       (and (eq? phase 'waiting)
                            (begin (set! phase 'cancelled) #t)))
                 (thread-terminate! monitor)
                 (unless (eq? monitor (current-thread))
                   (guard (e ((terminated-thread-exception? e) #t))
                     (thread-join! monitor)))))))
         (define (kill)
           (let-values (((done? reason exception) (actor-exit actor 0)))
             (if done?
                 (report reason :exception exception)
                 (let ((created? (eq? (actor-state actor) 'created)))
                   (actor-terminate! actor)
                   (let-values (((done? reason exception) (actor-exit actor #f)))
                     (report (if created? 'killed reason) :exception exception))))))
         ;; Actors have no protocol-independent graceful termination operation.
         ((p start observe #f kill (actor-execution-key actor)
             (lifecycle:*lifecycle-error-reporter*))
          actor))))))

(define (make-actor-lifecycle (actor actor?))
  (let ((lifecycle (%make-actor-lifecycle actor)))
    (unless (eq? (actor-state actor) 'created)
      (lifecycle:lifecycle-adopt! lifecycle))
    lifecycle))

(define (make-actor-child-spec id (factory procedure?) . options)
  (apply supervision:make-child-spec id
         (lambda () (make-actor-lifecycle (factory)))
         options))

(define-record-type (actor-supervisor %make-actor-supervisor actor-supervisor?)
  (opaque #t)
  (fields backend))

(define (make-actor-supervisor (children list?) . options)
  (unless (for-all supervision:child-spec? children)
    (assertion-violation 'make-actor-supervisor "actor child specifications required"
                         children))
  (%make-actor-supervisor
   (apply
    supervision:make-supervisor
    (map
     (lambda (spec)
       (supervision:make-child-spec
        (supervision:child-spec-id spec)
        (lambda ()
          (let ((lifecycle ((supervision:child-spec-factory spec))))
            (unless (actor-lifecycle? lifecycle)
              (assertion-violation 'make-actor-supervisor
                                   "child factory did not return an actor lifecycle"
                                   (supervision:child-spec-id spec)))
            lifecycle))
        :restart-policy (supervision:child-spec-restart-policy spec)
        :shutdown (supervision:child-spec-shutdown spec)
        :metadata (supervision:child-spec-metadata spec)))
     children)
    options)))

(define (actor-snapshot snapshot)
  (map (lambda (entry)
         (if (eq? (car entry) 'lifecycle)
             (cons 'actor (and (cdr entry) (actor-lifecycle-actor (cdr entry))))
             (cons (car entry) (cdr entry))))
       snapshot))

(define (actor-supervisor-start! (supervisor actor-supervisor?))
  (supervision:supervisor-start! (actor-supervisor-backend supervisor))
  supervisor)
(define (actor-supervisor-shutdown! (supervisor actor-supervisor?))
  (supervision:supervisor-shutdown! (actor-supervisor-backend supervisor))
  supervisor)
(define (actor-supervisor-running? (supervisor actor-supervisor?))
  (supervision:supervisor-running? (actor-supervisor-backend supervisor)))
(define (actor-supervisor-children (supervisor actor-supervisor?))
  (map actor-snapshot
       (supervision:supervisor-children (actor-supervisor-backend supervisor))))
(define (actor-supervisor-child-ref (supervisor actor-supervisor?) id)
  (let ((lifecycle
         (supervision:supervisor-child-ref (actor-supervisor-backend supervisor) id)))
    (and lifecycle (actor-lifecycle-actor lifecycle))))
(define (actor-supervisor-child-status (supervisor actor-supervisor?) id)
  (actor-snapshot
   (supervision:supervisor-child-status (actor-supervisor-backend supervisor) id)))
(define (actor-supervisor-stop-child! (supervisor actor-supervisor?) id)
  (actor-snapshot
   (supervision:supervisor-stop-child! (actor-supervisor-backend supervisor) id)))
(define (actor-supervisor-restart-child! (supervisor actor-supervisor?) id)
  (actor-snapshot
   (supervision:supervisor-restart-child! (actor-supervisor-backend supervisor) id)))

)

