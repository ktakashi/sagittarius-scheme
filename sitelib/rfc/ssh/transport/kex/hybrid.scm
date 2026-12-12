;;; -*- mode:scheme; coding:utf-8; -*-
;;;
;;; rfc/ssh/transport/kex/hybrid.scm - SSH hybrid post-quantum KEX
;;;
;;;   Copyright (c) 2026  Sagittarius contributors.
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
;;;   "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED
;;;   TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A
;;;   PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
;;;   OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
;;;   SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED
;;;   TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR
;;;   PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF
;;;   LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING
;;;   NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
;;;   SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
;;;

#!nounbound
(library (rfc ssh transport kex hybrid)
    (export ssh-kex-digest
	    <SSH-HYBRID-H>
	    ssh-hybrid-kex-names
	    ssh-hybrid-parse-kex-name
	    ssh-hybrid-calculate-key-agreement
	    ssh-hybrid-combine-secrets
	    ssh-hybrid-client-init-components
	    ssh-hybrid-server-reply-components
	    ssh-hybrid-valid-packet?)
    (import (rnrs)
	    (clos user)
	    (sagittarius)
	    (sagittarius regex)
	    (sagittarius crypto keys)
	    (sagittarius crypto digests)
	    (sagittarius crypto math ec)
	    (rfc ssh constants)
	    (rfc ssh types)
	    (rfc ssh transport kex api))

(define ssh-hybrid-kex-names
  (list +kex-mlkem768x25519-sha256+
	+kex-mlkem768nistp256-sha256+
	+kex-mlkem1024nistp384-sha384+))

(define (ssh-hybrid-parse-kex-name (name string?))
  (define pattern
    (regex "^mlkem(768|1024)(x25519|nistp256|nistp384)-(sha256|sha384)$"))
  (let ((m (pattern name)))
    (unless m
      (assertion-violation 'ssh-hybrid-parse-kex-name
			   "Unsupported hybrid key exchange name" name))
    (let ((kem (if (string=? (m 1) "768")
		   *key:ml-kem-768* *key:ml-kem-1024*))
	  (curve (string->symbol (m 2)))
	  (digest (if (string=? (m 3) "sha256")
		      *digest:sha-256* *digest:sha-384*)))
      (case curve
	((x25519) (values kem *key:ecdh* x25519-curve-parameter digest))
	((nistp256) (values kem *key:ecdsa* *ec-parameter:p256* digest))
	((nistp384) (values kem *key:ecdsa* *ec-parameter:p384* digest))))))

(define-method ssh-kex-digest ((name (member ssh-hybrid-kex-names)))
  (let-values (((kem scheme curve digest) (ssh-hybrid-parse-kex-name name)))
    (make-message-digest digest)))

(define-ssh-message <SSH-HYBRID-H> ()
  ((V-C :utf8-string)
   (V-S :utf8-string)
   (I-C :string)
   (I-S :string)
   (K-S :string)
   (C-INIT :string)
   (S-REPLY :string)
   (K :string)))

(define (classical-secret-size curve)
  (if (eq? curve *ec-parameter:p384*) 48 32))

(define (ssh-hybrid-calculate-key-agreement private public)
  (when (ecdsa-public-key? public)
    (let* ((curve (ec-parameter-curve (ecdsa-key-parameter public)))
	   (p (ec-field-fp-p (elliptic-curve-field curve)))
	   (Q (ecdsa-public-key-Q public)))
      (unless (and (not (ec-point-infinity? Q))
		   (<= 0 (ec-point-x Q)) (< (ec-point-x Q) p)
		   (<= 0 (ec-point-y Q)) (< (ec-point-y Q) p)
		   (valid-ec-point? curve Q))
	(error 'ssh-hybrid-calculate-key-agreement "Invalid ECDH public key"))))
  (let ((secret (calculate-key-agreement *key:ecdh* private public)))
    (when (and (rfc7748-public-key? public)
	       (bytevector=? secret (make-bytevector (bytevector-length secret) 0)))
      (error 'ssh-hybrid-calculate-key-agreement "Invalid X25519 shared secret"))
    secret))

(define (ssh-hybrid-combine-secrets pq-secret classical-secret
				    :optional (name +kex-mlkem768x25519-sha256+))
  (let-values (((kem scheme curve digest) (ssh-hybrid-parse-kex-name name)))
    (unless (and (= (bytevector-length pq-secret) 32)
		 (= (bytevector-length classical-secret)
		    (classical-secret-size curve)))
      (error 'ssh-hybrid-combine-secrets "Invalid hybrid shared secret length"))
    (digest-message (make-message-digest digest)
		    (bytevector-append pq-secret classical-secret))))

(define (hybrid-components input name reply?)
  (let-values (((kem scheme curve digest) (ssh-hybrid-parse-kex-name name)))
    (let* ((pq-size (if (eq? kem *key:ml-kem-1024*)
		       1568 (if reply? 1088 1184)))
	   (size (classical-secret-size curve))
	   (length (bytevector-length input)))
      (unless
	  (if (eq? scheme *key:ecdh*)
	      (= length (+ pq-size size))
	      (and (> length pq-size)
		   (case (bytevector-u8-ref input pq-size)
		     ((2 3) (= length (+ pq-size 1 size)))
		     ((4) (= length (+ pq-size 1 (* 2 size))))
		     (else #f))))
	(error (if reply? 'ssh-hybrid-server-reply-components
		   'ssh-hybrid-client-init-components)
	       "Invalid hybrid message component lengths"))
      (values (bytevector-copy input 0 pq-size)
	      (bytevector-copy input pq-size)))))

(define (ssh-hybrid-client-init-components init
		      :optional (name +kex-mlkem768x25519-sha256+))
  (hybrid-components init name #f))

(define (ssh-hybrid-server-reply-components reply
		      :optional (name +kex-mlkem768x25519-sha256+))
  (hybrid-components reply name #t))

(define (ssh-hybrid-valid-packet? packet message expected-type)
  (and (> (bytevector-length packet) 0)
       (= (bytevector-u8-ref packet 0) expected-type)
       (bytevector=? packet (ssh-message->bytevector message))))
)
