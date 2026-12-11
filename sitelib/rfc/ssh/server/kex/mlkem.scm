;;; -*- mode:scheme; coding:utf-8; -*-
;;;
;;; rfc/ssh/server/kex/mlkem.scm - SSH ML-KEM/ECDH hybrid key exchange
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
(library (rfc ssh server kex mlkem)
    (export ssh-server-exchange-kex-message)
    (import (rnrs)
	    (clos user)
	    (sagittarius)
	    (sagittarius object)
	    (sagittarius crypto keys)
	    (rfc ssh constants)
	    (rfc ssh types)
	    (rfc ssh crypto)
	    (rfc ssh transport)
	    (rfc ssh transport kex hybrid)
	    (rfc ssh server kex api))

(define-method ssh-server-exchange-kex-message
  ((name (member ssh-hybrid-kex-names)) transport server-packet client-packet)
  (let-values (((kem scheme curve digest) (ssh-hybrid-parse-kex-name name)))
    (define (compute-k K-S init)
      (let ((C-INIT (~ init 'C-INIT)))
	(let-values (((C-PK2 C-PK1)
		      (ssh-hybrid-client-init-components C-INIT name)))
	  (let* ((C-PUB (import-public-key kem C-PK2))
		 (C-EC-PUB (generate-public-key scheme C-PK1 curve))
		 (ec-key-pair (generate-key-pair scheme :ec-parameter curve)))
	    (let-values (((S-CT2 K-PQ) (encapsulate kem C-PUB)))
	      (let* ((S-PK1 (export-public-key
			     (key-pair-public ec-key-pair)
			     (public-key-format raw)))
		     (K-CL (ssh-hybrid-calculate-key-agreement
			    (key-pair-private ec-key-pair) C-EC-PUB))
		     (S-REPLY (bytevector-append S-CT2 S-PK1))
		     (K (ssh-hybrid-combine-secrets K-PQ K-CL name))
		     (hash-message
		      (make <SSH-HYBRID-H>
			:V-C (~ transport 'client-version)
			:V-S (~ transport 'server-version)
			:I-C client-packet :I-S server-packet
			:K-S K-S :C-INIT C-INIT
			:S-REPLY S-REPLY :K K)))
		(values K hash-message S-REPLY)))))))
    (define (make-reply K-S signature S-REPLY)
      (make <ssh-msg-kex-hybrid-reply>
	:K-S K-S
	:S-REPLY S-REPLY
	:signature (ssh-message->bytevector signature)))
    (ssh-kex-receive/send
     transport <ssh-msg-kex-hybrid-init> compute-k make-reply
     :validate-init
     (lambda (packet message)
       (unless (ssh-hybrid-valid-packet?
		packet message +ssh-msg-kex-hybrid-init+)
	 (error 'ssh-server-exchange-kex-message
		"Malformed hybrid key exchange initialization")))
     :shared-secret-encoding :string)))

)
