;;; -*- mode:scheme; coding:utf-8; -*-
;;;
;;; rfc/ssh/client/kex/mlkem.scm - SSH ML-KEM/ECDH hybrid key exchange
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
(library (rfc ssh client kex mlkem)
    (export ssh-client-exchange-kex-message)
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
	    (rfc ssh client kex api))

(define-method ssh-client-exchange-kex-message
  ((name (member ssh-hybrid-kex-names)) transport client-packet server-packet)
  (let*-values (((kem scheme curve digest) (ssh-hybrid-parse-kex-name name))
		((mlkem-key-pair) (generate-key-pair kem)))
    (dynamic-wind
      (lambda () #f)
      (lambda ()
	(let* ((ec-key-pair (generate-key-pair scheme :ec-parameter curve))
	       (C-PK2 (export-public-key (key-pair-public mlkem-key-pair)))
	       (C-PK1 (export-public-key (key-pair-public ec-key-pair)
					 (public-key-format raw)))
	       (C-INIT (bytevector-append C-PK2 C-PK1)))
	  (ssh-kex-send/receive
	   transport
	   (lambda ()
	     (make <ssh-msg-kex-hybrid-init> :C-INIT C-INIT))
	   <ssh-msg-kex-hybrid-reply>
	   (lambda (transport reply)
	     (let* ((K-S (~ reply 'K-S))
		    (S-REPLY (~ reply 'S-REPLY))
		    (signature (~ reply 'signature)))
	       (let-values (((S-CT2 S-PK1)
			     (ssh-hybrid-server-reply-components S-REPLY name)))
		 (let-values (((K-PQ)
			       (decapsulate kem
				 (key-pair-private mlkem-key-pair) S-CT2)))
		   (let* ((S-PUB (generate-public-key scheme S-PK1 curve))
			  (K-CL (ssh-hybrid-calculate-key-agreement
				 (key-pair-private ec-key-pair) S-PUB)))
		     (let* ((K (ssh-hybrid-combine-secrets K-PQ K-CL name))
			    (hash-message
			     (make <SSH-HYBRID-H>
			       :V-C (~ transport 'client-version)
			       :V-S (~ transport 'server-version)
			       :I-C client-packet :I-S server-packet
			       :K-S K-S :C-INIT C-INIT
			       :S-REPLY S-REPLY :K K)))
		       (values K
			       (ssh-verify-signature transport hash-message
						     K-S signature))))))))
	   :validate-reply
	   (lambda (packet message)
	     (unless (ssh-hybrid-valid-packet?
		      packet message +ssh-msg-kex-hybrid-reply+)
	       (error 'ssh-client-exchange-kex-message
		      "Malformed hybrid key exchange reply")))
	   :shared-secret-encoding :string)))
      (lambda () (destroy-key! (key-pair-private mlkem-key-pair)))))

)
)
