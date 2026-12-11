;;; -*- mode:scheme; coding:utf-8; -*-
;;;
;;; rfc/ssh/server/service/auth/public-key.scm - SSH2 server authentication API
;;;  
;;;   Copyright (c) 2025  Takashi Kato  <ktakashi@ymail.com>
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
(library (rfc ssh server service auth public-key)
    (export ssh-handle-userauth-request
	    <ssh-pubic-key-credential> ssh-pubic-key-credential?
	    ssh-credential-public-key)
    (import (rnrs)
	    (clos user)
	    (binary io)
	    (only (srfi :13 strings) string-prefix?)
	    (sagittarius object)
	    (only (sagittarius crypto keys) ml-dsa-public-key?)
	    (sagittarius crypto signatures)
	    (rfc ssh constants)
	    (rfc ssh types)
	    (rfc ssh crypto)
	    (rfc ssh transport)
	    (rfc ssh server service auth api))
(define-class <ssh-pubic-key-credential> (<ssh-credential>)
  ((public-key :init-keyword :public-key :reader ssh-credential-public-key)))
(define (ssh-pubic-key-credential? o) (is-a? o <ssh-pubic-key-credential>))

(define (read-mldsa-string in limit)
  (let ((size (get-u32 in (endianness big))))
    (unless (<= size (- limit (port-position in)))
      (error 'ssh-handle-userauth-request "Truncated ML-DSA SSH string"))
    (get-bytevector-n in size)))

;; Validate bounded ML-DSA requests without normalizing their signed bytes.
(define (mldsa-request-signature-offset packet signed?)
  (let ((in (open-bytevector-input-port packet))
	(limit (bytevector-length packet)))
    (unless (= (get-u8 in) +ssh-msg-userauth-request+)
      (error 'ssh-handle-userauth-request "Invalid ML-DSA request type"))
    (do ((i 0 (+ i 1))) ((= i 3)) (read-mldsa-string in limit))
    (when (eof-object? (get-u8 in))
      (error 'ssh-handle-userauth-request "Missing ML-DSA signature flag"))
    (read-mldsa-string in limit)
    (read-mldsa-string in limit)
    (let ((offset (port-position in)))
      (when signed? (read-mldsa-string in limit))
      (unless (eof-object? (lookahead-u8 in))
	(error 'ssh-handle-userauth-request "Trailing ML-DSA request data"))
      offset)))

(define (read-mldsa-signature algorithm blob)
  (let* ((in (open-bytevector-input-port blob))
	 (limit (bytevector-length blob))
	 (name (utf8->string (read-mldsa-string in limit)))
	 (signature (read-mldsa-string in limit)))
    (unless (string=? algorithm name)
      (error 'ssh-handle-userauth-request
	     "ML-DSA signature algorithm mismatch" algorithm name))
    (unless (eof-object? (lookahead-u8 in))
      (error 'ssh-handle-userauth-request "Trailing ML-DSA signature data"))
    signature))

(define-method ssh-handle-userauth-request 
  ((m (equal +ssh-auth-method-public-key+)) transport packet)
  (define (verify verifier session-id msg signature-offset)
    (let-values (((out e) (open-bytevector-output-port)))
      (ssh-write-message :string session-id out #f)
      (if signature-offset
	  (put-bytevector out packet 0 signature-offset)
	  (begin
	    (put-u8 out (~ msg 'type))
	    (ssh-write-message :string (~ msg 'user-name) out #f)
	    (ssh-write-message :string (~ msg 'service-name) out #f)
	    (ssh-write-message :string (~ msg 'method) out #f)
	    (ssh-write-message :boolean #t out #f)
	    (ssh-write-message :string (~ msg 'algorithm-name) out #f)
	    (ssh-write-message :string (~ msg 'blob) out #f)))
      (let ((signature
	     (if signature-offset
		 (read-mldsa-signature (~ msg 'algorithm-name) (~ msg 'signature))
		 (let ((sig (bytevector->ssh-message
			     <ssh-signature> (~ msg 'signature))))
		   (when (string-prefix? "ssh-mldsa-" (~ sig 'type))
		     (error 'ssh-handle-userauth-request
			    "ML-DSA signature requires an ML-DSA key"))
		   (~ sig 'signature)))))
	(verifier-verify-signature verifier (e) signature))))
  (define msg
    (bytevector->ssh-message <ssh-msg-public-key-userauth-request> packet))
  (let* ((public-key (ssh-message-bytevector->public-key (~ msg 'blob)))
	 (mldsa? (ml-dsa-public-key? public-key))
	 (signature-offset
	  (and mldsa? (mldsa-request-signature-offset
		       packet (~ msg 'has-signature?))))
	 (verifier (make-ssh-verifier (~ msg 'algorithm-name) public-key)))
    (when (and mldsa?
	       (not (string=? (~ msg 'algorithm-name)
			      (ssh-mldsa-key-algorithm public-key))))
      (error 'ssh-handle-userauth-request "ML-DSA public key algorithm mismatch"))
    (if (~ msg 'has-signature?)
	(and (verify verifier (~ transport 'session-id) msg signature-offset)
	     (ssh-authenticate-user (~ msg 'service-name)
				    (make <ssh-pubic-key-credential>
				      :username (~ msg 'user-name)
				      :public-key public-key)))
	;; okay, verifier can be created, so return pk-ok
	(ssh-write-ssh-message transport
			       (make <ssh-msg-userauth-pk-ok>
				 :algorithm-name (~ msg 'algorithm-name)
				 :blob (~ msg 'blob))))))
)
