#!read-macro=sagittarius/bv-string
(import (rnrs)
	(rnrs eval)
	(rfc base64)
	(rfc ssh)
	(prefix (rfc ssh crypto keys) keys:)
	(rfc ssh connection) ;; for test
	(rfc ssh server)
	(rfc ssh transport kex hybrid)
	(rfc ssh server types) ;; for test
	(sagittarius)
	(only (sagittarius regex) string-split)
	(sagittarius socket)
	(sagittarius crypto digests)
	(sagittarius crypto keys)
	(sagittarius crypto math ec)
	(sagittarius crypto signatures)
	(only (sagittarius crypto signatures types) make-signer-state)
	(util concurrent)
	(clos user)
	(srfi :18)
	(srfi :39)
	(srfi :64))

(define ed25519-host-key (generate-key-pair *key:ed25519*))
(define ed448-host-key (generate-key-pair *key:ed448*))
(define ecdsa-p256-host-key (generate-key-pair *key:ecdsa*))
(define ecdsa-p384-host-key (generate-key-pair *key:ecdsa* :ec-parameter *ec-parameter:p384*))
(define ecdsa-p521-host-key (generate-key-pair *key:ecdsa* :ec-parameter *ec-parameter:p521*))
(define rsa-host-key (generate-key-pair *key:rsa*))
(define dsa-host-key (generate-key-pair *key:dsa*))

(define username "username")
(define password "password")
(define mldsa-test-authorize (make-parameter #f))
(define mldsa-test-signer-options (make-parameter #f))

(define-method make-signer-state :before
  (scheme (key <ml-dsa-private-key>) . options)
  (when (mldsa-test-signer-options)
    ((mldsa-test-signer-options) options)))

(define-method ssh-authenticate-user ((m (equal +ssh-connection+))
				      (cred <ssh-interactive-credential>))
  ((ssh-credential-prompt-sender cred)
   (vector (make-ssh-interactive-prompt "Password:" #f)))
  (let ((resp ((ssh-credential-response-receiver cred))))
    (and (string=? username (ssh-credential-username cred))
	 (string=? password (vector-ref resp 0))
	 (make <ssh-auth-ticket>))))

(define-method ssh-authenticate-user ((m (equal +ssh-connection+))
				      (cred <ssh-pubic-key-credential>))
  (if (ml-dsa-public-key? (ssh-credential-public-key cred))
      (and (mldsa-test-authorize) ((mldsa-test-authorize) cred))
      ;; Keep the existing classical fixture.
      (and (string=? username (ssh-credential-username cred))
	   (make <ssh-auth-ticket>))))

(define-method ssh-userauth-supported-methods (username)
  (list +ssh-auth-method-public-key+ +ssh-auth-method-keyboard-interactive+))

(define-method ssh-handle-channel-request
  ((m (equal "subsystem")) channel ignore bv)
  (define (make-data-handler)
    (let ((env (environment '(rnrs) '(sagittarius))))
      (lambda (c data start count)
	;; #f means EOF
	(when data
	  (let* ((in (open-bytevector-input-port data (native-transcoder)
						 start (+ count start)))
		 (v (eval (get-datum in) env)))
	    (let-values (((out e) (open-bytevector-output-port
				   (native-transcoder))))
	      (put-string out v)
	      (ssh-deliver-channel-data c (e))))))))
  (define msg (bytevector->ssh-message <ssh-msg-channel-subsystem-request> bv))
  (and (string=? (slot-ref msg 'subsystem-name) "scheme")
       (make-data-handler)))

(define host-keys
  (map key-pair->ssh-host-key (list ed25519-host-key
				    ed448-host-key
				    ecdsa-p256-host-key
				    ecdsa-p384-host-key
				    ecdsa-p521-host-key
				    rsa-host-key
				    dsa-host-key)))
(define server-socket (make-server-socket "0"))
(define server-port (socket-info-port (socket-info server-socket)))
(define (custom-prompt-handler prompts) (list password))
(define u8 bytevector-u8-ref)

(define (print-auth-error service username method e)
  (report-error e))

(test-begin "SSH")

(test-group "hybrid KEX algorithms"
  (for-each
   (lambda (entry)
     (let ((name (car entry)))
       (test-equal name (cdr entry)
	 (call-with-values (lambda () (ssh-hybrid-parse-kex-name name)) list))))
   (list (list +kex-mlkem768x25519-sha256+
	       *key:ml-kem-768* *key:ecdh* x25519-curve-parameter *digest:sha-256*)
	 (list +kex-mlkem768nistp256-sha256+
	       *key:ml-kem-768* *key:ecdsa* *ec-parameter:p256* *digest:sha-256*)
	 (list +kex-mlkem1024nistp384-sha384+
	       *key:ml-kem-1024* *key:ecdsa* *ec-parameter:p384* *digest:sha-384*)
	 (list "mlkem1024nistp256-sha384"
	       *key:ml-kem-1024* *key:ecdsa* *ec-parameter:p256* *digest:sha-384*)))
  (for-each
   (lambda (name)
     (test-error name assertion-violation? (ssh-hybrid-parse-kex-name name)))
   '("mlkem768-x25519-sha256" "mlkem999x25519-sha256"
     "mlkem768unknown-sha256" "mlkem768x25519-unknown"
     "mlkem768x25519-sha256-extra"))
  (let ((pq (make-bytevector 32 1))
	(classical (make-bytevector 48 2)))
    (test-equal "P-384 combines 32-byte ML-KEM and 48-byte ECDH secrets"
      (digest-message (make-message-digest *digest:sha-384*)
		      (bytevector-append pq classical))
      (ssh-hybrid-combine-secrets pq classical +kex-mlkem1024nistp384-sha384+))
    (test-equal "P-384 exchange hash uses SHA-384"
      (digest-message (make-message-digest *digest:sha-384*) #vu8(1 2 3))
      (digest-message (ssh-kex-digest +kex-mlkem1024nistp384-sha384+) #vu8(1 2 3)))
    (test-error "P-384 rejects a truncated classical secret" condition?
      (ssh-hybrid-combine-secrets pq (make-bytevector 32 2)
				  +kex-mlkem1024nistp384-sha384+)))
  (for-each
   (lambda (entry)
     (let ((name (car entry))
	   (pk-size (cadr entry))
	   (ct-size (caddr entry))
	   (ec-size (cadddr entry)))
       (for-each
	(lambda (split pq-size)
	  (for-each
	   (lambda (point)
	     (let* ((pq (make-bytevector pq-size 1))
		    (payload (bytevector-append pq point)))
	       (test-equal "hybrid components retain both original encodings"
		 (list pq point)
		 (call-with-values (lambda () (split payload name)) list))
	       (test-error "hybrid rejects a truncated component" condition?
		 (split (bytevector-copy payload 0 (- (bytevector-length payload) 1))
			name))
	       (test-error "hybrid rejects trailing component bytes" condition?
		 (split (bytevector-append payload #vu8(0)) name))))
	   (if (= ec-size 32)
	       (list (make-bytevector 32 2))
	       (let ((size (div (- ec-size 1) 2)))
		 (list (bytevector-append #vu8(4) (make-bytevector (- ec-size 1) 2))
		       (bytevector-append #vu8(2) (make-bytevector size 2))
		       (bytevector-append #vu8(3) (make-bytevector size 2)))))))
	(list ssh-hybrid-client-init-components ssh-hybrid-server-reply-components)
	(list pk-size ct-size))))
   (list (list +kex-mlkem768x25519-sha256+ 1184 1088 32)
	 (list +kex-mlkem768nistp256-sha256+ 1184 1088 65)
	 (list +kex-mlkem1024nistp384-sha384+ 1568 1568 97)))
  (for-each
   (lambda (curve)
     (let* ((kp (generate-key-pair *key:ecdsa* :ec-parameter curve))
	    (private (key-pair-private kp))
	    (public (key-pair-public kp))
	    (Q (ecdsa-public-key-Q public))
	    (p (ec-field-fp-p (elliptic-curve-field (ec-parameter-curve curve))))
	    (raw (export-public-key public (public-key-format raw)))
	    (size (div (- (bytevector-length raw) 1) 2))
	    (compressed
	     (bytevector-append (if (odd? (ec-point-y Q)) #vu8(3) #vu8(2))
				(bytevector-copy raw 1 (+ size 1)))))
       (test-equal "compressed NIST point produces the same fixed-width secret"
	 (calculate-key-agreement *key:ecdh* private public)
	 (ssh-hybrid-calculate-key-agreement
	  private (generate-public-key *key:ecdsa* compressed curve)))
       (test-error "NIST point outside the curve is rejected" condition?
	 (ssh-hybrid-calculate-key-agreement
	  private (generate-public-key *key:ecdsa*
		    (bytevector-append #vu8(4) (make-bytevector (* 2 size) 0))
		    curve)))
       (test-error "NIST coordinate outside the field is rejected" condition?
	 (ssh-hybrid-calculate-key-agreement
	  private (make <ecdsa-public-key> :parameter curve
		    :Q (make-ec-point (+ p (ec-point-x Q)) (ec-point-y Q)))))))
   (list *ec-parameter:p256* *ec-parameter:p384*))
  (test-error "X25519 low-order point is rejected" condition?
    (ssh-hybrid-calculate-key-agreement
     (key-pair-private (generate-key-pair *key:x25519*))
     (generate-public-key *key:x25519* (make-bytevector 32 0)))))

;; Hybrid KEX wire format and secret combination
(test-group "hybrid KEX encoding"
  (let* ((C-INIT (make-bytevector (+ 1184 32) #x11))
	 (init (make <ssh-msg-kex-hybrid-init> :C-INIT C-INIT))
	 (packet (ssh-message->bytevector init))
	 (decoded (bytevector->ssh-message <ssh-msg-kex-hybrid-init> packet)))
    (test-equal "hybrid init message number"
      +ssh-msg-kex-hybrid-init+ (bytevector-u8-ref packet 0))
    (test-equal "hybrid init one string length"
      (+ 1 4 1184 32) (bytevector-length packet))
    (test-assert "hybrid init payload roundtrip"
      (bytevector=? C-INIT (slot-ref decoded 'C-INIT)))
    (test-assert "hybrid init packet canonical"
      (ssh-hybrid-valid-packet? packet decoded +ssh-msg-kex-hybrid-init+))
    (test-assert "hybrid init rejects trailing bytes"
      (not (ssh-hybrid-valid-packet?
	    (bytevector-append packet #vu8(0)) decoded
	    +ssh-msg-kex-hybrid-init+))))
  (test-error "hybrid init rejects incorrect component lengths" condition?
    (ssh-hybrid-client-init-components #vu8(0)))
  (let* ((S-REPLY (make-bytevector (+ 1088 32) #x22))
	 (reply (make <ssh-msg-kex-hybrid-reply>
		  :K-S #vu8(1 2)
		  :S-REPLY S-REPLY
		  :signature #vu8(3 4)))
	 (packet (ssh-message->bytevector reply))
	 (decoded (bytevector->ssh-message <ssh-msg-kex-hybrid-reply> packet)))
    (test-equal "hybrid reply message number"
      +ssh-msg-kex-hybrid-reply+ (bytevector-u8-ref packet 0))
    (test-assert "hybrid reply payload roundtrip"
      (bytevector=? S-REPLY (slot-ref decoded 'S-REPLY)))
    (test-assert "hybrid reply packet canonical"
      (ssh-hybrid-valid-packet? packet decoded +ssh-msg-kex-hybrid-reply+)))
  (test-error "hybrid reply rejects incorrect component lengths" condition?
    (ssh-hybrid-server-reply-components #vu8(0)))
  (test-equal "hybrid K is SHA-256 of both fixed-length secrets"
    #vu8(248 24 175 211 122 109 195 188 146 251 68 115 16 17 39 112
	 6 219 78 250 110 144 35 205 116 104 192 35 53 210 42 77)
    (ssh-hybrid-combine-secrets (make-bytevector 32 1)
				(make-bytevector 32 2)))
  (test-error "hybrid K rejects non-32-byte inputs" condition?
    (ssh-hybrid-combine-secrets (make-bytevector 31 1)
				(make-bytevector 32 2)))
  (let ((hash-message
	 (make <SSH-HYBRID-H>
	   :V-C "SSH-2.0-client"
	   :V-S "SSH-2.0-server"
	   :I-C #vu8(20 30)
	   :I-S #vu8(20 31)
	   :K-S #vu8(1 2)
	   :C-INIT (make-bytevector (+ 1184 32) #x11)
	   :S-REPLY (make-bytevector (+ 1088 32) #x22)
	   :K (make-bytevector 32 #x33))))
    (test-equal "RFC 10042 hybrid exchange-hash vector"
      #vu8(241 127 162 27 30 116 81 120 14 252 160 157 134 164 99 135
	   188 131 209 244 123 244 79 67 222 223 49 225 168 163 197 134)
      (digest-message
       (ssh-kex-digest +kex-mlkem768x25519-sha256+)
       (ssh-message->bytevector hash-message)))))

;; KEX and other algorithm testing
(let ()
  (define client-queue (make-shared-queue))
  (define client-result-queue (make-shared-queue))
  (define client-authenticate #f)
  (define (keyboard-authenticate transport)
    (ssh-authenticate transport
		      +ssh-auth-method-keyboard-interactive+ username
		      :prompt-handler custom-prompt-handler))
  (define ((public-key-authenticate kp) transport)
    (ssh-authenticate transport
		      +ssh-auth-method-public-key+ username
		      (key-pair-private kp)
		      (key-pair-public kp)))
  (define client-kex-list (*ssh-client-kex-list*))
  (define client-public-key-list (*ssh-client-public-key-list*))
  (define client-mac-list (*ssh-client-mac-list*))
  (define client-enc-list (*ssh-client-encryption-list*))
  ;; TODO public key authentication
  (define (client-thread)
    (let loop ()
      (when (shared-queue-get! client-queue)
	(let ((socket (make-client-socket "localhost"
					  (number->string server-port))))
	  (guard (e (else (print e)
			  (socket-close socket)
			  (shared-queue-put! client-result-queue
					     "unexpected error")
			  (loop)))
	    (let ((transport (socket->client-ssh-transport socket)))
	      (parameterize ((*ssh-client-kex-list* client-kex-list)
			     (*ssh-client-public-key-list* client-public-key-list)
			     (*ssh-client-mac-list* client-mac-list)
			     (*ssh-client-encryption-list* client-enc-list))
		(open-client-ssh-transport! transport)
		(if (client-authenticate transport)
		    (let ((c (open-client-ssh-session-channel transport)))
		      (ssh-request-subsystem c "scheme")
		      (ssh-send-channel-data c #*"(sagittarius-version)")
		      (let ((v (ssh-recv-channel-data c)))
			(shared-queue-put! client-result-queue (utf8->string v)))
		      (close-ssh-channel c))
		    (shared-queue-put! client-result-queue "auth failed")))
	      (close-client-ssh-transport! transport))
	    (loop))))))

  (define (test-ssh-server host-keys :key (kex #f) (mac #f) (enc #f))
    (define (wait-packet transport)
      (let loop ((packet (ssh-read-packet transport)))
	(when (ssh-server-handle-packet transport packet)
	  ;; extra packet handling for test :)
	  (when (= (bytevector-u8-ref packet 0) +ssh-msg-service-request+)
	    (let ((name (utf8->string packet 5)))
	      (test-equal "service connection" +ssh-userauth+ name)))
	  (unless (ssh-packet-msg-disconnect? packet)
	    (loop (ssh-read-packet transport))))))
    (define socket (socket-accept server-socket))

    (guard (e (else (print e)
		    (test-assert "unexpected error" #f)
		    (socket-shutdown socket SHUT_RDWR)
		    (socket-close socket)
		    (if kex
			(test-assert kex #f)
			(test-assert client-public-key-list #f))))
      (parameterize ((*ssh-server-kex-list* (or kex (*ssh-server-kex-list*)))
		     (*ssh-server-mac-list* (or mac (*ssh-server-mac-list*)))
		     (*ssh-server-encryption-list* (or enc (*ssh-server-encryption-list*)))
		     (*ssh-authentication-error-handler* print-auth-error))
	(let ((transport (socket->server-ssh-transport socket host-keys)))
	  (wait-packet transport)
	  (when (and kex (= (length kex) 1))
	    (test-equal "negotiated KEX" (car kex) (slot-ref transport 'kex)))
	  (unless kex
	    (test-equal "preferred default KEX"
	      +kex-mlkem768x25519-sha256+ (slot-ref transport 'kex)))
	  (when kex (test-assert kex #t))
	  (when mac (test-assert mac #t))
	  (when enc (test-assert enc #t))
	  (close-server-ssh-transport! transport
				       +ssh-disconnect-by-application+)
	  (let ((v (shared-queue-get! client-result-queue)))
	    (test-equal "result" (sagittarius-version) v))))))

  (thread-start! (make-thread client-thread))

  (test-group "keyboard interactive"
   (set! client-authenticate keyboard-authenticate)
   (test-group "generic case"
     (shared-queue-put! client-queue #t)
     (test-ssh-server host-keys))
   (test-group "test cryptographic algorithms"
    (test-group "test KEX"
      (let ((save client-kex-list))
	(print "---- KEX test ----")
	(for-each (lambda (kex)
		    (print kex)
		    (set! client-kex-list (list kex))
		    (shared-queue-put! client-queue #t)
		    (test-ssh-server host-keys :kex (list kex)))
		  (list +kex-diffie-hellman-group-exchange-sha256+
			+kex-diffie-hellman-group-exchange-sha1+
			+kex-diffie-hellman-group14-sha1+
			+kex-diffie-hellman-group1-sha1+
			+kex-diffie-hellman-group14-sha256+
			+kex-diffie-hellman-group15-sha512+
			+kex-diffie-hellman-group16-sha512+
			+kex-diffie-hellman-group17-sha512+
			+kex-diffie-hellman-group18-sha512+
			+kex-ecdh-sha2-nistp256+
			+kex-ecdh-sha2-nistp384+
			+kex-ecdh-sha2-nistp521+
			+kex-ecdh-sha2-nistk163+
			+kex-ecdh-sha2-nistp192+
			+kex-ecdh-sha2-nistp224+
			+kex-ecdh-sha2-nistk233+
			+kex-ecdh-sha2-nistb233+
			+kex-ecdh-sha2-nistk283+
			+kex-ecdh-sha2-nistk409+
			+kex-ecdh-sha2-nistb409+
			+kex-ecdh-sha2-nistt571+
			+kex-mlkem768x25519-sha256+
			+kex-mlkem768nistp256-sha256+
			+kex-mlkem1024nistp384-sha384+
			+kex-curve25519-sha256+
			+kex-curve448-sha512+))
	(set! client-kex-list save)
	(set! client-kex-list
	      (list +kex-mlkem768x25519-sha256+ +kex-curve25519-sha256+))
	(shared-queue-put! client-queue #t)
	(test-ssh-server host-keys :kex (list +kex-curve25519-sha256+))
	(set! client-kex-list save)))
    (test-group "test public key algorithms"
      (let ((save client-public-key-list))
	(define (->ssh-host-key kp pkey)
	  (make-ssh-host-key pkey (key-pair-private kp) (key-pair-public kp)))
	(print "---- Public key algorithm test ----")
	(for-each (lambda (host-key pkey)
		    (print pkey)
		    (set! client-public-key-list (list pkey))
		    (shared-queue-put! client-queue #t)
		    (test-ssh-server (list (->ssh-host-key host-key pkey))))
		  (list ed25519-host-key
			ed448-host-key
			ecdsa-p256-host-key
			ecdsa-p384-host-key
			ecdsa-p521-host-key
			rsa-host-key
			rsa-host-key
			rsa-host-key
			dsa-host-key)
		  (list +public-key-ssh-ed25519+
			+public-key-ssh-ed448+
			+public-key-ecdsa-sha2-nistp256+
			+public-key-ecdsa-sha2-nistp384+
			+public-key-ecdsa-sha2-nistp521+
			+public-key-rsa-sha2-256+
			+public-key-rsa-sha2-512+
			+public-key-ssh-rsa+
			+public-key-ssh-dss+))
	(print "---- Public key algorithm test recommended curves ----")
	;; recommended EC parameters
	(for-each
	 (lambda (name)
	   (let* ((param
		   (ssh-ecdsa-identifier->ec-parameter (string->keyword name)))
		  (ssh-name (string-append "ecdsa-sha2-" name))
		  (kp (generate-key-pair *key:ecdsa* :ec-parameter param)))
	     (print ssh-name)
	     (set! client-public-key-list (list ssh-name))
	     (shared-queue-put! client-queue #t)
	     (test-ssh-server (list (->ssh-host-key kp ssh-name)))))
	 '("nistk163"
	   "nistp192"
	   "nistp224"
	   "nistk233"
	   "nistb233"
	   "nistk283"
	   "nistk409"
	   "nistb409"
	   "nistt571"
	   ))
	(set! client-public-key-list save)))
    (test-group "test MAC algorithm"
      (let ((save client-mac-list))
	(print "---- MAC algorithm test ----")
	(for-each
	 (lambda (name)
	   (print name)
	   (set! client-mac-list (list name))
	   (shared-queue-put! client-queue #t)
	   (test-ssh-server host-keys :mac (list name)))
	 (list +mac-hmac-sha2-256+ +mac-hmac-sha1+))

	(set! client-mac-list save)))

    (test-group "test Encryption algorithm"
      (let ((save client-enc-list))
	(print "---- Encryption algorithm test ----")
	(for-each
	 (lambda (name)
	   (print name)
	   (set! client-enc-list (list name))
	   (shared-queue-put! client-queue #t)
	   (test-ssh-server host-keys :enc (list name)))
	 (list +enc-aes256-ctr+  
	       +enc-aes192-ctr+  
	       +enc-aes128-ctr+  
	       +enc-3des-ctr+    
	       +enc-blowfish-ctr+
	       +enc-aes256-cbc+  
	       +enc-aes128-cbc+  
	       +enc-3des-cbc+    
	       +enc-blowfish-cbc+))

	(set! client-enc-list save)))
    ))
  (test-group "public-key authentication"
   (print "==== public key auth ====")
   (for-each (lambda (kp)
	       (set! client-authenticate (public-key-authenticate kp))
	       (shared-queue-put! client-queue #t)
	       (test-ssh-server host-keys))
	     ;; layziness
	     (list ed25519-host-key
		   ed448-host-key
		   ecdsa-p521-host-key
		   ecdsa-p384-host-key
		   ecdsa-p256-host-key
		   rsa-host-key
		   dsa-host-key)))
  ;; end client thread
  (shared-queue-put! client-queue #f))
(socket-close server-socket)

(let ()
  (define variants
    (list
     (list "ssh-mldsa-44" *key:ml-dsa-44* *signature:ml-dsa-44*
	   *signature:hash-ml-dsa-44-with-sha512* 1312 2420)
     (list "ssh-mldsa-65" *key:ml-dsa-65* *signature:ml-dsa-65*
	   *signature:hash-ml-dsa-65-with-sha512* 1952 3309)
     (list "ssh-mldsa-87" *key:ml-dsa-87* *signature:ml-dsa-87*
	   *signature:hash-ml-dsa-87-with-sha512* 2592 4627)))
  (define pairs (map (lambda (v) (generate-key-pair (cadr v))) variants))
  (define session-id (make-bytevector 32 1))
  (define message #*"SSH user authentication transcript, not a prehash")
  (define default-extensions (*ssh-server-extension-creator*))
  (define classical-signatures
    '("ssh-ed25519" "ssh-ed448" "ecdsa-sha2-nistp256" "ecdsa-sha2-nistp384"
      "ecdsa-sha2-nistp521" "ecdsa-sha2-nistk163" "ecdsa-sha2-nistp192"
      "ecdsa-sha2-nistp224" "ecdsa-sha2-nistk233" "ecdsa-sha2-nistb233"
      "ecdsa-sha2-nistk283" "ecdsa-sha2-nistk409" "ecdsa-sha2-nistb409"
      "ecdsa-sha2-nistt571" "rsa-sha2-512" "rsa-sha2-256"))
  (define (uint32 n)
    (let ((bv (make-bytevector 4)))
      (bytevector-u32-set! bv 0 n (endianness big))
      bv))
  ;; Independent wire expectations, not the SSH message serializer.
  (define (ssh-string value)
    (let ((bv (if (string? value) (string->utf8 value) value)))
      (bytevector-append (uint32 (bytevector-length bv)) bv)))
  (define (raw-public key) (export-public-key key (public-key-format raw)))
  (define (key-blob name public)
    (bytevector-append (ssh-string name) (ssh-string (raw-public public))))
  (define (envelope name signature)
    (bytevector-append (ssh-string name) (ssh-string signature)))
  (define (public-text name blob)
    (string-append name " " (utf8->string (base64-encode blob :line-width #f))))
  (define (read-public-text text)
    (ssh-read-openssh-public-key (open-string-input-port text)))
  (define (changed bv)
    (let ((copy (bytevector-copy bv)))
      (bytevector-u8-set! copy 0 (bitwise-xor 1 (bytevector-u8-ref copy 0)))
      copy))
  (define (request-body name blob :key (user username)
			(service "ssh-connection") (method "publickey") (flag 1))
    (bytevector-append #vu8(50) (ssh-string user) (ssh-string service)
		       (ssh-string method) (make-bytevector 1 flag)
		       (ssh-string name) (ssh-string blob)))
  (define (sign-request body name scheme private sid)
    (bytevector-append body
      (ssh-string
       (envelope name
	 (signer-sign-message
	  (make-signer scheme private :deterministic? #t)
	  (bytevector-append (ssh-string sid) body))))))
  (define (check-key-reuse name kp)
    (test-assert "caller-owned private key remains usable"
      (verifier-verify-signature
       (make-ssh-verifier name (key-pair-public kp)) message
       (signer-sign-message (make-ssh-signer name (key-pair-private kp)) message))))
  (define (call-with-test-sockets proc)
    (let ((listener
	   (make-server-socket/resolver "0"
	     (lambda (service)
	       (get-addrinfo "127.0.0.1" service
		 (make-hint-addrinfo :family AF_INET :socktype SOCK_STREAM)))))
	  (client #f) (server #f))
      (dynamic-wind
       (lambda () #f)
       (lambda ()
	 (set! client (make-client-socket "127.0.0.1"
			(number->string
			 (socket-info-port (socket-info listener)))))
	 (set! server (socket-accept listener))
	 (socket-set-read-timeout! client 5000)
	 (socket-set-read-timeout! server 5000)
	 (proc client server))
       (lambda ()
	 (for-each
	  (lambda (s)
	    (when (and s (not (socket-closed? s)))
	      (unless (eq? s listener) (socket-shutdown s SHUT_RDWR))
	      (socket-close s)))
	  (list client server listener))))))
  (define (capture-request kp advertised)
    (call-with-test-sockets
     (lambda (client-socket server-socket)
       (let ((client (socket->client-ssh-transport client-socket))
	     (server (make <ssh-transport> :socket server-socket)))
	 (slot-set! client 'session-id session-id)
	 (slot-set! client 'server-signature-algorithms advertised)
	 (ssh-write-ssh-message server
	   (make <ssh-msg-service-accept> :service-name +ssh-userauth+))
	 (ssh-write-packet server #vu8(52))
	 (test-equal "client response contract" '(#t #f)
	   (call-with-values
	    (lambda ()
	      (ssh-authenticate client +ssh-auth-method-public-key+ username
		(key-pair-private kp) (key-pair-public kp)))
	    list))
	 (test-equal "userauth service request"
	   (bytevector-append #vu8(5) (ssh-string "ssh-userauth"))
	   (ssh-read-packet server))
	 (let ((packet (ssh-read-packet server)))
	   (test-assert "no probe or fallback request"
	     (not (ssh-data-ready? server 1000)))
	   packet)))))
  (define (check-auth packet sid allowed-user allowed-key tag calls errors)
    (call-with-test-sockets
     (lambda (client-socket server-socket)
       (let ((client (make <ssh-transport> :socket client-socket))
	     (server (make <ssh-server-transport> :socket server-socket))
	     (credentials '()) (conditions '()))
	 (slot-set! server 'session-id sid)
	 (slot-set! server 'state 'authenticating)
	 (parameterize
	     ((mldsa-test-authorize
	       (lambda (cred)
		 (set! credentials (cons cred credentials))
		 (and (string=? allowed-user (ssh-credential-username cred))
		      (bytevector=? (raw-public allowed-key)
				    (raw-public (ssh-credential-public-key cred)))
		      (make <ssh-auth-ticket>))))
	      (*ssh-authentication-error-handler*
	       (lambda (service user method e)
		 (set! conditions (cons e conditions)))))
	   (ssh-server-handle-packet server packet))
	 (let ((response (ssh-read-packet client)))
	   (test-equal "response" tag (u8 response 0))
	   (test-equal "authorization calls" calls (length credentials))
	   (test-equal "error-hook calls" errors (length conditions))
	   (test-equal "authentication state"
	     (if (= tag 52) 'authenticated 'authenticating)
	     (slot-ref server 'state))
	   (test-equal "ticket/connection only after successful authorization"
	     (= tag 52) (ssh-server-connection? server))
	   (if (= tag 52)
	       (test-assert "application issued a ticket"
		 (ssh-auth-ticket? (ssh-server-connection-auth-ticket server)))
	       (test-assert "no unauthenticated channel"
		 (not (ssh-server-handle-packet server
			(bytevector-append #vu8(90) (ssh-string "session")
			  (uint32 0) (uint32 1024) (uint32 1024))))))
	   (test-assert "no extra success or failure response"
	     (not (ssh-data-ready? client 1000)))
	   response)))))
  (define (check-session v kp user extensions expected-algorithms kex payload
			 :optional (replay #f))
    (call-with-test-sockets
     (lambda (client-socket server-socket)
       (let ((credentials '()) (errors '()) (requests '())
	     (snapshot #f) (extension-calls 0) (joined? #f))
	 (define worker
	   (make-thread
	    (lambda ()
	      ;; Return worker errors to the joining test thread, never as success.
	      (guard (e (else e))
		(parameterize
		    ((*ssh-server-kex-list* (or kex (*ssh-server-kex-list*)))
		     (*ssh-server-extension-creator*
		      (lambda (transport)
			(set! extension-calls (+ extension-calls 1))
			(extensions transport)))
		     (mldsa-test-authorize
		      (lambda (cred)
			(set! credentials (cons cred credentials))
			(and (string=? user (ssh-credential-username cred))
			     (bytevector=?
			      (raw-public (key-pair-public kp))
			      (raw-public (ssh-credential-public-key cred)))
			     (make <ssh-auth-ticket>))))
		     (*ssh-authentication-error-handler*
		      (lambda (service user method e)
			(set! errors (cons e errors)))))
		  (let ((server (socket->server-ssh-transport
				 server-socket
				 (list (key-pair->ssh-host-key ed25519-host-key)))))
		    (let loop ()
		      (let ((packet (ssh-read-packet server)))
			(ssh-server-handle-packet server packet)
			(when (= (u8 packet 0) 50)
			  (set! requests (cons packet requests))
			  (set! snapshot
				(list (slot-ref server 'state)
				      (and (ssh-server-connection? server)
					   (ssh-auth-ticket?
					    (ssh-server-connection-auth-ticket server))))))
			(unless (ssh-packet-msg-disconnect? packet) (loop))))
		    (list (slot-ref server 'session-id)
			  (slot-ref server 'public-key-algorithm)
			  (slot-ref server 'kex))))))))
	 (dynamic-wind
	  (lambda () (thread-start! worker))
	  (lambda ()
	    (let ((client (socket->client-ssh-transport client-socket)))
	      (open-client-ssh-transport! client)
	      (let-values (((ok detail)
			    (if replay
				(begin
				  (ssh-client-service-request client +ssh-userauth+)
				  (ssh-write-packet client replay)
				  (ssh-read-auth-response client
				    (lambda (p) (error 'check-session "Unexpected reply" p))))
				(ssh-authenticate client +ssh-auth-method-public-key+ user
				  (key-pair-private kp) (key-pair-public kp)))))
		(test-equal "real authentication result" (not replay) ok)
		(test-equal "server-sig-algs on client" expected-algorithms
		  (slot-ref client 'server-signature-algorithms))
		(test-equal "classical host key" "ssh-ed25519"
		  (slot-ref client 'public-key-algorithm))
		(when ok
		  (let ((channel (open-client-ssh-session-channel client)))
		    (ssh-request-subsystem channel "scheme")
		    (ssh-send-channel-data channel
		      (string->utf8 (string-append "\"" payload "\"")))
		    (test-equal "usable authenticated channel" payload
		      (utf8->string (ssh-recv-channel-data channel)))
		    (close-ssh-channel channel))))
	      (close-client-ssh-transport! client))
	    (let ((result (thread-join! worker 15 'timeout)))
	      (when (eq? result 'timeout)
		(error 'check-session "SSH server worker timed out"))
	      (set! joined? #t)
	      (when (condition? result) (raise result))
	      (test-equal "extension creator used" 1 extension-calls)
	      (test-equal "server authentication errors" '() errors)
	      (test-equal "one direct signed request" 1 (length requests))
	      (test-equal "server state and ticket"
		(if replay '(authenticating #f) '(authenticated #t)) snapshot)
	      (test-equal "server authorization count"
		(if replay 0 1) (length credentials))
	      (unless replay
		(let ((cred (car credentials)))
		  (test-equal "authorized username" user (ssh-credential-username cred))
		  (test-equal "authorized parameter set" (car v)
		    (ssh-mldsa-key-algorithm (ssh-credential-public-key cred)))
		  (test-equal "authorized raw key" (raw-public (key-pair-public kp))
		    (raw-public (ssh-credential-public-key cred)))))
	      (test-equal "server classical host key" "ssh-ed25519" (cadr result))
	      (test-equal "negotiated KEX"
		(if kex (car kex) +kex-mlkem768x25519-sha256+) (caddr result))
	      (check-key-reuse (car v) kp)
	      (list (car requests) (car result))))
	  (lambda ()
	    (unless joined?
	      (unless (socket-closed? server-socket)
		(socket-shutdown server-socket SHUT_RDWR))
	      (thread-terminate! worker)
	      (guard (e ((terminated-thread-exception? e) #f))
		(thread-join! worker 5)))))))))

  (dynamic-wind
   (lambda () #f)
   (lambda ()
     (test-group "ML-DSA keys, identities and factories"
       (for-each
	(lambda (v kp)
	  (let* ((name (car v)) (scheme (caddr v)) (hash-scheme (cadddr v))
		 (pk-size (list-ref v 4)) (sig-size (list-ref v 5))
		 (private (key-pair-private kp)) (public (key-pair-public kp))
		 (bytes (raw-public public)) (blob (key-blob name public))
		 (imported (keys:ssh-message-bytevector->public-key blob))
		 (signer (make-ssh-signer name private))
		 (verifier (make-ssh-verifier name imported))
		 (signature (signer-sign-message signer message)))
	    (test-group name
	      (test-equal "independent public blob" blob
		(ssh-message->bytevector (make-ssh-public-key public)))
	      (test-equal "public blob length" (+ 20 pk-size) (bytevector-length blob))
	      (test-equal "imported public bytes" bytes (raw-public imported))
	      (test-equal "public/private/imported parameter binding"
		(list name name name)
		(map ssh-mldsa-key-algorithm (list public private imported)))
	      (test-equal "public facade import" bytes
		(raw-public (ssh-message-bytevector->public-key blob)))
	      (for-each
	       (lambda (n)
		 (unless (= n pk-size)
		   (test-error "wrong declared public size"
		     (ssh-message-bytevector->public-key
		      (bytevector-append (ssh-string name) (uint32 n) bytes)))))
	       (append (list 0 (- pk-size 1) (+ pk-size 1) #xffffffff)
		       '(1312 1952 2592)))
	      (for-each
	       (lambda (bad)
		 (test-error "malformed bounded key"
		   (ssh-message-bytevector->public-key bad)))
	       (list (bytevector-copy blob 0 3) (bytevector-copy blob 0 15)
		     (bytevector-append (ssh-string name) #vu8(0 0 0))
		     (bytevector-append (ssh-string name) (uint32 pk-size))
		     (bytevector-copy blob 0 (- (bytevector-length blob) 1))
		     (bytevector-append blob #vu8(0)) (bytevector-append blob blob)
		     (key-blob "ssh-mldsa-66" public)))
	      (let ((in (open-bytevector-input-port (bytevector-append blob #vu8(1 2)))))
		(test-equal "port reader preserves enclosing stream" bytes
		  (raw-public (ssh-read-public-key in)))
		(test-equal #vu8(1 2) (get-bytevector-all in)))
	      (for-each
	       (lambda (text)
		 (test-equal "public text bytes" bytes (raw-public (read-public-text text)))
		 (test-equal "public text parameter" name
		   (ssh-mldsa-key-algorithm (read-public-text text))))
	       (list (public-text name blob)
		     (string-append " \t" (public-text name blob) "\t comment\r\n")))
	      (for-each
	       (lambda (text) (test-error "malformed ML-DSA public text" (read-public-text text)))
	       (list name (string-append name " !@#$")
		     (string-append name " !"
		       (utf8->string (base64-encode blob :line-width #f)))
		     (string-append (public-text name blob) "=")
		     (public-text name (bytevector-copy blob 0 19))
		     (public-text name (bytevector-append blob #vu8(0)))
		     (public-text "ssh-ed25519" blob)
		     (public-text name (key-blob "ssh-ed25519" (key-pair-public ed25519-host-key)))))
	      (for-each
	       (lambda (other)
		 (unless (string=? name (car other))
		   (test-error "text parameter mismatch"
		     (read-public-text (public-text (car other) blob)))
		   (test-error "signing parameter mismatch" (make-ssh-signer (car other) private))
		   (test-error "verification parameter mismatch" (make-ssh-verifier (car other) public))))
	       variants)
	      (for-each
	       (lambda (classical)
		 (test-error "wrong-family signer"
		   (make-ssh-signer name (key-pair-private classical)))
		 (test-error "wrong-family verifier"
		   (make-ssh-verifier name (key-pair-public classical))))
	       (list rsa-host-key ecdsa-p256-host-key ed25519-host-key ed448-host-key dsa-host-key))
	      (for-each
	       (lambda (wrong)
		 (test-error "wrong algorithm for ML-DSA signer" (make-ssh-signer wrong private))
		 (test-error "wrong algorithm for ML-DSA verifier" (make-ssh-verifier wrong public)))
	       '("ssh-mldsa-66" "ssh-rsa" "rsa-sha2-256" "rsa-sha2-512"
		 "ssh-ed25519" "ecdsa-sha2-nistp256"))
	      (test-error "public key cannot sign" (make-ssh-signer name public))
	      (test-error "private key cannot verify" (make-ssh-verifier name private))
	      (test-equal "raw signature size" sig-size (bytevector-length signature))
	      (test-equal "independent signature envelope" (envelope name signature)
		(ssh-message->bytevector (make <ssh-signature> :type name :signature signature)))
	      (test-equal "signature envelope size" (+ 20 sig-size)
		(bytevector-length (envelope name signature)))
	      (test-assert "SSH signature" (verifier-verify-signature verifier message signature))
	      (test-assert "SSH signature through direct pure verifier"
		(verifier-verify-signature
		 (make-verifier scheme public :context #vu8() :digest #f) message signature))
	      (test-assert "direct deterministic signature through SSH"
		(verifier-verify-signature verifier message
		  (signer-sign-message (make-signer scheme private :deterministic? #t) message)))
	      (for-each
	       (lambda (other-signer)
		 (test-assert "context/prehash signature rejected"
		   (not (verifier-verify-signature verifier message
			  (signer-sign-message other-signer message)))))
	       (list (make-signer scheme private :context #vu8(1) :deterministic? #t)
		     (make-signer hash-scheme private :deterministic? #t)))
	      (test-assert "no implicit caller prehash"
		(not (verifier-verify-signature verifier message
		       (signer-sign-message signer
			 (digest-message (make-message-digest *digest:sha-512*) message)))))
	      (for-each
	       (lambda (n)
		 (unless (= n sig-size)
		   (test-assert "wrong signature length is false"
		     (not (verifier-verify-signature verifier message (make-bytevector n 0))))))
	       (append (list 0 (- sig-size 1) (+ sig-size 1)) '(2420 3309 4627)))
	      (test-assert "same-length tampering is false"
		(not (verifier-verify-signature verifier message (changed signature))))
	      (let ((options #f))
		(parameterize
		    ((mldsa-test-signer-options (lambda (opts) (set! options opts))))
		  (make-ssh-signer name private))
		(test-equal "pure empty-context raw signing options"
		  '(#vu8() #f #f)
		  (map (lambda (key) (get-keyword key options 'missing))
		       '(:context :digest :der-encode)))
		(test-equal "secure hedged randomness defaults are not overridden"
		  '(default default)
		  (map (lambda (key) (get-keyword key options 'default))
		       '(:deterministic? :prng))))
	      (test-error "ML-DSA not added to host-key selection"
		(key-pair->ssh-host-key kp)))))
	variants pairs)
       (let* ((public (key-pair-public ed25519-host-key))
	      (blob (key-blob "ssh-ed25519" public)))
	 (test-equal "classical identity parsing remains lenient"
	   (raw-public public)
	   (raw-public (read-public-text
			(public-text "legacy-label" (bytevector-append blob #vu8(0))))))))

     (test-group "ML-DSA client transcript"
       (for-each
	(lambda (v kp)
	  (let* ((name (car v)) (blob (key-blob name (key-pair-public kp)))
		 (body (request-body name blob)))
	    (for-each
	     (lambda (advertised)
	       (let* ((packet (capture-request kp advertised))
		      (request (bytevector->ssh-message <ssh-msg-public-key-userauth-request> packet))
		      (sig (bytevector->ssh-message <ssh-signature> (slot-ref request 'signature)))
		      (signature (slot-ref sig 'signature)))
		 (test-equal "exact RFC 4252 request, no empty signature placeholder"
		   (bytevector-append body (ssh-string (envelope name signature))) packet)
		 (test-assert "independent transcript verification"
		   (verifier-verify-signature (make-verifier (caddr v) (key-pair-public kp))
		     (bytevector-append (ssh-string session-id) body) signature))))
	     (list (map car variants) #f '("ssh-rsa")))))
	variants pairs))

     (test-group "ML-DSA authentication boundaries (TEST-010..016,019)"
       (for-each
	(lambda (v kp)
	  (let* ((name (car v)) (scheme (caddr v))
		 (public (key-pair-public kp)) (private (key-pair-private kp))
		 (blob (key-blob name public)) (body (request-body name blob))
		 (packet (sign-request body name scheme private session-id))
		 (sig-field (bytevector-copy packet (bytevector-length body)))
		 (sig-blob (bytevector-copy sig-field 4))
		 (signature (bytevector-copy sig-blob 20)))
	    (define (reject p errors :optional (calls 0) (allowed public) (sid session-id))
	      (check-auth p sid username allowed 51 calls errors))
	    (test-group name
	      (check-auth packet session-id username public 52 1 0)
	      (for-each
	       (lambda (wrong)
		 (test-group (string-append "label " wrong)
		   (reject (bytevector-append body (ssh-string (envelope wrong signature))) 1)
		   (reject (sign-request (request-body wrong blob) name scheme private session-id) 1)
		   (reject (bytevector-append (request-body wrong blob) sig-field) 1)
		   (reject (sign-request
			    (request-body name (key-blob wrong public))
			    name scheme private session-id) 1)
		   (reject (request-body wrong blob :flag 0) 1)))
	       (append (filter (lambda (s) (not (string=? s name))) (map car variants))
		       '("ssh-mldsa-66" "ssh-ed25519")))
	      (for-each
	       (lambda (bad) (reject bad 1))
	       (list body
		     (bytevector-append body #vu8(0 0 0))
		     (bytevector-append body (uint32 (+ (bytevector-length sig-blob) 1)) sig-blob)
		     (bytevector-append body (uint32 (- (bytevector-length sig-blob) 1)) sig-blob)
		     (bytevector-append packet #vu8(0))
		     (bytevector-append body (ssh-string (bytevector-copy sig-blob 0 3)))
		     (bytevector-append body (ssh-string
		       (bytevector-append (ssh-string name)
			 (uint32 (+ (bytevector-length signature) 1)) signature)))
		     (bytevector-append body (ssh-string (bytevector-append sig-blob #vu8(0))))
		     (bytevector-append body (ssh-string (bytevector-append sig-blob (ssh-string #vu8()))))))
	      (for-each
	       (lambda (bad-signature)
		 (reject (bytevector-append body (ssh-string (envelope name bad-signature))) 0))
	       (list #vu8() (bytevector-copy signature 0 (- (bytevector-length signature) 1))
		     (bytevector-append signature #vu8(0)) (changed signature)))
	      (let* ((probe (request-body name blob :flag 0))
		     (response (check-auth probe session-id username public 60 0 0)))
		(test-equal "probe echoes exact original algorithm/blob"
		  (bytevector-append #vu8(60) (ssh-string name) (ssh-string blob)) response)
		(for-each (lambda (bad) (reject bad 1))
		  (list (bytevector-append probe #vu8(0))
			(bytevector-append probe (ssh-string sig-blob))
			(request-body name (bytevector-copy blob 0 20) :flag 0)
			(request-body "ssh-mldsa-66" blob :flag 0)
			(request-body name (key-blob "ssh-mldsa-66" public) :flag 0)
			(request-body name (bytevector-append blob #vu8(0)) :flag 0)
			(bytevector-copy probe 0 (- (bytevector-length probe) 1)))))
	      ;; Valid signatures reach policy, but cannot bypass its key/user checks.
	      (reject packet 0 1 (key-pair-public
				 (if (eq? kp (car pairs)) (cadr pairs) (car pairs))))
	      (reject (sign-request (request-body name blob :user "unapproved")
			name scheme private session-id) 0 1)
	      (for-each
	       (lambda (tampered-body)
		 (reject (bytevector-append tampered-body sig-field) 0))
	       (list (request-body name blob :user "tampered")
		     (request-body name blob :service "other-service")
		     (request-body name
		       (bytevector-append (ssh-string name) (ssh-string (changed (raw-public public)))))))
	      (reject (bytevector-append
		       (request-body name blob :method "unknown-auth-method") sig-field) 1)
	      (reject packet 0 0 public (make-bytevector 32 2))
	      (check-auth
	       (sign-request (request-body name blob :flag 2) name scheme private session-id)
	       session-id username public 52 1 0)
	      (check-key-reuse name kp))))
	variants pairs)
       (let* ((public (key-pair-public ecdsa-p256-host-key))
	      (blob (ssh-message->bytevector (make-ssh-public-key public)))
	      (body (request-body "ecdsa-sha2-nistp256" blob))
	      (signature (signer-sign-message
			  (make-ssh-signer "ecdsa-sha2-nistp256"
			    (key-pair-private ecdsa-p256-host-key))
			  (bytevector-append (ssh-string session-id) body))))
	 (check-auth (bytevector-append body (ssh-string (envelope "ssh-mldsa-44" signature)))
	   session-id username public 51 0 1))
       (for-each
	(lambda (name)
	  (let* ((public (key-pair-public rsa-host-key))
		 (body (request-body name
			 (ssh-message->bytevector (make-ssh-public-key public))))
		 (signature (signer-sign-message
			     (make-ssh-signer name (key-pair-private rsa-host-key))
			     (bytevector-append (ssh-string session-id) body))))
	    (check-auth (bytevector-append body (ssh-string (envelope name signature)))
	      session-id username public 52 0 0)))
	'("rsa-sha2-256" "rsa-sha2-512" "ssh-rsa")))

     (test-group "ML-DSA sessions and advertisement (TEST-013,016..021)"
       (let* ((extensions (default-extensions #f))
	      (names (string-split (utf8->string (slot-ref (car extensions) 'value)) #\,)))
	 (test-equal "advertisement preserves classical order and adds each name once"
	   (append classical-signatures (map car variants)) names)
	 (for-each
	  (lambda (name)
	    (test-assert "host preferences exclude ML-DSA"
	      (not (member name (slot-ref (*ssh-client-public-key-list*) 'names)))))
	  (map car variants))
	 (for-each
	  (lambda (v kp)
	    (check-session v kp username default-extensions names #f "ML-DSA channel"))
	  variants pairs)
	 (let* ((v (cadr variants)) (kp (cadr pairs))
		(user (string-append "user-" (string (integer->char #x3bb)))))
	   (check-session v kp user default-extensions names
	     (list +kex-curve25519-sha256+) "classical KEX")
	   (check-session v kp username (lambda (transport) '()) #f #f "no extension")
	   (check-session v kp username
	     (lambda (transport)
	       (list (make <ssh-msg-ext-info-extension>
		       :name "server-sig-algs" :value #*"ssh-rsa")))
	     '("ssh-rsa") #f "custom extension")
	   (let* ((first (check-session v kp username default-extensions names #f "replay source"))
		  (second (check-session v kp username default-extensions names #f ""
			    (car first))))
	     (test-assert "replay used distinct real session identifiers"
	       (not (bytevector=? (cadr first) (cadr second))))))
	 (let ((result (check-session (caddr variants) (caddr pairs)
			(make-string 9000 #\u) default-extensions names #f
			"large authentication request")))
	   (test-assert "signed request exceeds the 8192-byte read buffer"
	     (> (bytevector-length (car result)) 8192))))))
   (lambda ()
     (for-each (lambda (kp) (destroy-key! (key-pair-private kp))) pairs))))

(test-end)
