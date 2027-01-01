#!read-macro=sagittarius/bv-string
(import (rnrs)
	(clos user)
	(net server)
	(net socket)
	(sagittarius object)
	(sagittarius sandbox)
	(only (sagittarius threads) with-locking-mutex)
	(prefix (only (sagittarius tls-socket)
		      tls-socket-accept tls-server-socket-handshake
		      tls-socket-raw-socket) native:)
	(sagittarius)
	(sagittarius crypto keys)
	(util concurrent)
	(rfc x509)
	(srfi :18)
	(srfi :19)
	(srfi :64))

(define (print . args)
  (lock-port! (current-output-port))
  (for-each display args) (newline)
  (unlock-port! (current-output-port)))
(test-begin "Simple server framework")

(define-constant +shutdown-port+ "7500")

(define (pool-stopped? pool)
  (let ((deadline (add-duration (current-time) (make-time time-duration 0 5))))
    (let loop ()
      (cond ((zero? (fork-join-pool-thread-count pool)) #t)
	    ((time>=? (current-time) deadline) #f)
	    (else (thread-yield!) (loop))))))

(define-class <shutdown-test-server> (<simple-server>) ())
(define-method on-server-stop! ((server <shutdown-test-server>) . args)
  (server-stop! server)
  (shared-queue-put! (server-context server) (cons (wait-server-stop! server 0) args)))

(print "incomplete TLS handshakes during shutdown")
(let ((accept native:tls-socket-accept)
      (handshake native:tls-server-socket-handshake)
      (accepted (make-shared-queue))
      (handshaking (make-shared-queue))
      (handled (make-shared-queue))
      (stops (make-shared-queue)))
  (with-sandbox
   (lambda ()
     (define-in-sandbox '(sagittarius tls-socket) (tls-socket-accept socket . args)
       (let ((client (apply accept socket args)))
	 (shared-queue-put! accepted (list client args (current-thread)))
	 client))
     (define-in-sandbox '(sagittarius tls-socket) (tls-server-socket-handshake socket)
       (shared-queue-put! handshaking (list socket (current-thread)))
       (handshake socket))
     (let ((server
	    (make-simple-server "0"
	      (lambda (server socket) (shared-queue-put! handled socket))
	      :server-class <shutdown-test-server> :context stops
	      :config (make-server-config :secure? #t :grace-period 0
		       :max-thread 1 :shutdown-port "0"
		       :exception-handler (lambda args #t)))))
       (server-start! server :background #t)
       (let* ((listeners (~ server 'server-sockets))
	      (shutdown (~ server 'stopper-socket))
	      (client (make-client-socket "127.0.0.1" (server-port server)))
	      (first (shared-queue-get! accepted 5))
	      (active (shared-queue-get! handshaking 5))
	      (second-client (make-client-socket "127.0.0.1" (server-port server)))
	      (second (shared-queue-get! accepted 5)))
	 (test-equal "TLS acceptance explicitly defers handshake" '(:handshake #f)
		     (cadr first))
	 (test-assert "handshake does not run on the selector actor"
		      (not (eq? (caddr first) (cadr active))))
	 (with-locking-mutex (~ server 'lifecycle-lock)
	   (lambda ()
	     (test-assert "active handshake was tracked before entering native TLS"
			  (future? (hashtable-ref (~ server 'connections) (car active) #f)))
	     (test-assert "queued handshake is owned before worker execution"
			  (hashtable-contains? (~ server 'connections) (car second)))))
	 (let ((stoppers (map (lambda (i)
			       (thread-start!
				(make-thread (lambda () (server-stop! server) #t))))
			     '(1 2))))
	   (test-equal "zero-grace stop cancels incomplete and queued TLS handshakes"
		       '(#t #t)
		       (map (lambda (thread) (thread-join! thread 5 'blocked)) stoppers))
	   ;; Release peers even if this regression fails on a broken implementation.
	   (socket-shutdown client SHUT_RDWR)
	   (socket-close client)
	   (socket-shutdown second-client SHUT_RDWR)
	   (socket-close second-client))
	 (test-assert "TLS shutdown reaches stopped state" (server-stopped? server))
	 (test-assert "accepted TLS wrappers are closed"
		      (and (socket-closed? (car first)) (socket-closed? (car second))))
	 (test-assert "listeners and shutdown listener are closed"
		      (and (for-all socket-closed? listeners) (socket-closed? shutdown)))
	 (test-eqv "all accepted TLS ownership is released" 0
		   (hashtable-size (~ server 'connections)))
	 (test-eqv "incomplete peers never reach application handlers" #f
		   (shared-queue-get! handled 0 #f))
	 (test-eqv "queued handshake never starts after stopping" #f
		   (shared-queue-get! handshaking 0 #f))
	 (test-assert "TLS handshake workers exit" (pool-stopped? (~ server 'fork-join-pool)))
	 (test-equal "TLS stop hook can observe completion and runs once"
		     '(#t) (shared-queue-get! stops 5))
	 (test-eqv "no duplicate TLS stop hook" #f (shared-queue-get! stops 0 #f)))))))

(print "TLS handshake completion racing shutdown")
(let ((handshake native:tls-server-socket-handshake)
      (raw-socket native:tls-socket-raw-socket)
      (completed (make-shared-queue))
      (release (make-shared-queue))
      (cancelled (make-shared-queue))
      (handled (make-shared-queue)))
  (with-sandbox
   (lambda ()
     (define-in-sandbox '(sagittarius tls-socket) (tls-server-socket-handshake socket)
       (let ((result (handshake socket)))
	 (shared-queue-put! completed socket)
	 (shared-queue-get! release 5)
	 result))
     (define-in-sandbox '(sagittarius tls-socket) (tls-socket-raw-socket socket)
       (shared-queue-put! cancelled #t)
       (raw-socket socket))
     (let ((server
	    (make-simple-server "0"
	      (lambda (server socket) (shared-queue-put! handled socket))
	      :config (make-server-config :secure? #t :grace-period 0
		       :exception-handler (lambda args #t)))))
       (server-start! server :background #t)
       (let* ((connector
	       (thread-start!
		(make-thread (lambda () (make-client-tls-socket "127.0.0.1" (server-port server))))))
	      (accepted (shared-queue-get! completed 5))
	      (client (thread-join! connector 5 #f)))
	 (let ((stopper (thread-start! (make-thread (lambda () (server-stop! server) #t)))))
	   (test-eqv "shutdown reaches handshake transport cancellation" #t
		     (shared-queue-get! cancelled 5 #f))
	   (test-eqv "shutdown waits for the handshake task to release TLS state"
		     'pending (thread-join! stopper 0 'pending))
	   (test-assert "TLS state remains allocated until the handshake returns"
			(not (socket-closed? accepted)))
	   (shared-queue-put! release #t)
	   (test-eqv "shutdown finishes after racing handshake returns" #t
		     (thread-join! stopper 5 'blocked)))
	 (test-assert "racing completed handshake is closed" (socket-closed? accepted))
	 (test-eqv "completed handshake cannot dispatch after stopping" #f
		   (shared-queue-get! handled 0 #f))
	 (test-eqv "completed handshake leaves no owned connection" 0
		   (hashtable-size (~ server 'connections)))
	 (test-assert "racing handshake workers exit" (pool-stopped? (~ server 'fork-join-pool)))
	 (socket-close client))))))

(print "selector reporter initiated server shutdown")
(let ((clear socket-selector-clear!)
      (reported (make-shared-queue))
      (release (make-shared-queue))
      (cleared (make-shared-queue))
      (stops (make-shared-queue)))
  (with-sandbox
   (lambda ()
     (define-in-sandbox '(sagittarius tls-socket) (tls-socket-accept socket . args)
       (error 'server-test "injected selector accept error"))
     (define-in-sandbox '(net socket) (socket-selector-clear! selector)
       (shared-queue-put! cleared (current-thread))
       (clear selector))
     (let ((server
	    (make-simple-server "0" (lambda (server socket) #t)
	      :server-class <shutdown-test-server> :context stops
	      :config
	      (make-server-config :secure? #t :grace-period 0
		:exception-handler
		(lambda (server event e)
		  (server-stop! server)
		  (shared-queue-put! reported
		    (list event (condition-message e) (current-thread)))
		  (shared-queue-get! release 5))))))
       (server-start! server :background #t)
       (let* ((client (make-client-socket "127.0.0.1" (server-port server)))
	      (report (shared-queue-get! reported 5))
	      (stoppers (map (lambda (i)
			       (thread-start!
				(make-thread (lambda () (server-stop! server) #t))))
			     '(1 2))))
	 (test-equal "selector error handler returns from server-stop!"
		     '(on-read "injected selector accept error") (list-head report 2))
	 (test-equal "external stop callers wait for the reporting actor"
		     '(pending pending)
		     (map (lambda (thread) (thread-join! thread 0 'pending)) stoppers))
	 (test-eqv "server is not stopped before reporter returns" #f (server-stopped? server))
	 (test-eqv "wait-server-stop! remains pending before teardown" #f
		   (wait-server-stop! server 0))
	 (test-eqv "selector clear cannot run ahead of termination barrier" #f
		   (shared-queue-get! cleared 0 #f))
	 (shared-queue-put! release #t)
	 (test-equal "all external stop callers observe completed teardown" '(#t #t)
		     (map (lambda (thread) (thread-join! thread 5 'blocked)) stoppers))
	 (test-assert "reporter initiated shutdown publishes completion" (wait-server-stop! server 5))
	 (test-assert "reporter initiated shutdown reaches stopped" (server-stopped? server))
	 (test-assert "selector clear executes outside the reporter thread"
		      (not (eq? (caddr report) (shared-queue-get! cleared 5))))
	 (test-eqv "selector cleanup runs exactly once" #f (shared-queue-get! cleared 0 #f))
	 (test-equal "server hook can reenter stop and observe completion"
		     '(#t) (shared-queue-get! stops 5))
	 (server-stop! server)
	 (test-eqv "repeated stop cannot rerun hook" #f (shared-queue-get! stops 0 #f))
	 (test-assert "reporter shutdown workers exit" (pool-stopped? (~ server 'fork-join-pool)))
	 (socket-close client))))))

(print "shared server teardown failure")
(let ((clear socket-selector-clear!)
      (entered (make-shared-queue))
      (release (make-shared-queue))
      (attempts 0))
  (with-sandbox
   (lambda ()
     (define-in-sandbox '(net socket) (socket-selector-clear! selector)
       (let ((sockets (clear selector)))
	 (set! attempts (+ attempts 1))
	 (shared-queue-put! entered #t)
	 (shared-queue-get! release 5)
	 (error 'server-test "injected server teardown failure")))
     (let ((server (make-simple-server "0" (lambda (server socket) #t)
		      :config (make-server-config :grace-period 0))))
       (define (stop-result)
	 (guard (e ((uncaught-exception? e)
		   (condition-message (uncaught-exception-reason e))))
	   (server-stop! server)
	   'unexpected-success))
       (server-start! server :background #t)
       (let ((first (thread-start! (make-thread stop-result))))
	 (shared-queue-get! entered 5)
	 (let ((second (thread-start! (make-thread stop-result))))
	   (shared-queue-put! release #t)
	   (test-equal "all stop callers observe the same teardown failure"
		       '("injected server teardown failure" "injected server teardown failure")
		       (map (lambda (thread) (thread-join! thread 5 'blocked))
			    (list first second)))))
       (test-error "wait-server-stop! propagates teardown failure"
		   (lambda (e) (and (message-condition? e)
				    (string=? "injected server teardown failure" (condition-message e))))
		   (wait-server-stop! server 5))
       (test-equal "repeated stop preserves failure" "injected server teardown failure" (stop-result))
       (test-eqv "failed cleanup is not repeated" 1 attempts)
       (test-eqv "failed cleanup is not reported as stopped" #f (server-stopped? server))
       (test-assert "failed teardown still shut down its workers"
		    (pool-stopped? (~ server 'fork-join-pool)))))))

(let ((entered (make-shared-queue))
      (release (make-shared-queue))
      (errors (make-shared-queue)))
  (define server
    (make-simple-server "0"
      (lambda (server sock)
	(shared-queue-put! entered #t)
	(shared-queue-get! release)
	(socket-send sock #*"done"))
      :config (make-server-config
	       :grace-period 5000
	       :exception-handler
	       (lambda (server event e) (shared-queue-put! errors e)))))
  (server-start! server :background #t)
  (let ((client (make-client-socket "localhost" (server-port server))))
    (socket-set-read-timeout! client 5000)
    (socket-send client #*"request")
    (test-eqv "handler entered" #t (shared-queue-get! entered 5 #f))
    (let ((stopper (thread-start! (make-thread (lambda () (server-stop! server) #t)))))
      (let loop ()
	(unless (server-stopping? server) (thread-yield!) (loop)))
      (test-assert "shutdown waits for executing handler"
		   (not (thread-join! stopper 0 #f)))
      (shared-queue-put! release #t)
      (test-equal "graceful handler response" #*"done" (socket-recv client 4))
      (test-eqv "shutdown completes" #t (thread-join! stopper 5 #f))
      (test-equal "handler socket closed after shutdown"
		  #vu8() (guard (e (else #vu8())) (socket-recv client 1)))
      (test-eqv "no retry against closed selector"
		#f (shared-queue-get! errors 0 #f))
      (test-assert "server worker pool is shut down"
		   (not (fork-join-pool-available? (~ server 'fork-join-pool))))
      (test-assert "server workers exit after graceful shutdown"
		   (pool-stopped? (~ server 'fork-join-pool))))
    (socket-close client)))

(do ((i 0 (+ i 1))) ((= i 5))
  (let ((entered (make-shared-queue))
	(release (make-shared-queue))
	(errors (make-shared-queue)))
    (define server
      (make-simple-server "0"
	(lambda (server sock)
	  (socket-recv sock 1)
	  (shared-queue-put! entered #t)
	  (shared-queue-get! release))
	:config (make-server-config
		 :grace-period 0
		 :exception-handler
		 (lambda (server event e) (shared-queue-put! errors e)))))
    (server-start! server :background #t)
    (let ((client (make-client-socket "localhost" (server-port server))))
      (socket-set-read-timeout! client 5000)
      (socket-send client #vu8(1))
      (test-eqv "handler entered before grace expiry" #t
		(shared-queue-get! entered 5 #f))
      (server-stop! server)
      (test-equal "grace expiry closes the active connection"
		  #vu8() (socket-recv client 1))
      (shared-queue-put! release #t)
      (test-eqv "expired handler finishes without selector access"
		#t (fork-join-pool-wait-all! (~ server 'fork-join-pool) 5000))
      (test-assert "workers exit after grace expiry"
		   (pool-stopped? (~ server 'fork-join-pool)))
      (test-eqv "grace expiry has no late retry errors"
		#f (shared-queue-get! errors 0 #f))
      (socket-close client))))

;; use default config
;; no IPv6, no shutdown port and signel thread

(print "basic test")
(let ()
  (define (handler server socket)
    (let ((bv (socket-recv socket 255)))
      (socket-send socket bv)))
  (define server (make-simple-server "0" handler))
  (test-assert "server?" (server? server))
  (server-start! server :background #t)
  ;; wait until it's started
  (thread-sleep! 0.1)

  (let ((sock (make-client-socket "localhost" (server-port server))))
    (socket-send sock (string->utf8 "hello"))
    (test-equal "echo back" (string->utf8 "hello") (socket-recv sock 255))
    (socket-close sock))

  (test-assert "stop server" (server-stop! server))
)

(print "thread limitation")
(let ()
  (define config (make-server-config :shutdown-port +shutdown-port+
				     :exception-handler
				     (lambda (sr s e) (print e))
				     :max-thread 5
				     :use-ipv6? #t))
  (define (handler server socket)
    (let ((bv (socket-recv socket 255)))
      (socket-send socket bv)))
  (define server (make-simple-server "0" handler :config config))
  (define (test ai-family)
    (let ((t* (map (lambda (_)
		     (make-thread
		      (lambda ()
			;; IPv6 may not be supported
			(guard (e (else "hello"))
			  (define sock
			    (make-client-socket "localhost" (server-port server)
						ai-family))
			  (thread-sleep! 0.2)
			  (socket-send sock (string->utf8 "hello"))
			  (let ((r (utf8->string (socket-recv sock 255))))
			    (socket-close sock)
			    r)))))
		   ;; more than max thread
		   '(1 2 3 4 5 6 7 8 9 10))))
      (test-equal "multi threaded server"
		  '("hello" "hello" "hello" "hello" "hello"
		    "hello" "hello" "hello" "hello" "hello")
		  (map thread-join! (map thread-start! t*)))))
  (test-assert "config?" (server-config? config))
  (test-assert "server-config" (eq? config (server-config server)))

  (test-assert (not (server-stopping? server)))
  (test-assert (server-stopped? server))
  
  (server-start! server :background #t)
  (thread-sleep! 0.1)
  ;; test both sockets
  (test AF_INET6)
  (test AF_INET)
  (test-assert "stop server" (server-stop! server))
  (test-assert "server-stopped?" (server-stopped? server))
)

(print "shutdown handler and alpn")
(let ()
  (define (shutdown-handler server socket)
    ;; some heavy authentication process here
    (let ((bv (socket-recv socket 5)))
      (test-equal #vu8(1 2 3 4 5) bv)
      (thread-sleep! 1)
      #t))
  (define keypair (generate-key-pair *key:rsa*))
  (define cert (make-x509-basic-certificate keypair 1
					    (make-x509-issuer '((C . "NL")))
					    (make-validity (current-date)
							   (current-date))
					    (make-x509-issuer '((C . "NL")))))

  (define config (make-server-config :shutdown-port +shutdown-port+
				     :secure? #t
				     :use-ipv6? #t
				     :certificates (list cert)
				     :private-key (key-pair-private keypair)
				     :shutdown-handler shutdown-handler
				     :alpn '("s0" "s1")))
  (define (handler server socket)
    (let ((alpn (tls-socket-selected-alpn socket))
	  (bv (socket-recv socket 255)))
      (let-values (((out e) (open-bytevector-output-port)))
	(put-bytevector out (string->utf8 alpn))
	(put-bytevector out #*":")
	(put-bytevector out bv)
	(socket-send socket (e)))))
  (define server (make-simple-server "0" handler :config config))
  (define (test ai-family)
    (define option (tls-socket-options (ai-family ai-family) (alpn* '("s1"))))
    ;; IPv6 may not be supported
    (guard (e (else #t))
      (let ((sock (make-client-tls-socket "localhost" (server-port server)
					  option)))
	(let ((alpn (tls-socket-selected-alpn sock)))
	  (test-equal "s1" alpn)
	  (socket-send sock #*"hello")
	  (thread-sleep! 0.1)
	  (test-equal "TLS echo back" #*"s1:hello" (socket-recv sock 255))
	  (socket-close sock)))))
  (server-start! server :background #t)
  (thread-sleep! 0.1)
  ;; test both socket
  (test AF_INET)
  (test AF_INET6)

  ;; stop server by accessing shutdown port
  (let ((s (make-client-socket "localhost" +shutdown-port+)))
    (socket-send s #vu8(1 2 3 4 5))
    (socket-close s))
  (test-assert "finish simple server (2)" (wait-server-stop! server))
  ;; a bit weird location, the flag is always true after the server is
  ;; stopped ...
  (test-assert "server stopping?" (server-stopping? server))
  (test-assert "finish simple server (3)" (wait-server-stop! server))
  )

;; call #135
(print "lazy socket creation")
(let ()
  (define server (make-simple-server "0" (lambda (s sock) #t)))

  (test-assert "socket not created"
	       (let ((s (make-server-socket (server-port server))))
		 (socket-close s))))

(print "server context")
(let ((server (make-simple-server "0" (lambda (s sock) #t)
				  :context 'context)))
  (test-equal 'context (server-context server))
  #;(test-error (server-status server)))

;; Test for socket detachment functionality in the simple server framework.
;;
;; This test verifies that a server can detach sockets and hand them off to
;; external actors for processing, while maintaining proper thread pool status.
;; The test creates a non-blocking server that detaches incoming connections
;; to a shared-queue-channel-actor which handles the actual socket
;; communication.
(print "socket detachment")
(let ()
  ;; the thread management is done outside of our threads
  ;; thus there's no way to guarantee. let's hope...
  (define (hope-it-works)
    (thread-yield!)
    (thread-sleep! 1))
  ;; Actor that receives detached sockets and handles them independently.
  (define detached-actor
    (make-shared-queue-channel-actor
     (lambda (input-receiver output-sender)
       (define socket (input-receiver))
       (output-sender 'ready)
       (hope-it-works)
       (let ((msg (input-receiver)))
	   (socket-send socket msg))
       (output-sender 'done)
       ;; Wait for finish signal.
       (input-receiver)
       (socket-shutdown socket SHUT_RDWR)
       (socket-close socket))))
  (define config (make-server-config
		  :non-blocking? #t :max-thread 5
		  :exception-handler print))
  (define server (make-simple-server
		  "0" (lambda (s sock)
			;; Remove socket from server's management.
			(server-detach-socket! s sock)
			;; Hand it over to external actor.
			(actor-send-message! detached-actor sock))
		  :config config))
  (define (check-status server)
    (let ((status (server-status server)))
      (test-assert (server-status? status))
      (test-assert "Max 5 threads" (<= (server-status-thread-count status) 5))
      (test-equal server (server-status-target-server status))
      ;; always 0
      (test-equal 0 (length (server-status-thread-statuses status)))
      (for-each (lambda (ts)
		  (test-assert (number? (thread-status-thread-id ts)))
		  (test-assert (string? (thread-status-thread-info ts)))
		  (test-equal 0 (thread-status-active-socket-count ts)))
		(server-status-thread-statuses status))
      (test-assert
       (call-with-string-output-port
	(lambda (out) (report-server-status status out))))))

  (server-start! server :background #t)
  (test-assert (server-status server))
  (check-status server)

  (let ((sock (make-client-socket "localhost" (server-port server))))
    ;; Trigger socket detachment by connecting.
    (socket-send sock #vu8(0))
    (test-equal 'ready (actor-receive-message! detached-actor))
    ;; Send actual data through the detached socket.
    (actor-send-message! detached-actor #vu8(1 2 3 4 5))
    (test-equal 'done (actor-receive-message! detached-actor))
    (hope-it-works)
    ;; it should have 0 active socket on the server, it's detached
    ;; and server socket is not closed
    (check-status server)
    ;; Signal actor to finish and close socket.
    (actor-send-message! detached-actor 'finish)
    ;; Handle potential race condition where socket closes before read.
    (guard (e ((socket-error? e) (test-assert "server socket closed" #t))
              (else (test-assert (condition-message e) #f)))
      (let ((bv (socket-recv sock 5)))
        (test-equal #vu8(1 2 3 4 5) bv)))
    (socket-shutdown sock SHUT_RDWR)
    (socket-close sock))

  (server-stop! server))

;; Client certificate
(print "client certificate")
(let ()
  (define kp1 (generate-key-pair *key:ecdsa*))
  (define kp2 (generate-key-pair *key:ecdsa*))
  (define one-year (make-time time-duration 0 (* 3600 24 365)))
  (define now (add-duration (current-time) (make-time time-duration 0 -300)))
  (define cert1 (make-x509-basic-certificate kp1 1
      (make-x509-issuer '((CN . "sagittarius-client-1")))
      (make-validity (time-utc->date now)
         (time-utc->date (add-duration now one-year)))
      (make-x509-issuer '((CN . "sagittarius-client-1")))))
  (define cert2 (make-x509-basic-certificate kp2 2
      (make-x509-issuer '((CN . "sagittarius-client-2")))
      (make-validity (time-utc->date now)
         (time-utc->date (add-duration now one-year)))
      (make-x509-issuer '((CN . "sagittarius-client-2")))))
  (define cert1-bv (x509-certificate->bytevector cert1))
  (define cert2-bv (x509-certificate->bytevector cert2))
  (define tls-config (make-server-tls-config
		      :trusted-certificates (list cert1 cert2)
		      :client-certificate-required? #t
		      :certificate-verifier #t))
  (define config (make-server-config :secure? #t
				     :tls-config tls-config
				     :exception-handler print
				     :close-socket? #t))
  (define lock (make-mutex))
  (define (app server sock)
    (mutex-lock! lock)
    (guard (e (else (mutex-unlock! lock)))
      (print "    = server: " sock)
      (socket-recv sock 255) ;; discard
      (let ((cert (tls-socket-peer-certificate sock)))
	(print "    = cert: " (x509-certificate? cert))
	(test-assert "client certificate" (x509-certificate? cert))
	(socket-send sock (x509-certificate->bytevector cert))
	(socket-shutdown sock SHUT_RDWR)
	(socket-close sock))
      (mutex-unlock! lock)))
  (define server (make-simple-server "0" app :config config))
  (define option1
    (tls-socket-options
     (private-key (key-pair-private kp1))
     (certificates (list cert1))))
  (define option2
    (tls-socket-options
     (private-key (key-pair-private kp2))
     (certificates (list cert2))))

  (print "  - start server")
  (server-start! server :background #t)

  (print "  - ckient with cert 1")
  (mutex-lock! lock)
  (let ((sock (make-client-tls-socket "localhost" (server-port server) option1)))
    (socket-send sock #*"hello")
    (mutex-unlock! lock)
    (let ((cert (socket-recv sock 2048)))
      (test-assert "client cert #1" (bytevector->x509-certificate cert))
      (test-equal "client cert #1 bytes" cert1-bv cert))
    (socket-shutdown sock SHUT_RDWR)
    (socket-close sock))

  (print "  - ckient with cert 2")
  (mutex-lock! lock)
  (let ((sock (make-client-tls-socket "localhost" (server-port server) option2)))
    (socket-send sock #*"hello")
    (mutex-unlock! lock)
    (let ((cert (socket-recv sock 2048)))
      (test-assert "client cert #2" (bytevector->x509-certificate cert))
      (test-equal "client cert #2 bytes" cert2-bv cert)
      (test-assert "server cert result is refreshed"
                   (not (bytevector=? cert cert1-bv))))
    (socket-shutdown sock SHUT_RDWR)
    (socket-close sock))

  (print "  - ckient without certificate")
  (mutex-lock! lock)
  (test-assert "no auth"
               (let ((sock #f))
		 (define (close sock)
		   (when sock
		     (socket-shutdown sock SHUT_RDWR)
                     (socket-close sock)))
		 (guard (e (else (mutex-unlock! lock) (close sock) #t))
		   (print "    - making socket")
		   (set! sock (make-client-tls-socket
                               "localhost" (server-port server)))
		   (print "    - sock: " sock)
		   (socket-send sock #*"hello")
		   (print "    - send socket done")
		   (mutex-unlock! lock)
		   ;; if the server is slow, the socket may not
		   ;; be closed yet. in case the process reaches
		   ;; here, we check the data received is empty.
                   (let ((r (socket-recv sock 1)))
		     (print "    - recv socket done")
		     (close sock)
		     (zero? (bytevector-length r))))))

  (server-stop! server))

(test-end)
