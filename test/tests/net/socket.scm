#!read-macro=sagittarius/bv-string
(import (rnrs)
	(net socket)
	(sagittarius object)
	(sagittarius sandbox)
	(prefix (only (sagittarius socket) socket-selector-size
		      socket-selector-wait! socket-selector-closed?
		      close-socket-selector! socket-selector-add!) native:)
	(rfc x509)
	(srfi :1)
	(srfi :13)
	(srfi :18)
	(srfi :19)
	(srfi :64)
	(sagittarius atomic)
	(sagittarius threads)
	(util concurrent)
	(util concurrent atomic)
	(sagittarius crypto keys))

(test-begin "(net socket): Supposed to be modern socket library")

;; default
(let ((so (socket-options)))
  (test-assert "socket-options?" (socket-options? so))
  (test-assert "non-blocking?" (not (socket-options-non-blocking? so)))
  (test-equal #f (socket-options-connection-timeout so))
  (test-equal #f (socket-options-read-timeout so)))

(let ((so (socket-options (non-blocking? #t)
			  (connection-timeout 10)
			  (read-timeout 100))))
  (test-assert "socket-options?" (socket-options? so))
  (test-assert "non-blocking?" (socket-options-non-blocking? so))
  (test-equal 10 (socket-options-connection-timeout so))
  (test-equal 100 (socket-options-read-timeout so))
  (test-equal AF_INET (socket-options-ai-family so)))

(let ((so (tls-socket-options)))
  (test-assert "socket-options?" (socket-options? so))
  (test-assert "tls-socket-options?" (tls-socket-options? so))
  (test-assert "non-blocking?" (not (socket-options-non-blocking? so)))
  (test-equal #f (socket-options-connection-timeout so))
  (test-equal #f (socket-options-read-timeout so))
  (test-assert (tls-socket-options-handshake so)))

(let ((so (tls-socket-options (non-blocking? #t)
			      (certificates '(foo)))))
  (test-assert "socket-options?" (socket-options? so))
  (test-assert "tls-socket-options?" (tls-socket-options? so))
  (test-assert "non-blocking?" (socket-options-non-blocking? so))
  (test-equal #f (socket-options-connection-timeout so))
  (test-equal #f (socket-options-read-timeout so))
  (test-assert (tls-socket-options-handshake so))
  (test-equal '(foo) (tls-socket-options-certificates so)))

(let ((s* (make-server-socket* "0")))
  ;; should be 2, but we don't check the length in case IPv6 is not enabled
  (test-assert "make-server-socket*" (list? s*))
  (for-each socket-close s*))

(define (shutdown&close s)
  (socket-shutdown s SHUT_RDWR)
  (socket-close s))

(print "Testing basic socket operations")
(let ()
  (define server-socket (make-server-socket "0"))
  ;; addr is client socket
  (define (server-run wait)
    (lambda ()
      (guard (e (else #t))
	(let ((addr (socket-accept server-socket)))
	  (thread-sleep! wait)
	  (call-with-socket addr
	    (lambda (sock)
	      (let ((p (socket-port sock)))
		(call-with-port p
		  (lambda (p)
		    (put-bytevector p #*"hello"))))))))))
  (define port
    (number->string (socket-info-port (socket-info server-socket))))

  (let ()
    (define server-thread (make-thread (server-run 1)))
    (thread-start! server-thread)

    (let ((client-socket (make-client-socket "localhost" port
			     (socket-options (read-timeout 100))))
	  (buffer (make-bytevector 5)))
      (test-error socket-read-timeout-error? (socket-recv client-socket 5))
      (test-error socket-read-timeout-error?
		  (socket-recv! client-socket buffer 0 5))
      ;; On windows, this is ETIMEDOUT, so don't rely on it
      ;; (test-equal EWOULDBLOCK (socket-last-error client-socket))
      (socket-shutdown client-socket SHUT_RDWR)
      (socket-close client-socket)
      ))
  ;; nonblocking
  (let ()
    (define server-thread (make-thread (server-run 1)))
    (thread-start! server-thread)

    (let ((client-socket (make-client-socket "localhost" port
					     (socket-options
					      (non-blocking? #t)))))
      (test-equal #f (socket-recv client-socket 5))
      ;; (test-equal EWOULDBLOCK (socket-last-error client-socket))
      (socket-shutdown client-socket SHUT_RDWR)
      (socket-close client-socket)
      ))

  ;; normal
  (let ()
    (define server-thread (make-thread (server-run 0)))
    (thread-start! server-thread)

    (let ((client-socket (make-client-socket "localhost" port
					     (socket-options
					      (read-timeout 1000000)))))
      (test-equal #*"hello" (socket-recv client-socket 5))
      (socket-shutdown client-socket SHUT_RDWR)
      (socket-close client-socket)
      ))

  (socket-shutdown server-socket SHUT_RDWR)
  (socket-close server-socket)
  )

;; server read timeout
(print "Testing server read timeout")
(let ()
  (define server-socket (make-server-socket "0"))
  (define (server-run)
    (guard (e (else #t))
      (let ((addr (socket-accept server-socket)))
	(socket-set-read-timeout! addr 1)
	(let ((r (guard (e (else e))
		   (socket-send addr (socket-recv addr 5)))))
	  (socket-shutdown addr SHUT_RDWR)
	  (socket-close addr)
	  r))))
  (define port
    (number->string (socket-info-port (socket-info server-socket))))
  (let ()
    (define server-thread (thread-start! (make-thread server-run)))
    (let ((client-socket (make-client-socket "localhost" port)))
      (thread-sleep! 0.2)
      (let ((r (thread-join! server-thread)))
	(test-assert (socket-read-timeout-error? r)))
      (socket-shutdown client-socket SHUT_RDWR)
      (socket-close client-socket)
      ))
  (socket-shutdown server-socket SHUT_RDWR)
  (socket-close server-socket)
  )

;; TLS
(define keypair (generate-key-pair *key:rsa*))
(define 1year (make-time time-duration 0 (* 1 60 60 24 365)))
;; NB timezone must be set (probably with Z), so specifying zone offset 0.
(define cert (make-x509-basic-certificate keypair 1
              (make-x509-issuer '((C . "NL")))
              (make-validity (current-date 0)
			     (time-utc->date
			      (add-duration! (current-time) 1year) 0))
              (make-x509-issuer '((C . "NL")))))

(define client-keypair (generate-key-pair *key:rsa*))
(define client-cert (make-x509-basic-certificate client-keypair 2
		     (make-x509-issuer '((C . "NL")))
		     (make-validity (current-date 0)
				    (time-utc->date
				     (add-duration! (current-time) 1year) 0))
		     (make-x509-issuer '((C . "NL")))))

(print "Testing TLS sockets")
(let ()
  (define (shutdown&close s)
    (tls-socket-shutdown s SHUT_RDWR)
    (tls-socket-close s))

  (define options (server-tls-socket-options
		   (certificates (list cert))
		   (trusted-certificates (list client-cert))
		   (private-key (key-pair-private keypair))
		   (certificate-verifier #t)))
  (define server-socket (make-server-tls-socket "0" options))
  (define port
    (number->string (socket-info-port (socket-info server-socket))))
  (define (server-run wait)
    (lambda ()
      (guard (e (else #t))
	(let ((addr (socket-accept server-socket)))
	  (thread-sleep! wait)
	  (let ((p (socket-port addr)))
	    (call-with-port p
	      (lambda (p)
		(put-bytevector p #*"hello"))))))))
  
  (let ()
    (define server-thread (make-thread (server-run 1)))
    (thread-start! server-thread)

    ;; it's okey to use socket-options ;)
    (let ((client-socket (make-client-tls-socket "localhost" port
			   (socket-options (read-timeout 100))))
	  (buffer (make-bytevector 5)))
      (test-error socket-read-timeout-error? (tls-socket-recv client-socket 5))
      (test-error socket-read-timeout-error?
		  (tls-socket-recv! client-socket buffer 0 5))
      (shutdown&close client-socket))
    (thread-join! server-thread)))

(print "TLS server ALPN")
(let ()
  (define (shutdown&close s)
    (tls-socket-shutdown s SHUT_RDWR)
    (tls-socket-close s))

  (define options (server-tls-socket-options
		   (certificates (list cert))
		   (trusted-certificates (list client-cert))
		   (private-key (key-pair-private keypair))
		   (certificate-verifier #t)
		   (alpn* '("echo2" "echo"))))
  (define server-socket (make-server-tls-socket "0" options))
  (define port
    (number->string (socket-info-port (socket-info server-socket))))
  (define (server-run)
    (guard (e (else #t))
      (let ((addr (socket-accept server-socket)))
	(let ((p (socket-port addr))
	      (alpn (tls-socket-selected-alpn addr)))
	  (call-with-port p
	    (lambda (p)
	      (put-bytevector p (string->utf8 alpn))))))))

  (let ()
    (define server-thread (make-thread server-run))
    (thread-start! server-thread)

    (let ((client-socket (make-client-tls-socket "localhost" port
			   (tls-socket-options (alpn* '("echo"))))))
      (let ((r (tls-socket-recv client-socket 4)))
	(test-equal #*"echo" r))
      (shutdown&close client-socket))
    (thread-join! server-thread)))

(define (get-socket-count default)
  (or (and (cond ((getenv "FILE_LIMIT") =>
		  (lambda (v)
		    (min (div (- (string->number (string-trim-both v)) 20) 2) default)))
		 (else #f)))
      default))

(print "Testing server socket selector")
(let ()
  (define count (get-socket-count 100))
  (define (run-socket-selector hard-timeout soft-timeout)
    (define ready-sockets (make-atomic-fixnum 0))
    (define server-sock (make-server-socket "0"))
    (define mark #vu8(0))
    (define (echo sock e reuse-invoker)
      (define (close-socket s)
	(socket-shutdown sock SHUT_RDWR)
	(socket-close sock))
      (if e
	  (begin (socket-send sock mark) (reuse-invoker #f))
	  (let ((v (socket-recv sock 255)))
	    (if (bytevector=? v mark)
		(close-socket sock)
		(begin (socket-send sock v)
		       (reuse-invoker))))))
    (define server-thread
      (thread-start!
       (make-thread
	(lambda ()
	  (let-values (((socket-selector terminater)
			(make-socket-selector hard-timeout)))
	    (guard (e (else (print e) (terminater)))
	      (let loop ((i 0))
		(let ((sock (socket-accept server-sock)))
		  (unless sock (print "Server socket closed"))
		  (when sock
		    (atomic-fixnum-inc! ready-sockets)
		    (socket-send sock #vu8(1)) ;; let it wake up
		    (socket-selector sock echo soft-timeout)
		    (loop (+ i 1)))))
	      (terminater)))))))
    (define result (make-lock-free-queue))
    (define server-port
      (and server-sock
	   (number->string (socket-info-port (socket-info server-sock)))))

    (define (caller i)
      (thread-start!
       (make-thread
	(lambda ()
	  (guard (e (else (cons #f e)))
	    (let ((s (make-client-socket "localhost" server-port))
		  (msg (string->utf8
			(string-append "Hello world " (number->string i)))))
	      (socket-recv s 1) ;; wait for wake up :)
	      (socket-set-read-timeout! s 1000)
	      (guard (e (else (socket-shutdown s SHUT_RDWR)
			      (cons s e)))
		(when (even? i) (thread-yield!) (thread-sleep! 0.2));; 200ms
		(socket-send s msg)
		(let ((v (socket-recv s 255)))
		  (cond ((zero? (bytevector-u8-ref v 0)) ;; mark
			 (lock-free-queue-push! result #f))
			(else (lock-free-queue-push! result (utf8->string v)))))
		(socket-send s mark)
		(socket-shutdown s SHUT_RDWR)
		(cons s #f)))))
	(string-append "client-thread-" (number->string i)))))
    (define (safe-join! t)
      (guard (e ((uncaught-exception? e)
		 (uncaught-exception-reason e))
		(else #f))
	(thread-join! t 0.1)))
    (define (safe-close v)
      (when v
	(let ((s (car v))
	      (e (cdr v)))
	  (when (socket? s) (socket-close s))
	  (when (condition? e) (print (condition-message e))))))

    (let ((t* (map caller (iota count))))
      (do ((i 0 (+ i 1)))
	  ((or (= count (atomic-fixnum-load ready-sockets)) (= i 50)))
	(thread-sleep! 0.01))
      (print "Socket counts: " (atomic-fixnum-load ready-sockets))
      (for-each safe-close (map safe-join! t*)))
    ;; when all the threads are done, the socket must be the same
    ;; as count
    (test-equal "Expected client sockets count" count
		(atomic-fixnum-load ready-sockets))
    (socket-shutdown server-sock SHUT_RDWR)
    (socket-close server-sock)
    (guard (e (else #t)) (thread-join! server-thread 0.1))
    (lock-free-queue->list result))
  (let ((r (run-socket-selector 1000 #f)))
    (cond-expand (openbsd (test-expect-fail 1)) (else #t))
    (test-equal "no soft, hard = 1000ms" count (length (filter string? r))))
  (let ((r (run-socket-selector 50 #f)))
    ;; for some reason, Sagittarius is extremely slow on OpenBSD and 50ms of
    ;; waiting time might be too soon to be executed.
    (cond-expand (openbsd (test-expect-fail 1)) (else #t))
    (test-assert "no soft, hard = 50ms"
		 (<= (length (filter string? r)) (div count 2))))
  (let ((r (run-socket-selector 50 1000)))
    (cond-expand (openbsd (test-expect-fail 1)) (else #t))
    (test-equal "soft = 1000ms, hard = 50ms" count (length (filter string? r))))
  )

(print "Testing client socket selector")
(let ()
  (define server-sock (make-server-socket "0"))
  (define (close-socket! sock)
    (when sock
      (socket-shutdown sock SHUT_RDWR)
      (socket-close sock)))
  (define (echo sock)
    (lambda ()
      (guard (e (else (print e)))
	(let ((v (socket-recv sock 255)))
	  (thread-yield!)
	  (thread-sleep! 0.3) ;; wait 300ms
	  (socket-send sock v)
	  (thread-sleep! 0.5) ;; wait 500ms to let client finish
	  ))
      (close-socket! sock)))
  (define server-thread
    (thread-start!
     (make-thread
      (lambda ()
	(let loop ()
	  (guard (e (else #;(print e) (loop)))
	    (let ((sock (socket-accept server-sock)))
	      (when sock
		(socket-send sock #vu8(1)) ;; send wake up
		(guard (e (else (report-error e) (close-socket! sock)))
		  (socket-set-read-timeout! sock 2000) ;; 2s
		  (thread-start! (make-thread (echo sock))))
		(loop)))))))))
  (define count (get-socket-count 100))
  (define server-port
    (number->string (socket-info-port (socket-info server-sock))))
  (define (run-socket-selector hard-timeout soft-timeout)
    (define result (make-shared-queue))
    (define counter (make-atomic-fixnum 0))
    (define ((caller selector) i)
      (define (push-result sock e reuse)
	(atomic-fixnum-inc! counter)
	(shared-queue-put! result
	 (thread-start!
	  (make-thread
	   (lambda ()	      
	     (guard (ex (else (close-socket! sock) #;(print ex) ex))
	       (let ((v (or e (utf8->string (socket-recv sock 255)))))
		 (close-socket! sock)
		 (if (string? v)
		     (and (not (zero? (string-length v))) v)
		     e))))))))
      (guard (e (else (shared-queue-put! result
		       (thread-start! (make-thread (lambda () (raise e)))))))
	(let ((s (make-client-socket "localhost" server-port
				     (socket-options (read-timeout 2000)))))
	  (socket-recv s 1) ;; wait for wake up
	  (socket-set-read-timeout! s 1000)
	  (socket-send s (string->utf8
			  (string-append "Hello world " (number->string i))))
	  (selector s push-result soft-timeout))))
    (define (collect-thread)
      (format #t "Collecting threads...~!")
      ;; all the sockets must be in the selector,
      ;; so waiting for 1.5s here should conver all the sockets
      ;; execution (incl. timeout)
      (thread-yield!)
      (thread-sleep! 1.5)
      (do ((i 0 (+ i 1)) (r '() (cons (shared-queue-get! result 0.1) r)))
	  ((= i count) (format #t "done!~%") r)))
    (define (safe-join! t)
      (guard (e ((uncaught-exception? e)
		 (uncaught-exception-reason e))
		(else #f))
	(thread-join! t 0.1)))

    (let-values (((selector terminator) (make-socket-selector hard-timeout)))
      (format #t "Start client selector test - ~a:~a~%" hard-timeout soft-timeout)
      (for-each (caller selector) (iota count))
      (let ((r (map (lambda (t?) (and t? (safe-join! t?))) (collect-thread))))
	(format #t "Terminating socket selector...~!")
	(terminator)
	(format #t "done!~%")
	(values (atomic-fixnum-load counter) r))))

  (let-values (((c r) (run-socket-selector 1000 #f)))
    (cond-expand (openbsd (test-expect-fail 2)) (else #t))
    (test-equal "counter (1)" count c)
    (test-equal "hard 1000ms soft #f" count (length (filter string? r))))
  (let-values (((c r) (run-socket-selector 50 #f)))
    (cond-expand (openbsd (test-expect-fail 2)) (else #t))
    (test-equal "counter (2)" count c)
    (test-equal "hard 50ms soft #f" 0 (length (filter string? r))))
  (let-values (((c r) (run-socket-selector 50 1000)))
    (cond-expand (openbsd (test-expect-fail 2)) (else #t))
    (test-equal "counter (3)" count c)
    (test-equal "hard 50ms soft 1000ms" count (length (filter string? r))))
  (close-socket! server-sock)
  (guard (e (else #t)) (thread-join! server-thread 0.1)))

(print "Selector termination barriers")
(let ((wait native:socket-selector-wait!)
      (close native:close-socket-selector!)
      (polling (make-shared-queue))
      (dispatched (make-shared-queue))
      (closing (make-shared-queue))
      (poll-thread #f)
      (dispatch-thread #f)
      (listener (make-server-socket "0")))
  (with-sandbox
   (lambda ()
     (define-in-sandbox '(sagittarius socket) (socket-selector-wait! s . timeout)
       (set! poll-thread (current-thread))
       (shared-queue-put! polling (cons (current-thread) s))
       (apply wait s timeout))
     (define-in-sandbox '(sagittarius socket) (close-socket-selector! s)
       (shared-queue-put! closing
	 (map (lambda (thread) (not (eq? 'running (thread-join! thread 0 'running))))
	      (list poll-thread dispatch-thread)))
       (close s))
     (let-values (((selector terminate) (make-socket-selector)))
       (let* ((port (number->string (socket-info-port (socket-info listener))))
	      (client (make-client-socket "localhost" port))
	      (peer (socket-accept listener))
	      (poller (shared-queue-get! polling 5)))
	 (selector peer
	   (lambda (sock e retry)
	     (set! dispatch-thread (current-thread))
	     (shared-queue-put! dispatched (current-thread))))
	 (socket-send client #vu8(1))
	 (let ((dispatcher (shared-queue-get! dispatched 5)))
	   (terminate)
	   (test-assert "poller has exited when termination returns"
			(thread-join! (car poller) 5 #f))
	   (test-assert "dispatch has exited when termination returns"
			(thread-join! dispatcher 5 #f)))
	 (test-equal "both threads exit before native destruction"
		     '(#t #t) (shared-queue-get! closing 5))
	 (test-assert "termination closes the native selector"
		      (native:socket-selector-closed? (cdr poller)))
	 (test-equal "callback-owned sockets are not reclaimed"
		     '() (socket-selector-clear! selector))
	 (test-assert "repeated termination" (terminate))
	 (socket-close peer)
	 (socket-close client)))))
  (socket-close listener))

(let ((listener (make-server-socket "0"))
      (entered (make-shared-queue))
      (release (make-shared-queue))
      (retried (make-shared-queue))
      (pending-called (make-shared-queue))
      (errors (make-shared-queue)))
  (let-values (((selector terminate)
		(make-socket-selector #f
		 (lambda (event e) (shared-queue-put! errors e)))))
    (let* ((port (number->string (socket-info-port (socket-info listener))))
	   (client (make-client-socket "localhost" port))
	   (peer (socket-accept listener))
	   (pending-client (make-client-socket "localhost" port))
	   (pending-peer (socket-accept listener)))
      (selector peer
	(lambda (sock e retry)
	  (shared-queue-put! entered #t)
	  (shared-queue-get! release)
	  (shared-queue-put! retried (retry))))
      (socket-send client #vu8(1))
      (test-eqv "callback entered" #t (shared-queue-get! entered 5 #f))
      (selector pending-peer
	(lambda (sock e retry) (shared-queue-put! pending-called #t)))
      (socket-send pending-client #vu8(1))
      (let ((deadline (add-duration (current-time) (make-time time-duration 0 5))))
	(let loop ()
	  (cond ((zero? (native:socket-selector-size (~ selector 'native-selector))) #t)
		((time>=? (current-time) deadline)
		 (test-assert "second event was queued for dispatch" #f))
		(else (thread-yield!) (loop)))))
      (let ((stoppers (map (lambda (_)
			    (thread-start! (make-thread terminate)))
			  '(1 2))))
	;; Taking the same lifecycle lock observes the transition, not elapsed time.
	(let loop ()
	  (mutex-lock! (~ selector 'lock))
	  (let ((stopping? (~ selector 'termination-thread)))
	    (mutex-unlock! (~ selector 'lock))
	    (unless stopping? (thread-yield!) (loop))))
	(test-assert "termination waits for callback"
		     (not (thread-join! (car stoppers) 0 #f)))
	(test-error "clear rejects in-progress termination" assertion-violation?
		    (socket-selector-clear! selector))
	(test-error "registration rejects in-progress termination" assertion-violation?
		    (selector peer (lambda (sock e retry) #f)))
	(shared-queue-put! release #t)
	(for-each (lambda (t)
		    (test-assert "concurrent termination completes"
				 (thread-join! t 5 #f)))
		  stoppers))
      (test-eqv "retry during termination is cancelled"
		#f (shared-queue-get! retried 5 'missing))
      (test-eqv "shutdown does not report selector failures"
		#f (shared-queue-get! errors 0 #f))
      (test-eqv "pending callback is cancelled"
		#f (shared-queue-get! pending-called 0 #f))
      (let ((remaining (socket-selector-clear! selector)))
	(test-assert "cancelled callback sockets remain available for cleanup"
		     (and (memq peer remaining) (memq pending-peer remaining))))
      (test-equal "repeated clear does not return cancelled sockets twice"
		  '() (socket-selector-clear! selector))
      (socket-close peer)
      (socket-close client)
      (socket-close pending-peer)
      (socket-close pending-client)))
  (socket-close listener))

(let ((listener (make-server-socket "0"))
      (returned (make-shared-queue)))
  (let-values (((selector terminate) (make-socket-selector)))
    (let* ((port (number->string (socket-info-port (socket-info listener))))
	   (client (make-client-socket "localhost" port))
	   (peer (socket-accept listener)))
      (selector peer
	(lambda (sock e retry)
	  (thread-specific-set! (current-thread) #f)
	  (terminate)
	  (shared-queue-put! returned (retry))))
      (socket-send client #vu8(1))
      (test-eqv "callback can initiate its own termination"
		#f (shared-queue-get! returned 5 'missing))
      (test-assert "external termination joins callback-initiated shutdown"
		   (terminate))
      (socket-close peer)
      (socket-close client)))
  (socket-close listener))

(let ((listener (make-server-socket "0"))
      (reported (make-shared-queue))
      (failure (condition (make-error) (make-message-condition "callback failure")))
      (terminate #f))
  (let-values (((selector stop)
		(make-socket-selector #f
		 (lambda (event e)
		   (shared-queue-put! reported
		     (list event (condition-message e) (terminate)))))))
    (set! terminate stop)
    (let* ((port (number->string (socket-info-port (socket-info listener))))
	   (client (make-client-socket "localhost" port))
	   (peer (socket-accept listener)))
      (selector peer (lambda (sock e retry) (raise failure)))
      (socket-send client #vu8(1))
      (test-equal "dispatch error reporter can initiate termination"
		  '(on-read "callback failure" #t) (shared-queue-get! reported 5))
      (test-assert "external caller joins reporter-initiated termination" (stop))
      (socket-close peer)
      (socket-close client)))
  (socket-close listener))

(let ((entered (make-shared-queue))
      (release (make-shared-queue))
      (reported (make-shared-queue))
      (failure (condition (make-error) (make-message-condition "poll failure")))
      (terminate #f))
  (with-sandbox
   (lambda ()
     (define-in-sandbox '(sagittarius socket) (socket-selector-wait! s . timeout)
       (shared-queue-put! entered (current-thread))
       (shared-queue-get! release)
       (raise failure))
     (let-values (((selector stop)
		   (make-socket-selector #f
		    (lambda (event e)
		      (shared-queue-put! reported
			(list event (condition-message e) (terminate)))))))
       (set! terminate stop)
       (let ((poller (shared-queue-get! entered 5)))
	 (shared-queue-put! release #t)
	 (test-equal "poll error reporter can initiate termination"
		     '(selector "poll failure" #t) (shared-queue-get! reported 5))
	 (test-assert "external caller joins failed poller shutdown" (stop))
	 (test-eqv "failed poller has exited" #f (thread-join! poller 5 'pending))
	 (test-equal "clear after poll failure is Scheme-only"
		     '() (socket-selector-clear! selector)))))))

(let ((add native:socket-selector-add!)
      (entered (make-shared-queue))
      (release (make-shared-queue))
      (stopping (make-shared-queue))
      (listener (make-server-socket "0")))
  (with-sandbox
   (lambda ()
     (define-in-sandbox '(sagittarius socket) (socket-selector-add! . args)
       (shared-queue-put! entered #t)
       (shared-queue-get! release)
       (apply add args))
     (let-values (((selector stop) (make-socket-selector)))
       (let ((registration
	      (thread-start!
	       (make-thread
		(lambda () (selector listener (lambda (sock e retry) #f)) #t)))))
	 (shared-queue-get! entered 5)
	 (let ((stopper
		(thread-start!
		 (make-thread
		  (lambda ()
		    (shared-queue-put! stopping #t)
		    (stop))))))
	   (shared-queue-get! stopping 5)
	   (test-eqv "stop cannot pass a registration holding the selector lock"
		     'pending (thread-join! stopper 0 'pending))
	   (shared-queue-put! release #t)
	   (test-assert "racing registration completes" (thread-join! registration 5 #f))
	   (test-assert "stop waits for racing registration" (thread-join! stopper 5 #f))
	   (test-equal "racing registration remains recoverable"
		       (list listener) (socket-selector-clear! selector))
	   (test-error "registration after completion is rejected" assertion-violation?
		       (selector listener (lambda (sock e retry) #f))))))))
  (socket-close listener))

(let ((start-thread thread-start!)
      (fail-next? #f))
  (with-sandbox
   (lambda ()
     (define-in-sandbox '(sagittarius threads) (thread-start! thread)
       (if fail-next?
	   (begin
	     (set! fail-next? #f)
	     (error 'selector-test "injected thread startup failure"))
	   (start-thread thread)))
     (let-values (((selector stop) (make-socket-selector)))
       (set! fail-next? #t)
       (test-error "coordinator startup failure is reported"
		   (lambda (e)
		     (and (message-condition? e)
			  (string=? "injected thread startup failure" (condition-message e))))
		   (stop))
       (let ((stopper (thread-start! (make-thread stop))))
	 (test-assert "startup failure does not publish an unstarted coordinator"
		      (thread-join! stopper 5 #f)))))))

(let ((close native:close-socket-selector!)
      (native #f)
      (attempts 0)
      (release (make-shared-queue)))
  (with-sandbox
   (lambda ()
     (define-in-sandbox '(sagittarius socket) (close-socket-selector! s)
       (set! native s)
       (set! attempts (+ attempts 1))
       (error 'selector-test "injected close failure"))
     (let-values (((selector stop) (make-socket-selector)))
       (define (try-stop)
	 (guard (e ((uncaught-exception? e)
		    (condition-message (uncaught-exception-reason e))))
	   (stop)
	   'unexpected-success))
       (let ((stoppers
	      (map (lambda (i)
		     (thread-start!
		      (make-thread
		       (lambda () (shared-queue-get! release) (try-stop)))))
		   '(1 2 3))))
	 (for-each (lambda (i) (shared-queue-put! release #t)) stoppers)
	 (test-equal "concurrent callers observe the coordinator failure"
		     '("injected close failure" "injected close failure" "injected close failure")
		     (map (lambda (thread) (thread-join! thread 5 'pending)) stoppers))
	 (test-equal "repeated termination preserves failure"
		     "injected close failure" (try-stop))
	 (test-equal "only one coordinator attempts native destruction" 1 attempts)
	 (test-error "failed termination is not mistaken for closed" assertion-violation?
		     (socket-selector-clear! selector))
	 (close native))))))

(test-end)

