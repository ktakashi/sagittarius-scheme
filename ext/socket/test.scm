;; -*- scheme -*-
(add-load-path "./socket")
(add-load-path "./threads")
(add-load-path "./time")

#!read-macro=sagittarius/bv-string
(import (rnrs)
	(clos user)
	(sagittarius socket)
	(sagittarius) ;; for format
	;; use thread for testing
	(sagittarius threads)
	(sagittarius time)
	(sagittarius atomic)
	(prefix (binary io) b:)
	(util bytevector)
	(util concurrent)
	(util duration)
	(srfi :1 lists)
	(srfi :13 strings)
	(srfi :64 testing)
	(srfi :106))

(define (shutdown&close s)
  (socket-shutdown s SHUT_RDWR)
  (socket-close s))

(define echo-server-socket (make-server-socket "0"))
(define echo-server-queue (make-shared-queue))
;; addr is client socket
(define (server-run)
  (define stop? #f)
  (let loop ()
    (guard (e (else #t))
      (let ((addr (socket-accept echo-server-socket)))
	(call-with-socket addr
	  (lambda (sock)
	    (let ((p (socket-port sock)))
	      (call-with-port p
		(lambda (p)
		  (let lp2 ((l (b:get-line p)))
		    (let ((r (bytevector-trim-right l)))
		      (cond
		       ((or (eof-object? r) (bytevector=? r #*"end"))
			(set! stop? #t))
		       ((bytevector=? r #*"test-end")
			(put-bytevector p #vu8()))
		       (else
			(let ((res (bytevector-append r #*"\r\n")))
			  ;; wait one sec
			  (when (bytevector=? r #*"wait") (thread-sleep! 1))
			  (put-bytevector p res 0 (bytevector-length res))
			  (when (bytevector=? r #*"push")
			    (shared-queue-put! echo-server-queue #t))
			  (lp2 (b:get-line p))))))))))))))
    (unless stop? (loop))))
(define server-thread (make-thread server-run))

(define server-port
  (number->string (socket-info-port (socket-info echo-server-socket))))

(define default-thread-join-timeout 10)
(define default-queue-timeout 5)
(define default-selector-timeout-usec (* 5 1000 1000))

(define (timeout-failed who timeout)
  (test-assert (format "~a (timeout ~as)" who timeout) #f))

(define (join-thread/timeout who thread
			     :optional (timeout default-thread-join-timeout)
			     (timeout-value #f))
  (guard (e ((join-timeout-exception? e)
	     (guard (e (else #f))
	       (thread-terminate! thread))
	     (timeout-failed who timeout)
	     timeout-value)
	    (else (raise e)))
    (thread-join! thread timeout)))

(define (shared-queue-get/timeout who queue :optional (timeout default-queue-timeout))
  (let ((timeout-marker (gensym "timeout-marker")))
    (let ((v (shared-queue-get! queue timeout timeout-marker)))
      (if (eq? v timeout-marker)
	  (begin
	    (timeout-failed who timeout)
	    #f)
	  v))))

(define (wait-until/timeout who timeout step predicate)
  (let loop ((elapsed 0.0))
    (cond ((predicate) #t)
	  ((>= elapsed timeout)
	   (timeout-failed who timeout)
	   #f)
	  (else
	   (thread-sleep! step)
	   (loop (+ elapsed step))))))

(test-begin "Sagittarius socket")

;; start echo server
(thread-start! server-thread)

(print "Testing client creation and timeout")
(let ((s (make-client-socket "localhost" server-port)))
  ;; it returns 0, but should we check?
  (let ((to (socket-get-read-timeout s)))
    (test-assert "socket timeout (not set)" (time? to))
    (test-equal time-duration (time-type to))
    (test-equal 0 (time-second to))
    (test-equal 0 (time-nanosecond to)))
  
  (socket-set-read-timeout! s 1000) ;; 1000ms
  (let ((to (socket-get-read-timeout s)))
    (test-assert "socket timeout" (time? to))
    (test-equal time-duration (time-type to))
    (test-equal 1 (time-second to))
    (test-equal 0 (time-nanosecond to)))
  (socket-shutdown s SHUT_RDWR)
  (socket-close s))

(test-error "ai-passive" assertion-violation?
	    (make-client-socket #f server-port 0 0 AI_PASSIVE))

(print "Testing client / server socket (raw socket operation)")
(let ((client-socket (make-client-socket "localhost" server-port)))
  (test-assert "socket?"(socket? client-socket))
  (test-equal "raw socket-send"
	      (+ (string-length "push") 2) ;; for \r\n
	      (socket-send client-socket (string->utf8 "push\r\n") 0))
  (shared-queue-get/timeout "wait echo queue signal" echo-server-queue)
  ;; these are not documented
  (test-assert "socket-read-select"
	       (not (null? (socket-read-select #f client-socket))))
  (test-assert "socket-write-select"
	       (not (null? (socket-write-select #f client-socket))))
  ;; does socket even have error fd?
  ;; (test-assert "socket-error-select"
  ;;               (null? (socket-error-select 100 client-socket)))

  ;; fdset
  ;; `socket-select!`, `socket-select` and fdset related procedures
  ;; are not documented so may change especially socket doesn't have
  ;; error side FD so I think it's useless.
  (let ((fdset (make-fdset)))
    (test-assert "fdset?" (fdset? fdset))
    (test-assert "fdset-set! (1)" (fdset-set! fdset client-socket #t))
    (test-assert "fdset-ref  (1)" (fdset-ref fdset client-socket))
    (test-assert "fdset-set! (2)" (fdset-set! fdset client-socket #f))
    (test-assert "fdset-ref  (2)" (not (fdset-ref fdset client-socket)))
    (test-assert "fdset-set! (3)" (fdset-set! fdset client-socket #t))
    ;; it's ready already
    ;; what's good for specifying error fds?
    (let-values (((n r w e) (socket-select! fdset #f #f #f)))
      (test-equal "socket-select!" 1 n)
      (test-assert "socket-select!" (fdset? r))
      (test-assert "socket-select!" (not w))
      (test-assert "socket-select!" (not e)))

    (let-values (((n r w e) (socket-select fdset #f #f #f)))
      (test-equal "socket-select" 1 n)
      (test-assert "socket-select" (fdset? r))
      (test-assert "socket-select" (not w))
      (test-assert "socket-select" (not e)))
    
    (test-assert "fdset-ref  (3)" (fdset-ref fdset client-socket))
    (let ((l (list client-socket)))
      (test-equal "collect-sockets" l (collect-sockets fdset))
      (test-assert "sockets->fdset" (fdset? (sockets->fdset l)))))

  (test-equal "raw socket-recv"
	      (string->utf8 "push\r\n")
	      (socket-recv client-socket (+ (string-length "push") 2) 0))

  (test-equal "raw socket-send (2)"
	      (+ (string-length "hello") 2) ;; for \r\n
	      (socket-send client-socket (string->utf8 "hello\r\n") 0))
  (test-equal "raw socket-recv!"
	      (+ (string-length "hello") 2)
	      (let ((bv (make-bytevector (+ (string-length "hello") 2))))
		(socket-recv! client-socket bv 0 
			      (+ (string-length "hello") 2) 0)))

  ;; make port
  (let ((port (socket-port client-socket)))
    (test-assert "port?" (port? port))
    (test-assert "binary-port?" (binary-port? port))
    (test-assert "input-port?" (input-port? port))
    (test-assert "output-port?" (output-port? port))

    (put-bytevector port (string->utf8 "put from port\r\n"))
    (test-equal "get-bytevector-n"
		(string->utf8 "put from port\r\n")
		(get-bytevector-n port
				  (string-length "put from port\r\n")))
    ;; textual
    (let ((text-port (transcoded-port port
				      (make-transcoder (utf-8-codec)
						       'crlf))))
      (put-string text-port "put from text port\r\n")
      (test-equal "get-line" "put from text port" (get-line text-port))
      ;; end test
      (put-string text-port "test-end\r\n")
      )))

(print "Testing nonblocking client socket (raw socket operation)")
(let ((client-socket (make-client-socket "localhost" server-port)))
  (socket-nonblocking! client-socket)
  (test-equal "raw nonblocking socket-send"
	      (+ (string-length "wait") 2)
	      (socket-send client-socket (string->utf8 "wait\r\n") 0))
  (test-equal "raw nonblocking socket-recv"
	      #f
	      (socket-recv client-socket (+ (string-length "hello\r\n") 2) 0))
  (socket-send client-socket (string->utf8 "test-end\r\n") 0)
  (test-assert "socket-close" (socket-close client-socket))
  (test-assert "socket-closed? (1)" (socket-closed? client-socket))
  )


;; call #125
(print "Testing client socket (socket port)")
(let* ((client-socket (make-client-socket "localhost" server-port))
       (in/out (socket-port client-socket))
       (msg "hello\n"))
  (define (ensure-n in n)
    (let loop ((n n) (r '()))
      (let ((bv (get-bytevector-n in n)))
	(if (= (bytevector-length bv) n)
	    (bytevector-concatenate (reverse! (cons bv r)))
	    (loop (- n (bytevector-length bv)) (cons bv r))))))
  (test-assert "with display" (display msg in/out))
  (test-assert "with format" (format in/out msg))
  ;; response contains \r
  (let ((r (ensure-n in/out (+ (* (string-length msg) 2) 2))))
    ;;(write (utf8->string r)) (newline)
    (test-equal "result" #*"hello\r\nhello\r\n" r))

  (put-bytevector in/out #*"test-end\r\n")
  (close-port in/out)
  ;; socket-port without optional argument closes given socket
  (test-assert "socket-closed? (2)" (socket-closed? client-socket)))

;; now socket-port creates bidirectional port
(let ((port (socket-port (make-client-socket "localhost" server-port)))
      (text "bidirectional port\r\n"))
  (define recv-thread
    (make-thread
     (lambda ()
       (get-bytevector-n port (string-length text)))))
  (define send-thread
    (make-thread
     (lambda ()
       (put-bytevector port (string->utf8 text)))))
  ;; it's not a good test case because it's assuming it works properly.
  (thread-start! recv-thread)
  (thread-sleep! 0.1)
  (thread-start! send-thread)
  (let ((r (join-thread/timeout "bidirectional recv thread" recv-thread 5)))
    (when r
      (test-equal "bidirectional port" text 
		  (utf8->string r))))
  (put-bytevector port (string->utf8 "end\r\n"))
  (join-thread/timeout "bidirectional send thread" send-thread 5))

(test-assert "wait server ends" (join-thread/timeout "wait server thread ends"
						     server-thread 10))
(shutdown&close echo-server-socket)

;; addr info slots
(print "Testing addrinfo")
(let ((info (get-addrinfo "localhost" server-port
			  (make-hint-addrinfo
			   :family AF_INET
			   :socktype SOCK_DGRAM))))
  (test-assert "sockaddr?" (sockaddr? (addrinfo-sockaddr info)))
  (let ((s (make-socket AF_INET SOCK_DGRAM)))
    (test-equal "seocket-sendto" 4 
		(socket-sendto s #vu8(1 2 3 4) (addrinfo-sockaddr info)))))

;; TODO test for socket-recvfrom and socket-recvfrom!

(test-equal "msg-peek"    MSG_PEEK *msg-peek*)
(test-equal "msg-oob"     MSG_OOB *msg-oob*)
(test-equal "msg-waitall" MSG_WAITALL *msg-waitall*)

;; blocking retry of get-bytevector-n
(define (server-service sock)
  (number->string (socket-info-port (socket-info sock))))

(print "Testing socket port with get-bytevector-n")
(let ()
  (define server (make-server-socket "0"))
  
  (define t (make-thread
	     (lambda ()
	       (let ((s (socket-accept server)))
		 (socket-send s #vu8(0 1 2 3 4))))))
  (thread-start! t)
  (let ()
    (define client (make-client-socket "localhost" (server-service server)))
    (define in (socket-input-port client))
    (define buf (make-bytevector 10))
    (socket-set-read-timeout! client 2000)
    (test-equal "get-bytevector-n shouldn't block" #vu8(0 1 2 3 4)
		(get-bytevector-n in 10))
    (join-thread/timeout "get-bytevector-n server thread" t 5)
    (shutdown&close client)
    (shutdown&close server)))

;; thread-interrupt!
;; cancelling blocking socket operation in other threads
(print "Testing socket interruption")
(let ()
  (define server (make-server-socket "0"))
  (define t (make-thread
	     (lambda ()
	       (guard (e (else (print e)))
		 (socket-read-select #f server)))))
  (test-error "not blocked" condition? (thread-interrupt! t))
  (thread-start! t)
  (thread-yield!)
  (thread-sleep! 1) ;; wait a bit
  (test-assert "thread-interrupt!" (thread-interrupt! t))
  (test-equal "result" '() (join-thread/timeout "socket interruption thread join"
						t 5 '()))
  (socket-close server))

;; signal related
;; this test case is only relevant on multi core Linux
(let ()
  (define server (make-server-socket "0"))
  (define interrupted? #f)
  (define started? #f)
  (define t (thread-start!
	     (make-thread
	      (lambda ()
		(set! started? #t)
		(socket-read-select #f server)
		(set! interrupted? #t)))))
  (unless started?
    (thread-yield!)
    (thread-sleep! 1))
  (gc) ;; this uses signal on Linux
  (test-assert "not interrupted" (not interrupted?))
  (test-assert "thread-interrupt!" (thread-interrupt! t))
  (thread-yield!)
  (thread-sleep! 1)
  (test-assert "interrupted" interrupted?)
  (join-thread/timeout "signal interruption thread join" t 5)
  (shutdown&close server))

;; ditto
(let ()
  (define server (make-server-socket "0"))
  (define interrupting? #f)
  (define accepted #f)
  (define recieved #f)
  (define (yield!)
    (thread-yield!)
    (thread-sleep! 1))
  (define (invoke-gc)
    (gc) ;; this uses signal on Linux
    (set! interrupting? #t)
    (thread-interrupt! t) ;; interrupted flag on
    (yield!))
  (define t (thread-start!
	     (make-thread
	      (lambda ()
		(let loop ()
		  (let ((client (socket-accept server)))
		    (cond (client
			   (set! accepted #t)
			   (set! recieved (socket-recv client 1))
			   (socket-close client)
			   recieved)
			  (else
			   (if interrupting?
			       (test-assert "socket-accept (interrupt)" #t)
			       (test-assert "socket-accept (interrupt)" #f))
			   (loop)))))))))
  (invoke-gc)
  (test-assert "not accepted" (not accepted))
  (let ((client (make-client-socket "localhost" (server-service server))))
    (yield!)
    (test-assert "accepted" accepted)
    (test-assert "not recieved" (not recieved))
    (socket-send client #vu8(1))
    (test-equal "received" #vu8(1)
		(join-thread/timeout "socket-accept loop thread join" t 5 #f))
    (shutdown&close client))
  (shutdown&close server))

;; call #134, socket-select returns incorrect socket
(print "Testing socket-select")
(let ()
  (define server (make-server-socket "0"))
  (define vec (make-vector 5))
  (define server-lock (make-mutex))
  (define client-lock (make-mutex))
  (define t 
    (thread-start!
     (make-thread
      (lambda ()
	(mutex-lock! server-lock)
	(let loop ((i 0))
	  (unless (= i 5)
	    (let ((s (socket-accept server)))
	      (vector-set! vec i s)
	      (loop (+ i 1)))))
	;; FIXME we need something nicer
	(mutex-unlock! server-lock)
	(mutex-lock! client-lock)
	(mutex-unlock! client-lock)

	;; The two bytes are sent on separate connections, so they are not
	;; necessarily delivered at the same time. Keep selecting on the
	;; sockets which aren't ready yet until both are collected. Each
	;; `socket-read-select` must still report the correct sockets,
	;; which is what this test is about (call #134).
	(let loop ((rest (vector->list vec)) (found '()))
	  (if (or (null? rest) (= (length found) 2))
	      ;; report them in the order of `vec`
	      (filter (lambda (s) (memq s found)) (vector->list vec))
	      (let ((r (apply socket-read-select #f rest)))
		(loop (remp (lambda (s) (memq s r)) rest)
		      (append found r)))))))))
  ;; lock it
  (mutex-lock! client-lock)
  (let ((s* (map (lambda (i)
		   (make-client-socket "localhost" (server-service server)))
		 ;; whatever is fine
		 '(1 2 3 4 5))))
    ;; wait until server is done
    (let ((locked? (mutex-lock! server-lock 5)))
      (test-assert "socket-select wait acceptors" locked?)
      (when locked? (mutex-unlock! server-lock)))
    ;; send it (server is waiting for you!)
    (socket-send (car s*) #vu8(1))
    (socket-send (car (last-pair s*)) #vu8(1))
    ;; let server do select
    (mutex-unlock! client-lock)

    (let ((r (join-thread/timeout "socket-select worker thread join" t 10 '())))
      (test-equal "socket-select (size)" 2 (length r))
      (test-equal "socket-select (1)" (vector-ref vec 0) (car r))
      (test-equal "socket-select (2)" (vector-ref vec 4) (cadr r))
      (for-each shutdown&close s*)
      (vector-for-each shutdown&close vec)
      (shutdown&close server))))

(print "Testing socket-accept blocking mode")
(test-group "socket-accept blocking mode"
  (for-each
   (lambda (nonblocking?)
     (let ((server (make-server-socket "0")))
       (when nonblocking? (socket-nonblocking! server))
       (let ((client (make-client-socket "127.0.0.1" (server-service server))))
	 (socket-read-select default-selector-timeout-usec server)
	 (let* ((accepted (socket-accept server))
		(sender (make-thread
			 (lambda ()
			   (thread-sleep! 0.1)
			   (socket-send client #vu8(42))))))
	   (socket-set-read-timeout! accepted 2000)
	   (thread-start! sender)
	   (test-equal
	    (format "accepted socket waits for data (nonblocking listener: ~a)"
		    nonblocking?)
	    #vu8(42)
	    (socket-recv accepted 1))
	   (join-thread/timeout "socket-accept delayed sender join" sender 5)
	   (shutdown&close accepted))
	 (shutdown&close client))
       (shutdown&close server)))
   '(#f #t)))

;; condition
(test-error "&host-not-found" host-not-found-error?
	    (make-client-socket "localhost" "123456789"))
(guard (e ((host-not-found-error? e)
	   (test-assert "localhost" (host-not-found-error-node e))
	   (test-assert "123456789" (host-not-found-error-service e)))
	  (else (test-assert "unexpected condition" #f)))
  (make-client-socket "localhost" "123456789"))

(print "Testing explicit selector interruption during registration")
(let ((listener (make-server-socket "0")))
  (do ((i 0 (+ i 1))) ((= i 20))
    (let* ((selector (make-socket-selector))
	   (waiter (thread-start!
		    (make-thread
		     (lambda ()
		       (socket-selector-wait! selector default-selector-timeout-usec)
		       #t)))))
      (wait-until/timeout "selector entered native wait" 5 0.001
	(lambda () (socket-selector-waiting? selector)))
      (socket-selector-add! selector listener)
      (socket-selector-interrupt! selector)
      (test-eqv "explicit interrupt is not consumed by registration retry"
		#t (thread-join! waiter 1 #f))
      (close-socket-selector! selector)))
  (socket-close listener))

(print "Testing socket-selector (client)")
(let ()
  (define server (make-server-socket "0"))
  (define t (thread-start!
	     (make-thread
	      (lambda ()
		(let ((s (socket-accept server)))
		  (thread-sleep! 1) ;; 1s
		  (socket-send s #*"ok")
		  (thread-sleep! 1) ;; 1s
		  (socket-send s #*"ok2")
		  (socket-shutdown s SHUT_RDWR)
		  (socket-close s))))))
  (define selector (make-socket-selector))
  (define (make-selector-thread)
    (make-thread
     (lambda ()
       (socket-selector-wait! selector default-selector-timeout-usec))))
  (define t2 (make-selector-thread))
  (define s (make-client-socket "localhost" (server-service server)))

  (test-assert (socket-selector? (socket-selector-add! selector s)))
  (thread-start! t2)

  ;; This test may cause race condition, and a bit problematic to
  ;; implement a test to avoid, so disable it.
  ;; (test-error (socket-selector-wait! selector))
  (let ((s* (join-thread/timeout "socket-selector first wait thread join" t2 6 '())))
    (test-equal 1 (length s*))
    (test-equal '(#*"ok") (map (lambda (s) (socket-recv s 2))
			       (map car s*))))
  ;; nothing to wait and specifying timeout
  (test-equal '() (socket-selector-wait! selector 0))

  (socket-selector-add! selector s)
  ;; 1000 => 1ms (timeout = usec)
  (test-equal "selector (timeout)" '() (socket-selector-wait! selector 1000))
  (let-values (((s* t*) (socket-selector-wait! selector
						default-selector-timeout-usec)))
    (test-equal '() t*)
    (test-equal 1 (length s*))
    (test-equal '(#*"ok2") (map (lambda (s) (socket-recv s 3))
				(map car s*))))
  (close-socket-selector! selector)
  (socket-close server))

(print "Testing socket-selector (server)")
(define (selector-test count :optional (timeout #f))
  (define delay 0.01) ;; 10ms
  (define client-read-timeout-ms
    (if timeout
	2000
	(max 5000 (* count 20))))
  (define client-join-timeout-sec (if timeout 30 40))
  (define server (make-server-socket "0"))
  (define selector (make-socket-selector))
  (define timeouts (make-atomic-fixnum 0))
  (define ready-counts (make-atomic-fixnum 0))
  (define client-counts (make-atomic-fixnum 0))
  (define selected (make-atomic-fixnum 0))
  (define (echo-back s)
    (atomic-fixnum-inc! ready-counts)
    (socket-send s (socket-recv s 255)))
  (define end? #f)
  (define t (thread-start!
	     (make-thread
	      (lambda ()
		(let loop ()
		  (let ((s (socket-accept server)))
		    (when (and s (not end?))
		      (atomic-fixnum-inc! client-counts)
		      (socket-selector-add! selector s timeout)
		      (loop))))))))
  (define t2
    (thread-start!
     (make-thread
      (lambda ()
	(guard (e (else #;(print e) #f))
	(let loop ()
	  (unless (socket-selector-closed? selector)
	    (let-values (((socks timed-out) (socket-selector-wait! selector)))
	      (atomic-fixnum-add! selected (+ (length socks) (length timed-out)))
	      (for-each echo-back (map car socks))
	      (for-each (lambda (s)
			  (atomic-fixnum-inc! result-to)
			  (socket-send s #vu8(0))
			  (socket-shutdown s SHUT_RDWR)
			  (socket-close s))
			(map car timed-out))
	      (unless end? (loop))))))))))
  (define result (make-atomic-fixnum 0))
  (define result-to (make-atomic-fixnum 0))
  (define (make-client-socket/retry i)
    (define max-retry 100)
    (define retry-delay 0.01)
    (define service (server-service server))
    (let loop ((remaining max-retry) (last-error #f))
      (let ((s (guard (e (else e))
		 (make-client-socket "localhost" service))))
	(cond ((socket? s)
	       ;; Throttle a bit to avoid overwhelming accept backlog on CI.
	       (thread-sleep! 0.001)
	       s)
	      ((and (condition? s) (< 0 remaining))
	       (thread-sleep! retry-delay)
	       (loop (- remaining 1) s))
	      (else
	       (test-assert (format "selector-test client connect (~a)" i) #f)
	       (when (condition? s) (print s))
	       #f)))))
  (define (join-client-threads/timeout t*)
    (define waiter
      (thread-start!
       (make-thread
	(lambda ()
	  (map thread-join! t*)))))
    (let ((r (join-thread/timeout "socket-selector client workers join"
				  waiter client-join-timeout-sec #f)))
      (if r
	  r
	  (begin
	    (for-each (lambda (t)
			(guard (e (else #f))
			  (thread-terminate! t)))
		      t*)
	    #f))))
  (define (do-test i)
    (define s (make-client-socket/retry i))
    (make-thread
      (lambda ()
	(if s
	    (let ((msg (string->utf8 (string-append "hello " (number->string i)))))
	      (socket-set-read-timeout! s client-read-timeout-ms)
	      (guard (e (else (atomic-fixnum-inc! timeouts) #t))
		(socket-send s msg)
		(let ((r (socket-recv s 255)))
		  (when (bytevector=? r msg)
		    (atomic-fixnum-inc! result))))
	      (socket-shutdown s SHUT_RDWR)
	      (socket-close s)
	      s)
	    #f))))

  (let ((t* (map do-test (iota count))))
    ;; First wait until all the sockets are created
    (wait-until/timeout "socket-selector wait client registration"
			10 delay
			(lambda () (= count (atomic-fixnum-load client-counts))))
    ;; then send 
    (for-each thread-start! t*)
    (let ((r (join-client-threads/timeout t*)))
      (test-assert (and r
			(= (length r) count)
			(for-all socket? r)))))

  (set! end? #t)
  (let ((s (make-client-socket "localhost" (server-service server))))
    (socket-shutdown s SHUT_RDWR)
    (socket-close s))
  ;; this shouldn't be needed...
  (thread-sleep! (* delay 10)) ;; let's wait 10 times more than delay here

  (socket-selector-interrupt! selector)
  (close-socket-selector! selector)

  (join-thread/timeout "socket-selector server accept thread join" t 5)
  (join-thread/timeout "socket-selector server wait thread join" t2 5)

  (socket-shutdown server SHUT_RDWR)
  (socket-close server)

  (unless timeout
    (test-equal (format "timeouts (count = ~a, timeout = ~a): ~a"
			count timeout (atomic-fixnum-load timeouts))
		0 (atomic-fixnum-load timeouts)))
  (values (atomic-fixnum-load ready-counts)
	  (atomic-fixnum-load result) (atomic-fixnum-load result-to)))

;; compute count, we need to think that client and server are running the same here
(define count (or (and (cond ((getenv "FILE_LIMIT") =>
			      (lambda (v)
				(min (div (- (string->number (string-trim-both v)) 50) 2) 500)))
			     (else #f)))
		  500))

(let-values (((c r rt) (selector-test count)))
  (test-equal "no timeout (socket ready)" count c)
  (test-equal "no timeout (received)" count r)
  (test-equal "no timeout (timedout)" 0 rt))

(let-values (((c r rt) (selector-test count (duration:of-nanos 1))))
  ;; for some reason, some sockets don't timeout.
  (test-assert "with timeout (socket ready)" (= r c))
  (test-assert "with timeout (received)" (< r count))
  (test-assert "with timeout (timedout)" (< 0 rt))
  (test-equal "with timeout (total)" count (+ r rt)))

(let ((s* (make-server-socket* "0")))
  (test-assert "make-server-socket*" (list? s*))
  (for-each socket-close s*))

;; (define (random-port)
;;   (let* ((s (make-server-socket "0"))
;; 	 (r (server-service s)))
;;     (socket-shutdown s SHUT_RDWR)
;;     (socket-close s)
;;     r))

(print "Testing make-server-socket*")
(let ((s* (make-server-socket* "0")))
  (define (connect-candidate node service ai-family)
    (guard (e (else e))
      (make-client-socket node service ai-family SOCK_STREAM 0)))
  (define (resolve-client service ai-family)
    (define candidates
      (if (= ai-family AF_INET6)
	  '("::1" "localhost")
	  '("127.0.0.1" "localhost")))
    (let loop ((nodes candidates) (last-error #f))
      (if (null? nodes)
	  (values #f #f last-error)
	  (let* ((node (car nodes))
		 (result (connect-candidate node service ai-family)))
	    (if (socket? result)
		(values result node #f)
		(loop (cdr nodes) result))))))
  (define (echo-on-ready who)
    (guard (e (else (print e) #f))
      (let ((ready (apply socket-read-select default-selector-timeout-usec s*)))
	(and (pair? ready)
	     (let loop ((servers ready) (handled? #f))
	       (if (null? servers)
		   handled?
		   (let ((accepted (socket-accept (car servers))))
		     (if accepted
			 (begin
			   (socket-set-read-timeout! accepted 2000)
			   (socket-send accepted (socket-recv accepted 255))
			   (shutdown&close accepted)
			   (loop (cdr servers) #t))
			 (loop (cdr servers) handled?)))))))))
  (define (check server-socket)
    (define si (socket-info server-socket))
    (define ip-address (socket-info-ip-address si))
    (define ai-family (if (ip-v6-address? ip-address) AF_INET6 AF_INET))
    (define service (server-service server-socket))
    ;; debug print for non reproducible error on my environment
    (print server-socket ip-address ai-family `((AF_INET6 ,AF_INET6)
						(AF_INET ,AF_INET)))
    (let-values (((client target-node connect-error)
		  (resolve-client service ai-family)))
      (cond (client
	     (socket-set-read-timeout! client 5000)
	     (socket-send client (string->utf8 "hello"))
	     (let ((echoed? (echo-on-ready (list service ai-family target-node))))
	       (test-assert (format "server echo (~a ~a ~a)"
				    service ai-family target-node)
			    echoed?)
	       (when echoed?
		 (test-equal (list service ai-family target-node) "hello"
			     (utf8->string (socket-recv client 255)))))
	     (shutdown&close client))
	    ((and (= ai-family AF_INET6)
		  (host-not-found-error? connect-error))
	     ;; Some CI environments expose AF_INET6 listener creation but do not
	     ;; provide a routable IPv6 loopback (::1).
	     (test-assert (format "skip IPv6 loopback check (~a)" service) #t))
	    (else
	     (test-assert (format "connect failed (~a ~a)"
				  service ai-family)
			  #f)
	     (when (condition? connect-error) (print connect-error))))))
  (for-each socket-nonblocking! s*)
  (for-each check s*)
  (for-each socket-close s*))

(test-end)
