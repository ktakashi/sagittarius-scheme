(import (rnrs)
	(sagittarius continuations)
	(only (sagittarius) gc)
	(srfi :64))

(test-begin "Continuations")

(test-assert "continuation? (call/cc)"
	     (continuation? (call/cc values)))
(test-assert "continuation? (call/comp)"
	     (continuation? (call/prompt (lambda () (call/comp values)))))
(test-assert "continuation? (call/delimited-cc)"
	     (continuation? (call/prompt (lambda () (call/delim-cc values)))))

(test-assert "continuation? (symbol)" (not (continuation? 'a)))
(test-assert "continuation? (symbol)" (not (continuation? (lambda args args))))

(test-assert (not (composable-continuation? (call/cc values))))
(test-assert (not (composable-continuation?
		   (call/prompt (lambda () (call/delim-cc values))))))

(test-assert (composable-continuation?
	      (call/prompt (lambda () (call/comp values)))))

(test-assert (continuation-prompt-tag? (default-continuation-prompt-tag)))
(test-assert (continuation-prompt-tag? (make-continuation-prompt-tag)))

(let ((tag (make-continuation-prompt-tag)))
  (test-error continuation-violation? (call/comp values tag))
  (test-error continuation-violation? (call/delim-cc values tag)))

(let ((p1 (make-continuation-prompt-tag 'p1)))
  (define (check)
    (let ((k (call-with-continuation-prompt
	      (lambda ()
		((call/delim-cc
		  (lambda (k) (lambda () k))
		  p1)))
	      p1
	      (lambda (x) (display x) (newline) x))))
      (call-with-continuation-prompt
       (lambda () (k (lambda () 'invoked)))
       p1
       (lambda (x) 'outer x))))
  (test-equal 'invoked (check)))

(let ((p1 (make-continuation-prompt-tag 'p1))
      (p2 (make-continuation-prompt-tag 'p2)))
  ;; using delim-cc
  (let ((k (call-with-continuation-prompt
	    (lambda ()
	      (test-assert "p1 (#t)" (continuation-prompt-available? p1))
	      (test-assert "p2 (#f)" (not (continuation-prompt-available? p2)))
	      (call-with-continuation-prompt
	       (lambda ()
		 (call/delim-cc values p2))
	       p2))
	    p1)))
    (test-assert "delim-cc p1 (#f)" (not (continuation-prompt-available? p1 k)))
    (test-assert "delim-cc p2 (#t)" (continuation-prompt-available? p2 k)))

  ;; using full continuation
  (let ((k (call-with-continuation-prompt
	    (lambda ()
	      (call-with-continuation-prompt
	       (lambda () (call/cc values))
	       p2))
	    p1)))
    (test-assert "call/cc p1 (#t)" (continuation-prompt-available? p1 k))
    (test-assert "call/cc p2 (#t)" (continuation-prompt-available? p2 k))))

(define-syntax with-cc-variants
  (lambda (x)
    (syntax-case x ()
      ((k expr ...)
       (with-syntax ((call/cc (datum->syntax #'k 'call/cc))
		     (call-with-current-continuation
		      (datum->syntax #'k 'call-with-current-continuation)))
	 #'(begin
	     (define (a-test call/cc call-with-current-continuation)
	       (call/prompt (lambda () expr)) ...)
	     (a-test call/cc call-with-current-continuation)
	     (a-test call/delim-cc
		     call-with-delimited-current-continuation)))))))

(define-syntax test
  (lambda (x)
    (syntax-case x ()
      ((k expr expected)
       (with-syntax ((call/cc (datum->syntax #'k 'call/cc))
		     (call-with-current-continuation
		      (datum->syntax #'k 'call-with-current-continuation)))
	 #'(begin
	     (define (a-test call/cc call-with-current-continuation)
	       (test-equal expected (call/prompt (lambda () expr))))
	     ;; should work the same
	     (a-test call/cc call-with-current-continuation)
	     (a-test call/delim-cc
		     call-with-delimited-current-continuation)))))))

;; From R6RS test
(test (let ((path '())
            (c #f))
        (let ((add (lambda (s)
                     (set! path (cons s path)))))
          (dynamic-wind
              (lambda () (add 'connect))
              (lambda ()
                (add (call-with-current-continuation
                      (lambda (c0)
                        (set! c c0)
                        'talk1))))
              (lambda () (add 'disconnect)))
          (if (< (length path) 4)
              (c 'talk2)
              (reverse path))))
      '(connect talk1 disconnect
                connect talk2 disconnect))

(test (let ((n 0))
        (call-with-current-continuation
         (lambda (k)
           (dynamic-wind
               (lambda ()
                 (set! n (+ n 1))
                 (k))
               (lambda ()
                 (set! n (+ n 2)))
               (lambda ()
                 (set! n (+ n 4))))))
        n) 
      1)

(test (let ((n 0))
        (call-with-current-continuation
         (lambda (k)
           (dynamic-wind
               values
               (lambda ()
                 (dynamic-wind
                     values
                     (lambda ()
                       (set! n (+ n 1))
                       (k))
                     (lambda ()
                       (set! n (+ n 2))
                       (k))))
               (lambda ()
                 (set! n (+ n 4))))))
        n) 
      7)

;; Deviation of full call/cc
;; Full call/cc
;; (e) = (post mid pre)(post mid pre post mid pre)(post mid pre post mid pre)
;; v = #<unspecified>
;; NOTE: Racket's call/cc behaves the same as call/delim-cc
(let-values (((out e) (open-string-output-port)))
  (let ((v (call/prompt
	    (lambda ()
	      (define l '())
	      (define k #f)
	      (define count 0)
	      (let ((v (call/prompt
			(lambda ()
			  (dynamic-wind
			      (lambda () (set! l (cons 'pre l)))
			      (lambda ()
				(call/delim-cc (lambda (k0) (set! k k0)))
				(set! l (cons 'mid l))
				l)
			      (lambda () (set! l (cons 'post l))))))))
		(display l out)
		(set! count (+ count 1))
		(unless (= count 2) (k l))
		(display l out))))))
    (test-equal "(post mid pre)" (e))
    (test-equal '(mid pre post mid pre) v)))

;; From SRFI-226

(test-equal 4 (+ 1 (reset 3)))
(test-equal 5 (+ 1 (reset (* 2 (shift k 4)))))
(test-equal 9 (+ 1 (reset (* 2 (shift k (k 4))))))
(test-equal 17 (+ 1 (reset (* 2 (shift k (k (k 4)))))))
(test-equal 25 (+ 1 (reset (* 2 (shift k1 (* 3 (shift k2 (k1 (k2 4)))))))))

(let ()
  (define run-with-state
    (lambda (proc seed)
      (define tag (make-continuation-prompt-tag))
      (let f ((val seed)
              (k (lambda ()
                   (reset-at
                    tag
                    (call-with-values
			(lambda ()
			  (proc (lambda ()
				  (shift-at tag k (lambda (g p f) (g k))))
				(lambda (v)
				  (shift-at tag k (lambda (g p f) (p k v))))))
                      (lambda args
			(lambda (g p f)
			  (apply f args))))))))
	((k)
	 (lambda (k)
           (f val (lambda () (k val))))
	 (lambda (k new-val)
           (f new-val k))
	 values))))

  (test-equal '(a b)
	      (run-with-state
	       (lambda (get put)
		 (let ([x (get)])
		   (put 'b)
		   (list x (get))))
	       'a))
  
  (test-equal '(a b c d)
	      (run-with-state
	       (lambda (get1 put1)
		 (run-with-state
		  (lambda (get2 put2)
		    (let* ((x (get1))
			   (y (get2)))
		      (put1 'c)
		      (put2 'd)
		      (list x y (get1) (get2))))
		  'b))
	       'a)))

(let ()
  (define call-with-non-composable-continuation call/delim-cc)
  (test-equal 990
	      (let ([tag (make-continuation-prompt-tag)])
		(* 2
		   (call-with-continuation-prompt
		    (lambda ()
		      (* 3
			 (call-with-non-composable-continuation
			  (lambda (k)
			    (* 5
			       (call-with-continuation-prompt
				(lambda ()
				  (* 7 (k 11)))
				tag)))
			  tag)))
		    tag)))))

(test-equal 6930
	    (let ([tag (make-continuation-prompt-tag)])
	      (* 2
		 (call-with-continuation-prompt
		  (lambda ()
		    (* 3
		       (call-with-composable-continuation
			(lambda (k)
			  (* 5
			     (call-with-continuation-prompt
			      (lambda ()
				(* 7 (k 11)))
			      tag)))
			tag)))
		  tag))))

(test-equal 7 (prompt (+ 2 (control k (k 5)))))
(test-equal 5 (prompt (+ 2 (control k 5))))
(test-equal 12 (prompt (+ 5 (prompt (+ 2 (control k1 (+ 1 (control k2 (k2 6)))))))))
(test-equal 8 (prompt (+ 5 (prompt (+ 2 (control k1 (+ 1 (control k2 (k1 6)))))))))
(test-equal 18 (prompt
		(+ 12 (prompt (+ 5 (prompt (+ 2 (control k1 (control k2 (control k3 (k3 6)))))))))))

(let ((tag (make-continuation-prompt-tag)))
  (test-equal 7 (prompt-at tag (+ 2 (control-at tag k (k 5)))))
  (test-equal 5 (prompt-at tag (+ 2 (control-at tag k 5))))
  (test-equal 12 (prompt-at tag
		  (+ 5 (prompt-at tag 
			 (+ 2 (control-at tag k1 
				(+ 1 (control-at tag k2 (k2 6))))))))))

(define-syntax let/prompt
  (syntax-rules ()
    ((_ ((var val)  ...) body ...)
     (let/prompt (default-continuation-prompt-tag) ((var val) ...) body ...))
    ((_ tag ((var val)  ...) body ...)
     (call-with-continuation-prompt
      (lambda ()
	(let ((var val) ...) body ...))
      tag))))

(let ()
  (define call-with-non-composable-continuation call/delim-cc)
  (define tag (make-continuation-prompt-tag))
  (call-with-continuation-prompt
   (lambda ()
     (test-assert
      (continuation-prompt-available? tag
       (call-with-non-composable-continuation values))))
   tag)
  (call-with-continuation-prompt
   (lambda ()
     (test-assert
      (continuation-prompt-available? tag
       (call-with-non-composable-continuation values tag))))
   tag)
  (call-with-continuation-prompt
   (lambda ()
     (test-assert
      (not (continuation-prompt-available? tag
	    (call-with-composable-continuation values tag)))))
   tag))

(test-equal '(foo bar)
	    (let ([tag (make-continuation-prompt-tag)])
	      (call-with-continuation-prompt
	       (lambda ()
		 (+ 1
		    (abort-current-continuation tag 'foo 'bar)
		    2))
	       tag
	       list)))

(test-equal 27
	    (let ([tag (make-continuation-prompt-tag)])
	      (call-with-continuation-prompt
	       (lambda ()
		 (abort-current-continuation tag
		   (lambda ()
		     (abort-current-continuation tag
		       (lambda ()
			 27)))))
	       tag
	       #f)))

;; continuation barrier
(with-cc-variants
 (test-equal 103 (call-with-continuation-barrier
		  (lambda ()
		    (call/cc
		     (lambda (k)
		       (+ 100 (k 103)))))))

 (test-equal 104 (call/cc
		  (lambda (k)
		    (call-with-continuation-barrier
		     (lambda ()
		       (+ 100 (k 104)))))))
 
 (test-equal 112 (let/prompt ()
		  (call-with-current-continuation
		   (lambda (k)
		     (call-with-continuation-barrier
		      (lambda ()
			(call-with-continuation-prompt
			 (lambda ()
			   (k 112)))))))))

 (test-equal 'ok
	     (call/cc
	      (lambda (k)
		(call-with-continuation-barrier
		 (lambda ()
		   (k 'ok))))))
 )

(test-equal '((1 3 5) . 11)
	    (let ([res '()])
              (define put!
		(lambda (obj)
		  (set! res (cons obj res))))
              (define result
		(lambda ()
		  (reverse res)))
              (define val
		(call-with-continuation-prompt
		 (lambda ()
		   (+ 1
                      (call-with-composable-continuation
                       (lambda (k)
			 (call-with-continuation-barrier
			  (lambda ()
			    (dynamic-wind
				(lambda () (put! 1))
				(lambda ()
				  (put! (k 2))
				  10)
				(lambda () (put! 5)))))))))))
              (cons (result) val)))

(test-error continuation-violation?
	    (call-with-continuation-barrier
	     (lambda ()
	       (call/comp values))))

(with-cc-variants
 (test-assert (continuation?
	       (call-with-continuation-barrier
		(lambda ()
		  (call/cc values)))))
 (test-error continuation-violation?
	     ((call-with-continuation-barrier
	       (lambda ()
		 (call/cc values))))))

;; continuation marks
(test-assert (continuation-mark-set? (current-continuation-marks)))

(test-equal 'mark
	    (with-continuation-mark 'key 'mark
	     (call-with-immediate-continuation-mark 'key values)))

(test-equal 'default
	    (let ([tag (make-continuation-prompt-tag)])
	      (with-continuation-mark 'key 'mark
	       (call-with-continuation-prompt
		(lambda ()
		  (call-with-immediate-continuation-mark 'key values 'default))
		tag))))

(let ()
  (define tag (make-continuation-prompt-tag))
  (define key (make-continuation-mark-key))
  (define key1 (make-continuation-mark-key))
  (define key2 (make-continuation-mark-key))

  ;; With default prompt tag, marks outside the prompt boundary are
  ;; not visible.  mark2 replaces mark1 (same key, tail position), but
  ;; both are outside the prompt.
  (test-equal '(mark3)
	      (with-continuation-mark key 'mark1
	       (with-continuation-mark key 'mark2
	        (call-with-continuation-prompt
		 (lambda ()
		   (with-continuation-mark key 'mark3
		    (continuation-mark-set->list #f key)))))))
  ;; specifying tag would let continuation-mark-set->list to search
  ;; outside of the prompt (default prompt-tag)
  (test-equal '(mark3 mark2)
	      (with-continuation-mark key 'mark1
	       (with-continuation-mark key 'mark2
	        (call-with-continuation-prompt
		 (lambda ()
		   (with-continuation-mark key 'mark3
		    (continuation-mark-set->list #f key)))
		 tag))))

  ;; With custom prompt tag for installation but default tag for
  ;; querying, the prompt boundary is not detected, so all marks are
  ;; visible.
  (test-equal '(#(mark3 default) #(mark1 mark2))
	      (with-continuation-mark key1 'mark1
	       (with-continuation-mark key2 'mark2
	        (call-with-continuation-prompt
		 (lambda ()
		   (with-continuation-mark key1 'mark3
		    (continuation-mark-set->list* #f (list key1 key2) 'default)))
		 tag)))))

(test-equal 'mark2
	    (let ([tag (make-continuation-prompt-tag)]
		  [key (make-continuation-mark-key)])
	      (with-continuation-mark key 'mark1
	       (call-with-continuation-prompt
		(lambda ()
		  (with-continuation-mark key 'mark2
		   (continuation-mark-set-first #f key)))
		tag))))

(test-equal 'mark
	    (let ([tag (make-continuation-prompt-tag 'mytag)]
		  [key (make-continuation-mark-key)])
	      (define k
		(with-continuation-mark key 'mark
		 (call-with-continuation-prompt
		  (lambda ()
		    (call/cc values))
		  tag)))
	      (continuation-mark-set-first (continuation-marks k) key)))

(test-equal 'mark1
	    (with-continuation-mark 'key 'mark1
                (call-with-immediate-continuation-mark 'key values)))

(test-equal 'mark2
	    (with-continuation-mark 'key 'mark1
                (with-continuation-mark 'key 'mark2
                  (call-with-immediate-continuation-mark 'key values))))

(test-equal '(#f) 
	    (with-continuation-mark 'key 'mark1
              (list
                (call-with-immediate-continuation-mark 'key values))))

(test-equal '((mark1) (mark2))
       (with-continuation-mark 'key1 'mark1
         (with-continuation-mark 'key2 'mark2
           (list
            (continuation-mark-set->list #f 'key1)
            (continuation-mark-set->list #f 'key2)))))

(test-equal '((mark1) (mark2))
      (with-continuation-marks (['key1 'mark1]
                                ['key2 'mark2])
        (list
          (continuation-mark-set->list #f 'key1)
          (continuation-mark-set->list #f 'key2))))

(test-equal '(1)
      (let f ([n 10])
        (if (fxzero? n)
            (continuation-mark-set->list #f 'key)
            (with-continuation-mark 'key n
              (f (fx- n 1))))))

(test-equal '(mark2)
      (with-continuation-mark 'key 'mark1
        (call-with-continuation-prompt
         (lambda ()
           (with-continuation-mark 'key 'mark2
             (continuation-mark-set->list #f 'key))))))

(test-equal '(mark2)
      (with-continuation-mark 'key 'mark1
        (list
         (with-continuation-mark 'key 'mark2
           (continuation-mark-set-first #f 'key)))))

(test-equal '(((#(#f mark2) #(mark1 mark2))))
      (with-continuation-mark 'key1 'mark1
        (with-continuation-mark 'key2 'mark2
          (list
           (with-continuation-mark 'key3 'mark3
             (list
              (with-continuation-mark 'key2 'mark2
                (continuation-mark-set->list* #f '(key1 key2)))))))))


(test-equal 'mark
      (with-continuation-mark 'key 'mark
	(call-with-immediate-continuation-mark 'key values)))
(test-equal 'default
      (let ([tag (make-continuation-prompt-tag)])
	(with-continuation-mark 'key 'mark
	  (call-with-continuation-prompt
	   (lambda ()
	     (call-with-immediate-continuation-mark 'key values 'default))
	   tag))))

(test-equal #t (continuation-mark-set? (current-continuation-marks)))

(test-equal '(mark3 mark2)
      (let ([tag (make-continuation-prompt-tag)]
	    [key (make-continuation-mark-key)])
	(with-continuation-mark key 'mark1
	  (with-continuation-mark key 'mark2
	    (call-with-continuation-prompt
	     (lambda ()
	       (with-continuation-mark key 'mark3
		 (continuation-mark-set->list #f key)))
	     tag)))))
(test-equal '(#(mark3 default) #(mark1 mark2))
      (let ([tag (make-continuation-prompt-tag)]
	    [key1 (make-continuation-mark-key)]
	    [key2 (make-continuation-mark-key)])
	(with-continuation-mark key1 'mark1
	  (with-continuation-mark key2 'mark2
	    (call-with-continuation-prompt
	     (lambda ()
	       (with-continuation-mark key1 'mark3
		 (continuation-mark-set->list* #f (list key1 key2) 'default)))
	     tag)))))

(test-equal 'mark2
      (let ([tag (make-continuation-prompt-tag)]
	    [key (make-continuation-mark-key)])
	(with-continuation-mark key 'mark1
	  (call-with-continuation-prompt
	   (lambda ()
	     (with-continuation-mark key 'mark2
	       (continuation-mark-set-first #f key)))
	   tag))))

(test-equal 'mark
      (let ([tag (make-continuation-prompt-tag 'mytag)]
	    [key (make-continuation-mark-key)])
        (define k
	  (with-continuation-mark key 'mark
	    (call-with-continuation-prompt
	      (lambda ()
                (call/cc values))
	      tag)))
        (continuation-mark-set-first (continuation-marks k) key)))

(test-equal #t (continuation-mark-key? (make-continuation-mark-key)))
(test-equal #f (equal? (make-continuation-mark-key) (make-continuation-mark-key)))

;; call-in-continuation
(test-equal 5 (+ 1
		 (call/cc (lambda (k)
			    (call-in-continuation k (lambda () 4))))))

(test-equal 5 (+ 1
		 (call/cc (lambda (k)
			    (let ([n 0])
			      (dynamic-wind
				  values
				  (lambda ()
					; n accessed after post thunk
				    (call-in-continuation k (lambda () n)))
				  (lambda ()
				    (set! n 4))))))))

(test-equal 5 (+ 1
		 (with-continuation-mark
		     'n 4
		   (call/cc (lambda (k)
			      (with-continuation-mark
				  'n 0
				(call-in-continuation
				 k
				 (lambda ()
					; 'n mark accessed in continuation
				   (continuation-mark-set-first #f 'n)))))))))

(let ()
  (define key (make-continuation-mark-key))
  (define (walk n thunk)
    (if (zero? n) (thunk) (+ 1 (walk (- n 1) thunk))))

  (test-equal "empty frames do not borrow an immediate ancestor mark"
              '(32 missing (outer) outer)
              (with-continuation-mark key 'outer
                (let ((observed #f))
                  (let ((n (walk 32
                             (lambda ()
                               (set! observed
                                     (list
                                      (call-with-immediate-continuation-mark
                                       key values 'missing)
                                      (continuation-mark-set->list #f key)))
                               0))))
                    (list n (car observed) (cadr observed)
                          (continuation-mark-set-first #f key))))))

  (test-equal "installing a mark materializes only its own frame"
              '(16 (inner outer) outer)
              (with-continuation-mark key 'outer
                (let ((observed #f))
                  (let ((n (walk 16
                             (lambda ()
                               (with-continuation-mark key 'inner
                                 (begin
                                   (set! observed
                                         (continuation-mark-set->list #f key))
                                   0))))))
                    (list n observed
                          (continuation-mark-set-first #f key))))))

  (test-assert "repeated mark snapshots preserve empty frame grouping"
               (with-continuation-mark key 'outer
                 (let loop ((previous #f))
                   (let ((current (current-continuation-marks)))
                     (if previous
                         (equal? (vector-ref previous 1)
                                 (vector-ref current 1))
                         (loop current))))))

  (test-equal "marks survive spilling an unmarked stack and collection"
              '(4096 (outer) outer)
              (with-continuation-mark key 'outer
                (let ((observed #f))
                  (let ((n (walk 4096
                             (lambda ()
                               (gc)
                               (set! observed
                                     (continuation-mark-set->list #f key))
                               0))))
                    (list n observed
                          (continuation-mark-set-first #f key)))))))

(for-each
 (lambda (capture)
   (let ((key (make-continuation-mark-key)))
     (define captures
       (call/prompt
        (lambda ()
          (let loop ((n 0) (saved '()))
            (if (= n 3)
                (reverse saved)
                (with-continuation-mark key n
                  (let ((k (capture values)))
                    (loop (+ n 1) (cons k saved)))))))))
     (test-equal "captures isolate same-frame mark replacement"
                 '((0) (1) (2))
                 (map (lambda (k)
                        (continuation-mark-set->list (continuation-marks k) key))
                      captures))))
 (list call/cc call/comp call/delim-cc))

(let ((k (with-continuation-marks
             (['snapshot-a 'first] ['snapshot-b 'second]
              ['snapshot-a 'last] ['snapshot-false #f])
           (call/cc values))))
  (test-equal "batch replacement preserves entry order and false values"
              '((snapshot-false . #f) (snapshot-b . second) (snapshot-a . last))
              (find (lambda (frame) (assq 'snapshot-a frame))
                    (vector-ref (continuation-marks k) 1))))

(let* ((key (make-continuation-mark-key))
       (value (vector 'before))
       (k (with-continuation-mark key value (call/cc values))))
  (vector-set! value 0 'after)
  (test-eq "captured mark values retain object identity"
           value (continuation-mark-set-first (continuation-marks k) key))
  (test-equal "mark snapshots do not clone mutable values"
              '#(after)
              (continuation-mark-set-first (continuation-marks k) key)))

(let ((key (make-continuation-mark-key)))
  (define (snapshot value)
    (with-continuation-mark key value (call/cc values)))
  (define (rewrite k value)
    (call/cc
     (lambda (return)
       (call-in-continuation
        k
        (lambda ()
          (with-continuation-mark key value
            (return (call/cc values))))))))
  (let* ((a (snapshot 'a))
         (b (snapshot 'b))
         (c (rewrite a 'c))
         (d (rewrite a 'd)))
    (test-equal "resuming and changing marks preserves sibling snapshots"
                '(a b c d)
                (map (lambda (k)
                       (continuation-mark-set-first (continuation-marks k) key))
                     (list a b c d)))))

(let ((key (make-continuation-mark-key))
      (saved #f))
  (define (walk n)
    (if (zero? n)
        (begin
          (set! saved (call/cc values))
          (gc)
          0)
        (+ 1 (walk (- n 1)))))
  (test-equal "a shared snapshot survives further spilling and collection"
              8192
              (with-continuation-mark key 'preserved
                (+ (walk 4096) (walk 4096))))
  (test-equal "spilled snapshot retains its mark bindings"
              '(preserved)
              (continuation-mark-set->list (continuation-marks saved) key)))
(let ()
  (define (invoke-same-context n)
    (let ((resume #f) (remaining n))
      (call/cc
       (lambda (done)
         (call/cc (lambda (k) (set! resume k)))
         (if (zero? remaining)
             (done n)
             (begin
               (set! remaining (- remaining 1))
               (resume #f)))))))

  (test-equal "full invocation with identical empty winders"
              8
              (call-in-initial-continuation
               (lambda () (invoke-same-context 8))))

  (let ((events '()) (answer #f))
    (define (record event) (set! events (cons event events)))
    (dynamic-wind
        (lambda () (record 'outer-before))
        (lambda ()
          (dynamic-wind
              (lambda () (record 'middle-before))
              (lambda ()
                (dynamic-wind
                    (lambda () (record 'inner-before))
                    (lambda () (set! answer (invoke-same-context 8)))
                    (lambda () (record 'inner-after))))
              (lambda () (record 'middle-after))))
        (lambda () (record 'outer-after)))
    (test-equal "identical nonempty winders have only lifecycle effects"
                '(8 (outer-before middle-before inner-before
                     inner-after middle-after outer-after))
                (list answer (reverse events))))

  (let ((events '()) (answer #f))
    (define (record event) (set! events (cons event events)))
    (define (shared-after) (record 'after))
    (dynamic-wind
        (lambda () (record 'outer-before))
        (lambda ()
          (dynamic-wind
              (lambda () (record 'inner-before))
              (lambda () (set! answer (invoke-same-context 8)))
              shared-after))
        shared-after)
    (test-equal "identical winders do not deduplicate normal after calls"
                '(8 (outer-before inner-before after after))
                (list answer (reverse events)))))

(let ((key (make-continuation-mark-key))
      (resume #f) (phase 0) (observed '()))
  (with-continuation-mark key 'captured
    (let ((value (call/cc (lambda (k) (set! resume k) 'first))))
      (set! observed
            (cons (list value (continuation-mark-set-first #f key)) observed))
      (unless (= phase 2)
        (set! phase (+ phase 1))
        (gc)
        (with-continuation-mark key 'live (resume phase)))))
  (test-equal "identical winders still restore captured marks on every shot"
              '((first captured) (1 captured) (2 captured))
              (reverse observed)))

(for-each
 (lambda (expected)
   (test-equal "full invocation delivers every value with identical winders"
               expected
               (call-with-values
                   (lambda () (call/cc (lambda (k) (apply k expected))))
                 list)))
 (list '() '(1) '(1 2 3)
       (do ((i 39 (- i 1)) (result '() (cons i result)))
           ((< i 0) result))))

(test-end)
