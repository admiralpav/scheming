(define (cons-2 the-machine a b)
  (let ((free (register-get the-machine 'free)))
    (vset (register-get the-machine 'the-cars) (register-get the-machine 'free) a)
    (vset (register-get the-machine 'the-cdrs) (register-get the-machine 'free) b)
    (register-set the-machine 'free (increment-pointer free))
    free))

(define (car-2 the-machine a)
  (vref (register-get the-machine 'the-cars) a))

(define (cdr-2 the-machine a)
  (vref (register-get the-machine 'the-cdrs) a))

(define (pretty-print the-machine reg)
  (pretty-print-helper the-machine (register-get the-machine reg) 10))

(define (pretty-print-helper the-machine thing bailout)
  (if (and (pointer? thing) (> bailout 0))
    (cons (pretty-print-helper the-machine (car-2 the-machine thing) (- bailout 1))
          (pretty-print-helper the-machine (cdr-2 the-machine thing) (- bailout 1)))
    thing))

(define (rml-to-lisp-list item the-cars the-cdrs bailout)
  (if (and (pointer? item) (not (= bailout 0)))
    (cons (rml-to-lisp-list (vref the-cars item) the-cars the-cdrs (- bailout 1))
          (rml-to-lisp-list (vref the-cdrs item) the-cars the-cdrs (- bailout 1)))
    item))

(define (apply-primitive prim-name args-ptr the-cars the-cdrs)
  (apply (get-table p-table prim-name) (rml-to-lisp-list args-ptr the-cars the-cdrs -1)))

(define (the-RML)
  (with-input-from-file RML-file
    (lambda () ; No idea how this works, but apparently it does.
      (read))))

(define (the-program)
  (let ((prog (with-input-from-file lisp-2-file (lambda () (read)))))
    prog))

(define (load-program the-machine program)
  (if (pair? program)
    (cons-2 the-machine (load-program the-machine (car program))
                        (load-program the-machine (cdr program)))
    program))

(define (pop-substitute old)
  (quasiquote (
    (assign (reg stack-depth) (op decr) (reg stack-depth))
    (assign ,(cadr old) car (reg the-stack))
    (assign (reg the-stack) cdr (reg the-stack)))))
  
(define (push-substitute old) ; I use the sugared procedures here and then run them through pairify later
  (quasiquote (
    (assign (reg stack-depth) (op incr) (reg stack-depth))
    (assign (reg max-stack-depth) (op max) (reg stack-depth) (reg max-stack-depth))
    (assign (reg the-stack) cons ,(cadr old) (reg the-stack)))))



(define (expand-compound-pair-operator exp) ; turns an assign expression with a compound pair operator into a list of normal ones
  (define (expand-single-exp x)
      (list 'assign (second exp) (if (eq? #\a x) 'car 'cdr) (second exp)))
  (let* ((op (third exp))
         (c-and-d-only (char-set #\a #\d))
         (op-without-r-and-c (string-trim (symbol->string op) c-and-d-only))
         (sub-operators (reverse (string->list op-without-r-and-c))) ; reverse the order so the thing at the beginning of, say, cadr is run at the end
         (almost-done (map expand-single-exp sub-operators)))
    (set-car! (cdddar almost-done) (fourth exp)) ; this was easier than generating the first line separately and attaching it later
    almost-done))

(define (stackify-RML RML) ; Cadr and caddr will be expanded here so all the sugaring can be done in one round
  (cond 
    ((null? RML) ())

    ((and (pair? (car RML)) (eq? (caar RML) 'pop))
      (append 
        (pop-substitute (car RML)) 
        (stackify-RML (cdr RML))))

    ((and (pair? (car RML)) (eq? (caar RML) 'push))
      (append 
        (push-substitute (car RML))
        (stackify-RML (cdr RML))))

    ((and (list? (car RML)) ; if the head of the RML is an assign statement with a compound car/cdr expression. We can actually use a caaadddaaar-type expression of arbitrary length or complexity (but if you want I'll stick to cadr, caddr, and cadddr in my actual RML code to stay in spec)
          (> (length (car RML)) 3)
          (eq? (caar RML) 'assign)
          (symbol? (third (car RML)))
          (re-string-match "c[ad][ad]+r" ; lisp's regex package doesn't support {} in regexes
                           (symbol->string (third (car RML)))))
      (append
        (expand-compound-pair-operator (car RML))
        (stackify-RML (cdr RML))))

    (else 
      (cons 
        (car RML) 
        (stackify-RML (cdr RML))))))

(define (de-sweeten n old)
  (if (and (list? old) (> (length old) 3)) ; If it's well formed (long enough for an op and an argument)
    (let ((op (caddr old)) (l (string->symbol (string-append "by-knowingly-using-this-label-in-my-actual-code-I-acknowledge-that-my-code-will-not-work-and-claim-all-responsibility-for-its-brokenness-" (number->string n))))) ; if you use this label in your code, you consent to its brokenness
        (cond 
          ((eq? op 'cons)
          (quasiquote ( ; Quasiquote is the single best thing since sliced bread. It acts exactly like quote in every way except it evaluates everything inside (unquote) expressions (you can also use ,)
            (assign (reg p-1) ,(fourth old)) ; if it's a cons, set p1 and p2
            (assign (reg p-2) ,(fifth old))
            (assign (reg p-cont) (label ,l))
            (goto (label ,op))
            ,l
            (assign ,(second old) (reg p-val)))))
          ((eq? op 'car) (quasiquote ((assign ,(second old) (op vector-ref) (reg the-cars) ,(fourth old)))))
          ((eq? op 'cdr) (quasiquote ((assign ,(second old) (op vector-ref) (reg the-cdrs) ,(fourth old)))))
          (else (list old))))
    (list old)))

(define (pairify-helper RML n)
  (cond 
    ((null? RML) ())
    ((and (pair? (car RML)) (eq? (caar RML) 'assign))
      (append 
        (de-sweeten n (car RML)) 
        (pairify-helper (cdr RML) (+ n 1)))) ; it actually counts up for every assign statement, but the labels are still distinct
    (else 
      (cons 
        (car RML) 
        (pairify-helper (cdr RML) n)))))
    
(define (pairify RML) (pairify-helper RML 0)) ; wrapper procedure with n=0