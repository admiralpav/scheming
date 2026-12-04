; I tried to clean up my RML interpreter a bit and write some good comments
(load "RM-simulator.scm")
(define RML-file "4.11.rml")
(define lisp-2-file "baby-lisp.scm")
(define MAX-MEMORY-SIZE 5000) ; set to 200 and uncomment line 331 of 4.11.rml for the epilogue demo

; helper functions
(define (pointer? obj) 
  (and (pair? obj) 
       (eq? (car obj) 'p)))

(define (make-pointer n) (cons 'p n))

(define address cdr)

(define p-table (make-table))

(define (populate-primitive-table)
  (set-table p-table '+ +)
  (set-table p-table '- -)
  (set-table p-table '* *)
  (set-table p-table 'print print)
  (set-table p-table '= (lambda (x y) (if (= x y) 'true-object 'false-object))))

(define (increment-pointer p) (make-pointer (incr (address p))))

(define (vset vec pointer obj) ; Simple wrapper functions
  (vector-set! vec (address pointer) obj))

(define (vref vec pointer) 
  (vector-ref vec (address pointer)))

(load "regs.scm")
(load "lisp-2-library.scm")
(load "stdlib.scm")



(define (make-special-machine)
  (let ((the-machine (make-machine
                       (the-regs)
                       (the-ops)
                       (pairify (stackify-RML (the-RML)))))) ; Make a machine
    (post-process the-machine) ; modify it in place
    the-machine)) ; return it

; set initial values needed for Lisp-2
(define (post-process the-machine) 
  (map (lambda (x) (register-set the-machine x ())) (the-regs)) ; init all regs to null
  (register-set the-machine 'the-cars (make-vector MAX-MEMORY-SIZE))
  (register-set the-machine 'the-cdrs (make-vector MAX-MEMORY-SIZE))
  (register-set the-machine 'new-cars (make-vector MAX-MEMORY-SIZE))
  (register-set the-machine 'new-cdrs (make-vector MAX-MEMORY-SIZE))
  (register-set the-machine 'p-cont 'end)
  (register-set the-machine 'the-stack ())
  (register-set the-machine 'BH '(BH))
  (register-set the-machine 'free (make-pointer 0))
  (register-set the-machine 'null ())
  (register-set the-machine 'gc-margin 21)
  (register-set the-machine 'stack-depth 0)
  (register-set the-machine 'max-stack-depth 0)
  (register-set the-machine 'program (load-program the-machine (the-program)))
  (populate-primitive-table))
(define m (make-special-machine))
; (map print (m 'instructions))
; (exit)
(define a (lambda (reg) (print "Value:" (pretty-print m reg))))
(define b (lambda (thing) (pretty-print-helper m thing 10)))
(define c (lambda (n) (pretty-print-helper m (cons 'p n) 10)))
((lambda () (run-machine m)))
; (print (((m 'table)) 'full-table))
; (map print (vector->list (register-get m 'the-cars)) (vector->list (register-get m 'the-cdrs)))
; (map (lambda (x) (print x ":" (pretty-print m x))) (the-regs)) ; pretty print all register values
; (print (rml-to-lisp-list (register-get m 'env) (register-get m 'the-cars) (register-get m 'the-cdrs)))
; (print (pretty-print m 'argl))
(print "Execution done")
(a 'val)
(exit)

