; Basics
(define (square ~) (* ~ ~))
(define (cube ~) (* ~ ~ ~))
(define (incr ~) (+ ~ 1))
(define (decr ~) (+ ~ -1))
(define (identity ~) ~)
(define (print . ~) (map (lambda (~) (display ~) (display " ")) ~) (newline))
(define pie (acos -1))
(define (comp f g)
  (lambda (n) (f (g n))))
(set! *random-state* (make-random-state (get-universal-time)))
(define (randbool parameters)
  (= 1 (random 2)))
(define (if? a) (if a #t #f))
(load-option 'regular-expression)
; Data structures

(define (make-table)
  (let ((t ())) ; stash the table in an internal frame
    (define (get-pair k) ; gets the pair with a given key
      (find (lambda (x) (equal? (car x) k)) t))
    (define (set-table k v) ; modifies the pair if it exists, else creates it
      (let ((p (get-pair k)))
        (if p
          (set-cdr! p v)
          (set! t (cons (cons k v) t)))
      ))
    (define (get-table k)
      (cdr (get-pair k)))
    (define (dispatch proc)
      (case proc
        ('set-table set-table)
        ('get-table get-table)
        ('full-table t)
        ('dispatch dispatch))) ; Who knows, you might need to dispatch the dispatcher function
    dispatch))

(define (set-table t k v)
  ((t 'set-table) k v)) ; Wrapper function

(define (get-table t k)
  (let ((foo ((t 'get-table) k))) foo)) ; No helpful errors for you because values can be false 💀
    ; (if foo
    ;   foo
    ;   (error (string-append "Variable " (symbol->string k) " not found."))))) ; Throw an informative error

; RML

(define (make-machine reg-list op-pairs instructions)
  (let ((stack ())
          (var-table (make-table)) 
          (pointer instructions) ; This changes, instructions is fixed
          (operations (make-table)) 
          (max-stack-size 0) ; These two are for loggings
          (instructions-executed 0)
          (total-lines-executed 0))
    (map (lambda (x) 
           (set-table operations (car x) (cdr x))) 
         op-pairs) ; Register the operations in the table


    ; Basic acessors
    (define (self-table)
      var-table)

    (define (self-ops)
      operations)

    (define (self-program)
      instructions)
    
    (define (self-pointer)
      pointer)

    (define (self-stack)
      stack)
    
    (define (get-args rml-args) ; turns a list of consts and regs into hard data
      (map (lambda (x) 
             (if (eq? (car x) 'reg)
               (get-table var-table (cadr x))
               (cadr x))) 
           rml-args))

    ; The procedure to end all procedures
    (define (run logging)
      (set! total-lines-executed (incr total-lines-executed))
      ;(if (= (modulo total-lines-executed 100) 0) (print total-lines-executed))
      (if (null? pointer) ; Running nothing does nothing
        ()
        (let ((instruction (car pointer)) (nogo #f))
          (if #t (symbol? instruction) (print instruction)) ; Very Light logging. Keep the #t to not print, replace it with #f to print every line, and remove it to only print labels
          (if (pair? instruction)
            (let ((operator (car instruction)))
            (cond ; Changed it to a cond so I don't have to duplicate the goto/branch code

              ((eq? operator 'perform) (apply (get-table operations (cadadr instruction)) 
                                              (get-args (cddr instruction)))) ; If the operator is perform, get the arguments and perform the operation on them


              ((eq? operator 'push) (set! stack (cons (get-table var-table (cadadr instruction)) 
                                                      stack)) ; push the contents of the register to the stack
                     (if logging ; If logging is enabled, print the item pushed, and the final stack
                      (print (get-table var-table (cadadr instruction)) "Pushed to stack:" stack)))


              ((eq? operator 'pop)
                    (if logging ; Print the log before the pop is executed, so that it's easier to get the popped item
                      (print (car stack) "Popped from stack:" (cdr stack)))
                    (set-table var-table (cadadr instruction) (car stack)) ; Grab the variable
                    (set! stack (cdr stack))) ; And modify the stack
              
              ((eq? operator 'print) (apply print (map (lambda (x) (rml-to-lisp-list x (get-table var-table 'the-cars) (get-table var-table 'the-cdrs) 10)) (get-args (cdr instruction)))))

              ((or (eq? operator 'goto) (eq? operator 'branch)) ; goto and branch are identical
                (if (eq? (caadr instruction) 'label)
                  (set! pointer (member (cadadr instruction) instructions))
                  (set! pointer (member (get-table var-table (cadadr instruction)) instructions)))
                (set! nogo #t)
                (if logging ; Putting operator here lets us easily differentiate between goto and branch
                  (print operator "to label" (if (eq? (caadr instruction) 'label) 
                                                 (cadadr instruction) ; Gets the label that we went to
                                                 (get-table var-table (cadadr instruction))))))


              ((eq? operator 'test) (if (apply (get-table operations (cadadr instruction)) 
                                               (get-args (cddr instruction))) ; Applies the operation to the arguments, and based on the results,
                                        () ; returns nothing, OR
                                        (set! pointer (cdr pointer)))) ; returns nothing and increments pointer by one


              ((eq? operator 'assign) 
                (let ((signature (caaddr instruction)))
                (cond ; If we get assign, we have three cases, depending on the "type" of the second argument
                  ; If it's another register, we assign the first's value to the second
                  ((eq? signature 'reg) 
                    (set-table var-table 
                               (cadadr instruction) 
                               (get-table var-table 
                                          (car (cdaddr instruction))))) ; cadaddr

                  ; If it's a constant or label (they're identical), simply set its value
                  ((or (eq? signature 'const) (eq? signature 'label)) 
                    (set-table var-table 
                               (cadadr instruction) 
                               (car (cdaddr instruction))))

                  ; If it's an operator, we apply it to the following arguments and then set the variable's value
                  ((eq? signature 'op)
                    (set-table var-table 
                               (cadadr instruction) 
                               (apply (get-table operations (car (cdaddr instruction))) 
                                      (get-args (cdddr instruction))))))

                ; If we're logging, print the variable name and new value
                (if logging (print (cadadr instruction) "Set to" (get-table var-table (cadadr instruction)))))))))

          ; Basic stats are always collected
          (if nogo ; If we executed a goto, execute the line we went to
            ()
            (set! pointer (cdr pointer)))
          (set! instructions-executed (+ instructions-executed 1))
          (if (> (length stack) max-stack-size)
            (set! max-stack-size (length stack)))
          (run logging))))

    (define (print-stats) ; Print the basic stats
      (print)
      (print "Max stack size:" max-stack-size)
      (print "Instructions executed:" instructions-executed))

    (define (dispatch f)
      (case f
        ('table self-table)
        ('operations self-ops)
        ('program self-program)
        ('pointer self-pointer)
        ('stack self-stack)
        ('run run)
        ('print-stats print-stats)
        ('dispatch dispatch)
        ('instructions instructions)))
    
    dispatch))

; Wrapper functions

(define (register-set machine reg-name value)
  (set-table ((machine 'table)) reg-name value))

(define (register-get machine reg-name)
  (get-table ((machine 'table)) reg-name))

(define (run-machine machine)
  ((machine 'run) #f))

(define (run-machine-with-monitoring machine)
  ((machine 'run) #t)
  ((machine 'print-stats)))