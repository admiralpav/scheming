(
(define foo (lambda (x) (lambda (y) (+ x y))))
(define bar (foo 5))
(bar 10)
)
