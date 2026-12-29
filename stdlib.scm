; Standard Scheme functions, defined using the interpreter's primitives.

(define not (lambda (x) (if x #f #t)))

(define zero? (lambda (n) (= n 0)))
