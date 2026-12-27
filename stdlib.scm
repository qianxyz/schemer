; Functions the book assumes, defined using the interpreter's primitives.

(define not (lambda (x) (if x #f #t)))

; an atom is anything that's not a pair or the empty list
(define atom? (lambda (x) (and (not (pair? x)) (not (null? x)))))

(define add1 (lambda (n) (+ n 1)))
(define sub1 (lambda (n) (- n 1)))
(define zero? (lambda (n) (= n 0)))
