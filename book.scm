; Functions needed in The Little Schemer book.

; an atom is anything that's not a pair or the empty list
(define atom? (lambda (x) (if (or (pair? x) (null? x)) #f #t)))

(define add1 (lambda (n) (+ n 1)))
(define sub1 (lambda (n) (- n 1)))
(define zero? (lambda (n) (= n 0)))
