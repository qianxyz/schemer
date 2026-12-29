; Standard Scheme functions, defined using the interpreter's primitives.

(define (not x) (if x #f #t))

; numbers

(define (<= a b) (not (> a b)))
(define (>= a b) (not (< a b)))
(define (zero? n) (= n 0))
(define (even? n) (zero? (remainder n 2)))
(define (odd? n) (not (even? n)))
(define (abs n) (if (< n 0) (- 0 n) n))

; lists

(define (cadr l) (car (cdr l)))
(define (cddr l) (cdr (cdr l)))
(define (caddr l) (car (cddr l)))

(define (list-ref l n)
  (if (zero? n)
      (car l)
      (list-ref (cdr l) (- n 1))))

; (fold-left f init '(a b c)) is (f (f (f init a) b) c)
(define (fold-left f init l)
  (if (null? l)
      init
      (fold-left f (f init (car l)) (cdr l))))

(define (length l)
  (fold-left (lambda (n x) (+ n 1)) 0 l))

(define (reverse l)
  (fold-left (lambda (reversed x) (cons x reversed)) '() l))

(define (append a b)
  (if (null? a)
      b
      (cons (car a) (append (cdr a) b))))

(define (map f l)
  (if (null? l)
      '()
      (cons (f (car l)) (map f (cdr l)))))

(define (filter keep? l)
  (cond
    ((null? l) '())
    ((keep? (car l)) (cons (car l) (filter keep? (cdr l))))
    (else (filter keep? (cdr l)))))
