; An infinite stream of primes, using the sieve of Eratosthenes.

(load "stdlib.scm")

(define (head s) (car s))
(define (tail s) ((car (cdr s))))

(define (integers-from n)
  (list n (lambda () (integers-from (+ n 1)))))

(define (stream-filter keep? s)
  (if (keep? (head s))
      (list (head s) (lambda () (stream-filter keep? (tail s))))
      (stream-filter keep? (tail s))))

(define (take n s)
  (if (= n 0)
      '()
      (cons (head s) (take (- n 1) (tail s)))))

(define (multiple? n m)
  (cond
    ((= n 0) #t)
    ((< n m) #f)
    (else (multiple? (- n m) m))))

(define (sieve s)
  (define prime (head s))
  (define (keep? n) (not (multiple? n prime)))
  (list prime (lambda () (sieve (stream-filter keep? (tail s))))))

(display (take 10 (sieve (integers-from 2))))
; => (2 3 5 7 11 13 17 19 23 29)
