; The n-queens problem.

(load "stdlib.scm")

; f(0) + f(1) + ... + f(n - 1)
(define (sum f n)
  (if (= n 0)
      0
      (+ (f (- n 1)) (sum f (- n 1)))))

(define (queens size)
  ; placed holds the columns of the queens in the rows above, nearest first
  (define (safe? column distance placed)
    (or (null? placed)
        (and (not (= column (car placed)))
             (not (= column (+ (car placed) distance)))
             (not (= column (- (car placed) distance)))
             (safe? column (+ distance 1) (cdr placed)))))
  (define (count-from row placed)
    (define (count-with column)
      (if (safe? column 1 placed)
          (count-from (+ row 1) (cons column placed))
          0))
    (if (= row size) 1 (sum count-with size)))
  (count-from 0 '()))

(display (queens 6))
; => 4
