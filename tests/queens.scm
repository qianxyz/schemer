; The n-queens problem.

(load "stdlib.scm")

(define (sum l) (fold-left + 0 l))

; the numbers from 0 to n - 1
(define (range n)
  (define (from i)
    (if (= i n) '() (cons i (from (+ i 1)))))
  (from 0))

(define (queens size)
  (define columns (range size))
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
    (if (= row size) 1 (sum (map count-with columns))))
  (count-from 0 '()))

(display (queens 6))
; => 4
