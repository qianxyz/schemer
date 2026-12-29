; Quicksort, with the order given as a function.

(load "stdlib.scm")

(define (quicksort before? l)
  (define (before-pivot? x) (before? x (car l)))
  (define (after-pivot? x) (not (before-pivot? x)))
  (define (sort-rest keep?)
    (quicksort before? (filter keep? (cdr l))))
  (if (null? l)
      '()
      (append (sort-rest before-pivot?)
              (cons (car l) (sort-rest after-pivot?)))))

(define (median l)
  (list-ref (quicksort <= l) (quotient (length l) 2)))

; order numbers by how far they are from n
(define (closer-to n)
  (lambda (a b) (<= (abs (- a n)) (abs (- b n)))))

(define numbers '(3 1 4 1 5 9 2 6 8))

(display
  (list (quicksort <= numbers)
        (quicksort >= numbers)
        (quicksort (closer-to 5) numbers)
        (median numbers)))
; => ((1 1 2 3 4 5 6 8 9) (9 8 6 5 4 3 2 1 1) (5 6 4 3 8 2 9 1 1) 4)
