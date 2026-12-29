; Symbolic differentiation of expressions made of +, *, numbers and symbols.

(load "stdlib.scm")

(define (operator e) (car e))
(define (left e) (car (cdr e)))
(define (right e) (car (cdr (cdr e))))

(define (is? e n) (and (number? e) (= e n)))

; build a sum or a product, simplifying where possible
(define (make-sum a b)
  (cond
    ((and (number? a) (number? b)) (+ a b))
    ((is? a 0) b)
    ((is? b 0) a)
    (else (list '+ a b))))
(define (make-product a b)
  (cond
    ((and (number? a) (number? b)) (* a b))
    ((or (is? a 0) (is? b 0)) 0)
    ((is? a 1) b)
    ((is? b 1) a)
    (else (list '* a b))))

(define (derivative e x)
  (define (d e)
    (cond
      ((not (pair? e)) (if (eq? e x) 1 0))
      ((eq? (operator e) '+) (make-sum (d (left e)) (d (right e))))
      ((eq? (operator e) '*)
       (make-sum (make-product (left e) (d (right e)))
                 (make-product (d (left e)) (right e))))))
  (d e))

(display (derivative '(+ (* x (* x y)) (* 5 x)) 'x))
; => (+ (+ (* x y) (* x y)) 5)
