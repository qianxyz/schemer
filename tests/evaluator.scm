; The evaluator from The Little Schemer chapter 10.

(load "little-schemer/10-eval.scm")

; In plain Scheme:
;
; (define (plus n m)
;   (cond
;     ((zero? m) n)
;     (else (add1 (plus n (sub1 m))))))
; (define (times n m)
;   (cond
;     ((zero? m) 0)
;     (else (plus n (times n (sub1 m))))))
; (define (factorial n)
;   (cond
;     ((zero? n) 1)
;     (else (times n (factorial (sub1 n))))))
; (factorial 5)

(display
  (value
    '((lambda (Y)
        ((lambda (plus)
           ((lambda (times)
              ((Y (lambda (factorial)
                    (lambda (n)
                      (cond
                        ((zero? n) 1)
                        (else ((times n) (factorial (sub1 n))))))))
               5))
            (Y (lambda (times)
                 (lambda (n)
                   (lambda (m)
                     (cond
                       ((zero? m) 0)
                       (else ((plus n) ((times n) (sub1 m)))))))))))
         (Y (lambda (plus)
              (lambda (n)
                (lambda (m)
                  (cond
                    ((zero? m) n)
                    (else (add1 ((plus n) (sub1 m)))))))))))
      (lambda (le)
        ((lambda (f) (f f))
         (lambda (f)
           (le (lambda (x) ((f f) x)))))))))
; => 120
