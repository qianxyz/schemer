; Account objects in message passing style.

(define (make-account balance)
  (define (deposit amount)
    (set! balance (+ balance amount))
    balance)
  (define (withdraw amount)
    (if (< balance amount)
        'insufficient-funds
        (deposit (- 0 amount))))
  (lambda (message)
    (cond
      ((eq? message 'balance) balance)
      ((eq? message 'deposit) deposit)
      ((eq? message 'withdraw) withdraw))))

(define alice (make-account 100))
(define bob (make-account 20))

((alice 'withdraw) 30)
((alice 'deposit) 5)
((bob 'deposit) 5)

(display (list (alice 'balance) (bob 'balance) ((bob 'withdraw) 26)))
; => (75 25 insufficient-funds)
