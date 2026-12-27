#lang racket

(define node-pure
  (λ(tag) (λ(data) (cons tag (cons data '()))))
)

(define terminal
  (λ(balance)
    ((node-pure 'pure) balance)
  )
)

(define withdraw
  (λ(amt)
    (λ(next)
      ((node-pure 'withdraw) (cons amt (cons next '())))
    )
  )
)

(define deposit
  (λ(amt)
    (λ(next)
      (printf "Inside actual deposit")
      ((node-pure 'deposit) (cons amt (cons next '())))
    )
  )
)

(define withdraw-default
  (λ(amt)
    ((withdraw amt) (terminal 'dummy))
  )
)

(define deposit-default
  (λ(amt)
    ((deposit amt) (terminal 'dummy))
  )
)

(define do-with-balance
  (λ(decide-step)
    ((node-pure 'do-with-balance) decide-step)
  )
)

(define step
  (λ(lhs-step)
    (lhs-step ((node-pure 'pure) 'dummy))
  )
)

(define fmap-acc
  (λ(g)
    (λ(head)
      (let ((tag (car head))
            (data (car (cdr head)))
           )
        (cond
          ((eq? tag 'pure) ((node-pure 'pure) (g data)))
          ((eq? tag 'withdraw) ((withdraw (car data)) ((fmap-acc g) (car (cdr data)))))
          ((eq? tag 'deposit) ((deposit (car data)) ((fmap-acc g) (car (cdr data)))))
          (else ((node-pure 'do-with-balance) (λ(balance) (g (data balance)))))
        )
      )
    )
  )
)

(define compose-monad
  (λ(k)
    (λ(head)
      (let ((tag (car head))
            (data (car (cdr head)))
           )
        (printf "k is: ~a\n" k)
        (printf "data is: ~a\n" data)
        (cond
          ((eq? tag 'pure) (printf "In pure\n") (k data))
          ((eq? tag 'withdraw) (printf "In withdraw\n") ((withdraw (car data)) ((compose-monad k) (car (cdr data)))))
          ((eq? tag 'deposit) (let ((recurse-result (compose-monad k)))
                                 (printf "In deposit, compose-monad k will be ~a \n" recurse-result)
                                 (printf "In deposit, data is: ~a\n" (car (cdr data)))
                                 (printf "In deposit, deposite amt is: ~a\n" (car data))
                                 (printf "In deposit, recurse-result is ~a\n" recurse-result)
                                 (printf "In deposit, recurse-result application is ~a\n" (recurse-result (car (cdr data))))
                                 ((deposit (car data)) (recurse-result (car (cdr data))))
                              ))
          (else ((node-pure 'do-with-balance) (λ(balance) (k (data balance)))))
        )
      )
    )
  )
)

(define compose-step
  (λ(lhs-step rhs-step)
    ((compose-monad (λ(balance) (printf "Was I triggered? ~a and rhs-step=~a\n" balance rhs-step) rhs-step)) lhs-step)
  )
)

(define interpret
  (λ(head balance)
    (printf "Interpreting....\n")
    (let ((tag (car head))
          (data (car (cdr head)))
         )
            (cond
              ((eq? tag 'withdraw) (interpret (car (cdr data)) (- balance (car data))))
              ((eq? tag 'deposit) (interpret (car (cdr data)) (+ balance (car data))))
              ((eq? tag 'do-with-balance) (interpret (data balance) balance))
              (else (cons data balance))
            )
    )
  )
)

