#lang racket
(require racket/trace)

(define atom? (λ (x) (not (or (pair? x) (null? x)))))

(define dbl-logged
  (λ(n)
    (cons (* 2 n) (cons (λ(t) (cons 'doubled t)) '()))
  )
)


(define add1-logged
  (λ(n)
    (cons (add1 n) (cons (λ(t) (cons 'added-1 t)) '()))
  )
)

(define return
  (λ(n)
    (cons n (cons (λ(t) t) '()))
  )
)

;; (define a (car (cdr ((compose (bind add1-logged) (bind dbl-logged)) (return 5)))))
;; (a '())
(define bind
  (λ(step)
    (λ(wrapped)
      (let ((r (step (car wrapped))))
        (cons (car r) (cons (λ(t) ((car (cdr wrapped)) ((car (cdr r)) t))) '()))
      )
    )
  )
)

(define add (curry +))

(define Box
  (λ(x) (cons x (cons (λ(t) (cons (format "Original value is ~a" x) t)) '())))
)

;; ((car (cdr ((fmap (lambda(n) (* n 2))) (Box 5)))) '())
(define fmap
  (λ(f)
    (λ(b)
      (cons (f (car b)) (cdr b))
    )
  )
)

;; ((car (cdr ((applicative ((fmap add) (Box 5))) (Box 10)))) '())
(define applicative
  (λ(boxed-fn)
    (λ(box)
      (cons ((car boxed-fn) (car box)) (cons (λ(t) ((car (cdr boxed-fn)) ((car (cdr box)) t))) '()))
    )
  )
)

(define mk-ctr
  (λ(c)
    (λ() (cons c (mk-ctr (add1 c))))
  )
)

(define unit-ctr
  (λ(c)
    (cons '() c)
  )
)

(define ctr-step
  (λ(c)
    (cons (cons c '()) (add1 c))
  )
)

(define bind-st
  (λ(step)
    (λ(prev-state)
      (let ((current-state (step (cdr prev-state))))
        (cons (cons (car (car current-state)) (car prev-state)) (cdr current-state))
      )
    )
  )
)

(define withdraw
  (λ(amount)
    (λ(state)
      (cons (- (car state) amount) (format "withdrew ~a" amount))
    )
  )
)

(define bank-bind
  (λ(current-step next-strategy)
    (λ(state)
      (let ((current-state (current-step state)))
        ;; (printf "current-state is ~a\n" current-state)
        ((next-strategy (cdr current-state)) current-state)
      )
    )
  )
)

(define four-withdrawals
  (bank-bind (withdraw 100)
             (λ(prev-step-status-1)
               (bank-bind (withdraw 200)
                          (λ(prev-step-status-2)
                            (bank-bind (withdraw 300)
                                       (λ(prev-step-status-3)
                                         (bank-bind (withdraw 400)
                                                    (λ(prev-step-status-4) bank-unit)
                                         )
                                       )
                            )
                          )
               )
             )
  )
)

(define bank-unit
  (λ(state) state)
)

(define withdraw-upto
  (λ(max-amount)
    (λ(withdrawn)
      (λ(balance-state)
        (printf "In withdraw-upto with max-amount ~a\n" max-amount)
        (printf "In withdraw-upto with balance-state ~a\n" balance-state)
        (cond
          ((< (car balance-state) max-amount) 
           (cons
             (balance-operator (cons 0 (format "Withdrew all of ~a when trying to withdraw upto ~a" (car balance-state) max-amount)))
             (car balance-state)
           )
          )
          (else
            (cons
              (balance-operator (cons (- (car balance-state) max-amount) (format "Withdrew ~a when trying to withdraw upto ~a" max-amount max-amount)))
              max-amount
            )
          )
        )
      )
    )
  )
)

(define charge-fee
  (λ(withdraw-threshold fee-pct)
    (λ(withdrawn)
      (λ(balance-state)
        (if (> withdrawn withdraw-threshold)
          (let ((fee-amt (* withdrawn fee-pct)))
            (let ((new-balance-state (cons (- (car balance-state) fee-amt) (format "Fee charged was ~a" fee-amt))))
              (cons (balance-operator new-balance-state) fee-amt)
            )
          )
          (cons (balance-operator balance-state) 0)
        )
      )
    )
  )
)

(define withdraw-b
  (λ(amount)
    (λ(withdrawn)
      (λ(balance-state)
        (let ((new-balance-state (cons (- (car balance-state) amount) (format "Amount withdrawn was ~a" amount))))
          (printf "New balance is ~a. ~a\n" (car new-balance-state) (cdr new-balance-state))
          (cons (balance-operator new-balance-state) amount)
        )
      )
    )
  )
)

(define deposit-b
  (λ(amount)
    (λ(withdrawn)
      (λ(balance-state)
        (let ((new-balance-state (cons (+ (car balance-state) amount) (format "Amount deposited was ~a" amount))))
          (printf "New balance is ~a. ~a\n" (car new-balance-state) (cdr new-balance-state))
          (cons (balance-operator new-balance-state) (- amount))
        )
      )
    )
  )
)

(define balance-bind
  (λ(balance-op-and-value)
    (λ(delta)
      (printf "Withdraw amount is ~a\n" (cdr balance-op-and-value))
      (printf "Full balance-op-and-value is ~a\n" balance-op-and-value)
      (printf "car of balance-op-and-value is ~a\n" (car balance-op-and-value))
      (printf "(delta (cdr balance-op-and-value)) is ~a\n" (delta (cdr balance-op-and-value)))
      (let ((new-operator ((car balance-op-and-value) (delta (cdr balance-op-and-value)))))
        new-operator
      )
    )
  )
)

(define balance-operator
  (λ(balance-state)
    (λ(delta)
      (delta balance-state)
    )
  )
)

(define just (λ(x) (cons 'just x)))
(define nothing 'nothing)

(define maybe-bind
  (λ(lhs)
    (λ(rhs)
      (cond
        ((or (atom? lhs) (atom? rhs)) nothing)
        (else ((cdr lhs) (cdr rhs)))
      )
    )
  )
)

(define maybe-add
  (just (λ(lhs)
    (just (λ(rhs)
            (just (+ lhs rhs))
          ))
  ))
)

(define result (λ(r) (cons 'result r)))
(define error (λ(err) (cons 'error err)))

(define nothing-if-negative
  (λ(n)
    (if (< n 0) nothing (just n))
  )
)

(define console-maybe
  (λ(n)
    (printf "Got ~a\n" n)
    (just n)
  )
)

(define bindm
  (λ(maybe whats-next)
    (if (atom? maybe) nothing (whats-next (cdr maybe)))
  )
)

