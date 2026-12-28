#lang racket

(define double-cps
  (λ(combine xs)
    (cond
      ((null? xs) (λ(so-far)
                    (cons 
                      (λ() so-far)
                      (λ() '())
                    )
                  )
      )
      (else 
        (λ(so-far)
          (cons (λ()
                  (printf "Doubling: ~a\n" (car xs))
                  (combine so-far (car xs))
                )
                (λ()
                  (let ((hole (double-cps combine (cdr xs))))
                    (hole (combine so-far (car xs)))
                  )
                )
          )
        )
      )
    )
  )
)

(define append-ds
  (λ(so-far x)
    (λ(tail) (so-far (cons (* 2 x) tail)))
  )
)

;; Run it like: (define c ((double-cps append-ds '(1 2 3 4)) (lambda(t) t)))
