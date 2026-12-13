#lang racket
(require racket/trace)

(define dbl-logged
  (λ(n)
    (cons (* 2 n) (λ(t) (cons 'doubled t)))
  )
)


(define add1-logged
  (λ(n)
    (cons (add1 n) (λ(t) (cons 'added-1 t)))
  )
)

(define return
  (λ(n)
    (cons n (λ(t) t))
  )
)

(define bind
  (λ(step)
    (λ(wrapped)
      (let ((r (step (car wrapped))))
        (cons (car r) (λ(t) ((cdr wrapped) ((cdr r) t))))
      )
    )
  )
)

(define add (curry +))

(define Box
  (λ(x) (cons x (λ(t) (cons (format "Original value is ~a" x) t))))
)

(define fmap
  (λ(f)
    (λ(b)
      (cons (f (car b)) (cdr b))
    )
  )
)

(define applicative
  (λ(boxed-fn)
    (λ(box)
      (cons ((car boxed-fn) (car box)) (λ(t) ((cdr boxed-fn) ((cdr box) t))))
    )
  )
)
