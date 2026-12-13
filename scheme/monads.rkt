#lang racket
(require racket/trace)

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

