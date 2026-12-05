#lang racket
(require racket/trace)

(define atom? (λ (x) (not (or (pair? x) (null? x)))))

(define member?
  (λ(a ls)
    (cond
      ((null? ls) #f)
      (else (or (eq? a (car ls)) (member? a (cdr ls))))
    )
  )
)

(define two-in-a-row
  (λ(ls)
    (cond
      ((or (null? ls) (null? (cdr ls))) #f)
      ((eq? (car ls) (car (cdr ls))) #t)
      (else (two-in-a-row (cdr ls)))
    )
  )
)

(define is-first-b?
  (λ(head tail continue)
    (cond
      ((null? tail) #f)
      (else (or (eq? head (car tail)) (continue tail)))
    )
  )
)
(define two-in-a-row-2
  (λ(ls)
    (cond
      ((null? ls) #f)
      (else (is-first-b? (car ls) (cdr ls) two-in-a-row-2))
    )
  )
)

(define two-in-a-row-c
  (λ(a ls)
    (cond
      ((null? ls) #f)
      ((eq? (car ls) a) #t)
      (else (two-in-a-row-c (car ls) (cdr ls)))
    )
  )
)

(define two-in-a-row-final
  (λ(ls)
    (cond
      ((null? ls) #f)
      (else (two-in-a-row-c (car ls) (cdr ls)))
    )
  )
)

(define sum-of-prefixes-internal
  (λ(acc ls)
    (cond
      ((null? ls) '())
      (else (cons (+ acc (car ls)) (sum-of-prefixes-internal (+ acc (car ls)) (cdr ls))))
    )
  )
)

(define sum-of-prefixes
  (λ(ls)
    (cond
      ((null? ls) '())
      (else (sum-of-prefixes-internal 0 ls))
    )
  )
)

(define find-by-index
  (λ(index ls)
    (cond
      ((zero? index) (car ls))
      (else (find-by-index (sub1 index) (cdr ls)))
    )
  )
)

(define scramble
  (λ(ls so-far-reversed)
    (cond
      ((null? ls) '())
      (else (cons (find-by-index (sub1 (car ls)) (cons (car ls) so-far-reversed)) (scramble (cdr ls) (cons (car ls) so-far-reversed))))
    )
  )
)

(define member-letrec?
  (λ(a)
    (letrec
      ((yes? (λ(ls)
               (cond
                 ((null? ls) #f)
                 ((eq? a (car ls)) #t)
                 (else (yes? (cdr ls)))
               )
             )
      )) yes?
    )
  )
)

(define union
  (λ(set1 set2)
    (cond
      ((null? set1) set2)
      (((member-letrec? (car set1)) set2) (union (cdr set1) set2))
      (else (cons (car set1) (union (cdr set1) set2)))
    )
  )
)

(define union-letrec
  (λ(set2)
    (letrec
      (
       (uni
         (λ(set1)
          (cond
            ((null? set1) set2)
            (((mamber? (car set1)) set2) (union (cdr set1) set2))
            (else (cons (car set1) (union (cdr set1) set2)))
          )
         )
       )
       (mamber?
         (λ(a)
           (letrec
             ((M?
              (λ(ls)
               (cond
                 ((null? ls) #f)
                 ((eq? a (car ls)) #t)
                 (else (M? (cdr ls)))
               )
              )
             )) M?
           )
         )
       )
      ) uni
    )
  )
)

(define two-in-a-row-letrec
                    (λ (lst)
                      (letrec
                      (
                       (
                         B (λ (preceding lst)
                             (cond
                             ((null? lst) #f)
                             ((eq? preceding (car lst)) #t)
                             (else (B (car lst) (cdr lst)))
                             )
                           )
                       )) 
                       (cond
                         ((null? lst) #f)
                         (else (B (car lst) (cdr lst)))
                         )
                       )
                    )
)

(define intersect
  (λ(set1 set2)
    (cond
      ((null? set1) '())
      ((member? (car set1) set2) (cons (car set1) (intersect (cdr set1) set2)))
      (else (intersect (cdr set1) set2))
    )))

(define intersect-letrec
  (λ(set2)
    (letrec ((L
              (λ(set1)
                (cond
                  ((null? set1) '())
                  ((member? (car set1) set2) (cons (car set1) (intersect (cdr set1) set2)))
                  (else (intersect (cdr set1) set2))
                )))) L)))

(define intersectall-letrec
  (letrec ((I
    (λ(intersection sets)
      (cond
        ((null? sets) intersection)
        (else (I ((intersect-letrec intersection) (car sets)) (cdr sets)))
      )
    )))
      (λ(sets)
       (cond
         ((null? sets) '())
         (else (I (car sets) (cdr sets)))
         ))
    )
  )

(define rember-letrec
  (λ(a)
    (let/cc esc
      (letrec ((R
                  (λ(ls)
                    (cond
                      ((null? ls) '())
                      ((eq? (car ls) a) (cdr ls))
                      (else (cons (car ls) (R (cdr ls))))
                      )
                    )
                )) R)
      )
    )
  )

(define rember-beyond-first
  (λ(a)
    (let/cc esc
      (letrec ((R
                  (λ(ls)
                    (cond
                      ((null? ls) '())
                      ((eq? (car ls) a) '())
                      (else (cons (car ls) (R (cdr ls))))
                      )
                    )
                )) R)
      )
    )
  )

(define rember-upto-last
  (λ(a)
    (λ(ls)
      (let/cc esc
        (letrec ((R
                    (λ(remaining)
                      (cond
                        ((null? remaining) '())
                        ((eq? (car remaining) a) (esc (R (cdr remaining))))
                        (else (cons (car remaining) (R (cdr remaining))))
                        )
                      )
                  )) (R ls))
        )
      )
    )
  )

;;(trace rember-upto-last)
(define leftmost
  (λ(lst)
    (cond
      ((null? lst) '())
      ((atom? (car lst)) (car lst))
      (else
        (let ((lftmst (leftmost (car lst))))
          (cond
            ((atom? lftmst) lftmst)
            (else (leftmost (cdr lst)))
            )
          )
        )
      )
    )
  )

(trace leftmost)

(define eqlist?
  (λ(lhs rhs)
    (cond
      ((and (null? lhs) (null? rhs)) #t)
      ((or (null? lhs) (null? rhs)) #f)
      ((and (atom? (car lhs)) (atom? (car rhs))) (and (eq? (car lhs) (car rhs)) (eqlist? (cdr lhs) (cdr rhs))))
      ((and (not (atom? (car lhs))) (not (atom? (car rhs)))) (and (eqlist? (car lhs) (car rhs)) (eqlist? (cdr lhs) (cdr rhs))))
      (else #f)
      )
    )
  )

(define rember1-cc*
  (λ(a all)
    (letrec ((R
      (λ(oh lst)
        (cond
          ((null? lst) (oh 'no))
          ((atom? (car lst))
           (cond
             ((eq? a (car lst)) (cdr lst))
             (else (cons (car lst) (R oh (cdr lst))))
             )
           )
          (else 
            (let ((rembered-car (let/cc oh2 (R oh2 (car lst)))))
              (cond
                ((atom? rembered-car) (cons (car lst) (R oh (cdr lst))))
                (else (cons rembered-car (cdr lst)))
              )
            )
          )
        )
      ))) (let ((r (let/cc starthi (R starthi all))))
            (if (atom? r) all r)
          )
    )
  )
)

(define depth*
  (λ(lst)
    (cond
      ((null? lst) 1)
      ((atom? (car lst)) (depth* (cdr lst)))
      (else (max (add1 (depth* (car lst))) (depth* (cdr lst))))
    )
  )
)

(define max (λ(lhs rhs) (if (> lhs rhs) lhs rhs)))
(define leftmost-cc-rec
  (λ(all)
    (let/cc escape
      (letrec ((A 
        (λ(lst)
          (cond
            ((null? lst) '())
            ((atom? (car lst)) (escape (car lst)))
            (else
              (let ((lftmst (A (car lst))))
                (cond
                  ((atom? lftmst) (escape lftmst))
                  (else (A (cdr lst)))
                )
              )
            )
          )
        )
      )) (A all))
    )
  )
)

(define append
  (λ(a ls)
    (cond
      ((null? ls) (cons a '()))
      (else (cons (car ls) (append a (cdr ls))))
      )
    )
  )
