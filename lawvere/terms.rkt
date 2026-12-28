#lang racket

(struct variable (name) #:transparent)
(struct generator (name args)
  #:transparent
  )
(struct equation (lhs rhs) #:transparent)

;; Substitution.
(define (substitute-in t v s)
  (match (list t v)
    [(list (variable w) w)    s]
    [(list (variable w) v)    (variable w)]
    [(list (generator f a) v) (generator f (map (lambda (x) (substitute-in x v s)) a))]))

(substitute-in (generator 'f (list (variable 'x) (variable 'y))) 'x (generator 'h (list (variable 'z))))



