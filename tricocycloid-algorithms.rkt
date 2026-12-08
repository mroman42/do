#lang racket

(require do/tricocycloid)

(define (• p q) ((tricocycloid-• interval) p q))
(define (◦ p q) ((tricocycloid-◦ interval) p q))
(define (∗ p)   ((tricocycloid-∗ interval) p))


;; BASIC MOVEMENTS.
(define (turnRight e)
  (match e
    [(al x)               (al x)]
    [(a⊕ p (al x) y)      (a⊕ p (al x) y)]
    [(a⊕ p (a⊕ q x y) z)  (a⊕ (• p q) x (a⊕ (◦ p q) y z))]))

(define (turnLeft e)
  (match e
    [(al x)               (al x)]
    [(a⊕ p x (al y))      (a⊕ p x (al y))]
    [(a⊕ p x (a⊕ q y z))  (a⊕ (∗ (• (∗ p) (∗ q))) (a⊕ (∗ (◦ (∗ p) (∗ q))) x y) z)]))

(define (turnSwap e)
  (match e
    [(al x)          (al x)]
    [(a⊕ p x y)      (a⊕ (∗ p) y x)]))

(define (turnCollapse e)
  (match e
    [(al x)               (al x)]
    [(a⊕ p (al x) (al x)) (al x)]
    [e                         e]))

(define (onTheLeft f)
  (lambda (e)
    (match e
      [(al x)     (al x)]
      [(a⊕ p x y) (a⊕ p (f x) y)])))

(define (onTheRight f)
   (lambda (e)
     (match e
       [(al x)     (al x)]
       [(a⊕ p x y) (a⊕ p x (f y))])))


;; ASSOCIATING.
(define (rightAssoc e)
  (match e
    [(al x)                      ((compose)                         e)]
    [(a⊕ p (al x) y)             ((compose (onTheRight rightAssoc)) e)]
    [(a⊕ p (a⊕ p2 x1 x2) y)      ((compose rightAssoc turnRight)    e)]))

(rightAssoc (a⊕ 1/2 (a⊕ 1/3 (al 'x) (al 'y)) (al 'x)))

