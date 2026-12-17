#lang racket

(require do/tricocycloid/tricocycloid)
(require (for-syntax racket/syntax syntax/parse))

;; Rotations of a tricocycloid tree, parameterized by the tricocycloid.

(define-syntax (provide-rotations stx)
  (syntax-parse stx
    [(_ H)
     #:with turnRight (datum->syntax stx 'turnRight)
     #:with turnLeft (datum->syntax stx 'turnLeft)
     #:with turnSwap (datum->syntax stx 'turnSwap)
     #:with turnCollapse (datum->syntax stx 'turnCollapse)
     #:with onTheLeft (datum->syntax stx 'onTheLeft)
     #:with onTheRight (datum->syntax stx 'onTheRight)
     
     #'(begin
         (define (• p q) ((tricocycloid-• H) p q))
         (define (◦ p q) ((tricocycloid-◦ H) p q))
         (define (∗ p)   ((tricocycloid-∗ H) p))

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


         (provide turnLeft)
         (provide turnRight)
         (provide turnSwap)
         (provide turnCollapse)
         (provide onTheLeft)
         (provide onTheRight)

         )
     ]))

(provide provide-rotations)

