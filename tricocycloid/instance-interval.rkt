#lang racket

(require do/tricocycloid/tricocycloid)
(require rackunit)

;; Define the rational open interval tricocycloid.
(define (i• p q) (* p q))
(define (i◦ p q) (/ (* p (- 1 q)) (- 1 (* p q))))
(define (i∗ p)   (- 1 p))
(define interval (tricocycloid i• i◦ i∗))

;; Testing the tricocycloid axioms.
(define (test trico p q r)
  (define (• p q) ((tricocycloid-• trico) p q))
  (define (◦ p q) ((tricocycloid-◦ trico) p q))
  (define (∗ p)   ((tricocycloid-∗ trico) p))
  (check-equal?  (• (• p q) r)              (• p (• q r)))
  (check-equal?  (• (◦ p (• q r)) (◦ q r))  (◦ (• p q) r))
  (check-equal?  (◦ (◦ p (• q r)) (◦ q r))  (◦ p q))
  (check-equal?  (∗ (∗ p))                  p)
  (check-equal?  (• (∗ (• p q)) (◦ p q))    (• p (∗ q)))
  (check-equal?  (◦ (∗ (• p q)) (◦ p q))    (∗ (◦ p (∗ q)))))

(define (test-comm trico p q r)
  (define (• p q) ((tricocycloid-• trico) p q))
  (define (◦ p q) ((tricocycloid-◦ trico) p q))
  (define (∗ p)   ((tricocycloid-∗ trico) p))
  (test trico p q r)
  (check-equal? (• p q) (• q p))
  (check-equal? (• (∗ (◦ p q)) (∗ q)) (• (∗ (◦ q p)) (∗ p)))
  (check-equal? (◦ (∗ (◦ p q)) (∗ q)) (∗ (◦ (∗ (◦ q p)) (∗ p)))))


(provide interval)
