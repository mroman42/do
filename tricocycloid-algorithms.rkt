#lang racket

(require do/tricocycloid)
(require do/tricocycloid-rotations)

;; (define (• p q) ((tricocycloid-• interval) p q))
;; (define (◦ p q) ((tricocycloid-◦ interval) p q))
;; (define (∗ p)   ((tricocycloid-∗ interval) p))


;; ASSOCIATING.
(define (rightAssoc e)
  ((match e
     [(al x)                      (compose)]
     [(a⊕ p (al x) y)             (compose (onTheRight rightAssoc))]
     [(a⊕ p (a⊕ p2 x1 x2) y)      (compose rightAssoc turnRight)])
   e))

(define (leftAssoc e)
  ((match e
     [(al x)                      (compose)]
     [(a⊕ p x (al y))             (compose (onTheLeft leftAssoc))]
     [(a⊕ p x (a⊕ p2 y1 y2))      (compose leftAssoc turnLeft)])
   e))

(leftAssoc (rightAssoc (a⊕ 1/2 (a⊕ 1/3 (al 'x) (al 'y)) (al 'x))))

(define (bring x e)
  (match e
    ;; Nothing to do in this case.
    [(al y)        e]
    ;; Understand by cases.
    [(a⊕ p e1 e2) (bringTwoBranches x p e1 e2)]))

(define (bringTwoBranches x p e1 e2)
  (let* ([a1 (bring x e1)]
         [a2 (bring x e2)]
         [a  (a⊕ p a1 a2)])

    ((match (list x a1 a2)

      ;; 1. Whole and whole: collapse.
      [(list x (al x) (al x))
       (compose turnCollapse)]

      ;; 2. Whole and expression: merge.
      [(list x (al x) (a⊕ p (al x) e))
       (compose (onTheLeft turnCollapse) turnLeft)]

      ;; 3. Whole and nothing: do nothing.
      [(list x (al x) e)
       (compose)]
      
      ;; 4. Expression and whole: merge.
      [(list x (a⊕ p1 (al x) e1) (al x))
       (compose (onTheLeft turnCollapse) turnLeft (onTheRight turnSwap) turnRight)]

      ;; 5. Expression and expression: good luck.
      [(list x (a⊕ p1 (al x) e1) (a⊕ p2 (al x) e2))
       (compose 
        (onTheLeft turnCollapse)
        turnLeft
        (onTheRight turnRight) 
        (onTheRight (onTheLeft turnSwap))
        (onTheRight turnLeft)
        turnRight)]

      ;; 6. Expression and nothing: associate.
      [(list x (a⊕ p1 (al x) e1) e2)
       (compose turnRight)]

      ;; 7. Nothing and whole: swap.
      [(list x e (al x))
       (compose turnSwap)]
      
      ;; 8. Nothing and expression: merge and swap.
      [(list x e1 (a⊕ p1 (al x) e2))
       (compose turnRight (onTheLeft turnSwap) turnLeft)]

      ;; 9. Nothing and nothing: stay.
      [(list x e1 e2)
       (compose)]
      
      ) a)))

(define (weightOf x e)
  (match (list x (bring x e))
    [(list x (al x))       'top]
    [(list x (a⊕ p e1 e2)) p]
    [(list x e)            'bot]))


(define (variable-list e)
  (match e
    [(al x)       (list x)]
    [(a⊕ p e1 e2) (append (variable-list e1) (variable-list e2))]))

(define (variable-set e)
  (remove-duplicates (variable-list e)))

(define (weights-list e)
  (map (lambda (x) (list x (weightOf x e))) (variable-set e)))
