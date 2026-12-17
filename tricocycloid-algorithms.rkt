#lang racket

(require do/tricocycloid/tricocycloid)
(require do/tricocycloid/rotations)
(require do/tricocycloid/instance-interval)

(provide-rotations interval)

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




;; Display and struct.
(struct Tristribution (tristribution)
  #:transparent
  #:methods gen:custom-write
  [(define (write-proc x port mode)
     (fprintf port (tristribution->string (weights-list (Tristribution-tristribution x)))))])

(define (wrap x)   (Tristribution x))
(define (unwrap x) (Tristribution-tristribution x))

(define (list->string xs)
  (apply format (string-join (make-list (length xs) "~a") "") xs))

(define (term->string x v)
      (format "~a[~a]" v (list->string x)))

(define (tristribution->string xs)
  (define/match (go xs)
    [('()) ""]
    [((cons (list x v) xs))
     (string-append " + " (term->string x v) (go xs))])
  (match xs ['() "⊥"] [(cons (list x v) xs)
                       (string-append (term->string x v) (go xs))]))


(wrap (a⊕ 1/2 (a⊕ 1/3 (al '(x)) (al '(y))) (al '(x))))


(define (tri-return x) (al x))
(define (tri-bind xs f)
  (match xs
    [(al x)     (f x)]
    [(a⊕ p a b) (a⊕ p (tri-bind a f) (tri-bind b f))]))
(define (tri-map xs f)
  (match xs
    [(al x)     (al (f x))]
    [(a⊕ p a b) (a⊕ p (tri-map a f) (tri-map b f))]))


(require do/monad)

(define Dist
  (monad
   (lambda (x)    (wrap (tri-return x)))
   (lambda (xs f) (wrap (tri-bind (unwrap xs) (lambda (x) (unwrap (f x))))))
   (lambda (f xs) (wrap (tri-map (unwrap xs) f)))))


(require do/notation/leftDo)

(define uniformDoor
  (wrap (a⊕ 2/3 (a⊕ 1/2 (al '(L)) (al '(M))) (al '(R)))))

(define (host car choice)
  (match (cons car choice)
    [(cons 'L 'L)  (wrap (a⊕ 1/2 (al '(M)) (al '(R))))]
    [(cons 'L 'M)  (wrap (al '(R)))]
    [(cons 'L 'R)  (wrap (al '(L)))]
    [(cons 'M 'L)  (wrap (al '(R)))]
    [(cons 'M 'M)  (wrap (a⊕ 1/2 (al '(L)) (al '(R))))]
    [(cons 'M 'R)  (wrap (al '(L)))]
    [(cons 'R 'L)  (wrap (al '(M)))]
    [(cons 'R 'M)  (wrap (al '(L)))]
    [(cons 'R 'R)  (wrap (a⊕ 1/2 (al '(L)) (al '(M))))]))

(do Dist
    (x) <- uniformDoor
    (c) <- (host 'L x)
    return (c))


(provide weights-list)
