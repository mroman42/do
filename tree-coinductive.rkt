#lang racket

(struct cotree (val left right) #:transparent)
(struct coleaf (val) #:transparent)

(define (see-left t)  (force (cotree-left t)))
(define (see-right t) (force (cotree-right t)))
(define (see-val t)   (cotree-val t))
(define (see-leaf l)  (coleaf-val l))

(define-syntax-rule
  (def-tree n l r)
  (cotree n (lazy l) (lazy r)))

(define-syntax-rule
  (def-leaf n)
  (coleaf n))

(define-syntax-rule
  (case-tree t a b)
  (match t
    [(cotree _ _ _) a]
    [(coleaf _)     b]))


(provide see-left)
(provide see-right)
(provide see-val)
(provide see-leaf)
(provide def-leaf)
(provide def-tree)
(provide case-tree)


;; Examples: finite and infinite trees.
(define (infinite-tree n)
  (def-tree n
    (infinite-tree (* 2 n))
    (infinite-tree (+ (* 2 n) 1))))

(define (finite-tree n)
  (if (equal? n 0)
      (def-leaf 0)
      (def-tree 1 (finite-tree (- n 1)) (finite-tree (- n 1)))))


