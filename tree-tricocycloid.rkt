#lang racket

(require do/tree-coinductive)


(define (map-leaves f t)
  (case-tree t
     [def-tree (see-val t)
       (map-leaves f (see-left t))
       (map-leaves f (see-right t))]
     [def-leaf (f (see-leaf t))]))

(define (map-nodes f t)
  (case-tree t
     [def-tree (f (see-val t))
       (map-nodes f (see-left t))
       (map-nodes f (see-right t))]
     [def-leaf (see-leaf t)]))

(define (finite-tree n)
  (if (zero? n)
      (def-leaf 0)
      (def-tree 1 (finite-tree (- n 1)) (finite-tree (- n 1)))))


(define (toList t)
  (define (go ts)
    (match ts
      ['()         '()]
      [(cons t ls)
       (case-tree t
                  [cons (see-val t)
                        (go (append ls (list (see-left t)) (list (see-right t))))]
                  [cons (see-leaf t) (go ls)])]))
  (go (list t)))

(define (tree-bind f t)
  (case-tree t
     [def-tree (see-val t)
       (tree-bind f (see-left t))
       (tree-bind f (see-right t))]
     [f t]))

(define (tree-return x)
  (def-leaf x))

(define (tree-map f t)
  (map-leaves f t))


(require do/monad)

(monad tree-return
       tree-bind
       tree-map)

(for ([i (in-naturals 1)])
  (printf "\rProgress: ~a%" i)
  (flush-output)
  (sleep 0.05))
