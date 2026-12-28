#lang racket

(require do/tricocycloid/tricocycloid)

(struct U (x y a) #:transparent)

(define (U• u v)
  (match (list u v)
    [(list (U x1 y1 a1) (U x2 y2 a2))
     (U (* x1 x2) (* y1 y2) (+ (* x1 a2) (* a1 y2)))]))

()
