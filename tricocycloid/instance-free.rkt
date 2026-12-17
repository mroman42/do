#lang racket

(require do/tricocycloid/tricocycloid)

;; Free tricocycloids
(struct f• (p q) #:transparent)
(struct f◦ (p q) #:transparent)
(struct f∗ (p)   #:transparent)

(define (fdraw p)
  (match p
    [(f• p q) (format "(~a • ~a)" (fdraw p) (fdraw q))]
    [(f◦ p q) (format "(~a ◦ ~a)" (fdraw p) (fdraw q))]
    [(f∗ p)   (format "∗~a" (fdraw p))]
    [x        (format "~a" x)]))

(struct ft (p)
  #:transparent
  #:methods gen:custom-write
  [(define (write-proc x port mode)
     (fprintf port "~a" (fdraw (ft-p x))))])

(define • (match-lambda** [((ft p) (ft q)) (ft (f• p q))]))
(define ◦ (match-lambda** [((ft p) (ft q)) (ft (f◦ p q))]))
(define ∗ (match-lambda** [((ft p))        (ft (f∗ p))]))
(define free-tricocycloid (tricocycloid • ◦ ∗))
