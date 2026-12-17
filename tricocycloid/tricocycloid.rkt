#lang racket


;; Symmetric tricocycloid over Set.
(struct tricocycloid (• ◦ ∗))

;; Free tricocycloid algebras
(define (adraw p)
  (match p
    [(al x)     (format "~a" x)]
    [(a⊕ p x y) (format "(~a ⊕{~a} ~a)" (adraw x) p (adraw y))]))

(struct al (a)
  #:transparent
  #:methods gen:custom-write
  [(define (write-proc x port mode)
     (fprintf port "~a" (al-a x)))])

(struct a⊕ (p x y)
  #:transparent
  #:methods gen:custom-write
  [(define (write-proc x port mode)
     (fprintf port "(~a ⊕{~a} ~a)" (a⊕-x x) (a⊕-p x) (a⊕-y x)))])


(provide (struct-out tricocycloid))
(provide (struct-out a⊕))
(provide (struct-out al))
