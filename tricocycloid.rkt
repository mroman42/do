#lang racket

(require rackunit)

;; Symmetric tricocycloids over Sets.
(struct tricocycloid (• ◦ ∗))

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
  (check-equal? (◦ (∗ (◦ p q)) (∗ q)) (∗ (◦ (∗ (◦ q p)) (∗ p))))
  )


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







;; (define (leftAssoc trico e)
;;   (match trico [(tricocycloid • ◦ ∗)
;;      (match e
;;        [(al x)          (al x)]
;;        [(a⊕ p e (al y)) (a⊕ p (leftAssoc trico e) (al y))]
;;        [(a⊕ p e1 e2)    (leftAssoc trico (leftTurn trico (a⊕ p e1 e2)))])]))



;; ;; Rewriting the tricocycloid.
;; (define (appears? trico x e)
;;   (match trico [(tricocycloid • ◦ ∗)
;;                 (match (list x e)
;;                   [(list x (al x)) #t]
;;                   [(list x (al y)) #f]
;;                   [(a⊕ p e1 e2) (or (appears? x e2) (appears? x e1))])]))

;; (define (only? x e)
;;   (match (list x e)
;;     [(list x (al x)) #t]
;;     [(list x e1)     #f]))

;; (define (bringTwoBranches trico x p e1 e2)
;;   (let* ([a1 (bring trico x e1)]
;;          [a2 (bring trico x e2)]
;;          [a  (a⊕ p a1 a2)])
    
;;     (match (list x a1 a2)
      
;;       ;; 1. Whole and whole: collapse.
;;       [(list x (al x) (al x))
;;        (collapseTurn trico a)]
      
;;       ;; 2. Whole and nothing: stay.
;;       [(list x (al x) (al y))
;;        a]
      
;;       ;; 3. Whole and expression: merge.
;;       [(list x (al x) (a⊕ p1 (al x) e2))
;;        (onLeftBranch (collapseTurn trico) (leftTurn a))]

;;       ;; 4. Nothing and whole: swap.
;;       [(list x (al y) (al x))
;;        (swapTurn trico a)]
      
;;       ;; 5. Nothing and nothing: stay.
;;       [(list x (al y) (al z))
;;        a]

;;       ;; 6. Nothing and expression: merge and swap.
;;       [(list x (al y) (a⊕ p1 (al x) e2))
;;        (rightTurn (onLeftBranch swapTurn (leftTurn a)))]
      
;;       ;; 7. Expression and whole: merge.
;;       [(list x (a⊕ p1 (al x) e1) (al x))
;;        (onLeftBranch collapseTurn (leftTurn (onRightBranch swapTurn (rightTurn a))))]

;;       ;; 8. Expression and nothing: associate.
;;       [(list x (a⊕ p1 (al x) e1) (al y))
;;        (rightTurn a)]

;;       ;; 9. Expression and expression: good luck.
;;       [(list x (a⊕ p1 (al x) e1) (a⊕ p2 (al x) e2))
;;        (onLeftBranch collapseTurn
;;                      (leftTurn
;;                       (onRightBranch rightTurn 
;;                                      (onRightBranch (onLeftBranch swapTurn)
;;                                                     (onRightBranch leftTurn
;;                                                                    (rightTurn a))))))])))

;; (define (bring trico x e)
;;   (match e
;;     [(al y)                                        e]
;;     [(a⊕ p e1 e2) (bringTwoBranches trico x p e1 e2)]))

;; (bring interval 'b (a⊕ 1/3 (a⊕ 1/2 (al 'a) (al 'b)) (al 'c)))


(provide (struct-out tricocycloid))
(provide interval)
(provide (struct-out a⊕))
(provide (struct-out al))
