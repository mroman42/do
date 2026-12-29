#lang racket

(struct variable (name)
  #:transparent
  #:methods gen:custom-write
  [(define (write-proc x port mode)
     (fprintf port "~a" (variable-name x)))])

(define (display-list a)
  (match a
    ['() ""]
    [(cons x '()) (format "~a" x)]
    [(cons x a) (format "~a ~a" x (display-list a))]))

(struct generator (name args)
  #:transparent
  #:methods gen:custom-write
  [(define (write-proc x port mode)
     (fprintf port "(~a ~a)" (generator-name x) (display-list (generator-args x))))])

(struct equation (lhs rhs) #:transparent)

;; Substitution.
(define (substitute-in t v s)
  (match (list t v)
    [(list (variable w) w)    s]
    [(list (variable w) v)    (variable w)]
    [(list (generator f a) v) (generator f (map (lambda (x) (substitute-in x v s)) a))]))

(define (substitute-in-eq e v s)
  (equation (substitute-in (equation-lhs e) v s) (substitute-in (equation-rhs e) v s)))
  


(define-syntax EXPR
  (syntax-rules ()
    [(_ (f args ...)) (generator (syntax->datum (syntax f)) (EXPRLIST args ...))]
    [(_ x)            (variable (syntax->datum (syntax x)))]
    ))

(define-syntax EXPRLIST
  (syntax-rules ()
    [(_) (list)]
    [(_ x) (list (EXPR x))]
    [(_ x y ...) (cons (EXPR x) (EXPRLIST y ...))]))

(substitute-in (EXPR (f x y)) 'x (EXPR (h z)))


;; Unification algorithm.
(define (unify equations)
  (match equations
    
    ;; Error: empty equations.
    ['()  (error "Equations should not be empty!")]

    ;; Final case: vacuous equation, return MGU.
    [(cons (equation x x) '())
     x]

    ;; Trivial equation case: continue.
    [(cons (equation x x) eqs) (unify eqs)]
    
    ;; Decomposition case: remove outer structure.
    [(cons (equation (generator f a) (generator f b)) eqs)
     (unify (append (map equation a b) equations))]
    ;; Decomposition case: fail.
    [(cons (equation (generator f a) (generator g b)) eqs)
     '()]

    ;; Elimination case: unification.
    [(cons (equation (variable x) t) eqs)
     (unify (map (lambda (e) (substitute-in-eq e x t)) equations))]
    [(cons (equation t (variable x)) eqs)
     (unify (map (lambda (e) (substitute-in-eq e x t)) equations))]
    ))

(define (unifier equations)
  (define (go acc equations)
    (match equations
    
      ;; Empty equations: return
      ['()  acc]

      ;; Trivial equation case: continue.
      [(cons (equation x x) eqs) (go acc eqs)]

      ;; Decomposition case: remove outer structure.
      [(cons (equation (generator f a) (generator f b)) eqs)
       (go acc (append (map equation a b) eqs))]
      ;; Decomposition case: fail.
      [(cons (equation (generator f a) (generator g b)) eqs)
       #f]

      ;; Elimination case: unification.
      [(cons (equation (variable x) t) eqs)
       (go (cons (list x t) acc) (map (lambda (e) (substitute-in-eq e x t)) equations))]
      [(cons (equation t (variable x)) eqs)
       (go (cons (list x t) acc) (map (lambda (e) (substitute-in-eq e x t)) equations))]
      ))

    (go '() equations))

(define (display-unifier u)
  (display (apply string-append (map (match-lambda [(list v t) (format "~a -> ~a\n" v t)]) u))))

(display-unifier 
 (unifier (list (equation (EXPR (f (f x y) z)) (EXPR (f a (f b c)))))))


(define (critical-pairs-between s t)
  (define (positions s t)
    (match t
      [(variable x)    '()]
      [(generator f a) (cons (list s t) (apply append (map (lambda (x) (positions s x)) a)))]))
  
  (map (match-lambda ((list a b) (unify (list (equation a b))))) (positions s t)))
