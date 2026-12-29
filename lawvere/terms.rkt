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

(define-syntax EQT
  (syntax-rules (=)
    [(_ x = y) (equation (EXPR x) (EXPR y))]))

(substitute-in (EXPR (f x y)) 'x (EXPR (h z)))


;; UNIFICATION.
(struct unifier (rewrites)
  #:transparent
  #:methods gen:custom-write
  [(define (write-proc x port mode)
     (fprintf port "#:unifier ~a"
              (format-unifier (unifier-rewrites x))))])

(define (format-unifier u)
  (format "{~a|}"
          (apply string-append
                 (map (match-lambda [(list v t) (format "| ~a => ~a " v t)]) u))))


;; Unification algorithm.
;; It is missing the infinitely recursive case.
(define (unify-equations equations)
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

(define (unify eq) (unify-equations (list eq)))

(define (apply-unifier u t)
  (define (go l t)
    (match l
      ['() t]
      [(cons (list v s) l) (go l (substitute-in t v s))]))
  (go (unifier-rewrites u) t))


(unifier
 (unify (EQT (m (m x y) z) = (m a (m b c)))))

(apply-unifier
 (unifier
  (unify (EQT (m (m x y) z) = (m a (m b c)))))
 (EXPR (m (m x y) z)))


(define (critical-pairs-between s t)
  (define (positions s t)
    (match t
      [(variable x)    '()]
      [(generator f a) (cons (list s t) (apply append (map (lambda (x) (positions s x)) a)))]))
  
  (map (match-lambda ((list a b) (unifier (unify (equation a b))))) (positions s t)))

(critical-pairs-between (EXPR (m (m x y) z)) (EXPR (m a (m b c))))

(struct rewriting-rule (source target)
  #:transparent
  #:methods gen:custom-write
  [(define (write-proc x port mode)
     (fprintf port "#:rule [~a => ~a]"
              (rewriting-rule-source x)
              (rewriting-rule-target x)))])

(define-syntax RULE
  (syntax-rules (=>)
    [(_ x => y) (rewriting-rule (EXPR x) (EXPR y))]))


(RULE (m (m x y) z) => (m x (m y z)))
(RULE (m x x) => (m x y))


