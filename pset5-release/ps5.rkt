#lang plai-typed
(require "ps5-ast.rkt")

(define (parse-ty (s : s-expression)) : Type
  (cond
    [(s-exp-symbol? s)
     (case (s-exp->symbol s)
       [(boolT) (boolT)]
       [(voidT) (voidT)]
       [(numT) (numT)])]
    [(s-exp-list? s)
     (let [(l (s-exp->list s))]
       (cond
         [(s-exp-symbol? (first l))
          (case (s-exp->symbol (first l))
            [(funT) (funT (parse-ty (second l)) (parse-ty (third l)))]
            [(pairT) (pairT (parse-ty (second l)) (parse-ty (third l)))]
            [(boxT) (boxT (parse-ty (second l)))]
            [(listT) (listT (parse-ty (second l)))]
            )]))]))

(define (parse (s : s-expression)) : Expr
  (cond
    [(s-exp-number? s) (numC (s-exp->number s))]
    [(s-exp-boolean? s) (boolC (s-exp->boolean s))]
    [(s-exp-symbol? s) (idC (s-exp->symbol s))]
    [(s-exp-list? s)
     (let [(l (s-exp->list s))]
       (cond
         [(s-exp-symbol? (first l))
          (case (s-exp->symbol (first l))
            [(+) (plusC (parse (second l)) (parse (third l)))]
            [(*) (timesC (parse (second l)) (parse (third l)))]
            [(pair) (pairC (parse (second l)) (parse (third l)))]
            [(equal?) (equal?C (parse (second l)) (parse (third l)))]
            [(cons) (consC (parse (second l)) (parse (third l)))]
            [(is-empty?) (is-empty?C (parse (second l)))]
            [(empty) (emptyC (parse-ty (second l)))]
            [(first) (firstC (parse (second l)))]
            [(rest) (restC (parse (second l)))]
            [(fst) (fstC (parse (second l)))]
            [(snd) (sndC (parse (second l)))]
            [(box) (boxC (parse (second l)))]
            [(unbox) (unboxC (parse (second l)))]
            [(set-box!) (set-box!C (parse (second l)) (parse (third l)))]
            [(lambda) (lambdaC (s-exp->symbol (second l)) (parse-ty (third l)) (parse (fourth l)))]
            [(rec) (recC (s-exp->symbol (second l)) (s-exp->symbol (third l)) (parse-ty (fourth l))
                         (parse-ty (list-ref l 4)) (parse (list-ref l 5)))]
            [(let) (letC (s-exp->symbol (second l)) (parse (third l)) (parse (fourth l)))]
            [(if) (ifC (parse (second l)) (parse (third l)) (parse (fourth l)))]
            [else (appC (parse (first l)) (parse (second l)))]
            )]
         [else (appC (parse (first l)) (parse (second l)))]
       ))]
    ))



(define-type (Binding 'a)
  [bind (name : symbol) (val : 'a)])

(define-type-alias TyEnv (listof (Binding Type)))
(define empty-env empty)
(define extend-env cons)

(define (lookup (x : symbol) (env : (listof (Binding 'a)))) : 'a
  (cond
    [(cons? env)
     (if (equal? (bind-name (first env)) x)
         (bind-val (first env))
         (lookup x (rest env)))]
    [else (error 'lookup "No binding found")]))


(define (check-type (actual : Type) (expected : Type)) : Type
  (if (equal? actual expected)
      actual
      (error 'tc-env (string-append (string-append "Expected " (to-string expected))
                                    (string-append ", got " (to-string actual))))))

(define (numeric-result (left : Type) (right : Type)) : Type
  (if (and (numT? left) (numT? right))
      (numT)
      (error 'tc-env "Expected two numbers")))

(define (tc-env (env : TyEnv) (e : Expr)) : Type
  (type-case Expr e
    [numC (n) (numT)]
    [voidC () (voidT)]
    [boolC (b) (boolT)]
    [idC (x) (lookup x env)]

    [pairC (left right) (pairT (tc-env env left) (tc-env env right))]
    [fstC (p)
      (type-case Type (tc-env env p)
        [pairT (left right) left]
        [else (error 'fst "Expected a pair")])]
    [sndC (p)
      (type-case Type (tc-env env p)
        [pairT (left right) right]
        [else (error 'snd "Expected a pair")])]

    [plusC (left right) (numeric-result (tc-env env left) (tc-env env right))]
    [timesC (left right) (numeric-result (tc-env env left) (tc-env env right))]
    [equal?C (left right)
      (begin
        (check-type (tc-env env right) (tc-env env left))
        (boolT))]
    [ifC (test then-expr else-expr)
      (begin
        (check-type (tc-env env test) (boolT))
        (check-type (tc-env env else-expr) (tc-env env then-expr)))]

    [letC (x rhs body)
      (tc-env (extend-env (bind x (tc-env env rhs)) env) body)]
    [lambdaC (x argT body)
      (funT argT (tc-env (extend-env (bind x argT) env) body))]
    [appC (fn arg)
      (type-case Type (tc-env env fn)
        [funT (argT retT)
          (begin
            (check-type (tc-env env arg) argT)
            retT)]
        [else (error 'app "Expected a function")])]
    [recC (f x argT retT body)
      (let* ([signature (funT argT retT)]
             [fn-env (extend-env (bind f signature) env)]
             [body-env (extend-env (bind x argT) fn-env)])
        (begin
          (check-type (tc-env body-env body) retT)
          signature))]

    [emptyC (t) (listT t)]
    [consC (head tail)
      (check-type (tc-env env tail) (listT (tc-env env head)))]
    [firstC (xs)
      (type-case Type (tc-env env xs)
        [listT (t) t]
        [else (error 'first "Expected a list")])]
    [restC (xs)
      (type-case Type (tc-env env xs)
        [listT (t) (listT t)]
        [else (error 'rest "Expected a list")])]
    [is-empty?C (xs)
      (if (listT? (tc-env env xs))
          (boolT)
          (error 'is-empty? "Expected a list"))]

    [boxC (value) (boxT (tc-env env value))]
    [unboxC (b)
      (type-case Type (tc-env env b)
        [boxT (t) t]
        [else (error 'unbox "Expected a box")])]
    [set-box!C (b value)
      (begin
        (check-type (tc-env env b) (boxT (tc-env env value)))
        (voidT))]))

(define (tc (e : Expr))
  (tc-env empty-env e))

