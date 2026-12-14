#lang plai-typed
(require "ps4-ast.rkt")

(define (parse-field (s : s-expression)) : (symbol * Expr)
  (let ([parts (s-exp->list s)])
    (pair (s-exp->symbol (first parts)) (parse (second parts)))))

(define (parse-method (s : s-expression)) : MethodDecl
  (let ([parts (s-exp->list s)])
    (method-decl (s-exp->symbol (first parts))
                 (map s-exp->symbol (s-exp->list (second parts)))
                 (parse (third parts)))))

(define (parse (s : s-expression)) : Expr
  (cond
    [(s-exp-number? s) (numC (s-exp->number s))]
    [(s-exp-boolean? s) (boolC (s-exp->boolean s))]
    [(s-exp-symbol? s) (idC (s-exp->symbol s))]
    [(s-exp-list? s)
     (let ([forms (s-exp->list s)])
       (cond
         [(empty? forms) (error 'parse "Expected a nonempty expression")]
         [(s-exp-symbol? (first forms))
          (case (s-exp->symbol (first forms))
            [(+) (plusC (parse (second forms)) (parse (third forms)))]
            [(*) (timesC (parse (second forms)) (parse (third forms)))]
            [(equal?) (equal?C (parse (second forms)) (parse (third forms)))]
            [(if) (ifC (parse (second forms)) (parse (third forms))
                       (parse (fourth forms)))]
            [(let) (letC (s-exp->symbol (second forms)) (parse (third forms))
                         (parse (fourth forms)))]
            [(lambda) (lambdaC (s-exp->symbol (second forms))
                               (parse (third forms)))]
            [(begin) (beginC (map parse (rest forms)))]
            [(object)
             (objectC (none)
                      (map parse-field (s-exp->list (second forms)))
                      (map parse-method (s-exp->list (third forms))))]
            [(object-del)
             (objectC (some (parse (second forms)))
                      (map parse-field (s-exp->list (third forms)))
                      (map parse-method (s-exp->list (fourth forms))))]
            [(msg) (msgC (parse (second forms))
                          (s-exp->symbol (third forms))
                          (map parse (rest (rest (rest forms)))))]
            [(get-field) (get-fieldC (s-exp->symbol (second forms)))]
            [(set-field!) (set-field!C (s-exp->symbol (second forms))
                                       (parse (third forms)))]
            [else (parse-application forms)])]
         [else (parse-application forms)]))]
    [else (error 'parse "Unsupported expression")]))

(define (parse-application (forms : (listof s-expression))) : Expr
  (if (= (length forms) 2)
      (appC (parse (first forms)) (parse (second forms)))
      (error 'parse "A function application needs one argument")))

(define-type-alias Location number)

(define-type Binding
  [bind (name : symbol) (val : Value)])
(define-type-alias Env (listof Binding))

(define-type FieldBinding
  [field-bind (name : symbol) (loc : Location)])
(define-type-alias FieldEnv (listof FieldBinding))

(define-type Value
  [numV (n : number)]
  [boolV (b : boolean)]
  [closV (env : Env) (fields : FieldEnv) (x : symbol) (body : Expr)]
  [objectV (delegate : (optionof Value)) (fields : FieldEnv)
           (methods : (listof MethodDecl)) (env : Env)])

(define-type Storage
  [cell (loc : Location) (val : Value)])
(define-type-alias Store (listof Storage))

(define-type Result
  [res (v : Value) (s : Store)])
(define-type ValuesResult
  [values-res (vs : (listof Value)) (s : Store)])
(define-type FieldsResult
  [fields-res (fields : FieldEnv) (s : Store)])

(define (lookup (x : symbol) (env : Env)) : Value
  (cond
    [(empty? env) (error 'lookup "No binding found")]
    [(equal? x (bind-name (first env))) (bind-val (first env))]
    [else (lookup x (rest env))]))

(define (field-location (name : symbol) (fields : FieldEnv)) : Location
  (cond
    [(empty? fields) (error 'field-location "No field found")]
    [(equal? name (field-bind-name (first fields)))
     (field-bind-loc (first fields))]
    [else (field-location name (rest fields))]))

(define (fetch (loc : Location) (sto : Store)) : Value
  (cond
    [(empty? sto) (error 'fetch "No location found")]
    [(= loc (cell-loc (first sto))) (cell-val (first sto))]
    [else (fetch loc (rest sto))]))

(define (eval-fields (env : Env) (fields : FieldEnv) (sto : Store)
                      (defs : (listof (symbol * Expr)))) : FieldsResult
  (if (empty? defs)
      (fields-res empty sto)
      (let* ([definition (first defs)]
             [initial (eval-env env fields sto (snd definition))]
             [loc (length (res-s initial))]
             [remaining
              (eval-fields env fields
                           (cons (cell loc (res-v initial)) (res-s initial))
                           (rest defs))])
        (fields-res (cons (field-bind (fst definition) loc)
                          (fields-res-fields remaining))
                    (fields-res-s remaining)))))

(define (eval-args (env : Env) (fields : FieldEnv) (sto : Store)
                    (es : (listof Expr))) : ValuesResult
  (if (empty? es)
      (values-res empty sto)
      (let* ([item (eval-env env fields sto (first es))]
             [remaining (eval-args env fields (res-s item) (rest es))])
        (values-res (cons (res-v item) (values-res-vs remaining))
                    (values-res-s remaining)))))

(define (eval-begin (env : Env) (fields : FieldEnv) (sto : Store)
                     (es : (listof Expr))) : Result
  (cond
    [(empty? es) (error 'begin "Expected at least one expression")]
    [(empty? (rest es)) (eval-env env fields sto (first es))]
    [else
     (let ([item (eval-env env fields sto (first es))])
       (eval-begin env fields (res-s item) (rest es)))]))

(define (bind-args (names : (listof symbol)) (vs : (listof Value))
                    (env : Env)) : Env
  (cond
    [(and (empty? names) (empty? vs)) env]
    [(or (empty? names) (empty? vs)) (error 'msg "Wrong number of arguments")]
    [else (cons (bind (first names) (first vs))
                (bind-args (rest names) (rest vs) env))]))

(define (find-method (name : symbol) (methods : (listof MethodDecl)))
  : (optionof MethodDecl)
  (cond
    [(empty? methods) (none)]
    [(equal? name (method-decl-name (first methods))) (some (first methods))]
    [else (find-method name (rest methods))]))

(define (invoke (owner : Value) (receiver : Value) (name : symbol)
                 (args : (listof Value)) (sto : Store)) : Result
  (type-case (optionof MethodDecl) (find-method name (objectV-methods owner))
    [some (method)
     (eval-env (bind-args (method-decl-args method) (cons receiver args)
                          (objectV-env owner))
               (objectV-fields owner) sto (method-decl-body method))]
    [none ()
     (type-case (optionof Value) (objectV-delegate owner)
       [some (parent) (invoke parent receiver name args sto)]
       [none () (error 'msg "No method found")])]))

(define (make-object (env : Env) (fields : FieldEnv) (sto : Store)
                      (parent : (optionof Value))
                      (defs : (listof (symbol * Expr)))
                      (methods : (listof MethodDecl))) : Result
  (let ([initial (eval-fields env fields sto defs)])
    (res (objectV parent (fields-res-fields initial) methods env)
         (fields-res-s initial))))

(define (to-base (v : Value)) : BaseValue
  (type-case Value v
    [numV (n) (numBV n)]
    [boolV (b) (boolBV b)]
    [else (error 'eval-base "Expected a base value")]))

(define (eval-env (env : Env) (fields : FieldEnv) (sto : Store)
                   (e : Expr)) : Result
  (type-case Expr e
    [numC (n) (res (numV n) sto)]
    [boolC (b) (res (boolV b) sto)]
    [idC (x) (res (lookup x env) sto)]
    [lambdaC (x body) (res (closV env fields x body) sto)]
    [plusC (e1 e2)
     (let* ([left (eval-env env fields sto e1)]
            [right (eval-env env fields (res-s left) e2)])
       (res (numV (+ (numV-n (res-v left)) (numV-n (res-v right))))
            (res-s right)))]
    [timesC (e1 e2)
     (let* ([left (eval-env env fields sto e1)]
            [right (eval-env env fields (res-s left) e2)])
       (res (numV (* (numV-n (res-v left)) (numV-n (res-v right))))
            (res-s right)))]
    [equal?C (e1 e2)
     (let* ([left (eval-env env fields sto e1)]
            [right (eval-env env fields (res-s left) e2)])
       (res (boolV (equal? (to-base (res-v left)) (to-base (res-v right))))
            (res-s right)))]
    [ifC (guard e1 e2)
     (let ([test (eval-env env fields sto guard)])
       (eval-env env fields (res-s test)
                 (if (boolV-b (res-v test)) e1 e2)))]
    [letC (x e1 e2)
     (let ([item (eval-env env fields sto e1)])
       (eval-env (cons (bind x (res-v item)) env) fields (res-s item) e2))]
    [appC (e1 e2)
     (let* ([function (eval-env env fields sto e1)]
            [argument (eval-env env fields (res-s function) e2)]
            [closure (res-v function)])
       (eval-env (cons (bind (closV-x closure) (res-v argument))
                        (closV-env closure))
                 (closV-fields closure) (res-s argument) (closV-body closure)))]
    [beginC (es) (eval-begin env fields sto es)]
    [objectC (delegate defs methods)
     (type-case (optionof Expr) delegate
       [none () (make-object env fields sto (none) defs methods)]
       [some (parent-expr)
        (let ([parent (eval-env env fields sto parent-expr)])
          (make-object env fields (res-s parent) (some (res-v parent))
                       defs methods))])]
    [msgC (o method args)
     (let* ([target (eval-env env fields sto o)]
            [arguments (eval-args env fields (res-s target) args)])
       (invoke (res-v target) (res-v target) method
               (values-res-vs arguments) (values-res-s arguments)))]
    [get-fieldC (name) (res (fetch (field-location name fields) sto) sto)]
    [set-field!C (name e)
     (let ([item (eval-env env fields sto e)])
       (res (res-v item)
            (cons (cell (field-location name fields) (res-v item))
                  (res-s item))))]))

(define (eval-base (e : Expr)) : BaseValue
  (to-base (res-v (eval-env empty empty empty e))))

