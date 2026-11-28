#!chezscheme

(library (chezscheme-kanren v1 ukanren strict)
  (export ==
          conde
          fresh
          run*
          success
          failure)

  (import (chezscheme)
          (chezscheme-kanren v1 ukanren core))

  (define (== x y)
    (lambda (state)
      (meta-cond [(zero? (optimize-level))
                    (unless (state? state)
                      (assertion-violationf
                        '==
                        "expected (state? state) but got ~s"
                        state))])
      (cond [(unify x y state) => list]
            [else '()])))

  (define disj
    (case-lambda
      [(x) x]
      [xs (lambda (s) (apply append (map (lambda (x) (x s)) xs)))]))

  (define conj
    (case-lambda
      [(x) x]
      [(x y) (lambda (s) (apply append (map y (x s))))]
      [(x . xs) (conj x (apply conj xs))]))

  (define-syntax conde
    (syntax-rules ()
      [(_ (g0 g0* ...) (g* g** ...) ...)
        (disj (conj g0 g0* ...)
              (conj g* g** ...) ...)]))

  (define-syntax (with-vars code)
    (syntax-case code ()
      [(_ (x x* ...) body)
        #`(let (#,@(map
                    (lambda (id)
                      (if (identifier? id)
                          #`[#,id (make-var '#,(datum->syntax id (gensym (symbol->string (syntax->datum id)))))]
                          (syntax-error id "expected identifier but got")))
                    #'(x x* ...)))
            body)]))

  (define-syntax fresh
    (syntax-rules ()
      [(_ (x x* ...) body body* ...)
        (with-vars (x x* ...)
          (conj body body* ...))]))

  (define-syntax run*
    (syntax-rules ()
      [(_ q computation)
        (with-vars (q)
          (map
            (lambda (s) (walk q s))
            (computation empty-state)))]))

  (define (success s) (list s))

  (define (failure s) '()))
