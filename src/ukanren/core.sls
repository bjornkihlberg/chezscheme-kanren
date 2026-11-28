#!chezscheme

(library (chezscheme-kanren v1 ukanren core)
  (export empty-state
          state?
          state-substitutions

          make-var
          var?
          var-id

          walk
          unify)

  (import (chezscheme))

  (define-record-type state
    [fields substitutions]
    [protocol (lambda (new)
                (lambda (substitutions)
                  (meta-cond [(= (debug-level) 3)
                                (assert (list? substitutions))
                                (for-each
                                  (lambda (substitution)
                                    (assert (pair? substitution))
                                    (assert (var? (car substitution))))
                                  substitutions)])
                  (new substitutions)))])

  (define (extend-state x y state)
    (meta-cond [(= (debug-level) 3)
                  (assert (state? state))
                  (assert (var? x))
                  (assert (not (equal? x y)))
                  (assert (not (assoc x (state-substitutions state))))])
    (make-state (cons (cons x y) (state-substitutions state))))

  (define empty-state (make-state '()))

  (define-record-type var
    [fields id])

  (define (default-walk-extension e #:walk) e)

  (define walk
    (case-lambda
      [(e state) (walk e state default-walk-extension)]
      [(e state ext)
        (meta-cond [(zero? (optimize-level))
                      (unless (state? state)
                        (assertion-violationf
                          'walk
                          "expected (state? state) but got ~s"
                          state))
                      (unless (procedure? ext)
                        (assertion-violationf
                          'walk
                          "expected (procedure? ext) but got ~s"
                          ext))
                      (unless (logbit? 2 (procedure-arity-mask ext))
                        (assertion-violation
                          'walk
                          "expected (logbit? 2 (procedure-arity-mask ext))"))])
        (let loop ([e e])
          (cond [(pair? e) (cons (loop (car e)) (loop (cdr e)))]
                [(vector? e) (vector-map loop e)]
                [(and (var? e) (assoc e (state-substitutions state))) => (lambda (x/y) (loop (cdr x/y)))]
                [else (ext e loop)]))]))

  (define (default-unify-extension x y state #:unify) (and (equal? x y) state))

  (define unify
    (case-lambda
      [(x y state) (unify x y state default-unify-extension)]
      [(x y state ext)
        (meta-cond [(zero? (optimize-level))
                      (unless (state? state)
                        (assertion-violationf
                          'unify
                          "expected (state? state) but got ~s"
                          state))
                      (unless (procedure? ext)
                        (assertion-violationf
                          'unify
                          "expected (procedure? ext) but got ~s"
                          ext))
                      (unless (logbit? 4 (procedure-arity-mask ext))
                        (assertion-violation
                          'unify
                          "expected (logbit? 4 (procedure-arity-mask ext))"))])
        (let ([x (walk x state)]
              [y (walk y state)])
          (cond [(and (var? x) (var? y) (equal? x y)) state]
                [(var? x) (extend-state x y state)]
                [(var? y) (extend-state y x state)]
                [(and (pair? x) (pair? y))
                  (let ([state (unify (car x) (car y) state)])
                    (and state (unify (cdr x) (cdr y) state)))]
                [else (ext x y state unify)]))]))

  (record-type-equal-procedure (record-type-descriptor var)
    (lambda (a b e?) (e? (var-id a) (var-id b))))

  (record-type-hash-procedure (record-type-descriptor var)
    (lambda (r hash) (hash (var-id r)))))
