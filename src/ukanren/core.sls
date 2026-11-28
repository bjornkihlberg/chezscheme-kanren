#!chezscheme

(library (chezscheme-kanren v1 ukanren core)
  (export make-var
          var?
          var-id)

  (import (chezscheme))

  (define-record-type var
    [fields id])

  (record-type-equal-procedure (record-type-descriptor var)
    (lambda (a b e?) (e? (var-id a) (var-id b))))

  (record-type-hash-procedure (record-type-descriptor var)
    (lambda (r hash) (hash (var-id r)))))
