#lang racket

;; the module implements the parsing of a s-expression into an abstract syntax tree

(provide (contract-out
          ;; parses a s-expression into a program
          [parse (-> any/c @program?)]))

(require "ast.rkt")

;; parse-sexp : sexp -> (let | primitive | integer | variable)
(define (parse-sexp sexp)
  (match sexp
    [`(let ((,(? symbol? x) ,rhs)) ,body)
     (@let x (parse-sexp rhs) (parse-sexp body))]
    [`(,operator ,operands ...)
     (@primitive operator (map parse-sexp operands))]
    [(? symbol? x)
     (@variable x)]
    [(? integer? n)
     (@integer n)]))

;; parse : sexp -> @program
(define (parse sexp)
  (define ast (parse-sexp sexp))
  (@program empty ast))

(module+ test
  (require rackunit)

  (test-case "A list starting with + and two operands parses into a @primitive node"
             (check-equal? (parse-sexp '(+ 23 10)) (@primitive '+ (list (@integer 23)
                                                                   (@integer 10)))))

  (test-case "A symbol parses into a @variable node"
             (check-equal? (parse-sexp 'x) (@variable 'x)))

  (test-case "An integer parses into a @integer node"
             (check-equal? (parse-sexp 23) (@integer 23)))

  (test-case "A syntactically correct let s-expression parses into a @let node"
             (check-equal? (parse-sexp '(let ((x 23)) x)) (@let 'x (@integer 23) (@variable 'x)))))
