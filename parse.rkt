#lang racket

;; the module implements the parsing of a s-expression into an
;; abstract syntax tree

(provide (contract-out
          [parse (-> (or/c pair? list?) @program?)]))

(require "ast.rkt")

;; take a s-expression and parse it into an AST

(define (parse-sexp sexp)
  (match sexp
    [`(let ([,(? symbol? x) ,rhs]) ,body) (@let x (parse-sexp rhs) (parse-sexp body))]
    [`(if ,cnd ,thn ,els) (@if (parse-sexp cnd) (parse-sexp thn) (parse-sexp els))]
    [`(while ,cnd ,body) (@while (parse-sexp cnd) (parse-sexp body))]
    [`(begin ,effs ... ,body)
     (@begin (map parse-sexp effs) (parse-sexp body))]
    [`(set! ,(? symbol? var) ,val) (@set! var (parse-sexp val))]
    [`(,operator ,operands ...) (@primitive operator (map parse-sexp operands))]
    [(? boolean? b) (@boolean b)]
    [(? symbol? x) (@variable x)]
    [(? integer? n) (@integer n)]))

;; parse : sexp -> @program

(define (parse sexp)
  (define ast (parse-sexp sexp))
  (@program empty ast))
