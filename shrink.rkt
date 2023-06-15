#lang racket

;; the module implements desugaring

(provide (contract-out
          ;; desugar 'and' and 'or' expressions into if expressions
          [shrink (-> @program? @program?)]))

(require "ast.rkt")

;; shrink-expr : expression -> expression

;; desugar primitive 'and' and 'or' expressions into corresponding if
;; expressions

(define (shrink-expr expr)
  (match expr
    [(@primitive 'and (list e1 e2))
     (define shrunk-e1 (shrink-expr e1))
     (define shrunk-e2 (shrink-expr e2))
     (@if shrunk-e1 shrunk-e2 (@boolean #f))]
    [(@primitive 'or (list e1 e2))
     (define shrunk-e1 (shrink-expr e1))
     (define shrunk-e2 (shrink-expr e2))
     (@if shrunk-e1 (@boolean #t) shrunk-e2)]
    [(@primitive op args)
     (@primitive op (map shrink-expr args))]
    [(@if cnd thn els)
     (@if (shrink-expr cnd) (shrink-expr thn) (shrink-expr els))]
    [(@let var rhs body)
     (@let var (shrink-expr rhs) (shrink-expr body))]
    [(and non-shrinkable
          (or (@variable _)
              (@integer _)
              (@boolean _)))
     non-shrinkable]))

(define (shrink program)
  (match program
    [(@program info body)
     (@program info (shrink-expr body))]))

(module+ test
  (require rackunit)

  (test-case "A @primitive 'and expression translates into an if expression"
    (check-equal? (shrink-expr (@primitive 'and (list (@boolean #t)
                                                      (@boolean #f))))
                  (@if (@boolean #t) (@boolean #f) (@boolean #f))))

  (test-case "A @primitive 'or expression translates into an if expression"
    (check-equal? (shrink-expr (@primitive 'or (list (@boolean #t)
                                                      (@boolean #f))))
                  (@if (@boolean #t) (@boolean #t) (@boolean #f)))))
