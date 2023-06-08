#lang racket

;; the module implements the whole compiler as a pipeline function from s-expression to X86

(provide (contract-out
          ;; compiles a s-expression into a X86 string
          [compile (-> any/c string?)]))

(require "parse.rkt"
         "uniquify.rkt"
         "remove-complex-operands.rkt"
         "type-check.rkt"
         "explicate-control.rkt"
         "select-instructions.rkt"
         "assign-homes.rkt"
         "patch-instructions.rkt"
         "prelude-and-conclusion.rkt"
         "print-x86.rkt"
         threading)

;; compile : sexp -> program
(define (compile sexp)
  (~> sexp
      parse
      uniquify
      remove-complex-operands
      type-check
      explicate-control
      select-instructions
      assign-homes
      patch-instructions
      prelude-and-conclusion
      print-x86))

(module+ test
  (define compiled
    (compile '(+ (let ((x (+ 23 23))) (+ x 10))
                 23)))
  (display-to-file compiled "test.S" #:exists 'truncate))
