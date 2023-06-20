#lang racket

;; the module implements the whole compiler as a pipeline function from s-expression to X86

(provide ;; compiles a s-expression into a X86 string
         (contract-out [compile (-> any/c any/c)]))

(require "parse.rkt"
         "shrink.rkt"
         "uniquify.rkt"
         "uncover-set.rkt"
         "remove-complex-operands.rkt"
         "type-check.rkt"
         "explicate-control.rkt"
         "select-instructions.rkt"
         "build-control-flow.rkt"
         "uncover-live.rkt"
         "build-interference.rkt"
         "allocate-registers.rkt"
         "patch-instructions.rkt"
         "prelude-and-conclusion.rkt"
         "print-x86.rkt"
         threading)

;; compile : sexp -> program
(define (compile sexp)
  (~> sexp
      parse
      shrink
      uniquify
      uncover-get!
      remove-complex-operands
      type-check
      explicate-control
      ;; select-instructions
      ;; build-control-flow
      ;; uncover-live
      ;; build-interference
      ;; allocate-registers
      ;; patch-instructions
      ;; prelude-and-conclusion
      ;; print-x86
      ))

(compile '(let ([x 10])
            (+ (if (eq? x 10)
                   (let ([y 10])
                     (begin
                       (while (> y 0)
                              (set! y (- y 1)))
                       y))
                   20)
               32)))
