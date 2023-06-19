#lang racket

(require racket/cmdline
         "compiler.rkt")

;; (listof string) -> sexp

(define (args->sexp args)
  (match args
    [(== empty) (read)]
    [(list filename) (with-input-from-file filename (lambda () (read)))]))

(command-line #:program "miniracket"
              #:args args
              (define sexp (args->sexp args))
              (define compiled (compile sexp))
              (displayln compiled))
