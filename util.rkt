#lang racket

;; the module implements some utilities

(provide until)

(require syntax/parse/define)

(define-syntax-parse-rule (until cnd:expr (~optional (~seq #:result result:expr))
                                 body:expr ...+)
  (let loop ()
    (cond
      [cnd
       body ...
       (loop)]
      [else
       (~? result (void))])))
