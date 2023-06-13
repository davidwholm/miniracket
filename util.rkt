#lang racket

;; the module implements some utilities

(provide until)

(require (for-syntax syntax/parse))

(define-syntax (until stx)
  (syntax-parse stx
    [(_ cnd:expr (~optional (~seq #:result result:expr))
        body:expr ...+)
     #'(let loop ()
         (cond
           [(not cnd)
            body ...
            (loop)]
           [else
            (~? result (void))]))]))

