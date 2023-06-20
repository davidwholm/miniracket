#lang racket

;; the module implements some utilities

(provide until while)

(require (for-syntax syntax/parse))

(define-syntax (until stx)
  (syntax-parse stx
    [(_ cnd:expr (~optional (~seq #:result result:expr)) body:expr ...+)
     #'(let loop ()
         (cond
           [(not cnd)
            body ...
            (loop)]
           [else (~? result (void))]))]))

(define-syntax (while stx)
  (syntax-parse stx
    [(_ cnd:expr (~optional (~seq #:result result:expr)) body:expr ...+)
     #'(let loop ()
         (cond
           [cnd
            body ...
            (loop)]
           [else (~? result (void))]))]))
