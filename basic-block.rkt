#lang racket

;; the module implements basic blocks and some utilities

(provide (contract-out
          [generate-block (->* () (#:body any/c) (values symbol? basic-block?))]
          [struct basic-block ([info dict?]
                               [body any/c])]))

(define (generate-block #:body [body empty])
  (define label (gensym 'block))
  (define block (basic-block empty body))
  (values label block))

(struct basic-block (info body) #:transparent)
