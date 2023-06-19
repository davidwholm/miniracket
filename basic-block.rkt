#lang racket

;; the module implements basic blocks and some utilities

(provide (contract-out
          [generate-block (->* () (#:label (or/c boolean? symbol?) #:body any/c) (values symbol? basic-block?))]
          [struct basic-block ([info dict?]
                               [body any/c])]))

(define (generate-block #:label [label #f] #:body [body empty])
  (define block-label (or label (gensym 'block)))
  (define block (basic-block empty body))
  (values block-label block))

(struct basic-block (info body) #:transparent)
