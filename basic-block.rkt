#lang racket

;; the module implements basic blocks and some utilities

(provide create-block (contract-out
          #;[create-block (-> (or/c @goto? @assignment? @return? @sequence?)
                            (or/c empty? (list/c (cons/c symbol? basic-block?)))
                            (values @goto? (list/c (cons/c symbol? basic-block?))))]
          [struct basic-block ([info dict?]
                               [body any/c])]))

(require "ast.rkt")

;; create-block : tail -> (dict symbol basic-block) -> values @goto (dict symbol basic-block)

;; given a tail (c) and a dictionary of basic blocks, return a label
;; to a block containing the tail and the updated dictionary

(define (create-block tail blocks)
  (cond
    [(@goto? tail) (values tail blocks)]
    [else
     (define label (gensym 'block))
     (define goto (@goto label))
     (define block (basic-block empty tail))
     (define blocks/tail (dict-set blocks label block))
     (values goto blocks/tail)]))

(struct basic-block (info body) #:transparent)
