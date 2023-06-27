#lang racket

;; the module implements basic blocks and some utilities

(provide (contract-out
          [struct basic-block ([info dict?]
                               [body any/c])]))

(struct basic-block (info body) #:transparent)
