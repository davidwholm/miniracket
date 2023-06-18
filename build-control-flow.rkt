#lang racket

;; the module implements the construction of a control-flow graph
;; based on the basic blocks produced by explicate-control

(provide ;; build a control flow graph of the basic blocks in the program and store it in the info field under 'control-flow
         (contract-out [build-control-flow (-> @program? @program?)]))

(require "multigraph.rkt"
         "ast.rkt"
         "basic-block.rkt")

;; build-jumps* : block -> (list (list symbol symbol))

(define (build-jumps* block)
  (match-define (basic-block info instructions) block)
  (for/list ([instruction instructions] #:when (or (@jump? instruction) (@jumpif? instruction)))
    (match instruction
      [(or (@jump label) (@jumpif _ label)) label])))

;; build-jumps : (dict symbol basic-block) -> (list (list symbol symbol))

(define (build-jumps blocks)
  (for/fold ([edges empty]) ([(label block) (in-dict blocks)])
    (define jumps (build-jumps* block))
    (define label->jumps
      (for/list ([jump jumps])
        (list label jump)))
    (append edges label->jumps)))

;; build-graph : (dict symbol basic-block) -> multigraph symbol symbol

(define (build-graph blocks)
  (define jumping-edges (build-jumps blocks))
  (make-multigraph jumping-edges))

(define (build-control-flow program)
  (match program
    [(@program info blocks)
     (define graph (build-graph blocks))
     (@program (dict-set info 'control-flow graph) blocks)]))
