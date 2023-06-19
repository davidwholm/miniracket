#lang racket

;; the module implements the construction of a control-flow graph
;; based on the basic blocks produced by explicate-control

(provide ;; build a control flow graph of the basic blocks in the program and store it in the info field under 'control-flow
         (contract-out [build-control-flow (-> @program? @program?)]))

(require graph
         "multigraph.rkt"
         "ast.rkt"
         "basic-block.rkt")

(define jump?
  (disjoin @jump? @jumpif?))

;; build-control-flow-graph : (dict symbol basic-block) -> multigraph symbol symbol

(define (build-control-flow-graph blocks)
  (define graph (make-multigraph empty))
  (for* ([(label block) (in-dict blocks)]
         #:do [(add-vertex! graph label)]
         [instruction (basic-block-body block)]
         #:when (jump? instruction))
    (match-define (or (@jump label^)
                      (@jumpif _ label^)) instruction)
    (add-directed-edge! graph label label^))
  graph)

(define (build-control-flow program)
  (match program
    [(@program info blocks)
     (define graph (build-control-flow-graph blocks))
     (@program (dict-set info 'control-flow graph) blocks)]))
