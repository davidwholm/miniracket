#lang racket

;; the module implements liveness analysis, the result of which is
;; stored in each block info field under 'live


(provide (contract-out
          ;; determines for each program point the live variables and
          ;; stores it in the info field for each basic block
          [uncover-live (-> @program? @program?)]))

(require "ast.rkt"
         "basic-block.rkt"
         "location.rkt"
         graph)

;; reverse-topological-order : graph -> graph

(define (reverse-topological-order graph)
  (define transposed (transpose graph))
  (define topologically-sorted (tsort transposed))
  topologically-sorted)

;; uncover-live* : (list instruction) -> (list (set (or @variable @register)))

;; live-after(n) = ∅
;; live-after(k) = live-before(k + 1)
;; live-before(k) = (live-after(k) – W(k)) U R(k)

;; compute the list of sets of live variables at (between) any given program point
(define (uncover-live-in-instructions instructions label->live)
  (match instructions
    [(== empty) (list (set))]
    [(list* instruction instructions)
     (match-define (list* after0 after*) (uncover-live-in-instructions instructions label->live))
     (define live/not-written (set-subtract after0 (write-set instruction)))
     (define read (read-set instruction))
     (define before
       (match instruction
         [(@jump label) (dict-ref label->live label)]
         [(@jumpif cc label) (set-union (dict-ref label->live label)
                                        after0)]
         [non-jump (set-union live/not-written read)]))
     (list* before after0 after*)]))

(define (uncover-live-in-blocks blocks block-order)
  (for/fold ([blocks/live empty]
             [label->live empty]
             #:result blocks/live)
            ([block block-order])
    (match-define (basic-block info instructions) (dict-ref blocks block))
    (define live (uncover-live-in-instructions instructions label->live))
    (define block^ (basic-block (dict-set info 'live live) instructions))
    (values (dict-set blocks/live block block^)
            (dict-set label->live block (first live)))))

(define (uncover-live program)
  (match program
    [(@program info blocks)
     (define control-flow (dict-ref info 'control-flow))
     (define block-order (reverse-topological-order control-flow))
     (define blocks^ (uncover-live-in-blocks blocks block-order))
     (@program info blocks^)]))
