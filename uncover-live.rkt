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
         graph
         data/queue)

;; (analyze-liveness label-in-processing blocks live-after-approximation live-before)
(define (analyze-liveness label blocks label->live)
  (match-define (basic-block _ instructions) (dict-ref blocks label))
  (define (analyze instructions)
    (match instructions
      [(== empty) (list (set))]
      [(list* instruction instructions)
       (match-define (list* after0 after*) (analyze instructions))
       (define live/not-written (set-subtract after0 (write-set instruction)))
       (define read (read-set instruction))
       (define before (match instruction
                        [(@jump label) (dict-ref label->live label)]
                        [(@jumpif _ label)
                         (set-union (dict-ref label->live label)
                                    after0)]
                        [_ (set-union live/not-written read)]))
       (list* before after0 after*)]))
  (analyze instructions))

(define (make-worklist labels)
  (define worklist (make-queue))
  (for ([label labels])
    (enqueue! worklist label))
  worklist)

(define (analyze-dataflow graph blocks)
  ;; graph is the transposed control-flow graph (directed edges from
  ;; successors to predecessors).
  (define live-before (for/list ([label (in-vertices graph)])
                        (cons label (set))))
  (define worklist (make-worklist (get-vertices graph)))
  (define (analyze live-before blocks)
    (cond
      [(queue-empty? worklist) blocks]
      [else
       (define label-in-processing (dequeue! worklist))
       (match-define (and (list* before _) liveness)
         (analyze-liveness label-in-processing blocks live-before))
       (unless (equal? before (dict-ref live-before label-in-processing))
         (for ([jump-source (in-neighbors graph label-in-processing)])
           (enqueue! worklist jump-source)))
       (analyze (dict-set live-before label-in-processing before)
                (dict-update blocks label-in-processing
                             (match-lambda
                               [(basic-block info instructions)
                                (basic-block (dict-set info 'liveness liveness)
                                             instructions)])))]))
  (analyze live-before blocks))

(define (uncover-live program)
  (match program
    [(@program info blocks)
     (@program info
               (analyze-dataflow (transpose (dict-ref info 'control-flow)) blocks))]))
