#lang racket

;; the module implements the building of the interference graph, and
;; stores it in the info field under 'conflicts

;; given the list of instructions in a program, and liveness
;; analysis on said instructions, builds an interference
;; graph and stores it in the info field
(provide (contract-out [build-interference (-> @program? @program?)]))

(require "ast.rkt"
         "location.rkt"
         "basic-block.rkt"
         graph)

;; collect-conflicts : instruction -> ((list (or @variable @register)) -> (list (pair (or @variable @register) (or @variable @register))))

;; take an instruction and return a function that applied to a set of
;; live-after locations evaluates to a list of conflicting locations
;; in the form of edge descriptions; if a and b conflict, (list a b)
;; resides in the output list

(define (collect-conflicts instruction)
  (match instruction
    [(or (@instruction 'movq (list (and (or (@variable _)
                                            (@register _))
                                        src)
                                   (and (or (@variable _)
                                            (@register _))
                                        dst)))
         (@instruction 'movzbq (list (app expand-byteregister src)
                                     (and (or (@variable _)
                                              (@register _))
                                          dst))))
     (lambda (after)
       ;; for a move instruction, it conflicts with any live locations
       ;; written to, UNLESS they happen to be overwritten with the
       ;; value of the same live location, in which case they hold the
       ;; same value and no conflict occurs
       (for/list ([v after]
                  #:do [(define same-as-source? (equal? v src))
                        (define same-as-destination? (equal? v dst))
                        (define no-conflict? (or same-as-source? same-as-destination?))
                        (define conflicts? (not no-conflict?))]
                  #:when conflicts?)
         (list dst v)))]
    [non-move
     (lambda (after)
       ;; for a non-move instruction, it conflicts with the live
       ;; locations written to
       (for*/list ([dst (write-set non-move)]
                   [v after]
                   #:do [(define same-as-destination (equal? v dst))
                         (define no-conflict? same-as-destination)
                         (define conflicts? (not no-conflict?))]
                   #:when conflicts?)
         (list dst v)))]))

;; build-conflicts : (list instruction) -> (list (set (or @variable @register)) -> (list (list (or @variable @register))

;; iterate a list of instructions and a list of live sets, and produce
;; a list of conflict specifications, of the form (list a b) if
;; location a and b are in conflict

(define (build-conflicts instructions live)
  (for/fold ([conflicts empty] [live live] #:result conflicts)
            ([instruction instructions])
    (match-define (list* before after live*) live)
    (define conflicts^ ((collect-conflicts instruction) after))
    (values (append conflicts^ conflicts) (list* after live*))))

;; build-graph : (list instruction)
;;            -> (list (set (or @variable @register)))
;;            -> (undirected-graph (or @variable @register) (or @variable @register))

(define (add-interference-from-instructions! graph instructions live)
  (for* ([live-set live]
         [live-location live-set])
    (add-vertex! graph live-location))
  (define conflicting-edges (build-conflicts instructions live))
  (for ([edge conflicting-edges])
    (add-edge! graph (first edge) (second edge))))

(define (build-interference-graph blocks)
  (define graph (undirected-graph empty))
  (for ([(_ block) (in-dict blocks)])
    (match-define (basic-block block-info instructions) block)
    (define live (dict-ref block-info 'liveness))
    (add-interference-from-instructions! graph instructions live))
  graph)

(define (build-interference program)
  (match program
    [(@program info blocks)
     (define conflicts (build-interference-graph blocks))
     (@program (dict-set info 'conflicts conflicts) blocks)]))
