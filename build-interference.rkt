#lang racket

;; the module implements the building of the interference graph, and
;; stores it in the info field under 'conflicts

;; given the list of instructions in a program, and liveness
;; analysis on said instructions, builds an interference
;; graph and stores it in the info field
(provide (contract-out [build-interference (-> @program? @program?)]))

(require "ast.rkt"
         "basic-block.rkt"
         "location.rkt"
         graph
         (for-syntax syntax/parse))

(define (expand-bytereg bytereg)
  (match-define (@register name) bytereg)
  (match name
    [(or 'al 'ah) (@register 'rax)]))

(define-match-expander expanded-bytereg
  (syntax-parser
    [(_ pattern ...)
     #'(app expand-bytereg pattern ...)]))

;; collect-conflicts : instruction -> ((list (or @variable @register)) -> (list (pair (or @variable @register) (or @variable @register))))

;; take an instruction and return a function that applied to a set of
;; live-after locations evaluates to a list of conflicting locations
;; in the form of edge descriptions; if a and b conflict, (list a b)
;; resides in the output list

(define (collect-conflicts instruction)
  (match instruction
    [(or (@instruction 'movq (list (location src) (location dst)))
         (@instruction 'movzbq (list (expanded-bytereg (location src))
                                     (location dst))))
     (lambda (after)
       (displayln src)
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

(define (build-interference-graph instructions live)
  (define graph (undirected-graph empty))
  (for* ([live-set live]
         [live-location live-set])
    (add-vertex! graph live-location))
  (define conflicting-edges (build-conflicts instructions live))
  (for ([edge conflicting-edges])
    (add-edge! graph (first edge) (second edge)))
  graph)

(define (build-interference-in-blocks blocks)
  (for/fold ([blocks/interference empty])
            ([(label block) (in-dict blocks)])
    (match-define (basic-block block-info instructions) block)
    (define live (dict-ref block-info 'live))
    (define conflicts (build-interference-graph instructions live))
    (dict-set blocks/interference
              label
              (basic-block (dict-set block-info 'conflicts conflicts) instructions))))

(define (build-interference program)
  (match program
    [(@program info blocks)
     (define blocks^ (build-interference-in-blocks blocks))
     (@program info blocks^)]))
