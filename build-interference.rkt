#lang racket

;; the module implements the building of the interference graph, and
;; stores it in the info field under 'conflicts

(provide (contract-out
          ;; given the list of instructions in a program, and liveness
          ;; analysis on said instructions, builds an interference
          ;; graph and stores it in the info field
          [build-interference (-> @program? @program?)]))

(require "ast.rkt"
         "location.rkt"
         graph)

;; take an instruction and return a function that applied to a set of
;; live-after locations evaluates to a list of conflicting locations
;; in the form of edge descriptions; if a and b conflict, (list a b)
;; resides in the output list

;; collect-conflicts : instruction -> ((listof (or variable register)) -> (listof (pairof (or variable register) (or variable register))))
(define (collect-conflicts instruction)
  (match instruction
    [(@instruction 'movq (list src dst))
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

;; iterate a list of instructions and a list of live sets, and produce a list of conflict specifications, of the form (list a b) if location a and b are in conflict
;; build-conflicts : (listof instruction) -> (listof (setof (or variable register)) -> (listof (listof (or variable register)) 
(define (build-conflicts instructions live)
  (for/fold ([conflicts empty]
             [live live]
             #:result conflicts)
            ([instruction instructions])
    (match-define (list* before after live*) live)
    (define conflicts^ ((collect-conflicts instruction) after))
    (values (append conflicts^ conflicts)
            (list* after live*))))

;; build-graph : (listof instruction)
;;            -> (listof (setof (or variable register)))
;;            -> (graphof 'undirected (or variable register) (or variable register))
(define (build-graph instructions live)
  (define conflicting-edges (build-conflicts instructions live))
  (undirected-graph conflicting-edges))

(define (build-interference program)
  (match program
    [(@program info body)
     (define live (dict-ref info 'live))
     (define conflicts (build-graph body live))
     (@program (dict-set info 'conflicts conflicts) body)]))

(module+ test
  (require rackunit)

  (test-case "A move instruction with a write at a program point with one live variable results in a list of the corresponding conflict specification"
    (define instruction (@instruction 'movq (list (@immediate 10) (@variable 'y))))
    (define live (set (@variable 'x)))
    (define expected (list (list (@variable 'y) (@variable 'x))))
    (check-equal? ((collect-conflicts instruction) live)
                  expected))

  (test-case "A non-move instruction with a write at a program point with one live variable result in a list of the corresponding conflict specification"
    (define instruction (@instruction 'addq (list (@immediate 10) (@variable 'y))))
    (define live (set (@variable 'x)))
    (define expected (list (list (@variable 'y) (@variable 'x))))
    (check-equal? ((collect-conflicts instruction) live)
                  expected))

  (test-case "A move instruction with a write at a program point with one live variable")

  (test-case "Figure 3.5 from book"
    (define instructions (list (@instruction 'movq (list (@immediate 1) (@variable 'v)))
                               (@instruction 'movq (list (@immediate 42) (@variable 'w)))
                               (@instruction 'movq (list (@variable 'v) (@variable 'x)))
                               (@instruction 'addq (list (@immediate 7) (@variable 'x)))
                               (@instruction 'movq (list (@variable 'x) (@variable 'y))) 
                               (@instruction 'movq (list (@variable 'x) (@variable 'z)))
                               (@instruction 'addq (list (@variable 'w) (@variable 'z)))
                               (@instruction 'movq (list (@variable 'y) (@variable 't)))
                               (@instruction 'negq (list (@variable 't)))
                               (@instruction 'movq (list (@variable 'z) (@register 'rax)))
                               (@instruction 'addq (list (@variable 't) (@register 'rax)))
                               (@jump 'conclusion)))
    (define live (list (set (@register 'rsp))
                       (set (@variable 'v) (@register 'rsp))
                       (set (@variable 'v) (@variable 'w) (@register 'rsp))
                       (set (@variable 'w) (@variable 'x) (@register 'rsp))
                       (set (@variable 'w) (@variable 'x) (@register 'rsp))
                       (set (@variable 'w) (@variable 'x) (@variable 'y) (@register 'rsp))
                       (set (@variable 'w) (@variable 'y) (@variable 'z) (@register 'rsp))
                       (set (@variable 'y) (@variable 'z) (@register 'rsp))
                       (set (@variable 't) (@variable 'z) (@register 'rsp))
                       (set (@variable 't) (@variable 'z) (@register 'rsp))
                       (set (@register 'rax) (@variable 't) (@register 'rsp))
                       (set (@register 'rax) (@register 'rsp))
                       (set)))
    (define expected-graph (undirected-graph (list (list (@variable 't)
                                                         (@register 'rsp))
                                                   (list (@variable 't)
                                                         (@variable 'z))
                                                   (list (@variable 't)
                                                         (@register 'rax))
                                                   (list (@variable 'z)
                                                         (@register 'rsp))
                                                   (list (@variable 'z)
                                                         (@variable 'y))
                                                   (list (@variable 'z)
                                                         (@variable 'w))
                                                   (list (@variable 'y)
                                                         (@variable 'w))
                                                   (list (@variable 'y)
                                                         (@register 'rsp))
                                                   (list (@register 'rax)
                                                         (@register 'rsp))
                                                   (list (@variable 'w)
                                                         (@variable 'x))
                                                   (list (@variable 'w)
                                                         (@register 'rsp))
                                                   (list (@variable 'w)
                                                         (@variable 'v))
                                                   (list (@variable 'x)
                                                         (@register 'rsp))
                                                   (list (@variable 'v)
                                                         (@register 'rsp)))))
    (check-equal? (build-graph instructions live)
                  expected-graph)))
