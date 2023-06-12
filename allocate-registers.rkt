#lang racket

;; the module implements the allocation of variables to registers

(provide (contract-out
          ;; assigns to each variable a register if possible, or
          ;; spills it onto the stack otherwise; the assigned
          ;; locations are stored in the info field under 'locations
          [allocate-registers (-> @program? @program?)]))

(require "ast.rkt"
         "priority-queue.rkt"
         "util.rkt"
         graph)

;; take an interference graph and color it, and return a dictionary
;; mapping variables and registers to colors (registers will be
;; trivially mapped to the color corresponding to themselves)

(define registers/colors (for/hash ([register '(r15 r11 rbp rsp rax rcx rdx rsi rdi r8 r9 r10 rbx r12 r13 r14)]
                                    [color (in-range -5 11)])
                           (values (@register register) color)))

(define (select-color taken-colors)
  (define available-register-colors (set-subtract (range 11) taken-colors))
  (cond
    [(empty? available-register-colors)
     (define highest-color (if (empty? taken-colors)
                               -1
                               (apply max taken-colors)))
     (add1 highest-color)]
    [else
     (apply min available-register-colors)]))

(define (get-neighboring-colors graph colors location)
  (for/list ([neighbor (in-neighbors graph location)]
             #:when (dict-has-key? colors neighbor))
    (dict-ref colors neighbor)))

(define (degree-of-saturation graph colors location)
  (define neighboring-colors (get-neighboring-colors graph colors location))
  (length (remove-duplicates neighboring-colors)))

(define (make-worklist graph colors)
  (define (<=? loc-a loc-b)
    (>= (degree-of-saturation graph colors loc-a)
        (degree-of-saturation graph colors loc-b)))
  (make-pqueue <=?))

;; color-graph : (graphof undirected (or variable register) (or variable register)) -> (dictof (or variable register) integer)
(define (color-graph graph)
  (define colors (make-hash))
  (define handles (make-hash))
  (define worklist (make-worklist graph colors))
  ;; color all registers to the colors corresponding to themselves
  (for ([vertex (in-vertices graph)]
        #:when (@register? vertex)
        #:do [(define register-color (dict-ref registers/colors vertex))])
    (dict-set! colors vertex register-color))
  ;; add all locations to the worklist
  (for ([vertex (in-vertices graph)]
        #:when (@variable? vertex)
        #:do [(define handle (pqueue-push! worklist vertex))])
    (dict-set! handles vertex handle))
  ;; process the worklist until all variables are colored
  (until (zero? (pqueue-count worklist)) #:result colors
    (define next (pqueue-pop! worklist))
    (define next-color (select-color (get-neighboring-colors graph colors next)))
    (dict-set! colors next next-color)
    (for ([neighbor (in-neighbors graph next)]
          #:when (@variable? neighbor)
          #:do [(define handle (dict-ref handles neighbor))])
      (pqueue-decrease-key! worklist handle))))

;; take a dictionary mapping variables and registers to integers, and
;; return a dictionary mapping variable names to locations, either
;; registers or stack locations

(define registers/allocatable (for/vector ([register '(rcx rdx rsi rdi r8 r9 r10 rbx r12 r13 r14)])
                                (@register register)))

(define k (vector-length registers/allocatable))

(define (allocate-color color)
  (cond
    [(< color k)
     (vector-ref registers/allocatable color)]
    [else
     (define offset (modulo color k))
     (define offset*int-size (* offset 8))
     (@dereference 'rsp (- offset*int-size))]))

;; allocate-variables : (dictof (or variable register) integer) -> (dictof symbol -> (or register dereference))
(define (allocate-variables colors)
  (for/fold ([allocated empty])
            ([(location color) (in-dict colors)]
             #:when (@variable? location))
    (dict-set allocated location (allocate-color color))))

(define (allocate-registers program)
  (match program
    [(@program info body)
     (define conflicts (dict-ref info 'conflicts))
     (define colors (color-graph conflicts))
     (define locations (allocate-variables colors))
     (@program (dict-set info 'locations locations) body)]))
