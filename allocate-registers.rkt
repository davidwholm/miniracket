#lang racket

;; the module implements the allocation of variables to registers

(provide (contract-out
          ;; assigns to each variable a register if possible, or spills
          ;; it onto the stack otherwise; the assigned locations are
          ;; stored in the info field under 'locations, and each
          ;; variable occurrence in the program is replaced with its
          ;; assigned location
          [allocate-registers (-> @program? @program?)]))

(require "ast.rkt"
         "basic-block.rkt"
         "priority-queue.rkt"
         "util.rkt"
         "location.rkt"
         graph)

;; registers/colors : (dict @register integer)

;; all registers with their corresponding colors

(define registers/colors
  (for/hash ([register '(r15 r11 rbp rsp rax rcx rdx rsi rdi r8 r9 r10 rbx r12 r13 r14)]
             [color (in-range -5 11)])
    (values (@register register) color)))

;; registers/allocatable : (vector @register)

;; registers available for allocation

(define registers/allocatable
  (for/vector ([register '(rcx rdx rsi rdi r8 r9 r10 rbx r12 r13 r14)])
    (@register register)))

;; k : integer

;; number of available registers

(define k (vector-length registers/allocatable))

;; select-color : (list integer) -> integer

;; given a list of already taken colors, calculate the lowest
;; available color

(define (select-color taken-colors)
  (define available-register-colors (set-subtract (range k) taken-colors))
  (cond
    [(empty? available-register-colors)
     (define highest-color (if (empty? taken-colors) -1 (apply max taken-colors)))
     (add1 highest-color)]
    [else (apply min available-register-colors)]))

;; get-neighboring-colors : (undirected-graph (or @register @variable) (or @variable @register)) -> (dict @variable integer) -> (or @register @variable) -> (list integer)

;; compute the list of neighboring colors

(define (get-neighboring-colors graph colors location)
  (for/list ([neighbor (in-neighbors graph location)]
             #:when (dict-has-key? colors neighbor))
    (dict-ref colors neighbor)))

;; degree-of-saturation : (undirected-graph (or @register @variable) (or @variable @register)) -> (dict @variable integer) -> (or @register @variable) -> integer

(define (degree-of-saturation graph colors location)
  (define neighboring-colors (get-neighboring-colors graph colors location))
  (length (remove-duplicates neighboring-colors)))

;; make-worklist : (undirected-graph (or @register @variable) (or @variable @register)) -> (dict @variable integer) -> (priority-queue variable)

;; create a priority queue which determines priority based on the
;; maximum degree of saturation

(define (make-worklist graph colors)
  (define (<=? loc-a loc-b)
    (>= (degree-of-saturation graph colors loc-a) (degree-of-saturation graph colors loc-b)))
  (make-pqueue <=?))

;; color-graph : (undirected-graph (or @variable @register) (or @variable @register)) -> (dict @variable integer)

;; take an interference graph and color it, and return a dictionary
;; mapping variables to colors

(define (color-graph graph)
  (define colors (make-hash))
  (define handles (make-hash))
  (define worklist (make-worklist graph colors))
  ;; color all registers to the colors corresponding to themselves
  (for ([vertex (in-vertices graph)]
        #:when (@register? vertex))
    (define register-color (dict-ref registers/colors vertex))
    (dict-set! colors vertex register-color))
  ;; add all locations to the worklist
  (for ([vertex (in-vertices graph)]
        #:when (@variable? vertex))
    (define handle (pqueue-push! worklist vertex))
    (dict-set! handles vertex handle))
  ;; process the worklist until all variables are colored
  (until (zero? (pqueue-count worklist))
         #:result colors
         (define next (pqueue-pop! worklist))
         (define next-color (select-color (get-neighboring-colors graph colors next)))
         (dict-set! colors next next-color)
         (for ([neighbor (in-neighbors graph next)]
               #:when (@variable? neighbor))
           (define handle (dict-ref handles neighbor))
           (pqueue-decrease-key! worklist handle))))

;; allocate-color : integer -> (or @register @dereference)

;; choose a location corresponding to a color, either a register or a
;; stack location

(define (allocate-color color)
  (cond
    [(< color k) (vector-ref registers/allocatable color)]
    [else
     (define offset (modulo color k))
     (define offset*int-size (* offset 8))
     (@dereference 'rsp (- offset*int-size))]))

;; allocate-variables : (dict @variable integer) -> (dict @variable (or @register @dereference))

;; take a dictionary mapping variables and registers to integers, and
;; return a dictionary mapping variable names to locations, either
;; registers or stack locations

(define (allocate-variables colors)
  (for/fold ([allocated empty])
            ([(location color) (in-dict colors)]
             #:when (@variable? location))
    (dict-set allocated location (allocate-color color))))

;; replace-variables/homes : (dict @variable (or @register @dereference)) ->  instruction -> instruction

(define ((replace-variables/locations homes) instruction)
  (match instruction
    [(@instruction op args)
     (define args/homes
       (for/list ([arg args])
         (match arg
           [(@variable _) (dict-ref homes arg)]
           [_ arg])))
     (@instruction op args/homes)]
    [instruction/no-variables instruction/no-variables]))

;; collect-used-callees : (list (or @register @dereference)) -> (list @register)

(define (collect-used-callees locations)
  (define (callee? location)
    (and (@register? location) (member location callee-saved-registers)))
  (filter callee? locations))

;; collect-spilled : (list (or @register @dereference)) -> (list @dereference)

(define (collect-spilled locations)
  (define (spilled? location)
    (@dereference? location))
  (filter spilled? locations))

(define (replace-variables-in-blocks/locations blocks locations)
  (for/fold ([blocks/replaced empty])
            ([(label block) (in-dict blocks)])
    (match-define (basic-block info instructions) block)
    (define instructions/assigned (map (replace-variables/locations locations) instructions))
    (define block^ (basic-block info instructions/assigned))
    (dict-set blocks/replaced label block^)))

(define (allocate-registers program)
  (match program
    [(@program info blocks)
     (define conflicts (dict-ref info 'conflicts))
     (define colors (color-graph conflicts))
     (define locations (allocate-variables colors))
     (define blocks^ (replace-variables-in-blocks/locations blocks locations))
     (define used-callee (collect-used-callees locations))
     (define spilled (collect-spilled locations))
     (define info^ (dict-set* info
                              'locations locations
                              'used-callee used-callee
                              'spilled spilled))
     (@program info^ blocks^)]))
