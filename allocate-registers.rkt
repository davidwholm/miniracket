#lang racket

;; the module implements the allocation of variables to registers,
;; resulting in a variable-free program

(provide (contract-out
          ;; assigns to each variable a register if possible, or
          ;; spills it onto the stack otherwise; the resulting program
          ;; contains no variables, only registers and dereferences
          ;; (if spilling has occurred)
          [allocate-registers (-> @program? @program?)]))

(require "ast.rkt")

;; take an interference graph, including a list of variables, and
;; return a mapping from variable names to colors

;; color-graph : (graphof 'undirected (or register variable) (or register variable))
;;            -> (listof variable)
;;            -> (dictof symbol -> natural)
(define (color-graph) (error 'color-graph))

;; take a mapping from variable names to colors, and return a mapping
;; from variable names to either registers or stack locations

;; allocate : (dictof symbol -> natural) -> (dictof symbol -> (or register dereference))
(define (allocate) (error 'allocate))

;; take a list of instructions and a mapping from variables names to
;; either registers or stack locations, and replace each corresponding
;; variable in the program with its mapped location

;; assign-homes : (listof instruction) -> (dictof symbol -> (or register dereference)) -> (listof instruction)
(define (assign-homes) (error 'assign-homes))

(define (allocate-registers program)
  (match program
    [(@program info body)
     (define conflicts (dict-ref info 'conflicts))
     (define locals (dict-keys (dict-ref info 'locals-types)))
     (define variable-colors (color-graph conflicts locals))
     (define variable-locations (allocate variable-colors))
     (define body/assigned (assign-homes body variable-locations))
     (@program info body/assigned)]))
