#lang racket

;; the module defines abstract syntax nodes and auxiliary data structures

(provide (contract-out
          [struct @program ([info dict?]
                            [body any/c])]
          ;; l
          [struct @let ([var symbol?]
                        [rhs any/c]
                        [body any/c])]
          [struct @if ([cnd any/c]
                       [thn any/c]
                       [els any/c])]
          [struct @while ([cnd any/c]
                          [body any/c])]
          [struct @set! ([var symbol?]
                         [val any/c])]
          [struct @get! ([var symbol?])]
          [struct @begin ([es (listof any/c)])]
          [struct @primitive ([op symbol?]
                              [args (listof any/c)])]
          [struct @integer ([n integer?])]
          [struct @variable ([x symbol?])]
          [struct @boolean ([b boolean?])]
          [struct @void ()]
          ;; c
          [struct @goto ([label symbol?])]
          [struct @return ([val any/c])]
          [struct @sequence ([stmt @assignment?]
                             [tail (or/c @sequence? @return? @if?)])]
          [struct @assignment ([var any/c]
                               [val any/c])]
          ;; x86
          [struct @register ([name symbol?])]
          [struct @dereference ([reg symbol?]
                                [offset integer?])]
          [struct @jump ([label symbol?])]
          [struct @jumpif ([cc symbol?]
                           [label symbol?])]
          [struct @set ([cc symbol?]
                        [arg @register?])]
          [struct @instruction
                  ([op symbol?]
                   [args (listof
                          (or/c @dereference?
                                @variable?
                                @register?
                                @immediate?))])]
          [struct @immediate ([n integer?])]
          [struct @call ([label symbol?]
                         [arity integer?])]))

(struct @program (info body) #:transparent)

;; l
(struct @let (var rhs body) #:transparent)
(struct @while (cnd body) #:transparent)
(struct @set! (var val) #:transparent)
(struct @get! (var) #:transparent)
(struct @begin (es) #:transparent)
(struct @if (cnd thn els) #:transparent)
(struct @primitive (op args) #:transparent)
(struct @integer (n) #:transparent)
(struct @variable (x) #:transparent)
(struct @boolean (b) #:transparent)
(struct @void () #:transparent)

;; c
(struct @goto (label) #:transparent)
(struct @return (val) #:transparent)
(struct @sequence (stmt tail) #:transparent)
(struct @assignment (var val) #:transparent)

;; x86
(struct @register (name) #:transparent)
(struct @dereference (reg offset) #:transparent)
(struct @jump (label) #:transparent)
(struct @jumpif (cc label) #:transparent)
(struct @set (cc arg) #:transparent)
(struct @instruction (op args) #:transparent)
(struct @immediate (n) #:transparent)
(struct @call (label arity) #:transparent)
