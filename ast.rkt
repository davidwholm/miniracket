#lang racket

;; the module defines abstract syntax nodes and auxiliary data structures

(provide (contract-out
          [struct @program ((info dict?)
                            (body any/c))]

          ;; l-var
          [struct @let ((var symbol?)
                        (rhs any/c)
                        (body any/c))]
          [struct @primitive ((op symbol?)
                              (args (listof any/c)))]
          [struct @integer ((n integer?))]
          [struct @variable ((x symbol?))]

          ;; c-var
          [struct @return ((val any/c))]
          [struct @sequence ((stmt @assignment?)
                             (tail (or/c @sequence? @return?)))]
          [struct @assignment ((var any/c)
                               (val any/c))]

          ;; x86-var
          [struct @register ((name symbol?))]
          [struct @dereference ((reg symbol?)
                                (offset integer?))]
          [struct @jump ((label symbol?))]
          [struct @instruction ((op symbol?)
                                (args (listof (or/c @dereference?
                                                    @variable?
                                                    @register?
                                                    @immediate?))))]
          [struct @immediate ((n integer?))]
          [struct @call ((label symbol?)
                         (arity integer?))]))

(struct @program (info body) #:transparent)

;; l-var
(struct @let (var rhs body) #:transparent)
(struct @primitive (op args) #:transparent)
(struct @integer (n) #:transparent)
(struct @variable (x) #:transparent)

;; c-var
(struct @return (val) #:transparent)
(struct @sequence (stmt tail) #:transparent)
(struct @assignment (var val) #:transparent)

;; x86-var
(struct @register (name) #:transparent)
(struct @dereference (reg offset) #:transparent)
(struct @jump (label) #:transparent)
(struct @instruction (op args) #:transparent)
(struct @immediate (n) #:transparent)
(struct @call (label arity) #:transparent)
