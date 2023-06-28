#lang racket

;; the module defines abstract syntax nodes and auxiliary data structures

(provide (all-defined-out))

;; generic program struct, holding metadata in the info field and the actual program in the body field
(struct @program (info body) #:transparent)

;; l
(struct @let (var rhs body))
(struct @while (cnd body) #:transparent)
(struct @set! (var val) #:transparent)
(struct @get! (var) #:transparent)
(struct @begin (effs body) #:transparent)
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
