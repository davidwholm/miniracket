#lang racket

;; the module implements the flattening of the l-var abstract syntax
;; tree into a linear sequence of c-var statements, and these into
;; basic blocks

(provide (contract-out
          ;; flattens the body of program into a sequence of c-var
          ;; statements, and creates basic blocks; prelude and conclusion blocks are created,
          ;; although empty
          [explicate-control (-> @program? @program?)]))

(require "ast.rkt"
         "basic-block.rkt")

;; contains the result of calling any of the explication functions; a
;; tail and a dictionary of basic-blocks

(struct explicated (tail blocks) #:transparent)

;; create-block : tail -> (dict symbol basic-block) -> values @goto (dict symbol basic-block)

;; given a tail (c) and a dictionary of basic blocks, return a label
;; to a block containing the tail and the updated dictionary

(define (create-block tail blocks)
  (cond
    [(@goto? tail) (explicated tail blocks)]
    [else
     (define-values (label block)
       (generate-block #:body tail))
     (define goto (@goto label))
     (define blocks/tail (dict-set blocks label block))
     (explicated goto blocks/tail)]))

;; r-value? : expression -> boolean

;; given an expression, return true if it can occur as an argument in
;; a return statement, or as the right hand side of an assignment

(define r-value?
  (disjoin @variable? @integer? @primitive? @boolean?))

;; merge-blocks : (list (cons label statement)) ... -> (list (cons label statement))

;; take a variadic amount of blocks and merge them, removing any
;; entries with duplicate keys

(define (merge-blocks . blocks)
  (define merged-blocks (apply append blocks))
  (define merged-blocks/no-dups (remove-duplicates merged-blocks #:key car))
  merged-blocks/no-dups)

;; explicate-assign : symbol -> expression -> tail -> explicated

;; take a variable name, the expression it is assigned, and a tail,
;; and produce a tail with any created blocks

(define (explicate-assign var rhs cont blocks)
  (match rhs
    [(? r-value?)
     (define assign (@assignment (@variable var) rhs))
     (explicated (@sequence assign cont) blocks)]
    [(@if cnd thn els)
     (match-define (explicated goto/cont blocks/cont) (create-block cont blocks))
     (match-define (explicated assign/thn blocks/thn) (explicate-assign var thn goto/cont blocks))
     (match-define (explicated assign/els blocks/els) (explicate-assign var els goto/cont blocks))
     (define blocks^ (merge-blocks blocks/cont blocks/thn blocks/els))
     (explicate-pred cnd assign/thn assign/els blocks^)]
    [(@let var^ rhs^ body^)
     (match-define (explicated assign/var+body^ blocks/var+body^) (explicate-assign var body^ cont))
     (explicate-assign var^ rhs^ assign/var+body^ blocks/var+body^)]))

;; explicate-pred : expression -> tail -> tail -> explicated

;; take an expression in the predicate position of an if expression, a
;; tail for the then branch and a tail for the else branch, and return
;; a tail with any created blocks

(define (explicate-pred cnd thn els blocks)
  (match cnd
    [(@if cnd^ thn^ els^)
     (match-define (explicated goto/thn blocks/thn) (create-block thn blocks))
     (match-define (explicated goto/els blocks/els) (create-block els blocks))
     (match-define (explicated if/thn^ blocks/thn^) (explicate-pred thn^ goto/thn goto/els blocks))
     (match-define (explicated if/els^ blocks/els^) (explicate-pred els^ goto/thn goto/els blocks))
     (define blocks^ (merge-blocks blocks/thn blocks/els blocks/thn^ blocks/els^))
     (explicate-pred cnd^ if/thn^ if/els^ blocks^)]
    [(@let var rhs body)
     (match-define (explicated if/body blocks/body) (explicate-pred body thn els blocks))
     (match-define (explicated assign/var+rhs/if blocks/var+rhs/if)
       (explicate-assign var rhs if/body blocks))
     (define blocks^ (merge-blocks blocks/body blocks/var+rhs/if))
     (explicated assign/var+rhs/if blocks^)]
    [(or (? @primitive?) (? @variable?))
     (match-define (explicated goto/thn blocks/thn) (create-block thn blocks))
     (match-define (explicated goto/els blocks/els) (create-block els blocks))
     (define blocks^ (merge-blocks blocks/thn blocks/els))
     (explicated (@if cnd goto/thn goto/els) blocks^)]
    [(@boolean b)
     (explicated (if b thn els) blocks)]))

;; explicate-tail : expression -> explicated

;; take an expression in tail position and produce a tail and any
;; created blocks

(define (explicate-tail expr blocks)
  (match expr
    [(? r-value?)
     (explicated (@return expr) blocks)]
    [(@if cnd thn els)
     (match-define (explicated tail/thn blocks/thn) (explicate-tail thn blocks))
     (match-define (explicated tail/els blocks/els) (explicate-tail els blocks))
     (define blocks^ (merge-blocks blocks/thn blocks/els))
     (explicate-pred cnd tail/thn tail/els blocks^)]
    [(@let var rhs body)
     (match-define (explicated cont blocks/body) (explicate-tail body blocks))
     (define blocks^ (merge-blocks blocks/body blocks))
     (explicate-assign var rhs cont blocks^)]))

(define (explicate-control program)
  (match program
    [(@program info body)
     (define-values (prelude-label prelude-block) (generate-block #:label 'main))
     (define-values (conclusion-label conclusion-block) (generate-block))
     (match-define (explicated tail blocks) (explicate-tail body empty))
     (define-values (entry-label entry-block) (generate-block #:body tail))
     (define info/prelude+entry+conclusion (dict-set* info
                                                      'prelude prelude-label
                                                      'entry entry-label
                                                      'conclusion conclusion-label))
     (define blocks/prelude+entry+conclusion (dict-set* blocks
                                                      prelude-label prelude-block
                                                      entry-label entry-block
                                                      conclusion-label conclusion-block))
     (@program info/prelude+entry+conclusion
               blocks/prelude+entry+conclusion)]))
