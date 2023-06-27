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

;; given a tail and a dictionary of basic blocks, return a label to a
;; block containing the tail and the updated dictionary

(define (create-block tail blocks)
  (cond
    [(@goto? tail) (explicated tail blocks)]
    [else
     (define label (gensym 'block))
     (define block (basic-block empty tail))
     (explicated (@goto label) (dict-set blocks label block))]))

;; take a variadic amount of blocks and merge them, removing any
;; entries with duplicate keys

(define (merge-blocks . blocks)
  (remove-duplicates (apply append blocks) #:key car))

(define (explicate-while cnd body cont blocks)
  ;; explicating a while loop ought to create two blocks; first, a
  ;; block containing a conditional that either jumps to the loop body
  ;; or continues on to the continuation; second, a block containing
  ;; the loop body itself
  (define loop-header-label (gensym 'loop-header))
  (define loop-body-label (gensym 'loop-body))
  (match-define (explicated if-cnd blocks/cnd) (explicate-pred cnd (@goto loop-body-label) cont blocks))
  (define loop-header-block (basic-block empty if-cnd))
  (match-define (explicated body-eff blocks/body) (explicate-effect body
                                                                    (@goto loop-header-label)
                                                                    blocks))
  (define loop-body-block (basic-block empty body-eff))
  (explicated (@goto loop-header-label) (dict-set* (merge-blocks blocks/body blocks/cnd)
                                                   loop-header-label loop-header-block
                                                   loop-body-label loop-body-block)))

(define (explicate-effect* effs cont blocks)
  (for/fold ([c cont]
             [bs blocks]
             #:result (explicated c bs))
            ([eff (reverse effs)])
    (match-define (explicated c^ bs^) (explicate-effect eff c bs))
    (values c^ bs^)))

(define (explicate-effect effect cont blocks)
  (match effect
    [(or (@integer _)
         (@variable _)
         (@boolean _)
         (@primitive _ _)
         (@void))
     ;; discard pure expressions in effect position
     (explicated cont blocks)]
    [(@set! var rhs)
     (explicate-assign var rhs cont blocks)]
    [(@let var rhs body)
     (match-define (and explicated-body (explicated cont^ blocks/cont^))
       (explicate-effect body cont blocks))
     ;; if the explication of body yields the same as the input
     ;; continuation, it means there are only pure subexpressions
     ;; inside it; this means we can simply ignore the assignment and
     ;; return the same continuation as given in the input
     (if (equal? cont cont^)
         explicated-body
         (explicate-assign var rhs cont^ blocks/cont^))]
    [(@while cnd body)
     (explicate-while cnd body cont blocks)]
    [(@begin effs body)
     (explicate-effect* (append effs (list body)) cont blocks)]))

;; take a variable name, the expression it is assigned, and a tail,
;; and produce a tail with any created blocks

(define (explicate-assign var rhs cont blocks)
  (match rhs
    [(and (or (@variable _)
              (@integer _)
              (@primitive _ _)
              (@boolean _)
              (@void))
          simple)
     (define assign (@assignment (@variable var) simple))
     (explicated (@sequence assign cont) blocks)]
    [(@while cnd body)
     (explicate-while cnd body (@sequence (@assignment (@variable var) (@void)) cont) blocks)]
    [(@set! var^ rhs^)
     (explicate-assign var^ rhs^ (@sequence (@assignment (@variable var) (@void)) cont) blocks)]
    [(@begin effs body)
     (match-define (explicated assign-var blocks/var) (explicate-assign var body cont blocks))
     (explicate-effect* effs assign-var blocks/var)]
    [(@if cnd thn els)
     (match-define (explicated goto-cont blocks/cont) (create-block cont blocks))
     (match-define (explicated assign-thn blocks/thn) (explicate-assign var thn goto-cont blocks))
     (match-define (explicated assign-els blocks/els) (explicate-assign var els goto-cont blocks))
     (explicate-pred cnd assign-thn assign-els (merge-blocks blocks/cont blocks/thn blocks/els))]
    [(@let var^ rhs^ body^)
     (match-define (explicated assign/body^ blocks/body^) (explicate-assign var body^ cont blocks))
     (explicate-assign var^ rhs^ assign/body^ blocks/body^)]))

;; take an expression in the predicate position of an if expression, a
;; tail for the then branch and a tail for the else branch, and return
;; a tail with any created blocks

(define (explicate-pred cnd thn els blocks)
  (match cnd
    [(@if cnd^ thn^ els^)
     (match-define (explicated goto-thn blocks/thn) (create-block thn blocks))
     (match-define (explicated goto-els blocks/els) (create-block els blocks))
     (match-define (explicated if-thn^ blocks/thn^) (explicate-pred thn^ goto-thn goto-els blocks))
     (match-define (explicated if-els^ blocks/els^) (explicate-pred els^ goto-thn goto-els blocks))
     (explicate-pred cnd^ if-thn^ if-els^ (merge-blocks blocks/thn blocks/els blocks/thn^ blocks/els^))]
    [(@let var rhs body)
     (match-define (explicated if-body blocks/body) (explicate-pred body thn els blocks))
     (match-define (explicated assign-rhs blocks/rhs)
       (explicate-assign var rhs if-body blocks))
     (explicated assign-rhs (merge-blocks blocks/body blocks/rhs))]
    [(or (@primitive _ _)
         (@variable _))
     (match-define (explicated goto-thn blocks/thn) (create-block thn blocks))
     (match-define (explicated goto-els blocks/els) (create-block els blocks))
     (explicated (@if cnd goto-thn goto-els) (merge-blocks blocks/thn blocks/els))]
    [(@begin effs body)
     (match-define (explicated if-body blocks/body) (explicate-pred body thn els blocks))
     (explicate-effect* effs if-body blocks/body)]
    [(@boolean b)
     (explicated (if b thn els) blocks)]))

;; take an expression in tail position and produce a tail and any
;; created blocks

(define (explicate-tail expr blocks)
  (match expr
    [(and (or (@variable _)
              (@integer _)
              (@primitive _ _)
              (@boolean _)
              (@void))
          simple)
     (explicated (@return simple) blocks)]
    [(@set! var rhs)
     (explicate-assign var rhs (@return (@void)) blocks)]
    [(@while cnd body)
     (explicate-while cnd body (@return (@void)) blocks)]
    [(@begin effs body)
     (match-define (explicated tail blocks/tail) (explicate-tail body blocks))
     (explicate-effect* effs tail blocks/tail)]
    [(@if cnd thn els)
     (match-define (explicated thn-tail blocks/thn) (explicate-tail thn blocks))
     (match-define (explicated els-tail blocks/els) (explicate-tail els blocks))
     (explicate-pred cnd thn-tail els-tail (merge-blocks blocks/thn blocks/els))]
    [(@let var rhs body)
     (match-define (explicated body-tail blocks/body) (explicate-tail body blocks))
     (explicate-assign var rhs body-tail (merge-blocks blocks/body blocks))]))

(define (explicate-control program)
  (match program
    [(@program info body)
     (define prelude-label 'main)
     (define prelude-block (basic-block empty empty))
     (define conclusion-label 'conclusion)
     (define conclusion-block (basic-block empty empty))
     (match-define (explicated tail blocks/tail) (explicate-tail body empty))
     (define start-label 'start)
     (define start-block (basic-block empty tail))
     (@program (dict-set* info
                          'prelude prelude-label
                          'start start-label
                          'conclusion conclusion-label)
               (dict-set* blocks/tail
                          prelude-label prelude-block
                          start-label start-block
                          conclusion-label conclusion-block))]))
