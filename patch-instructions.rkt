#lang racket

;; the module implements any instructions that are invalid and need
;; patching before being valid X86

;; patches all invalid instructions in the program; that
;; means at most one memory reference in an instruction, and
;; immediates with a value of at most 2^16 when in the same
;; instruction as a memory reference
(provide (contract-out [patch-instructions (-> @program? @program?)]))

(require "ast.rkt")

(define immediate-limit (expt 2 16))

(define (immediate-too-large? n)
  (> n immediate-limit))

;; patch-instruction : instruction -> (list instruction)
(define (patch-instruction instruction)
  (match instruction
    [(or (@instruction op (list (and op1 (@dereference _ _)) (and op2 (@dereference _ _))))
         (@instruction op
                       (list (and op1 (@immediate (? immediate-too-large?)))
                             (and op2 (@dereference _ _)))))
     (list (@instruction 'movq (list op1 (@register 'rax)))
           (@instruction op (list (@register 'rax) op2)))]
    [ok-instruction (list ok-instruction)]))

;; trivial-move? : instruction -> bool

(define (trivial-move? instruction)
  (match instruction
    [(@instruction 'movq (list arg arg))
     #t]
    [_ #f]))

;; optimize-instructions : (list instruction) -> (list instruction)

(define (optimize-instructions instructions)
  (for/list ([instruction instructions]
             #:when (not (trivial-move? instruction)))
    instruction))

(define (patch-instructions program)
  (match program
    [(@program info body)
     (define patched (flatten (map patch-instruction body)))
     (define optimized (optimize-instructions patched))
     (@program info optimized)]))
