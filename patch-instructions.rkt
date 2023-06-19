#lang racket

;; the module implements any instructions that are invalid and need
;; patching before being valid X86

;; patches all invalid instructions in the program; that
;; means at most one memory reference in an instruction, and
;; immediates with a value of at most 2^16 when in the same
;; instruction as a memory reference
(provide (contract-out [patch-instructions (-> @program? @program?)]))

(require "ast.rkt"
         "basic-block.rkt"
         "location.rkt")

(define immediate-limit (expt 2 16))

(define (immediate-too-large? n)
  (> n immediate-limit))

;; patch-instruction : instruction -> (list instruction)
(define (patch-instruction instruction)
  (match instruction
    [(@instruction op (list (and op1 (@dereference _ _)) ; too many memory references
                            (and op2 (@dereference _ _))))
     (list (@instruction 'movq (list op1 (@register 'rax)))
           (@instruction op (list (@register 'rax) op2)))]
    [(@instruction op (list (and op1 (@immediate (? immediate-too-large?))) ; too large immediate operand
                            (and op2 (@dereference _ _))))
     (list (@instruction 'movq (list op1 (@register 'rax)))
           (@instruction op (list (@register 'rax) op2)))]
    [(@instruction 'cmpq (list op1 (? @immediate? op2))) ; second operand of cmpq is an immediate
     (list (@instruction 'movq (list op2 (@register 'rax)))
           (@instruction 'cmpq (list op1 (@register 'rax))))]
    [ok-instruction (list ok-instruction)]))

;; trivial-move? : instruction -> bool

(define (trivial-move? instruction)
  (match instruction
    [(@instruction 'movq (list (location arg) (location arg)))
     #t]
    [_ #f]))

;; optimize-instructions : (list instruction) -> (list instruction)

(define (optimize-instructions instructions)
  (for/list ([instruction instructions]
             #:when (not (trivial-move? instruction)))
    instruction))

(define (patch-instructions-in-blocks blocks)
  (for/fold ([blocks/patched empty])
            ([(label block) (in-dict blocks)])
    (match-define (basic-block info instructions) block)
    (define patched (append-map patch-instruction instructions))
    (define optimized (optimize-instructions patched))
    (dict-set blocks/patched label (basic-block info optimized))))

(define (patch-instructions program)
  (match program
    [(@program info blocks)
     (define blocks^ (patch-instructions-in-blocks blocks))
     (@program info blocks^)]))
