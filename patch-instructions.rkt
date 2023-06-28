#lang racket

;; the module implements any instructions that are invalid and need
;; patching before being valid X86

;; patches all invalid instructions in the program; that
;; means at most one memory reference in an instruction, and
;; immediates with a value of at most 2^16 when in the same
;; instruction as a memory reference
(provide (contract-out [patch-instructions (-> @program? @program?)]))

(require "ast.rkt"
         "basic-block.rkt")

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
    [_ (list instruction)]))

;; optimize-instructions : (list instruction) -> (list instruction)

(define (optimize-instructions instructions)
  (match instructions
    [(== empty) empty]
    ;; move x, x
    [(list* (@instruction 'movq (list (and (or (@variable _)
                                               (@register _)
                                               (@dereference _ _)) arg)
                                      arg))
            instructions)
     (optimize-instructions instructions)]
    ;; move x, y
    ;; move y, x
    [(list* (@instruction 'movq (list (and (or (@variable _)
                                               (@register _)
                                               (@dereference _ _)) arg1)
                                      (and (or (@variable _)
                                               (@register _)
                                               (@dereference _ _)) arg2)))
            (@instruction 'movq (list arg2 arg1))
            instructions)
     (optimize-instructions instructions)]
    [(list* instruction instructions)
     (list* instruction (optimize-instructions instructions))]))

(define (patch-instructions-in-blocks blocks)
  (for/fold ([blocks/patched empty])
            ([(label block) (in-dict blocks)])
    (match-define (basic-block info instructions) block)
    (dict-set blocks/patched
              label
              (basic-block info (optimize-instructions
                                 (flatten (map patch-instruction instructions)))))))

(define (patch-instructions program)
  (match program
    [(@program info blocks)
     (@program info (patch-instructions-in-blocks blocks))]))
