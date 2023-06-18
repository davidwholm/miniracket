#lang racket

;; the module implements the generation of any necessary setup
;; (prelude) and teardown (conclusion) in terms of X86 (base pointer,
;; stack pointer) before being able to run the main code

(provide (contract-out
          ;; generates prelude and conclusion for the main code and
          ;; stores it in the info field of the program
          [prelude-and-conclusion (-> @program? @program?)]))

(require "ast.rkt")

;; generate-prelude : integer -> (list @register) -> (list instruction)

(define (generate-prelude stack-size used-callee)
  (define stash-rbp (@instruction 'pushq (list (@register 'rbp))))
  (define set-rbp (@instruction 'movq (list (@register 'rsp) (@register 'rbp))))
  (define stash-used-callee (for/list ([used used-callee])
                              (@instruction 'pushq used)))
  (define adjust-rsp (@instruction 'subq (list (@immediate stack-size) (@register 'rsp))))
  (define jmp-to-code (@jump 'start))
  `(,stash-rbp ,set-rbp ,@stash-used-callee ,adjust-rsp ,jmp-to-code))

;; generate-conclusion : integer -> (list @register) -> (list instruction)

(define (generate-conclusion stack-size used-callee)
  (define adjust-rsp (@instruction 'addq (list (@immediate stack-size) (@register 'rsp))))
  (define restore-used-callee (for/list ([used (reverse used-callee)])
                                (@instruction 'popq used)))
  (define restore-rbp (@instruction 'popq (list (@register 'rbp))))
  (define return (@instruction 'retq empty))
  `(,adjust-rsp ,@restore-used-callee ,restore-rbp ,return))

;; align-stack : integer -> integer

(define (align-stack stack)
  (cond
    [(zero? (modulo stack 16)) stack]
    [else
     (define to-fill (- 16 (modulo stack 16)))
     (+ stack to-fill)]))

;; calculate-stack-size : integer -> integer -> integer

(define (calculate-stack-size spilled used-callee)
  (define spilled*int-size (* spilled 8))
  (define used-callee*int-size (* used-callee 8))
  (define spilled+used-callee (+ spilled*int-size used-callee*int-size))
  (define spilled+used-callee/aligned (align-stack spilled+used-callee))
  (- spilled+used-callee/aligned used-callee*int-size))

(define (prelude-and-conclusion program)
  (match program
    [(@program info body)
     (define spilled (dict-ref info 'spilled))
     (define used-callee (dict-ref info 'used-callee))
     (define stack-size (calculate-stack-size (length spilled) (length used-callee)))
     (define prelude (generate-prelude stack-size used-callee))
     (define conclusion (generate-conclusion stack-size used-callee))
     (define info* (dict-set* info 'prelude prelude 'conclusion conclusion))
     (@program info* body)]))
