#lang racket

;; the module implements the generation of any necessary setup
;; (prelude) and teardown (conclusion) in terms of X86 (base pointer,
;; stack pointer) before being able to run the main code

(provide (contract-out
          ;; generates prelude and conclusion for the main code and stores it in the info field of the program
          [prelude-and-conclusion (-> @program? @program?)]))

(require "ast.rkt")

;; generate-prelude : integer -> (listof instruction)
(define (generate-prelude stack-size)
  (define stash-rbp (@instruction 'pushq (list (@register 'rbp))))
  (define set-rbp (@instruction 'movq (list (@register 'rsp) (@register 'rbp))))
  (define adjust-rsp (@instruction 'subq (list (@immediate stack-size) (@register 'rsp))))
  (define jmp-to-code (@jump 'start))
  (list stash-rbp set-rbp adjust-rsp jmp-to-code))

;; generate-conclusion : integer -> (listof instruction)
(define (generate-conclusion stack-size)
  (define adjust-rsp (@instruction 'addq (list (@immediate stack-size) (@register 'rsp))))
  (define restore-rbp (@instruction 'popq (list (@register 'rbp))))
  (define return (@instruction 'retq empty))
  (list adjust-rsp restore-rbp return))

(define (prelude-and-conclusion program)
  (match program
    [(@program info body)
     (define stack-size (dict-ref info 'stack-size))
     (define prelude (generate-prelude stack-size))
     (define conclusion (generate-conclusion stack-size))
     (define info* (dict-set* info 'prelude prelude 'conclusion conclusion))
     (@program info* body)]))
