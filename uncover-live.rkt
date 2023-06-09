#lang racket

;; the module implements liveness analysis, the result of which is
;; stored in the info field under 'live

(provide (contract-out
          ;; determines for each program point the live variables and
          ;; stores it in the info field
          [uncover-live (-> @program? @program?)]))

(require "ast.rkt")

;; list of callee saved registers, that is, registers that the callee
;; has the responsibility of stashing away if being used

;; callee-saved-registers : (listof @register)
(define callee-saved-registers
  (for/list ([register '(rsp rbp rbx r12 r13 r14 r15)])
    (@register register)))

;; list of caller saved registers, that is, registers that the caller
;; has to stash away if being used

;; caller-saved-registers : (listof @register)
(define caller-saved-registers
  (for/list ([register '(rax rcx rdx rsi rdi r8 r9 r10 r11)])
    (@register register)))

;; list of argument passing registers, that is, registers used at call
;; sites to put arguments in

;; argument-passing-registers : (listof @register)
(define argument-passing-registers
  (for/list ([register '(rdi rsi rdx rcx r8 r9)])
    (@register register)))

;; compute the list of locations an instruction reads from

;; read-set : instruction -> (listof (variable | register))
(define (read-set instruction)
  (match instruction
    [(@instruction 'movq (list (and read (or (@variable _)
                                             (@register _)))
                               _))
     (list read)]
    [(@instruction (or 'addq 'subq) (list (and read-a (or (@variable _)
                                                          (@register _)))
                                          read-b)) ; read-b is always a location (cannot write to immediate)
     (list read-a read-b)]
    [(@instruction (or 'addq 'subq) (list _ read))
     (list read)]
    [(@call label arity)
     (take argument-passing-registers arity)]
    [instruction/no-reads empty]))

;; compute the list of locations an instruction writes to

;; write-set : instruction -> (listof (@register | @variable))
(define (write-set instruction)
  (match instruction
    [(@instruction (or 'movq 'addq 'subq) (list _ written))
     (list written)]
    [(@call label arity)
     caller-saved-registers]
    [instruction/no-writes empty]))

;; live-after(n) = ∅
;; live-after(k) = live-before(k + 1)
;; live-before(k) = (live-after(k) – W(k)) ∪ R(k)

;; compute the list of sets of live variables at (between) any given program point

;; uncover-live* : (listof instruction) -> (listof (setof (variable | register)))
(define (uncover-live* instructions label->live)
  (match instructions
    [(== empty)
     (list empty)]
    [(list* instruction instructions)
     (match-define (list* after0 after*) (uncover-live* instructions label->live))
     (define live/not-written (set-subtract after0 (write-set instruction)))
     (define read (read-set instruction))
     (define before (match instruction
                      [(@jump label) (dict-ref label->live label)]
                      [non-jump (set-union live/not-written read)]))
     (list* before after0 after*)]))

(define (uncover-live program)
  (match program
    [(@program info body)
     (define label->live (list (cons 'conclusion (list (@register 'rax)
                                                       (@register 'rsp)))))
     (define live (uncover-live* body label->live))
     (@program (dict-set info 'live live) body)]))



(module+ test
  (require rackunit)

  (test-case "Figure 3.4 from book"
    (define instructions (list (@instruction 'movq (list (@immediate 5) (@variable 'x)))
                               (@instruction 'movq (list (@immediate 30) (@variable 'b)))
                               (@instruction 'movq (list (@variable 'a) (@variable 'c)))
                               (@instruction 'movq (list (@immediate 10) (@variable 'b)))
                               (@instruction 'addq (list (@variable 'b) (@variable 'c)))))
    (define expected-live (list empty
                                (set (@variable 'a))
                                (set (@variable 'a))
                                (set (@variable 'a))
                                (set (@variable 'a))
                                (set (@variable 'c))
                                (set (@variable 'c))
                                (set (@variable 'b) (@variable 'c))
                                (set (@variable 'b) (@variable 'c))
                                empty))
    (check-equal? (uncover-live* instructions empty)
                  expected-live))

  (test-case "An empty list of instructions has one empty live set"
    (check-equal? (uncover-live* empty empty)
                  (list empty)))

  (test-case "A list with one write instruction and none that read again yields three empty live sets"
    (check-equal? (uncover-live* (list (@instruction 'movq (list (@immediate 23) (@variable 'x)))
                                       (@call 'read_int 0))
                                 empty)
                  (list empty empty empty)))

  (test-case "A list with one write instruction and one that reads it again yields one empty, one non-empty (with the written location), and one empty live set"
    (check-equal? (uncover-live* (list (@instruction 'movq (list (@immediate 23) (@variable 'x)))
                                       (@instruction 'movq (list (@variable 'x) (@variable 'y))))
                                 empty)
                  (list empty (list (@variable 'x)) empty)))

  (test-case "A list with one jump instruction yields the live variables at the target of the jump and one empty live set"
    (define live-at-conclusion (list (@register 'rax)
                                     (@register 'rsp)))
    (check-equal? (uncover-live* (list (@jump 'conclusion)) (list (cons 'conclusion live-at-conclusion)))
                  (list live-at-conclusion empty))))
