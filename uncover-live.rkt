#lang racket

;; the module implements liveness analysis, the result of which is
;; stored in the info field under 'live

(provide (contract-out
          ;; determines for each program point the live variables and
          ;; stores it in the info field
          [uncover-live (-> @program? @program?)]))

(require "ast.rkt"
         racket/trace)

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
     (set read)]
    [(@instruction 'negq (list read))
     (set read)]
    [(@instruction (or 'addq 'subq) (list (and read-a (or (@variable _)
                                                          (@register _)))
                                          read-b)) ; read-b is always a location (cannot write to immediate)
     (set read-a read-b)]
    [(@instruction (or 'addq 'subq) (list _ read))
     (set read)]
    [(@call label arity)
     (list->set (take argument-passing-registers arity))]
    [instruction/no-reads (set)]))

;; compute the list of locations an instruction writes to

;; write-set : instruction -> (listof (@register | @variable))
(define (write-set instruction)
  (match instruction
    [(@instruction (or 'movq 'addq 'subq) (list _ written))
     (set written)]
    [(@instruction 'negq (list written))
     (set written)]
    [(@call label arity)
     (list->set caller-saved-registers)]
    [instruction/no-writes (set)]))

;; live-after(n) = ∅
;; live-after(k) = live-before(k + 1)
;; live-before(k) = (live-after(k) – W(k)) ∪ R(k)

;; compute the list of sets of live variables at (between) any given program point

;; uncover-live* : (listof instruction) -> (listof (setof (variable | register)))
(define (uncover-live* instructions label->live)
  (match instructions
    [(== empty)
     (list (set))]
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
     (define label->live (list (cons 'conclusion (set (@register 'rax)
                                                      (@register 'rsp)))))
     (define live (uncover-live* body label->live))
     (@program (dict-set info 'live live) body)]))

(module+ test
  (require rackunit)

  (test-case "Figure 3.5 from book"
    (define instructions (list (@instruction 'movq (list (@immediate 1) (@variable 'v)))
                               (@instruction 'movq (list (@immediate 42) (@variable 'w)))
                               (@instruction 'movq (list (@variable 'v) (@variable 'x)))
                               (@instruction 'addq (list (@immediate 7) (@variable 'x)))
                               (@instruction 'movq (list (@variable 'x) (@variable 'y))) 
                               (@instruction 'movq (list (@variable 'x) (@variable 'z)))
                               (@instruction 'addq (list (@variable 'w) (@variable 'z)))
                               (@instruction 'movq (list (@variable 'y) (@variable 't)))
                               (@instruction 'negq (list (@variable 't)))
                               (@instruction 'movq (list (@variable 'z) (@register 'rax)))
                               (@instruction 'addq (list (@variable 't) (@register 'rax)))
                               (@jump 'conclusion)))
    (define expected-live (list (set (@register 'rsp))
                                (set (@variable 'v) (@register 'rsp))
                                (set (@variable 'v) (@variable 'w) (@register 'rsp))
                                (set (@variable 'w) (@variable 'x) (@register 'rsp))
                                (set (@variable 'w) (@variable 'x) (@register 'rsp))
                                (set (@variable 'w) (@variable 'x) (@variable 'y) (@register 'rsp))
                                (set (@variable 'w) (@variable 'y) (@variable 'z) (@register 'rsp))
                                (set (@variable 'y) (@variable 'z) (@register 'rsp))
                                (set (@variable 't) (@variable 'z) (@register 'rsp))
                                (set (@variable 't) (@variable 'z) (@register 'rsp))
                                (set (@register 'rax) (@variable 't) (@register 'rsp))
                                (set (@register 'rax) (@register 'rsp))
                                (set)))
    (check-equal? (uncover-live* instructions (list (cons 'conclusion (set (@register 'rax)
                                                                           (@register 'rsp)))))
                  expected-live))

  (test-case "Figure 3.4 from book"
    (define instructions (list (@instruction 'movq (list (@immediate 5) (@variable 'a)))
                               (@instruction 'movq (list (@immediate 30) (@variable 'b)))
                               (@instruction 'movq (list (@variable 'a) (@variable 'c)))
                               (@instruction 'movq (list (@immediate 10) (@variable 'b)))
                               (@instruction 'addq (list (@variable 'b) (@variable 'c)))))
    (define expected-live (list (set)
                                (set (@variable 'a))
                                (set (@variable 'a))
                                (set (@variable 'c))
                                (set (@variable 'b) (@variable 'c))
                                (set)))
    (check-equal? (uncover-live* instructions empty)
                  expected-live))

  (test-case "An empty list of instructions has one empty live set"
    (check-equal? (uncover-live* empty empty)
                  (list (set))))

  (test-case "A list with one write instruction and none that read again yields three empty live sets"
    (check-equal? (uncover-live* (list (@instruction 'movq (list (@immediate 23) (@variable 'x)))
                                       (@call 'read_int 0))
                                 empty)
                  (list (set) (set) (set))))

  (test-case "A list with one write instruction and one that reads it again yields one empty, one non-empty (with the written location), and one empty live set"
    (check-equal? (uncover-live* (list (@instruction 'movq (list (@immediate 23) (@variable 'x)))
                                       (@instruction 'movq (list (@variable 'x) (@variable 'y))))
                                 empty)
                  (list (set) (set (@variable 'x)) (set))))

  (test-case "A list with one jump instruction yields the live variables at the target of the jump and one empty live set"
    (define live-at-conclusion (set (@register 'rax)
                                    (@register 'rsp)))
    (check-equal? (uncover-live* (list (@jump 'conclusion)) (list (cons 'conclusion live-at-conclusion)))
                  (list live-at-conclusion (set)))))
