#lang racket

;; the module implements the conversion from the X86 ast to concrete syntax in form of a string

;; takes the program, prelude and conclusion and generates a string of valid X86 code
(provide (contract-out [print-x86 (-> @program? string?)]))

(require "ast.rkt"
         "basic-block.rkt")

;; normalize-label : symbol -> symbol

(define normalize-label
  (match (system-type 'os)
    ['macosx (lambda (lbl) (string->symbol (format "_~a" lbl)))]
    [not-macos identity]))

;; print-x86-arg : argument -> string

(define (print-x86-arg arg)
  (match arg
    [(@register reg) (format "%~a" reg)]
    [(@dereference reg offset) (format "~a(%~a)" offset reg)]
    [(@immediate n) (format "$~a" n)]))

;; print-x86-instruction : instruction -> string

(define (print-x86-instruction instruction)
  (match instruction
    [(@instruction op args)
     (define args/printed (map print-x86-arg args))
     (format "~a ~a" op (string-join args/printed ", "))]
    [(@set cc reg) (format "set~a ~a" cc (print-x86-arg reg))]
    [(@call label arity) (format "callq ~a" (normalize-label label))]
    [(@jump label) (format "jmp ~a" (normalize-label label))]
    [(@jumpif cc label) (format "j~a ~a" cc (normalize-label label))]))

;; print-x86-block : symbol (listof instruction) -> (listof string)

(define (print-x86-block label body)
  (if (empty? body)
      empty
      (list* (format "~a:" (normalize-label label)) (map print-x86-instruction body))))

;; globl : symbol -> string

(define (globl label)
  (format ".globl ~a" (normalize-label label)))

;; build-program : (listof string) ... -> string

(define (build-program . lines)
  (string-join (flatten lines) "\n"))

(define (print-x86 program)
  (match program
    [(@program info blocks)
     (define prelude (dict-ref info 'prelude))
     (define x86-blocks
       (for/list ([(label block) (in-dict blocks)])
         (match-define (basic-block info instructions) block)
         (print-x86-block label instructions)))
     (define globl-directive (globl prelude))
     (apply build-program globl-directive x86-blocks)]))
