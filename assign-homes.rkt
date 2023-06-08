#lang racket

;; the module implements the assignment of homes (locations) to variables.
;; this currently amounts to allocating all values (integers) to the stack

(provide (contract-out
          ;; replaces all occurrences of variables in the instructions of the program with stack locations
          [assign-homes (-> @program? @program?)]))

(require "ast.rkt")

;; type-sizes : dictof symbol integer
(define type-sizes
  '((Int . 8)))

;; align-stack : integer -> integer
(define (align-stack stack)
  (cond
    [(zero? (modulo stack 16))
     stack]
    [else
     (define to-fill (- 16 (modulo stack 16)))
     (+ stack to-fill)]))

;; replace-variables/homes : (dictof symbol @dereference) -> instruction -> instruction
(define ((replace-variables/homes homes) instruction)
  (match instruction
    [(@instruction op args)
     (define args/homes (for/list ([arg args])
                          (match arg
                            [(@variable x)
                             (dict-ref homes x)]
                            [_ arg])))
     (@instruction op args/homes)]
    [instruction/no-variables instruction/no-variables]))

;; assign-homes+calculate-stack : (dictof symbol symbol) -> (values (dictof symbol @dereference) integer)
(define (assign-homes+calculate-stack locals-types)
  (define-values (homes stack)
    (for/fold ([homes empty]
               [stack 0])
              ([(local type) (in-dict locals-types)])
      (define homes/local (dict-set homes local (@dereference 'rsp stack)))
      (define stack+type-size (+ stack (dict-ref type-sizes type)))
      (values homes/local
              stack+type-size)))
  (values homes (align-stack stack)))

(define (assign-homes program)
  (match program
    [(@program info body)
     (define-values (homes stack-size) (assign-homes+calculate-stack
                                        (dict-ref info 'locals-types)))
     (define body/replaced-variables (map (replace-variables/homes homes) body))
     (define info* (dict-set* info 'homes homes 'stack-size stack-size))
     (@program info*
               body/replaced-variables)]))

(module+ test
  (require rackunit)

  (test-case "Assigning homes of zero variables results in zero allocations and stack-size 0"
    (define-values (homes stack)
      (assign-homes+calculate-stack empty))
    (check-equal? homes empty)
    (check-equal? stack 0))

  (test-case "Assigning homes of one variable of type 'Int results in one allocation at the top of the stack and stack-size 16"
    (define-values (homes stack)
      (assign-homes+calculate-stack '((x . Int))))
    (check-equal? homes `((x . ,(@dereference 'rsp 0))))
    (check-equal? stack 16))

  (test-case "Assigning homes of four variables of type 'Int results in four allocations and stack-size 32"
    (define-values (homes stack)
      (assign-homes+calculate-stack '((x . Int) (y . Int) (z . Int) (a . Int))))
    (check-equal? `((x . ,(@dereference 'rsp 0))
                    (y . ,(@dereference 'rsp 8))
                    (z . ,(@dereference 'rsp 16))
                    (a . ,(@dereference 'rsp 24)))
                  homes)
    (check-equal? stack 32))

  (test-case "Assigning homes of five variables of type 'Int results in five allocations and stack-size 64"
    (define-values (homes stack)
      (assign-homes+calculate-stack '((x . Int) (y . Int) (z . Int) (a . Int) (b . Int))))
    (check-equal? `((x . ,(@dereference 'rsp 0))
                    (y . ,(@dereference 'rsp 8))
                    (z . ,(@dereference 'rsp 16))
                    (a . ,(@dereference 'rsp 24))
                    (b . ,(@dereference 'rsp 32)))
                  homes)
    (check-equal? stack 48))

  (test-case "Replacing variables with homes in an instruction with no variables is the identity function"
    (define instruction (@instruction '+ (list (@immediate 32) (@immediate 10))))
    (check-equal? ((replace-variables/homes empty) instruction)
                  instruction))

  (test-case "Replacing variables with homes in an instruction with variables but no bound homes raises an exception"
    (define instruction (@instruction '+ (list (@variable 'x) (@immediate 10))))
    (check-exn exn:fail? (lambda ()
                           ((replace-variables/homes empty) instruction))))

  (test-case "Replacing variables with homes in an instruction with bound variables replaces them"
    (define instruction (@instruction '+ (list (@variable 'x) (@variable 'y))))
    (define expected (@instruction '+ (list (@dereference 'rsp 0) (@dereference 'rsp 8))))
    (check-equal? ((replace-variables/homes `((x . ,(@dereference 'rsp 0))
                                              (y . ,(@dereference 'rsp 8)))) instruction)
                  expected)))
