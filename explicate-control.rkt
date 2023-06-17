#lang racket

;; the module implements the flattening of the l-var abstract syntax
;; tree into a linear sequence of c-var statements, and these into
;; basic blocks

(provide ;; flattens the body of program into a sequence of c-var
         ;; statements, and creates basic blocks
         (contract-out [explicate-control (-> @program? @program?)]))

(require "ast.rkt")

;; merge-blocks : (list (cons label statement)) ... -> (list (cons label statement))

;; take a variadic amount of blocks and merge them, removing any
;; entries with duplicate keys

(define (merge-blocks . blocks)
  (define merged-blocks (apply append blocks))
  (define merged-blocks/no-dups (remove-duplicates merged-blocks #:key car))
  merged-blocks/no-dups)

(struct explicated (tail blocks) #:transparent)

;; explicate-assign : symbol -> expression -> tail -> explicated

;; take a variable name, the expression it is assigned, and a tail,
;; and produce a tail with any created blocks

(define (explicate-assign var rhs cont blocks)
  (match rhs
    [(or (@variable _) (@integer _) (@primitive _ _) (@boolean _))
     (define assign (@assignment (@variable var) rhs))
     (explicated (@sequence assign cont) blocks)]
    [(@if cnd thn els)
     ;; (let ([x (if #t 23 10)])
     ;;   (+ x 10))
     ;; =>
     ;; (explicate-assign x (if #t 23 10) (return (+ x 10)) blocks)

     ;; goto cont-label * (cont-label => (return (+ x 10)))
     (match-define (explicated goto/cont blocks/cont) (create-block cont blocks))
     ;; (assign x 23), (goto cont-label) * (cont-label => (return (+ x 10)))
     (match-define (explicated assign/thn blocks/thn) (explicate-assign var thn goto/cont blocks))
     ;; (assign x 10), (goto cont-label) * (cont-label => (return (+ x 10)))
     (match-define (explicated assign/els blocks/els) (explicate-assign var els goto/cont blocks))
     (explicate-pred cnd assign/thn assign/els (merge-blocks blocks/cont blocks/thn blocks/els))]
    [(@let var^ rhs^ body^)
     (match-define (explicated assign/var+body^ blocks/var+body^) (explicate-assign var body^ cont))
     (explicate-assign var^ rhs^ assign/var+body^ blocks/var+body^)]))

;; explicate-pred : expression -> tail -> tail -> explicated

;; take an expression in the predicate position of an if expression, a
;; tail for the then branch and a tail for the else branch, and return
;; a tail with any created blocks

(define (explicate-pred cnd thn els blocks)
  (match cnd
    [(@if cnd^ thn^ els^)
     ;; (if (if (and #t #t)
     ;;         #t
     ;;         #f)
     ;;     (return 42)
     ;;     (return 24))
     ;; (goto 42-label) * (42-label => (return 42))
     (match-define (explicated goto/thn blocks/thn) (create-block thn blocks))
     ;; (goto 24-label) * (24-label => (return 24))
     (match-define (explicated goto/els blocks/els) (create-block els blocks))
     ;; (if #t (goto 42-label) (goto 24-label)) * ...
     (match-define (explicated if/thn^ blocks/thn^) (explicate-pred thn^ goto/thn goto/els blocks))
     ;; (if #f (goto 42-label) (goto 24-label)) * ...
     (match-define (explicated if/els^ blocks/els^) (explicate-pred els^ goto/thn goto/els blocks))
     ;; (explicate-pred (and #t #t)
     ;;                 (if #t (goto 42-label) (goto 24-label))
     ;;                 (if #f (goto 42-label) (goto 24-label))
     ;;                 (42-label => (return 42), 24-label => (return 24)))
     (explicate-pred cnd^
                     if/thn^
                     if/els^
                     (merge-blocks blocks/thn blocks/els blocks/thn^ blocks/els^))]
    [(@let var rhs body)
     ;; (explicate-pred (let ([x 23]) (eq? x 23)) (return 10) (return 20))
     ;; (if (eq? x 23) (goto 10-label) (goto 20-label)) * (10-label => (return 10), 20-label => (return 20))
     (match-define (explicated if/body blocks/body) (explicate-pred body thn els blocks))
     ;; (assign x 23), (if (eq? x 23) (goto 10-label) (goto 20-label)) * ...
     (match-define (explicated assign/var+rhs/if blocks/var+rhs/if)
       (explicate-assign var rhs if/body blocks))
     (explicated assign/var+rhs/if (merge-blocks blocks/body blocks/var+rhs/if))]
    [(or (@primitive _ _) (@variable _))
     ;; (if (and #t #f) (return (+ 10 20)) (return (+ 30 40)))
     ;; (goto thn-label) * (thn-label => (return (+ 10 20)))
     (match-define (explicated goto/thn blocks/thn) (create-block thn blocks))
     ;; (goto els-label) * (els-label => (return (+ 30 40)))
     (match-define (explicated goto/els blocks/els) (create-block els blocks))
     (explicated (@if cnd goto/thn goto/els) (merge-blocks blocks/thn blocks/els))]
    [(@boolean b) ; constant booleans as conditionals simply discard
     ; the if expression and keep the then branch if it
     ; is true, or the else branch otherwise
     (explicated (if b thn els) blocks)]))

;; create-block : tail -> blocks -> explicated

(define (create-block tail blocks)
  (cond
    [(@goto? tail) (explicated tail blocks)]
    [else
     (define label (gensym 'block))
     (define goto (@goto label))
     (define block (@block empty tail))
     (define blocks/tail (dict-set blocks label block))
     (explicated goto blocks/tail)]))

;; explicate-tail : expression -> explicated

;; take an expression in tail position and produce a tail and any
;; created blocks

(define (explicate-tail expr blocks)
  (match expr
    [(or (@variable _) (@integer _) (@primitive _ _) (@boolean _)) (explicated (@return expr) blocks)]
    [(@if cnd thn els)
     (match-define (explicated tail/thn blocks/thn) (explicate-tail thn blocks))
     (match-define (explicated tail/els blocks/els) (explicate-tail els blocks))
     (explicate-pred cnd tail/thn tail/els (merge-blocks blocks/thn blocks/els))]
    [(@let var rhs body)
     (match-define (explicated cont blocks/body) (explicate-tail body blocks))
     (explicate-assign var rhs cont (merge-blocks blocks/body blocks))]))

(define (explicate-control program)
  (match program
    [(@program info body)
     (match-define (explicated tail blocks) (explicate-tail body empty))
     (match-define (explicated (@goto entry-point) blocks/tail) (create-block tail blocks))
     (@program (dict-set info 'entry-point entry-point) blocks/tail)]))

#;(module+ test
    (require rackunit)

    (test-case "Explicating control of an @integer node in tail position returns it"
      (check-equal? (explicate-tail (@integer 10)) (@return (@integer 10))))

    (test-case "Explicating control of a @variable node in tail position returns it"
      (check-equal? (explicate-tail (@variable 'x)) (@return (@variable 'x))))

    (test-case "Explicating control of a @primitive node in tail position returns it"
      (define @primitive-node (@primitive '+ (list (@integer 10) (@variable 'x))))
      (check-equal? (explicate-tail @primitive-node) (@return @primitive-node)))

    (test-case "Explicating control of an @integer node in assignment position assigns it"
      (check-equal? (explicate-assign 'x (@integer 10) (@return (@variable 'x)))
                    (@sequence (@assignment (@variable 'x) (@integer 10)) (@return (@variable 'x)))))

    (test-case "Explicating control of a @variable node in assignment position assigns it"
      (check-equal? (explicate-assign 'x (@variable 'y) (@return (@variable 'x)))
                    (@sequence (@assignment (@variable 'x) (@variable 'y)) (@return (@variable 'x)))))

    (test-case "Explicating control of a @primitive node in assignment position assigns it"
      (define @primitive-node (@primitive '+ (list (@integer 10) (@integer 20))))
      (check-equal? (explicate-assign 'x @primitive-node (@return (@variable 'x)))
                    (@sequence (@assignment (@variable 'x) @primitive-node)
                               (@return (@variable 'x))))))
