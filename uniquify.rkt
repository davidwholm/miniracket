#lang racket

;; the module implements uniquification of l-var programs;
;; uniquification entails replacing all variable names with unique
;; variable names to make scoping explicit


(provide (contract-out
          ;; uniquifies all variables present in the body of the
          ;; program
          [uniquify (-> @program? @program?)]))

(require "ast.rkt")

;; uniquify* : (dict symbol symbol) -> expression -> expression

;; take an environment mapping original variable names to their new
;; unique name, and replace all occurrences in the expression with the
;; new name

(define ((uniquify* env) expr)
  (match expr
    [(@integer n) (@integer n)]
    [(@boolean b) (@boolean b)]
    [(@variable x)
     (define uniquified (dict-ref env x #f))
     (if uniquified
         (@variable uniquified)
         (error 'uniquify
                (format "the variable '~a' is unbound in the current uniquification environment" x)))]
    [(@primitive op args)
     (define uniquified-args (map (uniquify* env) args))
     (@primitive op uniquified-args)]
    [(@if cnd thn els)
     (@if ((uniquify* env) cnd)
          ((uniquify* env) thn)
          ((uniquify* env) els))]
    [(@let var rhs body)
     (define unique-var (gensym var))
     (define uniquified-rhs ((uniquify* env) rhs))
     (define uniquified-body ((uniquify* (dict-set env var unique-var)) body))
     (@let unique-var uniquified-rhs uniquified-body)]))

(define (uniquify program)
  (match program
    [(@program info body) (@program info ((uniquify* empty) body))]))

(module+ test
  (require rackunit)

  (test-case "Uniquification of an @integer node is the identity function"
    (check-equal? ((uniquify* empty) (@integer 23)) (@integer 23)))

  (test-case "Uniquification of a @primitive node with no variables is the identity function"
    (check-equal? ((uniquify* empty) (@primitive '+ (list (@integer 10) (@integer 10))))
                  (@primitive '+ (list (@integer 10) (@integer 10)))))

  (test-case "Uniquification of a @let node replaces the variable (and all its occurrences) with a symbol not equal to the original one"
    (check-match
     ((uniquify* empty) (@let 'x (@integer 10) (@primitive '+ (list (@integer 10) (@variable 'x)))))
     (@let unique-var _ (@primitive _ (list _ (@variable unique-var))))
     (not (equal? 'x unique-var))))

  (test-case "Uniquification of a @variable node in an empty environment raises a exn:fail:unbound-uniquified error"
    (check-exn exn:fail? (lambda () ((uniquify* empty) (@variable 'x)))))

  (test-case "Uniquification of a @variable node with a corresponding mapping in the environment replaces it with the mapped variable"
    (check-equal? ((uniquify* (dict-set empty 'x 'unique-x)) (@variable 'x)) (@variable 'unique-x))))
