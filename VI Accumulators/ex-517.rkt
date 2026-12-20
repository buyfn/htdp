#lang htdp/isl+

(define NOT-LAMBDA-EXPR-ERROR "Not a λ-expression")
(define NOT-APPLICATION-EXPR-ERROR "Not a function application")

; A Lam is one of:
; - a Symbol
; - (list 'λ (list Symbol) Lam)
; - (list Lam Lam)

; A LamSD is one of:
; - N
; - (list 'λ () LamSD)
; - (list LamSD LamSD)

(define ex1 '(λ (x) x))
(define ex2 '(λ (x) y))
(define ex3 '(λ (y) (λ (x) y)))
(define ex4 '((λ (x) (x x)) (λ (x) (x x))))

; x is bound in the first λ and is free in the second
(define ex5 '((λ (x) (x x)) (λ (y) x)))

(define ex6 '(λ (*undeclared) ((λ (x) (x *undeclared)) y)))

; Lam -> Boolean
(check-expect (is-var? 'x) #true)
(check-expect (is-var? '(λ (x) x)) #false)
(check-expect (is-var? '((λ (x) x) y)) #false)
(define is-var? symbol?)

; Lam -> Boolean
(check-expect (is-λ? 'x) #false)
(check-expect (is-λ? '(λ (x) x)) #true)
(check-expect (is-λ? '((λ (x) x) y)) #false)
(define (is-λ? ex)
  (and (list? ex)
       (= (length ex) 3)
       (symbol? (first ex))
       (symbol=? (first ex) 'λ)))

; Lam -> Boolean
(check-expect (is-app? 'x) #false)
(check-expect (is-app? '(λ (x) x)) #false)
(check-expect (is-app? '((λ (x) x) y)) #true)
(check-expect (is-app? ex4) #true)
(check-expect (is-app? '(λ (x) (x x))) #false)
(check-expect (is-app? '(x x)) #true)
(define (is-app? ex)
  (and (list? ex)
       (= (length ex) 2)))

; (list 'λ (list Symbol) Lam) -> Symbol
; extracts the parameter from a λ expression
(check-expect (λ-para '(λ (x) x)) 'x)
(define (λ-para ex)
  (cond
    [(is-λ? ex) (first (second ex))]
    [else (error NOT-LAMBDA-EXPR-ERROR)]))

; (list 'λ (list Symbol) Lam) -> Lam
; extracts the body from a λ expression
(check-expect (λ-body '(λ (x) y)) 'y)
(define (λ-body ex)
  (cond
    [(is-λ? ex) (third ex)]
    [else (error NOT-LAMBDA-EXPR-ERROR)]))

; (list Lam Lam) -> Lam
; extracts the function from an application
(check-expect (app-fun '((λ (x) x) y)) '(λ (x) x))
(check-expect (app-fun ex4) '(λ (x) (x x)))
(check-expect (app-fun '(x x)) 'x)
(define (app-fun ex)
  (cond
    [(is-app? ex) (first ex)]
    [else (error NOT-APPLICATION-EXPR-ERROR)]))

; (list Lam Lam) -> Lam
; extracts the argument from an application
(check-expect (app-arg '((λ (x) x) y)) 'y)
(check-expect (app-arg ex4) '(λ (x) (x x)))
(check-expect (app-arg '(x x)) 'x)
(define (app-arg ex)
  (cond
    [(is-app? ex) (second ex)]
    [else (error NOT-APPLICATION-EXPR-ERROR)]))

; Lam -> LamSD
; replaces all occurences of variables with a natural number that
; represents how far away the declaring λ is
(check-expect (static-distance ex1) '(λ () 0))
(check-expect (static-distance ex3) '(λ () (λ () 1)))
(check-expect (static-distance '((λ (x) ((λ (y) (y x)) x)) (λ (z) z)))
              '((λ () ((λ () (0 1)) 0)) (λ () 0)))
(define (static-distance le0)
    (local (; Lam [List-of Symbol] -> LamSD
          ; accumulator declareds is a list of all λ 
          ; parameters on the path from le0 to le
          (define (static-distance/a le declareds)
            (cond
              [(is-var? le)
               (if (member? le declareds)
                   (index-of le declareds)
                   (list '*undeclared le))]
              [(is-λ? le)
               (local ((define para (λ-para le))
                       (define body (λ-body le))
                       (define newd (cons para declareds)))
                 (list 'λ '()
                   (static-distance/a body newd)))]
              [(is-app? le)
               (local ((define fun (app-fun le))
                       (define arg (app-arg le)))
               (list (static-distance/a fun declareds)
                     (static-distance/a arg declareds)))])))
    (static-distance/a le0 '())))

; [X] X [List-of X] -> N
; returns the index of the element in the list
(define (index-of x l)
  (cond
    [(empty? l) (error "Element does not occur in list")]
    [(equal? (first l) x) 0]
    [else (add1 (index-of x (rest l)))]))
