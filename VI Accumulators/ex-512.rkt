#lang htdp/isl+

(define NOT-LAMBDA-EXPR-ERROR "Not a λ-expression")
(define NOT-APPLICATION-EXPR-ERROR "Not a function application")

; A Lam is one of:
; - a Symbol
; - (list 'λ (list Symbol) Lam)
; - (list Lam Lam)

(define ex1 '(λ (x) x))
(define ex2 '(λ (x) y))
(define ex3 '(λ (y) (λ (x) y)))
(define ex4 '((λ (x) (x x)) (λ (x) (x x))))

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

; Lam -> [List-of Symbol]
; produces the list of all symbols used as λ parameters in a λ term
(check-expect (declareds ex1) '(x))
(check-expect (declareds ex2) '(x))
(check-expect (declareds ex3) '(y x))
(check-expect (declareds ex4) '(x x))
(check-expect (declareds '(λ (x) (x x))) '(x))
(define (declareds ex)
  (cond
    [(is-var? ex) '()]
    [(is-λ? ex) (cons (λ-para ex)
                      (declareds (λ-body ex)))]
    [(is-app? ex) (append (declareds (app-fun ex))
                          (declareds (app-arg ex)))]
    [else (error "Unparsable expression: " ex)]))
