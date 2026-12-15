#lang htdp/isl+

; A Lam is one of:
; - a Symbol
; - Function
; - Application

(define-struct fun [para body])
; A Function is a structure
; (make-fun Symbol Lam)

(define-struct app [fun arg])
; An Application is a structure
; (make-app Lam Lam)

(define ex1 (make-fun 'x 'x))
(define ex2 (make-fun 'x 'y))
(define ex3 (make-fun 'y (make-fun 'x 'y)))
(define ex4 (make-app (make-fun 'x (make-app 'x 'x))
                      (make-fun 'x (make-app 'x 'x))))

; Lam -> Boolean
(check-expect (is-var? 'x) #true)
(check-expect (is-var? (make-fun 'x 'x)) #false)
(check-expect (is-var? (make-app (make-fun 'x 'x) 'y)) #false)
(define is-var? symbol?)

; Lam -> [List-of Symbol]
; produces the list of all symbols used as λ parameters in a λ term
(check-expect (declareds ex1) '(x))
(check-expect (declareds ex2) '(x))
(check-expect (declareds ex3) '(y x))
(check-expect (declareds ex4) '(x x))
(check-expect (declareds (make-fun 'x (make-app 'x 'x))) '(x))
(define (declareds ex)
  (cond
    [(is-var? ex) '()]
    [(fun? ex) (cons (fun-para ex)
                     (declareds (fun-body ex)))]
    [(app? ex) (append (declareds (app-fun ex))
                       (declareds (app-arg ex)))]
    [else (error "Unparsable expression: " ex)]))
