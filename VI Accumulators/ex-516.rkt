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

; Lam -> Lam 
(define (undeclareds le0)
  (local (; Lam [List-of Symbol] -> Lam
          ; accumulator declareds is a list of all λ 
          ; parameters on the path from le0 to le
          (define (undeclareds/a le declareds)
            (cond
              [(is-var? le)
               (if (member? le declareds)
                   (string->symbol
                    (string-append "declared:"
                                   (symbol->string le)))
                   (string->symbol
                    (string-append "undeclared:"
                                   (symbol->string le))))]
              [(fun? le)
               (local ((define para (fun-para le))
                       (define body (fun-body le))
                       (define newd (cons para declareds)))
                 (make-fun para (undeclareds/a body newd)))]
              [(app? le)
               (local ((define fun (app-fun le))
                       (define arg (app-arg le)))
                 (make-app (undeclareds/a fun declareds)
                           (undeclareds/a arg declareds)))])))
    (undeclareds/a le0 '())))
