#lang htdp/isl+

; Matrix -> Matrix
; finds a row that doesn't start with 0 and
; uses it as the first one
; generative moves the first row to last place
(check-expect (rotate '((0 4 5) (1 2 3)))
              '((1 2 3) (0 4 5)))
(define (rotate M)
  (cond
    [(all-first-zero? M) (error "All leading coefficients are 0")]
    [(not (= (first (first M)) 0)) M]
    [else
     (rotate (append (rest M) (list (first M))))]))

(check-expect (rotate.v2 '((0 4 5) (1 2 3)))
              '((1 2 3) (0 4 5)))
(define (rotate.v2 M0)
  (local (; Matrix Matrix -> Matrix
          ; accumulator seen contains the rows we already checked
          ; and found they start with 0
          (define (rotate/a M seen)
            (cond
              [(empty? M)
               (error "Can't find a row starting with non-zero")]
              [else (if (eq-first-zero? (first M))
                        (rotate/a (rest M)
                                  (cons (first M) seen))
                        (append M seen))])))
    (rotate/a M0 '())))

; Matrix -> Boolean
; determines whether all rows start with zero
(check-expect (all-first-zero? '((2 3 3 8)
                                 (2 3 -2 3)))
              #false)
(check-expect (all-first-zero? '((0 3 3 8)
                                 (2 3 -2 3)))
              #false)
(check-expect (all-first-zero? '((0 3 3 8)
                                 (0 3 -2 3)))
              #true)
(define (all-first-zero? soe)
  (andmap eq-first-zero? soe))

; Row -> Boolean
; determines whether the first item in the row is zero
(check-expect (eq-first-zero? '(2 3 8)) #false)
(check-expect (eq-first-zero? '(0 3 8)) #true)
(define (eq-first-zero? e) (= 0 (first e)))

(define M (append (make-list 1000 '(0 4 5))
                  (list (list 1 4 5))))

(time (first (rotate M))) ; cpu time: 33 real time: 35 gc time: 3
(time (first (rotate.v2 M))) ; cpu time: 0 real time: 0 gc time: 0

