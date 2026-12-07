#lang htdp/isl+

; [X Y] [X Y -> Y] Y [List-of X] -> Y
(define (f*ldl f i l0)
  (local (; Y [List-of X] -> Y
          ; accumulator a is the result of folding values
          ; in l0 with f from left to right, that precede l
          (define (foldr/a a l)
            (cond
              [(empty? l) a]
              [else
               (foldr/a (f (first l) a) (rest l))])))
    (foldr/a i l0)))

; [X] N [N -> X] -> [List-of X]
; creates a list of length n by applying f to elements
; 0..n-1
(check-expect (build-l*st 3 add1) (build-list 3 add1))
(define (build-l*st n f)
  (local (; N [List-of X] -> [List-of X]
          ; creates a list of length i by applying f to
          ; elements 0..(i-1) and appends the result to acc
          ; accumulator acc is a list f(i)..f(n - 1)
          (define (build-l*st/a i acc)
            (cond
              [(zero? i) acc]
              [else (build-l*st/a (sub1 i) (cons (f (sub1 i)) acc))])))
    (build-l*st/a n '())))
