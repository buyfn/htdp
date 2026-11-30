#lang htdp/isl+

; [List-of Number] -> Number
; computes the product of a list of numbers
; performance: O(n) - performs as many multiplications
; as there are items in the input list
(check-expect (product '(1 2 3)) 6)
(check-expect (product '()) 1)
(define (product lon0)
  (local (; [List-of Number] Number -> Number
          ; computes the product of a list of numbers
          ; accumulator acc is the product of numbers
          ; in part of lon0 that is outside of lon
          (define (product/a lon acc)
            (cond
              [(empty? lon) acc]
              [else (product/a (rest lon) (* acc (first lon)))])))
    (product/a lon0 1)))
