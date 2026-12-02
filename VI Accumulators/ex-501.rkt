#lang htdp/isl+

(define THRESHOLD 0.001)

; N -> Number
; adds n0 to pi without using +
(check-within (add-to-pi 2) (+ 2 pi) THRESHOLD)
(define (add-to-pi n0)
  (local (; N Number -> Number
          ; adds n to acc without using +
          ; accumulator acc is acc + n0 - n
          (define (add-to-pi/a n acc)
            (cond
              [(zero? n) acc]
              [else (add-to-pi/a (sub1 n) (add1 acc))])))
    (add-to-pi/a n0 pi)))
