#lang htdp/isl+

; [List-of N] -> N
; produces a corresponding number from a list of digits
(check-expect (to10 '(1 0 2)) 102)
(define (to10 lod0)
  (local (; [List-of N] N -> N
          ; produces a number from a list of digits
          ; by attaching them to the end of acc
          ; accumulator acc is a number produced from digits
          ; from lod0 preceding digits in lod
          (define (to10/a lod acc)
            (cond
              [(empty? lod) acc]
              [else (to10/a (rest lod) (+ (* acc 10) (first lod)))])))
    (to10/a lod0 0)))
