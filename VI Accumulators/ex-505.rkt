#lang htdp/isl+

; N [>=1] -> Boolean
; determines whether given number is a prime
(check-expect (is-prime 1) #false)
(check-expect (is-prime 2) #true)
(check-expect (is-prime 3) #true)
(check-expect (is-prime 4) #false)
(check-expect (is-prime 5) #true)
(check-expect (is-prime 9) #false)
(check-expect (is-prime 11) #true)
(define (is-prime n)
  (local (; N [>=1] -> Boolean
          ; determines whether n is prime
          ; accumulator i is a number between (- n 1) and 1
          ; such that no integers between (- n 1) and (+ i 1)
          ; divide n
          (define (is-prime/a i)
            (cond
              [(= i 1) #true]
              [(zero? (remainder n i)) #false]
              [else (is-prime/a (sub1 i))])))
    (if (= 1 n) #false
        (is-prime/a (sub1 n)))))
