#lang htdp/isl+

; [NEList-of 1String] -> [NEList-of 1String]
; creates a palindrome from s0
(check-expect (palindrome (explode "abc"))
              (explode "abcba"))
(check-expect (palindrome (explode "ab"))
              (explode "aba"))
(check-expect (palindrome (list "a")) (list "a"))
(define (palindrome s0)
  (local (; [NEList-of 1String] [List-of 1String] -> [NEList-of 1String]
          ; creates a palindrome from s
          ; accumulator acc holds already traversed items
          ; in reversed order
          (define (palindrome/a s acc)
            (cond
              [(empty? (rest s)) (cons (first s) acc)]
              [else (cons (first s)
                          (palindrome/a (rest s) (cons (first s) acc)))])))
    (palindrome/a s0 '())))
