#lang htdp/isl+

; List -> N
; determines the number of items in list l0
(check-expect (how-many '()) 0)
(check-expect (how-many '(1 2 3)) 3)
(define (how-many l0)
  (local (; List N -> N
          ; determines the number of items in list l
          ; accumulator acc is the number of items in
          ; the part of l0 outside of l
          (define (how-many/a l acc)
            (cond
              [(empty? l) acc]
              [else (how-many/a (rest l) (add1 acc))])))
    (how-many/a l0 0)))

;; Accumulator doesn't improve the performance of function, it's still O(n). It does improve the space requirement. There are no multiple pending add1 application in the end.
