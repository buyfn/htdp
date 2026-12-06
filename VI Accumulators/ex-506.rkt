#lang htdp/isl+

; [X Y] [X -> Y] [List-of X] -> [List-of Y]
; applies f to every element of l0
(check-expect (my-map add1 '(1 2 3)) '(2 3 4))
(define (my-map f l0)
  (local (; [List-of X] [List-of X] -> [List-of X]
          ; applies f to every element of l
          ; accumulator l is a list of items in l0 that are not part of l
          ; with f applied to them and in reverse order
          (define (my-map/a l acc)
            (cond
              [(empty? l) acc]
              [else (my-map/a (rest l)
                              (cons (f (first l)) acc))])))
    (reverse (my-map/a l0 '()))))
