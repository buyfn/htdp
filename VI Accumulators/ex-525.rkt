#lang htdp/isl+
(require 2htdp/image)

(define THRESHOLD 10)

(define LINE-COLOR "black")
(define MT (empty-scene 400 400))
(define A (make-posn 200  50))
(define B (make-posn  27 350))
(define C (make-posn 373 350))

; Image Posn Posn Posn -> Image 
; generative adds the triangle (a, b, c) to scene0, 
; subdivides it into three triangles by taking the 
; midpoints of its sides; stop if (a, b, c) is too small
; accumulator the function accumulates the triangles of scene0
(define (add-sierpinski scene0 a b c)
  (cond
    [(too-small? a b c) scene0]
    [else
     (local
       ((define scene1 (add-triangle scene0 a b c))
        (define mid-a-b (mid-point a b))
        (define mid-b-c (mid-point b c))
        (define mid-c-a (mid-point c a))
        (define scene2
          (add-sierpinski scene1 a mid-a-b mid-c-a))
        (define scene3
          (add-sierpinski scene2 b mid-b-c mid-a-b)))
       ; —IN—
       (add-sierpinski scene3 c mid-c-a mid-b-c))]))

; Image Posn Posn Posn -> Image 
; adds the black triangle a, b, c to scene
(define (add-triangle scene a b c)
  (connect-points
   (connect-points
    (connect-points scene a b) b c) c a))
 
; Posn Posn Posn -> Boolean 
; is the triangle a, b, c too small to be divided
(define (too-small? a b c)
  (< (distance a b) THRESHOLD))
 
; Posn Posn -> Posn 
; determines the midpoint between a and b
(define (mid-point a b)
  (local ((define mid-x
            (/ (+ (posn-x a) (posn-x b)) 2))
          (define mid-y
            (/ (+ (posn-y a) (posn-y b)) 2)))
    (make-posn mid-x mid-y)))

; Image Posn Posn -> Image
; draws a line to the scene connecting two points
(define (connect-points scene a b)
  (scene+line scene
              (posn-x a) (posn-y a)
              (posn-x b) (posn-y b)
              LINE-COLOR))

; Posn Posn -> Number
; measures the distance between two points
(define (distance a b)
  (sqrt
   (+ (sqr (- (posn-x a) (posn-x b)))
      (sqr (- (posn-y a) (posn-y b))))))
