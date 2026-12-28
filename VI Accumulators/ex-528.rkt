#lang htdp/isl+
(require 2htdp/image)

(define THRESHOLD 10)

(define LINE-COLOR "black")
(define MT (empty-scene 400 400))

; Image Posn Posn Posn -> Image
; adds a bezier curvie to image from a to c
; using control point b
(define (bezier scene0 a b c)
  (cond
    [(small-enough? a b c)
     (connect-points scene0 a c)]
    [else
     (local ((define a-b (mid-point a b))
             (define b-c (mid-point b c))
             (define a-b-c (mid-point a-b b-c))
             (define scene1 (bezier scene0 a a-b a-b-c))
             (define scene2 (bezier scene1 a-b-c b-c c)))
       scene2)]))

; Posn Posn Posn -> Boolean
; is the triangle small enough
(define (small-enough? a b c)
  (and
   (< (distance a b) THRESHOLD)
   (< (distance b c) THRESHOLD)))

; Posn Posn -> Number
; measures the distance between two points
(define (distance a b)
  (sqrt
   (+ (sqr (- (posn-x a) (posn-x b)))
      (sqr (- (posn-y a) (posn-y b))))))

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

(define p1 (make-posn 10 5))
(define p2 (make-posn 300 200))
(define pc (make-posn 100 380))

(bezier MT p1 pc p2)
