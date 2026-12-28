#lang htdp/isl+
(require 2htdp/image)

(define THRESHOLD 15)
(define LEFT-ANGLE 0.15)
(define LEFT-FACTOR 2/3)
(define RIGHT-ANGLE 0.2)
(define RIGHT-FACTOR 4/5)

(define LINE-COLOR "black")
(define MT (empty-scene 400 400))

; Image Number Number Number Number -> Image
(define (add-savannah scene0 base-x base-y len ang)
  (cond
    [(too-small? len) scene0]
    [else
     (local
         ((define trunk-end-posn
            (posn-at base-x base-y len ang))
          (define left-base-posn
            (posn-at base-x base-y (* len 1/3) ang))
          (define right-base-posn
            (posn-at base-x base-y (* len 2/3) ang))
          (define with-trunk
            (connect-points scene0
                            (make-posn base-x base-y)
                            trunk-end-posn))
          (define with-left
            (add-savannah with-trunk
                          (posn-x left-base-posn)
                          (posn-y left-base-posn)
                          (* len LEFT-FACTOR)
                          (+ ang LEFT-ANGLE))))
       (add-savannah with-left
                     (posn-x right-base-posn)
                     (posn-y right-base-posn)
                     (* len RIGHT-FACTOR)
                     (- ang RIGHT-ANGLE)))]))

; Number Number Number Number -> Posn
; creates a Posn by shifting (make-posn x y)
; by (make-polar dist ang)
(define (posn-at x y dist ang)
  (local ((define polar (make-polar dist ang)))
    (make-posn (+ x (real-part polar))
               (- y (imag-part polar)))))

; Number -> Boolean
; is the branch too short to branch further
(define (too-small? l)
  (< l THRESHOLD))

; Image Posn Posn -> Image
; draws a line to the scene connecting two points
(define (connect-points scene a b)
  (scene+line scene
              (posn-x a) (posn-y a)
              (posn-x b) (posn-y b)
              LINE-COLOR))

(add-savannah MT 200 400 120 (/ pi 2))
