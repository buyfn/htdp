#lang htdp/isl+

(define CENTER (make-posn 200 200))
(define RADIUS 200) ; the radius in pixels 
 
; Number -> Posn
; determines the point on the circle with CENTER 
; and RADIUS whose angle is factor of a full circle
 
; examples
; what are the x and y coordinates of the desired 
; point, when given: 120/360, 240/360, 360/360
(check-within (circle-pt 360/360) (make-posn 400 200) 0.01)
(check-within (circle-pt 180/360) (make-posn 0 200) 0.01)
(check-within (circle-pt 90/360) (make-posn 200 0) 0.01)
(check-within (circle-pt 270/360) (make-posn 200 400) 0.01)
(define (circle-pt factor)
  (local ((define polar
            (make-polar RADIUS (* (* 2 pi) factor))))
    (make-posn (+ (posn-x CENTER)
                  (real-part polar))
               (- (posn-y CENTER)
                  (imag-part polar)))))
