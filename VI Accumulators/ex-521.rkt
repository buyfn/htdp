#lang htdp/isl+
(require 2htdp/image)

(define SHORE-WIDTH 30)
(define SHORE-HEIGHT (* SHORE-WIDTH 3))
(define RIVER-WIDTH (* SHORE-WIDTH 3))
(define PERSON-WIDTH 5)
(define BOAT-WIDTH (* PERSON-WIDTH 3))

(define-struct mac-state [left right boat])
; A MACState (missionary-and-cannibal state) is a structure
; (make-mac-state Count Count BoatLocation)
; interpretation: (make-mac-state lc rc bl)
; represents a state with lc persons on the left shore,
; rc persons on the right shore and the boat at location bl

(define-struct count [missionaries cannibals])
; A Count is a structure
; (make-count N N)
; interpretation: (make-count m c)
; represents m missionaries and c cannibals

; A BoatLocation is one of:
; - 'left
; - 'right
; represents the location of the boat

(define initial-state
  (make-mac-state (make-count 3 3)
                  (make-count 0 0)
                  'left))

(define final-state
  (make-mac-state (make-count 0 0)
                  (make-count 3 3)
                  'right))

(define intermediate-state
  (make-mac-state (make-count 1 1)
                  (make-count 2 2)
                  'left))

; MACState -> Boolean
; detects if everybody in the given state is on the right bank
(check-expect (final? initial-state) #false)
(check-expect (final? final-state) #true)
(check-expect (final? intermediate-state) #false)
(define (final? s)
  (and (zero? (count-missionaries (mac-state-left s)))
       (zero? (count-cannibals (mac-state-left s)))))

; MACState -> Image
; maps a state of the puzzle to an image
(define (render-mc s)
  (local ((define left-shore (render-count (mac-state-left s)))
          (define right-shore (render-count (mac-state-right s)))
          (define river (render-river (mac-state-boat s))))
    (beside left-shore
            river
            right-shore)))

; Count -> Image
; renders a shore
(define (render-count c)
  (local ((define shore
            (rectangle SHORE-WIDTH
                       SHORE-HEIGHT
                       "solid"
                       "wheat"))
          (define missionaries
            (render-missionaries (count-missionaries c)))
          (define cannibals
            (render-cannibals (count-cannibals c))))
    (overlay (beside missionaries cannibals) shore)))

; N -> Image
; renders n missionaries
(define (render-missionaries n)
  (foldl above empty-image
         (make-list n (circle PERSON-WIDTH "solid" "black"))))

; N -> Image
; renders n cannibals
(define (render-cannibals n)
  (foldl above empty-image
         (make-list n (circle PERSON-WIDTH "outline" "black"))))

; BoatLocation -> Image
; renders a river
(define (render-river bl)
  (local ((define river (rectangle RIVER-WIDTH SHORE-HEIGHT "solid" "light sea green"))
          (define boat (ellipse BOAT-WIDTH PERSON-WIDTH "solid" "brown")))
    (overlay/align bl "middle" boat river)))
