#lang htdp/isl+
(require 2htdp/image)
(require 2htdp/universe)

(define SHORE-WIDTH 30)
(define SHORE-HEIGHT (* SHORE-WIDTH 3))
(define RIVER-WIDTH (* SHORE-WIDTH 3))
(define PERSON-WIDTH 5)
(define BOAT-WIDTH (* PERSON-WIDTH 3))

(define-struct mc [current prev])
; An MC is a structure (make-mc MACState [List-of MACState])
; interpretation: (make-mc c p)
; represents a state of the puzzle with the current state c
; and a list of previous states traversed to get there
; accumulator prev stores states in order, with latest
; in the beggining of the list and doesn't include current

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

(define initial-mc (make-mc initial-state '()))
(define intermediate-mc
  (make-mc intermediate-state (list initial-state)))

; MC -> MC
; is the final state reachable from state0
; generative creates a tree of possible boat rides 
(define (solve state0)
  (local (; [List-of MC] -> MC
          ; generative generates the successors of los
          (define (solve* los)
            (cond
              [(ormap final? los)
               (first (filter final? los))]
              [else
               (solve* (create-next-states los))])))
    (solve* (list state0))))


; MC -> Boolean
; detects if everybody in the given state is on the right bank
(check-expect (final? initial-mc) #false)
(check-expect (final? intermediate-mc) #false)
(define (final? s)
  (and (zero? (count-missionaries (mac-state-left (mc-current s))))
       (zero? (count-cannibals (mac-state-left (mc-current s))))))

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
  (local ((define river
            (rectangle RIVER-WIDTH SHORE-HEIGHT "solid" "light sea green"))
          (define boat
            (ellipse BOAT-WIDTH PERSON-WIDTH "solid" "brown")))
    (overlay/align bl "middle" boat river)))

; [List-of MC] -> [List-of MC]
; generates a list of states a boat can reach
; from given states
(define (create-next-states ls)
  (local (; MC -> [List-of MC]
          ; generates a list of states a boat can reach
          ; from the given state
          (define (create-next-states/single s)
            (local ((define current-state (mc-current s))
                    (define origin
                      ((if (symbol=? (mac-state-boat current-state) 'left)
                           mac-state-left
                           mac-state-right)
                       current-state))
                    (define crews (crews-from-count origin)))
              (map (lambda (next-state)
                     (make-mc next-state (cons current-state
                                               (mc-prev s))))
                   (filter (lambda (safe-state)
                             (not
                              (contains? (mc-prev s) safe-state)))
                           (filter safe?
                                   (map (lambda (c)
                                          (transport current-state c))
                                        crews)))))))
    (flat
     (map create-next-states/single ls))))

; [List-of MACState] MACState -> Boolean
; determines whether a list of states contains given state
(check-expect (contains? (list initial-state) initial-state) #true)
(check-expect (contains? (list initial-state) final-state) #false)
(define (contains? ls s)
  (cond
    [(empty? ls) #false]
    [(mac-state-equal? s (first ls)) #true]
    [else (contains? (rest ls) s)]))

; MACState MACState -> Boolean
; determines whether two states are equal
(check-expect (mac-state-equal? initial-state initial-state) #true)
(define (mac-state-equal? s1 s2)
  (and (count-equal? (mac-state-left s1)
                     (mac-state-left s2))
       (count-equal? (mac-state-right s1)
                     (mac-state-right s2))
       (symbol=? (mac-state-boat s1)
                 (mac-state-boat s2))))

; Count Count -> Boolean
; determines whether two Counts are equal
(define (count-equal? c1 c2)
  (and (= (count-missionaries c1)
          (count-missionaries c2))
       (= (count-cannibals c1)
          (count-cannibals c2))))

; MACState -> Boolean
; signals if the state is safe, meaning the amount of
; cannibals doesn't exceed the amount of missionaries
; on both shores
(check-expect (safe? (make-mac-state (make-count 3 3)
                                     (make-count 0 0)
                                     'left))
              #true)
(check-expect (safe? (make-mac-state (make-count 2 3)
                                     (make-count 1 0)
                                     'right))
              #false)
(check-expect (safe? (make-mac-state (make-count 3 2)
                                     (make-count 0 1)
                                     'right))
              #true)
(check-expect (safe? (make-mac-state (make-count 3 1)
                                     (make-count 0 2)
                                     'right))
              #true)
(define (safe? s)
  (local ((define left-count (mac-state-left s))
          (define right-count (mac-state-right s)))
    (not
     (or (and (> (count-cannibals left-count)
                 (count-missionaries left-count))
              (not (zero? (count-missionaries left-count))))
         (and (> (count-cannibals right-count)
                 (count-missionaries right-count))
              (not (zero? (count-missionaries right-count))))))))

; Count -> Count
; generates a list of all possible combinations from
; the given count of people
(check-expect (crews-from-count (make-count 3 3))
              (list (make-count 2 0)
                    (make-count 1 1)
                    (make-count 0 2)
                    (make-count 1 0)
                    (make-count 0 1)))
(check-expect (crews-from-count (make-count 3 0))
              (list (make-count 2 0)
                    (make-count 1 0)))
(check-expect (crews-from-count (make-count 0 0)) '())
(define (crews-from-count c)
  (filter (lambda (candidate-crew)
            (and
             (>= (count-missionaries c)
                 (count-missionaries candidate-crew))
             (>= (count-cannibals c)
                 (count-cannibals candidate-crew))))
          (list (make-count 2 0)
                (make-count 1 1)
                (make-count 0 2)
                (make-count 1 0)
                (make-count 0 1))))

; MACState Count -> MACState
; transports a given crew to the opposite shore
; assumption: crew can be created from the shore
; where the boat currently is
(check-expect (transport (make-mac-state (make-count 0 0)
                                         (make-count 3 3)
                                         'right)
                         (make-count 0 1))
              (make-mac-state (make-count 0 1)
                              (make-count 3 2)
                              'left))
(check-expect (transport initial-state (make-count 0 1))
              (make-mac-state (make-count 3 2)
                              (make-count 0 1)
                              'right))
(define (transport state crew)
  (cond
    [(symbol=? (mac-state-boat state) 'left)
     (make-mac-state (sub-count (mac-state-left state) crew)
                     (add-count (mac-state-right state) crew)
                     'right)]
    [(symbol=? (mac-state-boat state) 'right)
     (make-mac-state (add-count (mac-state-left state) crew)
                     (sub-count (mac-state-right state) crew)
                     'left)]
    [else (error "The boat was lost")]))

; Count Count -> Count
; subtracts c2 from c1
(check-expect (sub-count (make-count 3 3)
                         (make-count 0 1))
              (make-count 3 2))
(define (sub-count c1 c2)
  (make-count (- (count-missionaries c1)
                 (count-missionaries c2))
              (- (count-cannibals c1)
                 (count-cannibals c2))))

; Count Count -> Count
; adds count c1 and c2 together
(check-expect (add-count (make-count 0 0)
                         (make-count 0 1))
              (make-count 0 1))
(define (add-count c1 c2)
  (make-count (+ (count-missionaries c1)
                 (count-missionaries c2))
              (+ (count-cannibals c1)
                 (count-cannibals c2))))

; [X] [List-of [List-of X]] -> [List-of X]
; flattens a list of nested lists
(define (flat l)
  (foldl append '() l))

(define solution (solve initial-mc))
(define states (cons (mc-current solution)
                     (mc-prev solution)))

(run-movie 3 (map render-mc (reverse states)))
