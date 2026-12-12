#lang htdp/isl+
(require 2htdp/image)

(define FONT-SIZE 11)
(define FONT-COLOR "black")
 
; [List-of 1String] -> Image
; renders a string as an image for the editor 
(define (editor-text s)
  (text (implode s) FONT-SIZE FONT-COLOR))
 
(define-struct editor [pre post])
; An Editor is a structure:
;   (make-editor [List-of 1String] [List-of 1String])
; interpretation if (make-editor p s) is the state of 
; an interactive editor, (reverse p) corresponds to
; the text to the left of the cursor and s to the
; text on the right 

; [List-of 1String] N -> Editor
; produces an editor (make-editor p s) such that:
; 1. p and s make up ed
; 2. x is larger than the image of p
; and smaller than the image of p extended with
; the first 1String on s (if any)
(check-expect (split (explode "abc") 0)
              (make-editor '() '("a" "b" "c")))
(check-expect (split (explode "abc") 7)
              (make-editor '("a") '("b" "c")))
(check-expect (split (explode "abc") 13)
              (make-editor '("b" "a") '("c")))
(check-expect (split (explode "abc") 20)
              (make-editor '("c" "b" "a") '()))
(check-expect (split '() 10)
              (make-editor '() '()))
(define (split ed x)
  (local (; [List-of 1String] [List-of 1String] -> Editor
          ; produces an editor (make-editor p s) such that:
          ; 1. p and s make up (append (reverse pre) rst)
          ; 2. x is larger that the image of p
          ; accumulator pre contains in reverse order items from ed
          ; such that picture of pre is not wider than x
          (define (split/a pre rst)
            (cond
              [(empty? rst) (make-editor pre rst)]
              [else
               (local ((define next-pre (cons (first rst) pre))
                       (define pre-width
                         (image-width (editor-text (reverse next-pre)))))
                 (cond
                   [(> pre-width x)
                    (make-editor pre rst)]
                   [else (split/a next-pre (rest rst))]))])))
    (split/a '() ed)))
