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

(define ed (make-editor (list "a" "b") (list "c")))

; [List-of 1String] N -> Editor
; produces an editor (make-editor p s) such that:
; 1. p and s make up ed
; 2. x is larger than the image of p
; and smaller than the image of p extended with
; the first 1String on s (if any)
(check-expect (split-structural (explode "abc") 0)
              (make-editor '() '("a" "b" "c")))
(check-expect (split-structural (explode "abc") 7)
              (make-editor '("a") '("b" "c")))
(check-expect (split-structural (explode "abc") 13)
              (make-editor '("b" "a") '("c")))
(define (split-structural ed x)
  (if (empty? ed)
      (make-editor '() '())
      (local ((define first-width
                (image-width (editor-text (list (first ed))))))
        (if (> first-width x)
            (make-editor '() ed)
            (add-to-pre (first ed)
                        (split-structural (rest ed) (- x first-width)))))))

; 1String Editor -> Editor
; appends a char to the pre of the ed
(define (add-to-pre char ed)
  (make-editor (append (editor-pre ed) (list char))
               (editor-post ed)))
