#lang htdp/isl+
(require 2htdp/batch-io)

; N String String -> String
; reads all words from file in-f, rearranges them into
; strings not exceeding w symbols long and writes the
; result into file out-f
(define (fmt w in-f out-f)
  (local ((define words (read-words in-f)))
    (write-file out-f (format-words w words))))

; N [List-of String] -> String
; formats a list of strings words into lines of width
; not exceeding w
(define (format-words w words)
  (local (; N [List-of String] -> String
          ; accumulator acc is a string containing words from in-f
          ; that precede rest-of-words combined into lines of length
          ; not exceeding w
          ; accumulator current-line is string of words from words
          ; that are not in acc or rest-of-words
          (define (format-words/a acc current-line rest-of-words)
            (cond
              [(empty? rest-of-words)
               (append-line acc current-line)]
              [else
               (local ((define next-word (first rest-of-words))
                       (define updated-line
                         (append-word current-line next-word)))
                 (if (> (string-length updated-line) w)
                     (format-words/a (append-line acc current-line)
                                     next-word
                                     (rest rest-of-words))
                     (format-words/a acc
                                     (append-word current-line
                                                  next-word)
                                     (rest rest-of-words))))])))
    (format-words/a "" "" words)))

; String -> String
; appends string s on a next line of string initial
(define (append-line initial s)
  (cond
    [(string=? initial "") s]
    [else (string-append initial "\n" s)]))

; String -> String
; appends a word w to given string s
(check-expect (append-word "" "word") "word")
(check-expect (append-word "word" "two") "word two")
(define (append-word s w)
  (cond
    [(string=? s "") w]
    [else (string-append s " " w)]))
