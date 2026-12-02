#lang racket
(require racket/function)

; 1. Parse input.
; [List-of String] -> [List-of Numbwer]
; parses a list of strings into a list of numbers
(define (parse input)
  (map string->number input))

; 2. Count how many times each id is used.
; An IdCount is (cons N N)
; interpretation: (cons id count) represents that
; id occurs count times in the input
; [List-of Number] -> [List-of IdCount]
(define (count-ids ids)
  (map (lambda (g) (cons (first g) (length g)))
       (group-by identity ids)))

; 3. Sort in desc order.
; [List-of IdCount] -> [List-of IdCount]
(define (sort-counts cs less-than?)
  (sort cs less-than? #:key cdr))

; 4. Pick first three items
; 5. Pick ids. [List-of (cons N N)] -> [List-of N]
; 6. Multiply together
; String -> N
(define (solve filename #:part part)
  (local ((define input (parse (file->lines filename)))
          (define sorted-counts
            (sort-counts
             (count-ids input)
             (cond
               [(= part 1) >]
               [(= part 2) <]
               [else (error "there are two part")])))
          (define first-3
            (map car
                 (take sorted-counts 3))))
    (foldl (lambda (x product) (* x product))
           1
           first-3)))

(solve "input.txt" #:part 1)
(solve "input.txt" #:part 2)
