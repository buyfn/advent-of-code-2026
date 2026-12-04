#lang racket
(require rackunit)

; 1. Parse input
(define input (string->list
               (string-normalize-spaces
                (file->string "input.txt"))))

; 2. Define representation for the colors pattern and a program
; A Color is a Char
; A ColorsPattern is a [List-of Color]
(define pattern-example (string->list "roygbv"))
; A Program is a [List-of Color]
(define program-1 (string->list "obbvb"))
(define program-2 (string->list "vbgyor"))
(define program-3 (string->list "vvvvvv"))
(define program-4 (string->list "rybryb"))
(define program-5 (string->list "vrvbvg"))
(define program-6 (string->list "groovyyoyo"))
(define program-7 (string->list "roygbvroygbvroygbv"))

; 3. Given a ColorsPattern calculate a distance between
; any two colors
; ColorsPattern Color Color -> N
(define (get-distance pattern start end)
  (local ((define start-index (index-of pattern start))
          (define end-index (index-of pattern end)))
    (cond
      [(> end-index start-index) (- end-index start-index)]
      [(< end-index start-index)
       (+ (length pattern) (- end-index start-index))]
      [else (length pattern)])))

(check-equal? (get-distance pattern-example #\r #\o) 1)
(check-equal? (get-distance pattern-example #\o #\b) 3)
(check-equal? (get-distance pattern-example #\b #\b) 6)
(check-equal? (get-distance pattern-example #\b #\v) 1)
(check-equal? (get-distance pattern-example #\v #\b) 5)
(check-equal? (get-distance pattern-example #\r #\r) 6)

; 4. Calculate distance traveled by following a Program
; with given ColorPattern starting at a given color
; Program ColorsPattern Color -> N
(define (solve program pattern start)
  (local ((define (solve/a rest-of-program current acc)
            (cond
              [(empty? rest-of-program) acc]
              [else 
               (solve/a (rest rest-of-program)
                        (first rest-of-program)
                        (+ acc (get-distance pattern
                                             current
                                             (first rest-of-program))))])))
    (solve/a program start 0)))

(check-equal? (solve program-1 pattern-example #\r) 16)
(check-equal? (solve program-2 pattern-example #\r) 30)
(check-equal? (solve program-3 pattern-example #\r) 35)

; 5. Calculate distance travelled while rearranging
; the program at every step for max distance
; Program ColorsPattern Color -> N
(define (solve-2 program pattern start)
  (local (; Program Color -> Program
          (define (sort-steps p current)
            (sort p > #:key (lambda (step)
                              (get-distance pattern current step))))
          ; Program N -> N
          ; accumulator acc is the distance travelled
          ; by following the program so far
          (define (solve/a rest-of-program current acc)
            (cond
              [(empty? rest-of-program) acc]
              [else
               (local ((define sorted-steps
                         (sort-steps rest-of-program current)))
                 (solve/a (rest sorted-steps)
                          (first sorted-steps)
                          (+ acc (get-distance pattern
                                               current
                                               (first sorted-steps)))))])))
    (solve/a program start 0)))

(check-equal? (solve-2 program-4 pattern-example #\r) 32)
(check-equal? (solve-2 program-5 pattern-example #\r) 33)
(check-equal? (solve-2 program-6 pattern-example #\r) 55)
(check-equal? (solve-2 program-7 pattern-example #\r) 103)

(solve input pattern-example #\r)
(solve-2 input pattern-example #\r)
