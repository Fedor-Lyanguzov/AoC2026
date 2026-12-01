#lang racket
(require rackunit)
(define // quotient)
(define % remainder)
(define ((input type) in)
  (port->list read (type in)))
(define input-string (input open-input-string))
(define input-file (input open-input-file))

(define (task1-1 in op)
  (let go ([in in] [res (hash)])
    (if (empty? in) (mul-max-3 res op)
        (let* ([a (first in)]
               [has (hash-ref res a #f)]
               [res (hash-set res a (if has (add1 has) 1))])
          (go (rest in) res)))))

(define (mul-max-3 in op)
  (let* ([in (hash->list in)]
         [sorted (sort in op #:key cdr)]
         [max-3 (map car (take sorted 3))])
    (apply * max-3)))

(define test-input "57 57 55 57 76 78 57 45 43 78 43 76 43 78 57 45 57 76 43 43 76")
(check-equal? (task1-1 (input-string test-input) >) 186276)

(printf "Day 1 task 1: ~a~n" (task1-1 (input-file "01input") >))
(printf "Day 1 task 2: ~a~n" (task1-1 (input-file "01input") <))