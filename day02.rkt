#lang racket
(require rackunit)
(define // quotient)
(define % remainder)
(define ((input type) in)
  (port->list read (type in)))
(define input-string (input open-input-string))
(define input-file (input open-input-file))

(define ring (for/hash ([i (in-range 6)] [c (in-string "roygbv")]) (values c i)))

(define (task1 s)
  (let-values ([(pos res) (for/fold
   ([pos 0] [res 0])
   ([c (in-string s)])
    (let*
        ([t (hash-ref ring c)]
         [l (f pos t)])
      (values t (+ res l))))])
    res))
      
(define (f pos t)
  (if (< pos t)
      (- t pos)
      (+ 6 (- t pos))))

(define (sorted s)
  (list->string (sort (string->list s) < #:key (λ (x) (% (- 6 (hash-ref ring x)) 6)))))

(define (task2 s)
  (task1 (sorted s)))

(check-equal? (f 0 0) 6)
(check-equal? (task1 "roygbv") 11)
(check-equal? (task1 "vbgyor") 30)
(check-equal? (task1 "vvvvvv") 35)
(check-equal? (sorted "rybryb") "rrbbyy")
(printf "Day 2 task 1: ~a~n" (task1 (read-line (open-input-file "02input"))))
(printf "Day 2 task 2: ~a~n" (task2 (read-line (open-input-file "02input"))))