#lang racket
(require racket/hash)
(require rackunit)
(define // quotient)
(define % remainder)
(define ((input type) in)
  (port->list read-line (type in)))
(define input-string (input open-input-string))
(define input-file (input open-input-file))
(define (show . rest)
  (displayln (string-join (map ~a rest) " ")))

(define test-case1 (string-trim "
Seed: abcde
Password start: 60
Password length: 8
"))

(define (parse in)
  (let* ([a (car in)]
         [b (cadr in)]
         [c (caddr in)]
         [a (second (regexp-match #px"Seed: (\\w+)" a))]
         [b (second (regexp-match #px"Password start: (\\d+)" b))]
         [c (second (regexp-match #px"Password length: (\\d+)" c))]
         [b (string->number b)]
         [c (string->number c)])
    (values a b c)))

(define (make-s i s)
  (let* ([new (substring s (sub1 i) (+ i i -1))]
         [new (list->string (reverse (string->list new)))])
    (string-append s new)))
         

(define (task1 in)
  (let-values ([(seed pos len) (parse in)])
    (let go ([i 1] [s seed])
      (cond [(>= (string-length s) (+ (sub1 pos) len)) (substring s (sub1 pos) (+ len pos -1))]
            [else (go (add1 i) (make-s i s))]))))

(define (task2 in)
  (let-values ([(seed pos len) (parse in)])
    (let ([pos (+ pos 100000000000000)])
      (let go ([i 1] [s seed])
        (cond [(>= (string-length s) (+ (sub1 pos) len)) (substring s (sub1 pos) (+ len pos -1))]
              [else (go (add1 i) (make-s i s))])))))
  
(check-equal? (task1 (input-string test-case1)) "dceacbed")
(check-equal? (task2 (input-string test-case1)) "edebcaac")
(printf "Day 8 task 1: ~a~n" (task1 (input-file "08input")))
