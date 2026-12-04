#lang racket
(require racket/hash)
(require rackunit)
(define // quotient)
(define % remainder)
(define ((input type) in)
  (map string->list (port->list read-line (type in))))
(define input-string (input open-input-string))
(define input-file (input open-input-file))
(define (show . rest)
  (displayln (string-join (map ~a rest) " ")))
(define test-case1 (string-trim "
rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???
"))

(define test-case2 (string-trim "
rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r
"))

(define (task1 in)
  (for/sum ([x (in-list in)])
    (calc x)))

(define (calc x)
  (let go ([l 1])
    (cond [(possible? x l) l]
          [else (go (add1 l))])))
           

(define (possible? x m)
  (define y (list->vector (take x m)))
  (let go ([s x] [p 0])
    (cond [(empty? s) #t]
          [(= p (vector-length y)) (go s 0)]
          [else (let ([ss (car s)] [pp (vector-ref y p)])
                  (cond [(equal? ss pp) (go (cdr s) (add1 p))]
                        [(equal? ss #\?) (go (cdr s) (add1 p))]
                        [(equal? pp #\?) (vector-set! y p ss) (go (cdr s) (add1 p))]
                        [else #f]))])))

(define (task2 in)
  (calc (flatten in)))

(check-equal? (calc (string->list "rgbrgbrgbr")) 3)
(check-equal? (calc (string->list "?rv")) 2)
(check-equal? (calc (string->list "o??v???y")) 5)
(check-equal? (calc (string->list "??bg?v??")) 4)
(check-equal? (calc (string->list "??b?????")) 1)
(check-equal? (calc (string->list "???")) 1)
(check-equal? (task1 (input-string test-case1)) 16)
(check-equal? (task2 (input-string test-case2)) 16)
(printf "Day 4 task 1: ~a~n" (task1 (input-file "04input")))
(printf "Day 4 task 2: ~a~n" (task2 (input-file "04input")))
