#lang racket
(require racket/hash)
(require rackunit)
(define // quotient)
(define % remainder)
(define ((input type) in)
  (read-line (type in)))
(define input-string (input open-input-string))
(define input-file (input open-input-file))
(define (show . rest)
  (displayln (string-join (map ~a rest) " ")))

(define test-case1 (string-trim "
[9] [*9] [/2] [1->9] [oct] [bksp]
"))

(define (buttons in)
  (for/list ([x (in-list (string-split in " "))])
    (match x
      ["[bksp]" (λ (n) (// n 10))]
      ["[oct]" (λ (n) (string->number (number->string n 8)))]
      [(pregexp #px"\\[(\\d)->(\\d)\\]" (list _ a b))
       (λ (n) (string->number (string-replace (number->string n) a b)))]
      [(pregexp #px"\\[/(\\d)\\]" (list _ a))
       (λ (n) (// n (string->number a)))]
      [(pregexp #px"\\[\\*(\\d)\\]" (list _ a))
       (λ (n) (* n (string->number a)))]
      [(pregexp #px"\\[(\\d)\\]" (list _ a))
       (λ (n) (+ (* 10 n) (string->number a)))])))

(define (task1 in)
  (for/sum ([x (in-hash-keys (calc (buttons in) 3))]) x))

(define (calc buttons n)
  (let go ([i 0] [res (hash 0 #f)])
    (cond [(= i n) res]
          [else (go (add1 i) (apply-buttons res buttons))])))

(define (apply-buttons h buttons)
  (for*/hash ([x (in-hash-keys h)] [f (in-list buttons)]) (values (f x) #f)))
                                  
(define (task2 in)
  (for/sum ([x (in-hash-keys (calc2 (buttons in)))]) x))
                  
(define (calc2 buttons)
  (let go ([prev (hash 0 #f)] [res (apply-buttons (hash 0 #f) buttons)])
    (cond [(= (hash-count prev) (hash-count res)) res]
          [else (go res (apply-buttons2 res buttons))])))

(define (apply-buttons2 h buttons)
  (for*/hash ([x (in-hash-keys h)] [f (in-list buttons)])
    (values (let ([y (f x)]) (if (> y 9999) 0 y)) #f)))
    
(check-equal? (task1 (input-string test-case1)) 4268)
(check-equal? (task2 (input-string test-case1)) 35332647)
(printf "Day 5 task 1: ~a~n" (task1 (input-file "05input")))
(printf "Day 5 task 2: ~a~n" (task2 (input-file "05input")))
