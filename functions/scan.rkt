#lang racket

;; scanl :: (a -> b -> b) -> b -> List a -> List b
(define (scanl f init xs)
  (let scanl* ([result (list init)]
               [acc init]
               [xs xs])
    (if (null? xs)
        (reverse result)
        (match-let* ([(cons x rest) xs]
                     [acc* (f x acc)])
          (scanl* (cons acc* result) acc* rest)))))

;; scanr :: (a -> b -> b) -> b -> List a -> List b
(define (scanr f init xs)
  (match xs
    ['() (list init)]
    [(cons x rest)
     (let ([result (scanr f init rest)])
       (cons (f x (car result)) result))]))


(module+ test
  (require rackunit)

  (test-case "scanl: empty list"
    (check-equal?
     (scanl + 0 '())
     '(0)))

  (test-case "scanl: numbers with +"
    (check-equal?
     (scanl + 0 '(1 2 3 4))
     '(0 1 3 6 10)))

  (test-case "scanl: numbers with *"
    (check-equal?
     (scanl * 1 '(2 3 4))
     '(1 2 6 24)))

  (test-case "scanl: non-commutative function, cons"
    (check-equal?
     (scanl cons '() '(1 2 3))
     '(() (1) (2 1) (3 2 1))))

  (test-case "scanl: string building"
    (check-equal?
     (scanl string-append "" '("a" "b" "c"))
     '("" "a" "ba" "cba")))

  (test-case "scanr: empty list"
    (check-equal?
     (scanr + 0 '())
     '(0)))

  (test-case "scanr: numbers with +"
    (check-equal?
     (scanr + 0 '(1 2 3 4))
     '(10 9 7 4 0)))

  (test-case "scanr: numbers with *"
    (check-equal?
     (scanr * 1 '(2 3 4))
     '(24 12 4 1)))

  (test-case "scanr: non-commutative function, cons"
    (check-equal?
     (scanr cons '() '(1 2 3))
     '((1 2 3) (2 3) (3) ())))

  (test-case "scanr: string building"
    (check-equal?
     (scanr string-append "" '("a" "b" "c"))
     '("abc" "bc" "c" ""))))