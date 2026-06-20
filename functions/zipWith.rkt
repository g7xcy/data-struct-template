#lang racket

;; zipWith :: (a -> b -> c) -> List a -> List b -> List c
(define (zipWith f xs ys)
  (let zipWith* ([xs xs]
                 [ys ys])
    (cond
      [(null? xs) '()]
      [(null? ys) '()]
      [else
       (match-let ([(list x rest-xs ...) xs]
                   [(list y rest-ys ...) ys])
         (cons (f x y) (zipWith* rest-xs rest-ys)))])))

(module+ test
  (require rackunit)

  (check-equal?
    (zipWith + '() '())
    '())

  (check-equal?
    (zipWith + '() '(1 2 3))
    '())

  (check-equal?
    (zipWith + '(1 2 3) '())
    '())

  (check-equal?
    (zipWith + '(1 2 3) '(10 20 30))
    '(11 22 33))

  (check-equal?
    (zipWith + '(1 2) '(10 20 30 40))
    '(11 22))

  (check-equal?
    (zipWith + '(1 2 3 4) '(10 20))
    '(11 22))

  (check-equal?
    (zipWith cons '(a b c) '(1 2 3))
    '((a . 1) (b . 2) (c . 3)))

  (check-equal?
    (zipWith list '(a b c) '(x y z))
    '((a x) (b y) (c z)))

  (check-equal?
    (zipWith
      (lambda (x y)
        (string x #\- y))
      (string->list "abc")
      (string->list "xyz"))
    '("a-x" "b-y" "c-z"))

  (check-equal?
    (zipWith
      (lambda (x y) (- x y))
      '(10 20 30)
      '(1 2 3))
    '(9 18 27)))