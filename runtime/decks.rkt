#lang racket
;; Built-in deck types.

(require "deck-type.rkt")

(provide standard52 uno)

;; deck-type standard52:
;;   attributes: suit: hearts, diamonds, clubs, spades
;;               rank: 2..10, J, Q, K, A
;;   contains: suit x rank
(define suits '(hearts diamonds clubs spades))
(define ranks (append (range 2 11) '(J Q K A)))

(define standard52
  (make-deck-type 'standard52
                  (list (cons 'suit suits)
                        (cons 'rank ranks))
                  (product (list (cons 'suit suits)
                                 (cons 'rank ranks)))))

;; deck-type uno:
;;   attributes: color: red, green, blue, yellow, black
;;               value: 0..9, skip, reverse, draw2, wild, wild4
;;   contains: for each non-black color:
;;               1 x value 0
;;               2 x 1..9, skip, reverse, draw2
;;             4 x (black, wild)
;;             4 x (black, wild4)
;;   = 4 x 25 + 8 = 108 cards
(define uno-colors '(red green blue yellow))
(define uno-values (append (range 0 10) '(skip reverse draw2 wild wild4)))

(define uno
  (make-deck-type 'uno
                  (list (cons 'color (append uno-colors '(black)))
                        (cons 'value uno-values))
                  (list
                   (for/list ([c (in-list uno-colors)])
                     (list (entry `((color . ,c) (value . 0)))
                           (times 2 (product `((color ,c)
                                               (value ,@(range 1 10) skip reverse draw2))))))
                   (times 4 (entry '((color . black) (value . wild))))
                   (times 4 (entry '((color . black) (value . wild4)))))))
