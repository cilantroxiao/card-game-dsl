#lang racket
;; The built-in decks have exactly the cards the spec describes.

(require rackunit "../runtime/main.rkt")

;; how many cards in deck have all the given attribute values
(define (count-with deck alist)
  (for/sum ([c (in-list deck)])
    (if (for/and ([p (in-list alist)]) (equal? (card-ref c (car p)) (cdr p))) 1 0)))

(define suits '(hearts diamonds clubs spades))
(define ranks '(2 3 4 5 6 7 8 9 10 J Q K A))

(test-case "standard52"
  (define deck (build-deck standard52))
  (check-equal? (deck-type-size standard52) 52)
  (check-equal? (length deck) 52)
  (check-equal? (deck-type-attribute-names standard52) '(suit rank))
  (check-equal? (deck-type-attribute-values standard52 'suit) suits)
  (check-equal? (deck-type-attribute-values standard52 'rank) ranks)
  (for ([s (in-list suits)])
    (check-equal? (count-with deck `((suit . ,s))) 13 (format "cards of suit ~a" s)))
  (for ([r (in-list ranks)])
    (check-equal? (count-with deck `((rank . ,r))) 4 (format "cards of rank ~a" r)))
  (for* ([s (in-list suits)] [r (in-list ranks)])
    (check-equal? (count-with deck `((suit . ,s) (rank . ,r))) 1 (format "~a of ~a" r s))))

(define uno-colors '(red green blue yellow))
(define uno-doubled (append (range 1 10) '(skip reverse draw2)))

(test-case "uno"
  (define deck (build-deck uno))
  (check-equal? (deck-type-size uno) 108)
  (check-equal? (length deck) 108)
  (check-equal? (deck-type-attribute-names uno) '(color value))
  (for ([c (in-list uno-colors)])
    (check-equal? (count-with deck `((color . ,c))) 25 (format "~a cards" c))
    (check-equal? (count-with deck `((color . ,c) (value . 0))) 1 (format "~a 0" c))
    (for ([v (in-list uno-doubled)])
      (check-equal? (count-with deck `((color . ,c) (value . ,v))) 2 (format "~a ~a" c v)))
    (check-equal? (count-with deck `((color . ,c) (value . wild))) 0)
    (check-equal? (count-with deck `((color . ,c) (value . wild4))) 0))
  (check-equal? (count-with deck '((color . black))) 8)
  (check-equal? (count-with deck '((color . black) (value . wild))) 4)
  (check-equal? (count-with deck '((color . black) (value . wild4))) 4))
