#lang racket
;; Deck-type construction and validation.

(require rackunit "../runtime/main.rkt")

(define tiny-attrs '((color red blue) (size 1 2 3)))

(define tiny
  (make-deck-type 'tiny tiny-attrs
                  (list (product tiny-attrs)
                        (times 2 (entry '((color . red) (size . 1)))))))

(test-case "a small deck type builds and counts its cards"
  (check-equal? (deck-type-size tiny) 8)            ; 2 x 3 + 2
  (check-equal? (length (build-deck tiny)) 8)
  (check-equal? (map card-id (build-deck tiny)) (range 8))
  (check-equal? (deck-type-attribute-names tiny) '(color size))
  (check-equal? (deck-type-attribute-values tiny 'size) '(1 2 3)))

(test-case "product varies the first attribute slowest"
  (define deck (build-deck tiny))
  (check-equal? (for/list ([c (in-list (take deck 6))])
                  (list (card-ref c 'color) (card-ref c 'size)))
                '((red 1) (red 2) (red 3) (blue 1) (blue 2) (blue 3))))

(test-case "identical cards are still distinct cards"
  (define reds (filter (λ (c) (and (eq? (card-ref c 'color) 'red)
                                   (equal? (card-ref c 'size) 1)))
                       (build-deck tiny)))
  (check-equal? (length reds) 3)
  (check-equal? (length (remove-duplicates (map card-id reds))) 3))

(test-case "times multiplies nested entries"
  (define dt (make-deck-type 'd '((x a b))
                             (times 3 (list (entry '((x . a))) (entry '((x . b)) 2)))))
  (check-equal? (deck-type-size dt) 9))

(test-case "unknown attribute name"
  (check-exn exn:card-game:unknown-attribute?
             (λ () (make-deck-type 'd '((color red)) (entry '((colour . red))))))
  (check-exn exn:card-game:unknown-attribute?
             (λ () (deck-type-attribute-values tiny 'weight)))
  (check-exn exn:card-game:unknown-attribute?
             (λ () (card-ref (first (build-deck tiny)) 'weight))))

(test-case "unknown attribute value"
  (check-exn exn:card-game:unknown-attribute-value?
             (λ () (make-deck-type 'd '((color red)) (entry '((color . green))))))
  (check-exn exn:card-game:unknown-attribute-value?
             (λ () (make-deck-type 'd tiny-attrs (product '((color red) (size 1 2 3 4)))))))

(test-case "malformed definitions"
  (define (bad thunk) (check-exn exn:card-game:definition? thunk))
  ;; a card missing an attribute
  (bad (λ () (make-deck-type 'd tiny-attrs (entry '((color . red))))))
  ;; attribute declared twice
  (bad (λ () (make-deck-type 'd '((color red) (color blue)) (entry '((color . red))))))
  ;; value listed twice
  (bad (λ () (make-deck-type 'd '((color red red)) (entry '((color . red))))))
  ;; attribute with no values
  (bad (λ () (make-deck-type 'd '((color)) '())))
  ;; no attributes at all
  (bad (λ () (make-deck-type 'd '() '())))
  ;; no cards
  (bad (λ () (make-deck-type 'd '((color red)) '())))
  ;; zero counts
  (bad (λ () (times 0 (entry '((color . red))))))
  (bad (λ () (entry '((color . red)) 0)))
  ;; same attribute twice in one entry
  (bad (λ () (entry '((color . red) (color . blue)))))
  ;; contains is not made of entries
  (bad (λ () (make-deck-type 'd '((color red)) '(1 2))))
  ;; name is not a symbol
  (bad (λ () (make-deck-type "d" '((color red)) (entry '((color . red)))))))
