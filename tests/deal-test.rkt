#lang racket
;; deal: a failed deal leaves the state unchanged and says what it needed.

(require rackunit "../runtime/main.rkt" "harness.rkt")

(define st (new-game (go-fish-game standard52) 2))
(define deck (zone st 'deck))

;; every zone and its cards, in order
(define (snapshot s)
  (for/list ([r (in-list (zone-refs s))]) (cons r (cards-in s r))))

(test-case "a deal that needs more cards than the deck has fails"
  ;; 27 each x 2 players = 54 > 52
  (check-exn exn:card-game:not-enough-cards? (λ () (deal st 27 deck 'hand)))
  ;; not-enough-cards is a kind of empty-zone error
  (check-exn exn:card-game:empty-zone? (λ () (deal st 27 deck 'hand))))

(test-case "a failed deal leaves the state unchanged"
  (define before (snapshot st))
  (check-exn exn:card-game? (λ () (deal st 27 deck 'hand)))
  (check-equal? (snapshot st) before))

(test-case "a failed deal from a partly used deck leaves that state unchanged"
  (define st1 (deal st 20 deck 'hand))          ; 12 cards left
  (define before (snapshot st1))
  (check-exn exn:card-game? (λ () (deal st1 7 deck 'hand)))
  (check-equal? (snapshot st1) before))

(test-case "a failed deal says how many cards it needed and how many the deck has"
  (check-exn (λ (e)
               (and (exn:card-game:empty-zone? e)
                    (regexp-match? #rx"needs 54 cards" (exn-message e))
                    (regexp-match? #rx"deck has 52" (exn-message e))))
             (λ () (deal st 27 deck 'hand)))
  (define st1 (deal st 20 deck 'hand))
  (check-exn (λ (e)
               (and (regexp-match? #rx"needs 14 cards" (exn-message e))
                    (regexp-match? #rx"deck has 12" (exn-message e))))
             (λ () (deal st1 7 deck 'hand))))

(test-case "a deal that fits still works"
  (define st1 (deal st 26 deck 'hand))
  (check-equal? (cards-in st1 deck) '())
  (check-equal? (length (cards-in st1 (zone st1 'hand 0))) 26)
  (check-equal? (length (cards-in st1 (zone st1 'hand 1))) 26))
