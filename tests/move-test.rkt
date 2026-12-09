#lang racket
;; Example-based tests for games, zones, players and move.

(require rackunit
         "../runtime/main.rkt"
         (only-in "../runtime/deck-type.rkt" card)
         "harness.rkt")

(define gf (go-fish-game standard52))
(define st0 (new-game gf 3))
(define deck (zone st0 'deck))
(define (hand i) (zone st0 'hand i))
(define (pairs i) (zone st0 'pairs i))
(define deck0 (cards-in st0 deck))
(define c0 (first deck0))
(define c1 (second deck0))
(define c2 (third deck0))

;; ---------------------------------------------------------------------------
;; Setting up a game

(test-case "a new game puts every card in the deck"
  (check-equal? (length deck0) 52)
  (check-equal? (map card-id deck0) (range 52))
  (check-equal? (length (all-cards st0)) 52)
  (check-equal? (length (zone-refs st0)) 7)          ; deck + 3 hands + 3 pairs
  (for ([i (in-range 3)])
    (check-equal? (cards-in st0 (hand i)) '())
    (check-equal? (cards-in st0 (pairs i)) '())))

(test-case "player count must be within the game's bounds"
  (check-exn exn:card-game:player-count? (λ () (new-game gf 1)))
  (check-exn exn:card-game:player-count? (λ () (new-game gf 7)))
  (check-not-exn (λ () (new-game gf 2)))
  (check-not-exn (λ () (new-game gf 6)))
  (check-exn exn:card-game:player-count? (λ () (new-game (uno-game uno) 11))))

(test-case "players have indices and names"
  (define st (new-game gf 2 '("Ana" "Bo")))
  (check-equal? (map player-index (game-state-players st)) '(0 1))
  (check-equal? (map player-name (game-state-players st)) '("Ana" "Bo"))
  (check-equal? (map player-name (game-state-players st0)) '("Player 1" "Player 2" "Player 3"))
  (check-equal? (zone st 'hand (second (game-state-players st))) (zone-ref 'hand 1)))

(test-case "zone names are checked"
  (check-exn exn:card-game:unknown-zone? (λ () (zone st0 'graveyard)))
  (check-exn exn:card-game:unknown-zone? (λ () (zone st0 'hand)))      ; whose hand?
  (check-exn exn:card-game:unknown-zone? (λ () (zone st0 'deck 0)))    ; deck is shared
  (check-exn exn:card-game:unknown-player? (λ () (zone st0 'hand 3)))
  (check-exn exn:card-game:unknown-zone? (λ () (cards-in st0 (zone-ref 'graveyard #f))))
  (check-exn exn:card-game:unknown-zone? (λ () (move st0 c0 (zone-ref 'graveyard #f) deck))))

(test-case "visibility"
  (check-false (visible-to? st0 deck 0))
  (check-true (visible-to? st0 (hand 0) 0))
  (check-false (visible-to? st0 (hand 0) 1))
  (check-false (visible-to? st0 (hand 0) #f))
  (check-true (visible-to? st0 (pairs 2) 0)))

(test-case "game definitions are checked"
  (define deck-zone (make-zone 'deck 'hidden 'shared))
  (check-exn exn:card-game:unknown-zone?
             (λ () (make-game-def 'g standard52 2 4 (list deck-zone) '((deck . graveyard)))))
  (check-exn exn:card-game:unknown-zone?        ; default initial zone 'deck is missing
             (λ () (make-game-def 'g standard52 2 4 (list (make-zone 'pile 'hidden 'shared)) '())))
  (check-exn exn:card-game:definition?          ; initial zone must be shared
             (λ () (make-game-def 'g standard52 2 4 (list (make-zone 'deck 'hidden 'per-player)) '())))
  (check-exn exn:card-game:definition?          ; min > max
             (λ () (make-game-def 'g standard52 4 2 (list deck-zone) '())))
  (check-exn exn:card-game:definition?          ; zone declared twice
             (λ () (make-game-def 'g standard52 2 4 (list deck-zone deck-zone) '())))
  (check-exn exn:card-game:definition?          ; a shared zone can't be owner-visible
             (λ () (make-zone 'discard 'owner 'shared)))
  (check-exn exn:card-game:definition?
             (λ () (make-zone 'discard 'secret 'shared)))
  (check-exn exn:card-game:definition?
             (λ () (make-zone 'discard 'public 'everyone))))

;; ---------------------------------------------------------------------------
;; move

(test-case "moving one card"
  (define st1 (move st0 c0 deck (hand 0)))
  (check-equal? (cards-in st1 (hand 0)) (list c0))
  (check-equal? (cards-in st1 deck) (rest deck0))
  (check-equal? (cards-in st1 (hand 1)) '())
  ;; the old state is untouched
  (check-equal? (cards-in st0 deck) deck0)
  (check-equal? (cards-in st0 (hand 0)) '()))

(test-case "moved cards go on top, in the order given"
  (define st1 (move st0 (list c2 c0) deck (hand 1)))
  (check-equal? (cards-in st1 (hand 1)) (list c2 c0))
  (check-equal? (take (cards-in st1 deck) 2) (list c1 (fourth deck0)))
  (define st2 (move st1 c1 deck (hand 1)))
  (check-equal? (cards-in st2 (hand 1)) (list c1 c2 c0)))

(test-case "moving an empty list changes nothing"
  (check-eq? (move st0 '() deck (hand 0)) st0)
  (check-eq? (move st0 '() (hand 0) (pairs 0)) st0))

(test-case "moves between two players' zones of the same name"
  (define st1 (move st0 c0 deck (hand 0)))
  (define st2 (move st1 c0 (hand 0) (hand 2)))
  (check-equal? (cards-in st2 (hand 0)) '())
  (check-equal? (cards-in st2 (hand 2)) (list c0)))

(test-case "moves the game doesn't allow"
  (define st1 (move st0 c0 deck (hand 0)))
  (check-exn exn:card-game:move-not-allowed? (λ () (move st0 c0 deck (pairs 0))))
  (check-exn exn:card-game:move-not-allowed? (λ () (move st1 c0 (hand 0) deck)))
  ;; checked even for an empty list of cards
  (check-exn exn:card-game:move-not-allowed? (λ () (move st0 '() deck (pairs 0)))))

(test-case "moving a zone to itself reorders it, with no rule needed"
  (check-false (move-allowed? gf 'deck 'deck))
  (define st1 (move st0 (list c2 c0) deck deck))
  (check-equal? (take (cards-in st1 deck) 4) (list c2 c0 c1 (fourth deck0)))
  (check-equal? (length (cards-in st1 deck)) 52)
  ;; a per-player zone to itself too
  (define st2 (move (move (move st0 c0 deck (hand 0)) c1 deck (hand 0)) c0 (hand 0) (hand 0)))
  (check-equal? (cards-in st2 (hand 0)) (list c0 c1))
  ;; the same checks apply
  (check-exn exn:card-game:empty-zone? (λ () (move st0 c0 (hand 0) (hand 0))))
  (check-exn exn:card-game:card-not-in-zone? (λ () (move st2 c2 (hand 0) (hand 0))))
  (check-exn exn:card-game:duplicate-card? (λ () (move st0 (list c0 c0) deck deck))))

(test-case "moving from an empty zone"
  (check-exn exn:card-game:empty-zone? (λ () (move st0 c0 (hand 0) (hand 1)))))

(test-case "moving a card that isn't in the source zone"
  (define st1 (move st0 c0 deck (hand 0)))
  (check-exn exn:card-game:card-not-in-zone? (λ () (move st1 c1 (hand 0) (pairs 0))))
  (check-exn exn:card-game:card-not-in-zone? (λ () (move st1 (list c0 c1) (hand 0) (pairs 0))))
  ;; a forged card with a real id but different attributes
  (define forged (card (card-id c0) (hash-set (card-attrs c0) 'rank 'joker)))
  (check-exn exn:card-game:card-not-in-zone? (λ () (move st1 forged (hand 0) (pairs 0)))))

(test-case "listing a card twice"
  (check-exn exn:card-game:duplicate-card? (λ () (move st0 (list c0 c0) deck (hand 0)))))

(test-case "bad arguments are contract errors, not game errors"
  (check-exn exn:fail:contract? (λ () (move st0 'ace deck (hand 0))))
  (check-exn exn:fail:contract? (λ () (move st0 c0 'deck (hand 0))))
  (check-exn exn:fail:contract? (λ () (move 'not-a-state c0 deck (hand 0)))))
