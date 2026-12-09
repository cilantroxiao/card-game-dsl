#lang racket
;; define-game and define-deck: compile-time errors that point at the source,
;; and definitions that compile into working games.

(require rackunit syntax/macro-testing "../runtime/main.rkt" "../games/go-fish.rkt")

;; Expand a define-game form named g and return the game. A compile error
;; becomes an exception raised when this runs.
(define-syntax-rule (try-game clause ...)
  (convert-compile-time-error
   (let ()
     (define-game g clause ...)
     g)))

;; A small game with three clauses filled in by each test.
(define-syntax-rule (small-game players-clause moves-clause uses-clause)
  (try-game players-clause
            (deck standard52)
            (zones [deck hidden shared] [hand owner per-player] [discard public shared])
            moves-clause
            uses-clause
            (setup (st) st)
            (turn (st) st)
            (end-when (st) #t)
            (winner (st) (game-state-players st))))

;; the syntax error from compiling form, or #f if it compiled
(define-syntax-rule (compile-error form)
  (with-handlers ([exn:fail:syntax? values]) form #f))

;; what the error highlights, as data
(define (highlighted e) (map syntax->datum (exn:fail:syntax-exprs e)))

(define (highlights? e datum) (and (member datum (highlighted e)) #t))

;; ---------------------------------------------------------------------------
;; Games that compile

(test-case "a correct game compiles and runs"
  (define g (small-game (players 2 4)
                        (allowed-moves [deck -> hand] [hand -> discard])
                        (uses #:zones (deck hand)
                              #:moves ([deck -> hand])
                              #:attributes ([suit hearts] [rank])
                              #:deals ([5 deck hand]))))
  (check-true (game? g))
  (check-equal? (game-def-name (game-definition g)) 'g)
  (check-equal? (game-result-reason (play-game g 2)) 'end-condition))

(test-case "clauses come in any order, and the optional ones reach the definition"
  (define g (try-game (winner (st) '())
                      (initial-zone pile)
                      (vars [score 0] [color #f])
                      (turn-limit 7)
                      (end-when (st) #t)
                      (turn (st) st)
                      (setup (st) st)
                      (allowed-moves)
                      (zones [pile hidden shared] [hand owner per-player])
                      (deck uno)
                      (players 1 3)))
  (define def (game-definition g))
  (check-equal? (game-def-turn-limit def) 7)
  (check-equal? (game-def-vars def) '((score . 0) (color . #f)))
  (check-equal? (game-def-initial-zone def) 'pile)
  (check-equal? (game-def-uses def) #f)
  (check-equal? (deck-type-name (game-def-deck-type def)) 'uno))

(test-case "the uses clause becomes the game's declaration, enforced while it runs"
  (define g (try-game (players 2 2)
                      (deck standard52)
                      (zones [deck hidden shared] [hand owner per-player] [discard public shared])
                      (allowed-moves [deck -> hand] [hand -> discard])
                      (uses #:zones (deck hand discard) #:deals ([1 deck hand]))
                      (setup (st) (deal st 1 (zone st 'deck) 'hand))
                      ;; hand -> discard is allowed but not declared. The zone name
                      ;; is computed, so define-game can't infer the move.
                      (turn (st) (let ([h (zone st 'hand (current-player st))])
                                   (move st (top-of st h) h
                                         (zone st (string->symbol "discard")))))
                      (end-when (st) #f)
                      (winner (st) '())))
  (check-exn exn:card-game:undeclared-move? (λ () (play-game g 2))))

(test-case "Go Fish is a define-game game"
  (check-true (game? go-fish-game))
  (check-eq? (game-definition go-fish-game) go-fish)
  (check-equal? (map car (uses-attributes (game-def-uses go-fish))) '(rank)))

;; ---------------------------------------------------------------------------
;; One compile error per static error, pointing at the bad part

(test-case "unknown zone in the uses clause"
  (define e (compile-error (small-game (players 2 4)
                                       (allowed-moves [deck -> hand] [hand -> discard])
                                       (uses #:zones (deck hnad)))))
  (check-true (exn:fail:syntax? e))
  (check-regexp-match #rx"g has 1 problem" (exn-message e))
  (check-regexp-match #rx"zone hnad \\(in #:uses zones\\) is not a zone of g; its zones are deck, hand, discard"
                      (exn-message e))
  (check-true (highlights? e 'hnad))
  ;; in a move, the bad zone itself is highlighted
  (define e2 (compile-error (small-game (players 2 4)
                                        (allowed-moves [deck -> hand] [hand -> discard])
                                        (uses #:moves ([deck -> hnad])))))
  (check-true (highlights? e2 'hnad)))

(test-case "unknown zone in allowed-moves"
  (define e (compile-error (small-game (players 2 4)
                                       (allowed-moves [deck -> hnad])
                                       (uses))))
  (check-regexp-match #rx"zone hnad \\(in allowed-moves\\) is not one of the zones: deck, hand, discard"
                      (exn-message e))
  (check-true (highlights? e 'hnad)))

(test-case "unknown attribute"
  (define e (compile-error (small-game (players 2 4)
                                       (allowed-moves [deck -> hand] [hand -> discard])
                                       (uses #:attributes ([colour])))))
  (check-regexp-match #rx"attribute colour is not an attribute of deck type standard52; its attributes are suit, rank"
                      (exn-message e))
  (check-true (highlights? e 'colour)))

(test-case "unknown attribute value"
  (define e (compile-error (small-game (players 2 4)
                                       (allowed-moves [deck -> hand] [hand -> discard])
                                       (uses #:attributes ([suit hearts green])))))
  (check-regexp-match #rx"green is not a value of attribute suit in deck type standard52" (exn-message e))
  (check-true (highlights? e 'green))
  (check-false (highlights? e 'hearts)))

(test-case "move not allowed"
  (define e (compile-error (small-game (players 2 4)
                                       (allowed-moves [deck -> hand] [hand -> discard])
                                       (uses #:moves ([deck -> hand] [hand -> deck])))))
  (check-regexp-match #rx"the move hand -> deck \\(in #:uses moves\\) is not one of g's allowed moves: deck -> hand, hand -> discard"
                      (exn-message e))
  (check-true (highlights? e '(hand -> deck)))
  (check-false (highlights? e '(deck -> hand))))

(test-case "deal too large"
  (define e (compile-error (small-game (players 2 6)
                                       (allowed-moves [deck -> hand] [hand -> discard])
                                       (uses #:deals ([9 deck hand])))))
  (check-regexp-match #rx"dealing 9 cards to each of up to 6 players needs 54 cards, but deck type standard52 has only 52"
                      (exn-message e))
  (check-true (highlights? e '(9 deck hand)))
  ;; the same deal fits with at most 5 players
  (check-true (game? (small-game (players 2 5)
                                 (allowed-moves [deck -> hand] [hand -> discard])
                                 (uses #:deals ([9 deck hand]))))))

;; ---------------------------------------------------------------------------
;; Several problems at once

(test-case "every static problem is reported in one error, each highlighted"
  (define e (compile-error (small-game (players 2 4)
                                       (allowed-moves [deck -> hand] [hand -> discard])
                                       (uses #:zones (hnad)
                                             #:moves ([hand -> deck])
                                             #:attributes ([colour] [suit green])
                                             #:deals ([20 deck hand])))))
  (define msg (exn-message e))
  (check-regexp-match #rx"g has 5 problems:" msg)
  (check-regexp-match #rx"1\\. zone hnad" msg)
  (check-regexp-match #rx"2\\. the move hand -> deck" msg)
  (check-regexp-match #rx"3\\. attribute colour" msg)
  (check-regexp-match #rx"4\\. green is not a value" msg)
  (check-regexp-match #rx"5\\. dealing 20 cards" msg)
  (for ([d (in-list '(hnad (hand -> deck) colour green (20 deck hand)))])
    (check-true (highlights? e d) (format "~s is highlighted" d))))

(test-case "problems in the definition itself are reported together too"
  (define e (compile-error (try-game (players 3 2)
                                     (deck standard52)
                                     (zones [deck hidden shared] [hand owner per-player] [hand public per-player])
                                     (allowed-moves [deck -> pile])
                                     (setup (st) st) (turn (st) st) (end-when (st) #t) (winner (st) '()))))
  (define msg (exn-message e))
  (check-regexp-match #rx"g has 3 problems:" msg)
  (check-regexp-match #rx"zone hand is declared more than once" msg)
  (check-regexp-match #rx"zone pile \\(in allowed-moves\\)" msg)
  (check-regexp-match #rx"max players \\(2\\) is less than min players \\(3\\)" msg)
  (check-true (highlights? e 'pile))
  (check-true (highlights? e '(players 3 2))))

(test-case "the initial zone must exist and be shared"
  (define e (compile-error (try-game (players 2 4) (deck standard52)
                                     (zones [pile hidden shared] [hand owner per-player])
                                     (allowed-moves)
                                     (setup (st) st) (turn (st) st) (end-when (st) #t) (winner (st) '()))))
  (check-regexp-match #rx"there is no zone named deck to hold the cards" (exn-message e))
  (define e2 (compile-error (try-game (players 2 4) (deck standard52)
                                      (zones [deck hidden shared] [hand owner per-player])
                                      (allowed-moves)
                                      (initial-zone hand)
                                      (setup (st) st) (turn (st) st) (end-when (st) #t) (winner (st) '()))))
  (check-regexp-match #rx"the initial zone hand must be shared" (exn-message e2))
  (check-true (highlights? e2 'hand)))

(test-case "malformed or missing clauses are syntax errors"
  ;; no winner clause
  (check-regexp-match #rx"winner clause"
                      (exn-message (compile-error (try-game (players 2 4) (deck standard52)
                                                            (zones [deck hidden shared]) (allowed-moves)
                                                            (setup (st) st) (turn (st) st) (end-when (st) #t)))))
  ;; two deck clauses
  (check-regexp-match #rx"deck clause"
                      (exn-message (compile-error (try-game (players 2 4) (deck standard52) (deck uno)
                                                            (zones [deck hidden shared]) (allowed-moves)
                                                            (setup (st) st) (turn (st) st) (end-when (st) #t)
                                                            (winner (st) '())))))
  ;; an unknown visibility
  (check-true (exn:fail:syntax? (compile-error (try-game (players 2 4) (deck standard52)
                                                         (zones [deck secret shared]) (allowed-moves)
                                                         (setup (st) st) (turn (st) st) (end-when (st) #t)
                                                         (winner (st) '()))))))

;; ---------------------------------------------------------------------------
;; Decks

(define-deck tiny-deck
  (make-deck-type 'tiny '((color red blue)) (product '((color red blue)))))

(test-case "a define-deck deck is an ordinary value too"
  (check-equal? (deck-type-size tiny-deck) 2)
  (check-equal? (deck-type-size standard52) 52)
  (check-equal? (deck-type-size uno) 108))

(test-case "a game using your own define-deck deck is checked while compiling"
  (define e (compile-error (try-game (players 1 2) (deck tiny-deck)
                                     (zones [deck hidden shared] [hand owner per-player])
                                     (allowed-moves [deck -> hand])
                                     (uses #:attributes ([color green]))
                                     (setup (st) st) (turn (st) st) (end-when (st) #t) (winner (st) '()))))
  (check-regexp-match #rx"green is not a value of attribute color in deck type tiny" (exn-message e))
  (check-true (highlights? e 'green)))

(test-case "a deck given as an ordinary expression is checked when the game starts instead"
  (define g (try-game (players 2 4)
                      (deck (make-deck-type 'tiny '((color red blue)) (product '((color red blue)))))
                      (zones [deck hidden shared] [hand owner per-player])
                      (allowed-moves [deck -> hand])
                      (uses #:attributes ([colour]))
                      (setup (st) st) (turn (st) st) (end-when (st) #t) (winner (st) '())))
  (check-true (game? g))
  (check-exn exn:card-game:static? (λ () (play-game g 2))))
