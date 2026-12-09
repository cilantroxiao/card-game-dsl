#lang racket
;; scratch.rkt: a playground for the runtime. Not part of the runtime or tests.
;;
;; Run it:              racket scratch.rkt
;; Or explore it:       racket -i   then   ,enter scratch.rkt
;; (or open it in DrRacket and press Run). Everything defined here is then
;; available, along with the whole runtime.
;;
;; It plays two tiny games with run-game: a 3-player Go Fish-shaped game and a
;; 3-player Uno-shaped game. Setup follows the spec; each turn the current
;; player just draws one card. Both games have a turn limit of 5, so each
;; stops after 5 turns. The state is printed after setup and after every turn.

(require "runtime/main.rkt")

(provide go-fish uno-game show play)

;; ---------------------------------------------------------------------------
;; Games

(define go-fish
  (make-game-def 'go-fish standard52 2 6
                 (list (make-zone 'deck 'hidden 'shared)
                       (make-zone 'hand 'owner 'per-player)
                       (make-zone 'pairs 'public 'per-player))
                 '((deck . hand) (hand . hand) (hand . pairs))
                 #:turn-limit 5))

(define uno-game
  (make-game-def 'uno uno 2 10
                 (list (make-zone 'deck 'hidden 'shared)
                       (make-zone 'discard 'public 'shared)
                       (make-zone 'hand 'owner 'per-player))
                 '((deck . hand) (hand . discard) (discard . deck) (deck . discard))
                 #:turn-limit 5
                 #:vars '((current_color . #f))))

;; ---------------------------------------------------------------------------
;; Printing

(define suit-symbols (hash 'hearts "♥" 'diamonds "♦" 'clubs "♣" 'spades "♠"))

;; 10♥ for standard cards, red-7 / black-wild4 for Uno cards
(define (card-label c)
  (define a (card-attrs c))
  (if (hash-has-key? a 'suit)
      (format "~a~a" (hash-ref a 'rank) (hash-ref suit-symbols (hash-ref a 'suit)))
      (format "~a-~a" (hash-ref a 'color) (hash-ref a 'value))))

;; Long zones (the deck) show their top 10 cards and a count of the rest.
(define (cards-label cs)
  (if (> (length cs) 12)
      (format "~a ... (+~a more)" (string-join (map card-label (take cs 10)) " ") (- (length cs) 10))
      (string-join (map card-label cs) " ")))

;; The game's variables, then one line per zone, top card first.
(define (show st)
  (for ([v (in-list (game-def-vars (game-state-def st)))])
    (printf "  ~a = ~a\n" (car v) (get-var st (car v))))
  (for ([r (in-list (zone-refs st))])
    (define cs (cards-in st r))
    (printf "  ~a (~a): ~a\n" (zone-ref->string r) (length cs) (cards-label cs))))

;; ---------------------------------------------------------------------------
;; Setup, turn, end condition, winners

;; Go Fish setup: shuffle(deck), deal(7, deck, hand)
(define (go-fish-setup st)
  (define deck (zone st 'deck))
  (deal (shuffle st deck) 7 deck 'hand))

;; Uno setup: shuffle, deal 7, turn over the top card, take its color.
;; The spec has a player choose a color if that card is black; there is no
;; `choose` yet, so this picks red.
(define (uno-setup st)
  (define deck (zone st 'deck))
  (define discard (zone st 'discard))
  (define dealt (deal (shuffle st deck) 7 deck 'hand))
  (define started (move dealt (top-of dealt deck) deck discard))
  (define color (card-ref (top-of started discard) 'color))
  (set-var started 'current_color (if (eq? color 'black) 'red color)))

;; The whole turn: the current player draws one card.
(define (draw-one st)
  (define me (current-player st))
  (define after (draw st 1 (zone st 'deck) me))
  (printf "\n-- turn ~a: ~a draws ~a\n"
          (add1 (turn-number st)) (player-name me)
          (card-label (top-of after (zone after 'hand me))))
  (show after)
  after)

(define (deck-empty? st) (null? (cards-in st (zone st 'deck))))

;; the players whose score is best (several for a tie)
(define (best-by st score better?)
  (define ps (game-state-players st))
  (define best (for/fold ([b (score (first ps))]) ([p (in-list (rest ps))])
                 (if (better? (score p) b) (score p) b)))
  (filter (λ (p) (= (score p) best)) ps))

(define (most-pairs st)
  (best-by st (λ (p) (count (cards-in st (zone st 'pairs p)))) >))

(define (fewest-in-hand st)
  (best-by st (λ (p) (count (cards-in st (zone st 'hand p)))) <))

;; ---------------------------------------------------------------------------
;; Playing

(define player-names '("Ana" "Bo" "Cy" "Di" "Ed" "Flo"))

;; Run a game, printing the state after setup and after every turn.
(define (play def n setup end? winner #:seed [seed 2026])
  (printf "=== ~a, ~a players ===\n" (game-def-name def) n)
  (define (setup-and-show st)
    (define s (setup st))
    (printf "\n-- after setup\n")
    (show s)
    s)
  (define result
    (run-game def n setup-and-show draw-one end? winner
              #:seed seed #:names (take player-names n)))
  (printf "\n-- stopped (~a) after ~a turns; winners: ~a\n\n"
          (game-result-reason result) (game-result-turns result)
          (string-join (map player-name (game-result-winners result)) ", "))
  result)

(define go-fish-result (play go-fish 3 go-fish-setup deck-empty? most-pairs))
(define uno-result (play uno-game 3 uno-setup deck-empty? fewest-in-hand))

;; Final states, for poking at in the REPL
(define go-fish-end (game-result-state go-fish-result))
(define uno-end (game-result-state uno-result))
