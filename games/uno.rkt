#lang racket
;; Simplified Uno, following spec.md section 2, written with define-game.
;;
;;   game: Simplified Uno
;;     players: min 2, max 10
;;     deck-type: uno (defined below with define-deck)
;;     zones: deck (hidden), discard (public), hand (owner)
;;     allowed moves: deck -> hand, hand -> discard, discard -> deck, deck -> discard
;;     state: current_color
;;     setup: shuffle, deal 7, turn over the top card; its color is the
;;            current color, or if it's black (a wild) player 0 chooses one
;;     turn: play a card that matches the current color or the top card's
;;           value, or a black card, and apply its effect; if none can be
;;           played, draw one
;;     effects: skip: the next player is skipped
;;              reverse: play changes direction
;;              draw2: the next player draws 2 and is skipped
;;              wild: the player chooses the color
;;              wild4: the player chooses the color; the next player draws 4
;;                     and is skipped
;;              any other card: its color becomes the current color
;;     draw_with_refill: if the deck has too few cards, the discard pile
;;            except its top card is shuffled back into the deck first
;;     endCondition: a player has an empty hand, or turn limit (50)
;;     winner: fewest cards in hand
;;
;; Where the spec leaves a detail open:
;;   - draw2 makes the next player draw 2, wild4 makes them draw 4
;;   - with 2 players, reverse also skips the other player (the same player
;;     goes again), as in real Uno; the runtime's reverse-order only flips
;;     the direction
;;   - if the deck is still short after refilling (every other card is in
;;     someone's hand), the player draws what there is
;;   - the first card's only effect is its color, as the spec says
;;
;; What happens is reported through current-uno-log, as in Go Fish: messages
;; for everyone have `to` = #f; drawn cards are only reported to the drawer.

(require "../runtime/main.rkt")

(provide uno-deck
         simplified-uno
         uno-def
         uno-setup
         uno-turn
         uno-over?
         uno-winners
         play-uno
         current-uno-log)

;; ---------------------------------------------------------------------------
;; The deck (spec: deck-type uno)

(define-deck uno-deck
  (let ([colors '(red green blue yellow)])
    (make-deck-type 'uno
                    (list (cons 'color (append colors '(black)))
                          (cons 'value (append (range 0 10) '(skip reverse draw2 wild wild4))))
                    (list
                     ;; for each color: one 0, two each of 1..9, skip, reverse, draw2
                     (for/list ([c (in-list colors)])
                       (list (entry `((color . ,c) (value . 0)))
                             (times 2 (product `((color ,c)
                                                 (value ,@(range 1 10) skip reverse draw2))))))
                     (times 4 (entry '((color . black) (value . wild))))
                     (times 4 (entry '((color . black) (value . wild4))))))))

;; ---------------------------------------------------------------------------

;; (msg to) -> void; `to` is #f for everyone, or the only player who may see it
(define current-uno-log (make-parameter (λ (msg to) (void))))

(define (log! msg [to #f]) ((current-uno-log) msg to))

;; the colors a player can choose for a wild
(define colors '(red yellow green blue))

(define (cards->string cs) (string-join (map option->string cs) ", "))

(define (cards-word k) (if (= k 1) "a card" (format "~a cards" k)))

;; ---------------------------------------------------------------------------
;; The game

(define-game simplified-uno
  (players 2 10)
  (deck uno-deck)
  (zones [deck hidden shared]
         [discard public shared]
         [hand owner per-player])
  (allowed-moves [deck -> hand]
                 [hand -> discard]
                 [discard -> deck]
                 [deck -> discard])
  (vars [current_color #f])
  ;; No uses clause: everything the code below uses is inferred and checked
  ;; while compiling, including the literal values black, skip, reverse,
  ;; draw2 and wild4.

  (setup (st)
    (define deck (zone st 'deck))
    (define discard (zone st 'discard))
    (define dealt (deal (shuffle st deck) 7 deck 'hand))
    (define started (move dealt (top-of dealt deck) deck discard))
    (define first-card (top-of started discard))
    (log! (format "The first card is ~a." (option->string first-card)))
    (if (equal? (card-ref first-card 'color) 'black)
        (let* ([chooser (current-player started)]
               [color (choose started chooser colors)])
          (log! (format "~a chooses ~a." (player-name chooser) color))
          (set-var started 'current_color color))
        (set-var started 'current_color (card-ref first-card 'color))))

  (turn (st)
    (define me (current-player st))
    (define name (player-name me))
    (define my-hand (zone st 'hand me))
    (define deck (zone st 'deck))
    (define discard (zone st 'discard))

    ;; draw_with_refill(n, deck, p)
    (define (draw-with-refill st n p)
      (define refilled
        (if (< (count (cards-in st deck)) n)
            (let* ([top (top-of st discard)]
                   [under (where (cards-in st discard) (λ (c) (not (equal? c top))))])
              (log! "The deck is short, so the discard pile is shuffled back into it.")
              (shuffle (move st under discard deck) deck))
            st))
      (define k (min n (count (cards-in refilled deck))))
      (define after (draw refilled k deck p))
      (log! (format "~a draws ~a." (player-name p) (cards-word k)))
      (when (> k 0)
        (log! (format "~a drew ~a." (player-name p)
                      (cards->string (take (cards-in after (zone after 'hand p)) k)))
              p))
      after)

    ;; playable(card)
    (define (playable? c)
      (or (equal? (card-ref c 'color) (get-var st 'current_color))
          (equal? (card-ref c 'value) (card-ref (top-of st discard) 'value))
          (equal? (card-ref c 'color) 'black)))

    ;; apply_effect(card)
    (define (apply-effect st card)
      (let* ([st (if (equal? (card-ref card 'value) 'skip)
                     (begin (log! (format "~a is skipped." (player-name (next-player st))))
                            (skip-next st))
                     st)]
             [st (if (equal? (card-ref card 'value) 'reverse)
                     (let ([reversed (reverse-order st)])
                       (log! "Play changes direction.")
                       ;; with 2 players, reverse also skips the other player
                       (if (= 2 (length (game-state-players st)))
                           (skip-next reversed)
                           reversed))
                     st)]
             [st (if (equal? (card-ref card 'value) 'draw2)
                     (let ([victim (next-player st)])
                       (log! (format "~a must draw 2 and is skipped." (player-name victim)))
                       (skip-next (draw-with-refill st 2 victim)))
                     st)]
             [st (if (equal? (card-ref card 'color) 'black)
                     (let* ([color (choose st me colors)]
                            [st (set-var st 'current_color color)])
                       (log! (format "~a chooses ~a." name color))
                       (if (equal? (card-ref card 'value) 'wild4)
                           (let ([victim (next-player st)])
                             (log! (format "~a must draw 4 and is skipped." (player-name victim)))
                             (skip-next (draw-with-refill st 4 victim)))
                           st))
                     (set-var st 'current_color (card-ref card 'color)))])
        st))

    (log! (format "\n-- Turn ~a: ~a (color ~a, top card ~a) --"
                  (add1 (turn-number st)) name (get-var st 'current_color)
                  (option->string (top-of st discard))))
    (define options (where (cards-in st my-hand) playable?))
    (if (pair? options)
        (let* ([card (choose st me options)]
               [played (move st card my-hand discard)])
          (log! (format "~a plays ~a." name (option->string card)))
          (apply-effect played card))
        (begin
          (log! (format "~a can't play." name))
          (draw-with-refill st 1 me))))

  (end-when (st)
    (for/or ([p (in-list (game-state-players st))])
      (null? (cards-in st (zone st 'hand p)))))

  (winner (st)
    (define (held p) (count (cards-in st (zone st 'hand p))))
    (define ps (game-state-players st))
    (define fewest (apply min (map held ps)))
    (filter (λ (p) (= (held p) fewest)) ps)))

;; ---------------------------------------------------------------------------
;; The pieces, for tests and other programs

(define uno-def (game-definition simplified-uno))
(define uno-setup (game-setup simplified-uno))
(define uno-turn (game-turn simplified-uno))
(define uno-over? (game-end? simplified-uno))
(define uno-winners (game-winner simplified-uno))

;; Play a whole game. Same keywords as run-game.
(define (play-uno n-players #:choosers [choosers #f] #:seed [seed #f] #:names [names #f])
  (play-game simplified-uno n-players #:choosers choosers #:seed seed #:names names))
