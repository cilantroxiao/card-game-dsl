#lang racket
;; Simplified Uno, one turn at a time, with scripted choosers and tables set
;; up card by card.

(require rackunit "../runtime/main.rkt" "../games/uno.rkt")

(define names '("Ana" "Bo" "Cy"))

;; does card c match spec (color value)?
(define (is? c spec)
  (and (eq? (card-ref c 'color) (first spec)) (equal? (card-ref c 'value) (second spec))))

;; A table where player i holds hands[i] (a list of (color value) specs), the
;; discard pile's top card is `top`, the current color is `color`, and it's
;; player 0's turn.
;;   #:deck-top  these cards go on top of the deck, first on top
;;   #:deck      the deck holds exactly these cards (first on top); every other
;;               card goes under the top of the discard pile
(define (table hands top color #:deck-top [deck-top '()] #:deck [exact-deck #f])
  (define n (length hands))
  (define st0 (new-game uno-def n (take names n)))
  (define deck (zone st0 'deck))
  (define discard (zone st0 'discard))
  ;; the first card in the deck matching spec that isn't in `taken`
  (define (find-card s spec [taken '()])
    (or (findf (λ (c) (and (is? c spec) (not (member c taken)))) (cards-in s deck))
        (error 'table "no ~a left in the deck" spec)))
  (define (find-cards s specs [taken '()])
    (for/fold ([acc '()] #:result (reverse acc)) ([spec (in-list specs)])
      (cons (find-card s spec (append taken acc)) acc)))
  (define dealt
    (for/fold ([s st0]) ([specs (in-list hands)] [i (in-naturals)])
      (move s (find-cards s specs) deck (zone s 'hand i))))
  (define top-card (find-card dealt top))
  (define on-top (find-cards dealt (or exact-deck deck-top) (list top-card)))
  (define buried
    (if exact-deck
        (move dealt
              (filter (λ (c) (not (or (equal? c top-card) (member c on-top)))) (cards-in dealt deck))
              deck discard)
        dealt))
  (define topped (move buried top-card deck discard))
  (set-var (move topped on-top deck deck) 'current_color color))

(define (hand-of st i) (cards-in st (zone st 'hand i)))
(define (labels cards) (sort (map option->string cards) string<?))
(define (hand-labels st i) (labels (hand-of st i)))
(define (the-card st i spec) (findf (λ (c) (is? c spec)) (hand-of st i)))
(define (deck-size st) (length (cards-in st (zone st 'deck))))
(define (discard-pile st) (cards-in st (zone st 'discard)))
(define (next-name st) (player-name (next-player st)))

;; Give player 0 a scripted chooser, run one turn, and collect the log.
(define (play-turn st answers)
  (define messages '())
  (define after
    (parameterize ([current-uno-log (λ (msg to) (set! messages (cons msg messages)))])
      (uno-turn (set-chooser st 0 (scripted-chooser answers)))))
  (values after (reverse messages)))

(define (logged? messages rx) (for/or ([m (in-list messages)]) (regexp-match? rx m)))

;; ---------------------------------------------------------------------------
;; draw2

(test-case "draw2 makes the next player draw 2, and skips them"
  ;; Ana: red draw2, blue 5   Bo: green 3   Cy: yellow 4   top: red 9
  (define st (table '(((red draw2) (blue 5)) ((green 3)) ((yellow 4)))
                    '(red 9) 'red
                    #:deck-top '((green 1) (green 2) (blue 7))))
  (define-values (after log) (play-turn st (list (the-card st 0 '(red draw2)))))
  (check-equal? (hand-labels after 0) '("blue 5"))
  (check-equal? (hand-labels after 1) '("green 1" "green 2" "green 3"))
  (check-equal? (hand-labels after 2) '("yellow 4"))
  (check-true (is? (first (discard-pile after)) '(red draw2)))
  (check-equal? (get-var after 'current_color) 'red)
  (check-equal? (deck-size after) (- (deck-size st) 2))
  ;; Bo is skipped: Cy plays next
  (check-equal? (next-name after) "Cy")
  (check-equal? (player-name (current-player (end-turn after))) "Cy")
  (check-true (logged? log #rx"Bo must draw 2 and is skipped")))

;; ---------------------------------------------------------------------------
;; reverse

(test-case "reverse with 2 players: the same player goes again"
  (define st (table '(((red reverse) (blue 5)) ((green 3))) '(red 9) 'red))
  (define-values (after log) (play-turn st (list (the-card st 0 '(red reverse)))))
  (check-equal? (play-direction after) 'reversed)
  (check-equal? (next-name after) "Ana")
  (check-equal? (player-name (current-player (end-turn after))) "Ana")
  (check-equal? (hand-labels after 1) '("green 3")))

(test-case "reverse with 3 players: play goes back the other way, nobody is skipped"
  (define st (table '(((red reverse) (blue 5)) ((green 3)) ((yellow 4))) '(red 9) 'red))
  (define-values (after log) (play-turn st (list (the-card st 0 '(red reverse)))))
  (check-equal? (play-direction after) 'reversed)
  (check-equal? (next-name after) "Cy"))

;; ---------------------------------------------------------------------------
;; skip, wild, wild4

(test-case "skip skips the next player"
  (define st (table '(((red skip) (blue 5)) ((green 3)) ((yellow 4))) '(red 9) 'red))
  (define-values (after log) (play-turn st (list (the-card st 0 '(red skip)))))
  (check-equal? (next-name after) "Cy"))

(test-case "a wild lets the player choose the color"
  (define st (table '(((black wild) (blue 5)) ((green 3))) '(red 9) 'red))
  (define-values (after log) (play-turn st (list (the-card st 0 '(black wild)) 'blue)))
  (check-equal? (get-var after 'current_color) 'blue)
  (check-equal? (next-name after) "Bo"))

(test-case "a wild4 chooses the color, and the next player draws 4 and is skipped"
  (define st (table '(((black wild4) (blue 5)) ((green 3)) ((yellow 4)))
                    '(red 9) 'red
                    #:deck-top '((green 1) (green 2) (green 4) (green 5))))
  (define-values (after log) (play-turn st (list (the-card st 0 '(black wild4)) 'yellow)))
  (check-equal? (get-var after 'current_color) 'yellow)
  (check-equal? (hand-labels after 1) '("green 1" "green 2" "green 3" "green 4" "green 5"))
  (check-equal? (next-name after) "Cy"))

(test-case "a numbered card sets the current color to its own"
  ;; the blue 9 matches the top card's value, not the color
  (define st (table '(((blue 9) (green 5)) ((green 3))) '(red 9) 'red))
  (define-values (after log) (play-turn st (list (the-card st 0 '(blue 9)))))
  (check-equal? (get-var after 'current_color) 'blue))

;; ---------------------------------------------------------------------------
;; What can be played

(test-case "the options are cards matching the color or the top card's value, and black cards"
  (define offered (box #f))
  (define st (table '(((red 2) (blue 9) (green 4) (black wild) (yellow 1)) ((green 3)))
                    '(red 9) 'red))
  (uno-turn (set-chooser st 0 (λ (v options)
                                (set-box! offered options)
                                (findf (λ (c) (is? c '(red 2))) options))))
  (check-equal? (labels (unbox offered)) '("black wild" "blue 9" "red 2")))

(test-case "a player with nothing playable draws one"
  (define st (table '(((blue 5) (green 4)) ((green 3))) '(red 9) 'red
                    #:deck-top '((yellow 7))))
  (define-values (after log) (play-turn st '()))   ; no choice is made
  (check-equal? (hand-labels after 0) '("blue 5" "green 4" "yellow 7"))
  (check-equal? (length (discard-pile after)) 1)
  (check-true (logged? log #rx"Ana can't play")))

;; ---------------------------------------------------------------------------
;; Refilling the deck from the discard pile

(test-case "drawing from an empty deck refills it from the discard pile, keeping the top card"
  ;; Ana: blue 5 (nothing playable)   Bo: green 3   top: red 9   deck: empty
  (define st (table '(((blue 5)) ((green 3))) '(red 9) 'red #:deck '()))
  (check-equal? (deck-size st) 0)
  (check-equal? (length (discard-pile st)) 106)
  (define-values (after log) (play-turn st '()))
  (check-equal? (length (hand-of after 0)) 2)
  ;; 105 cards went back into the deck and one was drawn
  (check-equal? (deck-size after) 104)
  (check-equal? (length (discard-pile after)) 1)
  (check-true (is? (first (discard-pile after)) '(red 9)))
  (check-equal? (length (all-cards after)) 108)
  (check-true (logged? log #rx"shuffled back")))

(test-case "a draw2 with one card left in the deck refills it first"
  ;; deck: just the green 1
  (define st (table '(((red draw2) (blue 5)) ((green 3))) '(red 9) 'red #:deck '((green 1))))
  (check-equal? (deck-size st) 1)
  (define-values (after log) (play-turn st (list (the-card st 0 '(red draw2)))))
  (check-equal? (length (hand-of after 1)) 3)
  ;; the discard pile keeps only the draw2 just played
  (check-equal? (length (discard-pile after)) 1)
  (check-true (is? (first (discard-pile after)) '(red draw2)))
  (check-equal? (deck-size after) (- 108 (length (hand-of after 0)) (length (hand-of after 1)) 1))
  (check-equal? (length (all-cards after)) 108))

(test-case "a deck with enough cards isn't refilled"
  (define st (table '(((blue 5)) ((green 3))) '(red 9) 'red #:deck '((yellow 7) (yellow 8))))
  (define-values (after log) (play-turn st '()))
  (check-equal? (deck-size after) 1)
  (check-equal? (length (discard-pile after)) (length (discard-pile st)))
  (check-false (logged? log #rx"shuffled back")))

;; ---------------------------------------------------------------------------
;; Setup and a wild as the first card

;; Seeds 0, 1, 2, ... until setup turns over a card for which `want?` holds.
;; Ana's chooser answers green, which is only asked for when that card is black.
(define (setup-with-first-card want?)
  (for/or ([seed (in-range 500)])
    (define st (with-seed seed
                 (λ () (uno-setup (new-game uno-def 2 '("Ana" "Bo")
                                            #:choosers (list (scripted-chooser '(green)) #f))))))
    (and (want? (first (discard-pile st))) st)))

(define (with-seed seed thunk)
  (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
    (random-seed seed)
    (thunk)))

(test-case "setup deals 7 each and turns over one card"
  (define st (setup-with-first-card (λ (c) #t)))
  (check-equal? (length (hand-of st 0)) 7)
  (check-equal? (length (hand-of st 1)) 7)
  (check-equal? (length (discard-pile st)) 1)
  (check-equal? (deck-size st) (- 108 15)))

(test-case "a colored first card sets the current color, with no choice"
  (define st (setup-with-first-card (λ (c) (not (eq? (card-ref c 'color) 'black)))))
  (check-not-false st)
  (check-equal? (get-var st 'current_color) (card-ref (first (discard-pile st)) 'color)))

(test-case "a wild as the first card: player 0 chooses the color"
  (define st (setup-with-first-card (λ (c) (eq? (card-ref c 'color) 'black))))
  (check-not-false st "some seed under 500 turns over a black card first")
  (check-equal? (get-var st 'current_color) 'green))

;; ---------------------------------------------------------------------------

(test-case "the inferred declaration covers every zone, move and value the game uses"
  (define u (game-def-uses uno-def))
  (check-equal? (list->set (uses-zones u)) (set 'deck 'discard 'hand))
  (check-equal? (list->set (uses-moves u))
                (set '(deck . discard) '(hand . discard) '(discard . deck) '(deck . hand)))
  (check-equal? (uses-deals u) '((7 deck hand)))
  (check-equal? (list->set (cdr (assoc 'value (uses-attributes u))))
                (set 'skip 'reverse 'draw2 'wild4))
  (check-equal? (cdr (assoc 'color (uses-attributes u))) '(black)))
