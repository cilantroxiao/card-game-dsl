#lang racket
;; Example tests for the built-ins and game variables.
;; (More deal tests, about failures, are in deal-test.rkt.)

(require rackunit "../runtime/main.rkt" "harness.rkt")

(define gf (go-fish-game standard52))
(define st0 (new-game gf 3))
(define deck (zone st0 'deck))
(define (hand i) (zone st0 'hand i))
(define (pairs i) (zone st0 'pairs i))
(define deck0 (cards-in st0 deck))   ; card i has id i
(define (ids cards) (map card-id cards))

;; ---------------------------------------------------------------------------
;; shuffle

(test-case "shuffle reorders a zone and keeps its cards"
  (define st1 (with-seed 1 (λ () (shuffle st0 deck))))
  (define d1 (cards-in st1 deck))
  (check-equal? (sort (ids d1) <) (range 52))
  (check-not-equal? (ids d1) (range 52))
  (for ([i (in-range 3)])
    (check-equal? (cards-in st1 (hand i)) '())))

(test-case "shuffle with the same seed gives the same order"
  (check-equal? (cards-in (with-seed 7 (λ () (shuffle st0 deck))) deck)
                (cards-in (with-seed 7 (λ () (shuffle st0 deck))) deck)))

(test-case "shuffling an empty zone does nothing"
  (check-equal? (cards-in (shuffle st0 (hand 0)) (hand 0)) '()))

(test-case "shuffle needs no move rule (deck -> deck isn't one of Go Fish's)"
  (check-false (move-allowed? gf 'deck 'deck))
  (check-not-exn (λ () (shuffle st0 deck))))

(test-case "shuffle leaves the old state alone"
  (shuffle st0 deck)
  (check-equal? (cards-in st0 deck) deck0))

;; ---------------------------------------------------------------------------
;; deal

(test-case "deal goes around the table one card at a time"
  (define st1 (deal st0 5 deck 'hand))
  (check-equal? (cards-in st1 deck) (drop deck0 15))
  ;; player i gets cards i, i+3, i+6, ...; each new card lands on top
  (for ([i (in-range 3)])
    (check-equal? (ids (cards-in st1 (hand i)))
                  (reverse (for/list ([k (in-range 5)]) (+ i (* 3 k)))))))

(test-case "deal starts with the current player"
  (define st1 (deal (end-turn st0) 1 deck 'hand))
  (check-equal? (ids (cards-in st1 (hand 1))) '(0))
  (check-equal? (ids (cards-in st1 (hand 2))) '(1))
  (check-equal? (ids (cards-in st1 (hand 0))) '(2)))

(test-case "deal 0 changes nothing"
  (check-equal? (cards-in (deal st0 0 deck 'hand) deck) deck0))

(test-case "deal follows the game's move rules"
  (check-exn exn:card-game:move-not-allowed? (λ () (deal st0 1 deck 'pairs)))
  (check-exn exn:card-game:unknown-zone? (λ () (deal st0 1 deck 'graveyard))))

;; ---------------------------------------------------------------------------
;; draw

(test-case "draw moves the top cards onto the player's hand, in order"
  (define st1 (draw st0 2 deck 1))
  (check-equal? (ids (cards-in st1 (hand 1))) '(0 1))
  (check-equal? (cards-in st1 deck) (drop deck0 2))
  (check-equal? (cards-in st1 (hand 0)) '()))

(test-case "draw takes a player or a player index"
  (define bo (second (game-state-players st0)))
  (check-equal? (ids (cards-in (draw st0 1 deck bo) (hand 1))) '(0)))

(test-case "draw 0 changes nothing"
  (check-equal? (cards-in (draw st0 0 deck 0) deck) deck0))

(test-case "draw more cards than there are"
  (define st1 (draw st0 50 deck 0))             ; 2 left
  (check-exn exn:card-game:not-enough-cards? (λ () (draw st1 3 deck 1)))
  (check-exn (λ (e) (regexp-match? #rx"needs 3 cards from deck, but it has 2" (exn-message e)))
             (λ () (draw st1 3 deck 1)))
  (define st2 (draw st1 2 deck 1))              ; empty
  (check-exn exn:card-game:empty-zone? (λ () (draw st2 1 deck 0))))

(test-case "draw into another zone follows the move rules"
  (check-exn exn:card-game:move-not-allowed? (λ () (draw st0 1 deck 0 'pairs))))

;; ---------------------------------------------------------------------------
;; cards-in, count, top-of

(test-case "count"
  (check-equal? (count '()) 0)
  (check-equal? (count (cards-in st0 deck)) 52)
  (check-equal? (count (cards-in st0 (hand 0))) 0)
  (check-exn exn:fail:contract? (λ () (count deck))))

(test-case "top-of"
  (check-equal? (top-of st0 deck) (first deck0))
  (check-equal? (top-of (draw st0 3 deck 0) (hand 0)) (first deck0))
  (check-exn exn:card-game:empty-zone? (λ () (top-of st0 (hand 0))))
  ;; with move, as in Uno's setup: move top-of(deck) from deck to hand
  (define st1 (move st0 (top-of st0 deck) deck (hand 2)))
  (check-equal? (cards-in st1 (hand 2)) (list (first deck0))))

;; ---------------------------------------------------------------------------
;; where, group-by, values-of

(test-case "where"
  (define spades (where deck0 (λ (c) (eq? (card-ref c 'suit) 'spades))))
  (check-equal? (ids spades) (range 39 52))
  (check-equal? (where deck0 (λ (c) #f)) '())
  (check-equal? (where '() (λ (c) #t)) '())
  (check-exn exn:fail:contract? (λ () (where deck (λ (c) #t)))))

(test-case "values-of"
  (check-equal? (values-of 'rank deck0) '(2 3 4 5 6 7 8 9 10 J Q K A))
  (check-equal? (values-of 'suit (list (list-ref deck0 13) (list-ref deck0 0) (list-ref deck0 14)))
                '(diamonds hearts))
  (check-equal? (values-of 'suit '()) '())
  (check-exn exn:card-game:unknown-attribute? (λ () (values-of 'color deck0))))

(test-case "group-by"
  (define groups (group-by 'suit deck0))
  (check-equal? (map (λ (g) (card-ref (first g) 'suit)) groups) '(hearts diamonds clubs spades))
  (check-equal? (map length groups) '(13 13 13 13))
  (check-equal? (ids (first groups)) (range 13))
  (check-equal? (group-by 'rank '()) '())
  (check-exn exn:card-game:unknown-attribute? (λ () (group-by 'color deck0))))

(test-case "group-by can express Go Fish's pairs-in"
  (define (pairs-in cards)
    (append* (filter (λ (g) (>= (count g) 2)) (group-by 'rank cards))))
  ;; 2 of hearts, 2 of diamonds, 7 of hearts
  (define cards (list (list-ref deck0 0) (list-ref deck0 13) (list-ref deck0 5)))
  (check-equal? (ids (pairs-in cards)) '(0 13))
  (check-equal? (pairs-in (list (list-ref deck0 5))) '()))

;; ---------------------------------------------------------------------------
;; game variables

(define vars-game
  (make-game-def 'vars standard52 2 4 (list (make-zone 'deck 'hidden 'shared)) '()
                 #:vars '((current_color . #f) (go_again . #t))))

(test-case "game variables start at their declared values and can be set"
  (define vs (new-game vars-game 2))
  (check-equal? (get-var vs 'current_color) #f)
  (check-equal? (get-var vs 'go_again) #t)
  (define vs2 (set-var vs 'current_color 'red))
  (check-equal? (get-var vs2 'current_color) 'red)
  (check-equal? (get-var vs 'current_color) #f))  ; old state unchanged

(test-case "undeclared game variables"
  (define vs (new-game vars-game 2))
  (check-exn exn:card-game:undefined-name? (λ () (get-var vs 'score)))
  (check-exn exn:card-game:undefined-name? (λ () (set-var vs 'score 1)))
  (check-exn exn:card-game:undefined-name? (λ () (get-var st0 'current_color))))

(test-case "malformed variable declarations"
  (define zones (list (make-zone 'deck 'hidden 'shared)))
  (check-exn exn:card-game:definition?
             (λ () (make-game-def 'g standard52 2 4 zones '() #:vars '((x . 1) (x . 2)))))
  (check-exn exn:card-game:definition?
             (λ () (make-game-def 'g standard52 2 4 zones '() #:vars '(x)))))
