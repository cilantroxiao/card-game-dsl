#lang racket
;; Built-ins from spec section 1.
;;
;; Every built-in that moves cards (shuffle, deal, draw) does it with `move`,
;; so it gets the same checks and can't create or destroy cards. The others
;; only read: they take lists of cards and return lists or values.
;;
;; shuffle, count and group-by share names with Racket functions; modules that
;; require the runtime get these versions instead.

(require (only-in racket/list [shuffle list-shuffle])
         "errors.rkt" "deck-type.rkt" "game.rkt" "state.rkt" "move.rkt" "turns.rkt")

(provide shuffle deal draw count top-of where group-by values-of)

;; ---------------------------------------------------------------------------
;; Built-ins that move cards

;; shuffle(zone): random reordering, as a move from the zone to itself.
;; Uses current-pseudo-random-generator, so a seeded generator gives a
;; repeatable shuffle.
(define (shuffle st z)
  (move st (list-shuffle (cards-in st z)) z z))

;; deal(n, from, zone-name): n cards to each player's `zone-name` zone, one at a
;; time around the table, starting with the current player. Checks first that
;; there are enough cards for everyone, so it never deals part of a round.
(define (deal st n from zone-name)
  (check-count 'deal n)
  (define recipients (cons (current-player st) (others st)))
  (define needed (* n (length recipients)))
  (define available (length (cards-in st from)))
  (when (> needed available)
    (raise-card-game-error exn:card-game:not-enough-cards 'deal
                           "dealing ~a cards to each of ~a players needs ~a cards, but ~a has ~a"
                           n (length recipients) needed (zone-ref->string from) available))
  (for*/fold ([s st])
             ([_ (in-range n)]
              [p (in-list recipients)])
    (move-top 'deal s 1 from (zone s zone-name p))))

;; draw(n, from, player): the top n cards of `from` onto that player's hand (or
;; another of their zones), keeping their order.
(define (draw st n from who [zone-name 'hand])
  (check-count 'draw n)
  (move-top 'draw st n from (zone st zone-name who)))

(define (move-top who st n from to)
  (define cs (cards-in st from))
  (when (> n (length cs))
    (raise-card-game-error exn:card-game:not-enough-cards who
                           "needs ~a cards from ~a, but it has ~a"
                           n (zone-ref->string from) (length cs)))
  (move st (take cs n) from to))

(define (check-count who n)
  (unless (exact-nonnegative-integer? n)
    (raise-argument-error who "exact-nonnegative-integer?" n)))

;; ---------------------------------------------------------------------------
;; Built-ins that only read

(define (check-cards who cards)
  (unless (and (list? cards) (andmap card? cards))
    (raise-argument-error who "(listof card?)" cards)))

;; count(cards)
(define (count cards)
  (check-cards 'count cards)
  (length cards))

;; top-of(zone): the top card. Raises empty-zone if there is none.
(define (top-of st z)
  (define cs (cards-in st z))
  (when (null? cs)
    (raise-card-game-error exn:card-game:empty-zone 'top-of "~a is empty" (zone-ref->string z)))
  (first cs))

;; cards where pred: the cards for which pred is true, in their original order
(define (where cards pred)
  (check-cards 'where cards)
  (unless (procedure? pred) (raise-argument-error 'where "procedure?" pred))
  (filter pred cards))

;; values-of(attribute, cards): the distinct values, in order of first appearance
(define (values-of attr cards)
  (check-cards 'values-of cards)
  (remove-duplicates (for/list ([c (in-list cards)]) (card-ref c attr))))

;; group-by(attribute, cards): a list of groups (lists of cards), one per value,
;; in order of first appearance; each group keeps the cards' original order.
(define (group-by attr cards)
  (check-cards 'group-by cards)
  (for/list ([v (in-list (values-of attr cards))])
    (filter (λ (c) (equal? (card-ref c attr) v)) cards)))
