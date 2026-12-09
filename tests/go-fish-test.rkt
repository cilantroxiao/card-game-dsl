#lang racket
;; Go Fish rules, one turn at a time, with scripted choosers and hands set up
;; card by card.

(require rackunit "../runtime/main.rkt" "../games/go-fish.rkt")

;; Card ids in the unshuffled standard52 deck: hearts 0-12, diamonds 13-25,
;; clubs 26-38, spades 39-51, each suit in rank order 2 ... A.
(define ranks '(2 3 4 5 6 7 8 9 10 J Q K A))
(define suits '(hearts diamonds clubs spades))
(define (id rank suit) (+ (* 13 (index-of suits suit)) (index-of ranks rank)))

;; A game where player i holds exactly hands[i] (card ids, top first) and it's
;; player 0's turn. With #:deck-top, those cards go on top of the deck first.
;; With #:empty-deck, the rest of the deck goes into the last player's pairs.
(define (start-with hands #:scripts scripts #:deck-top [deck-top '()] #:empty-deck [empty-deck? #f])
  (define n (length hands))
  (define st0 (new-game go-fish n (take '("Ana" "Bo" "Cy") n)
                        #:choosers (map scripted-chooser scripts)))
  (define deck (zone st0 'deck))
  (define all (cards-in st0 deck))
  (define (card-of i) (list-ref all i))
  (define dealt
    (for/fold ([s st0]) ([ids (in-list hands)] [i (in-naturals)])
      (move s (map card-of ids) deck (zone s 'hand i))))
  (define topped (move dealt (map card-of deck-top) deck deck))
  (if empty-deck?
      (let* ([last-hand (zone topped 'hand (sub1 n))]
             [rest (cards-in topped deck)]
             [s (move topped rest deck last-hand)])
        (move s rest last-hand (zone s 'pairs (sub1 n))))
      topped))

(define (hand-ids st i) (map card-id (cards-in st (zone st 'hand i))))
(define (pair-ids st i) (sort (map card-id (cards-in st (zone st 'pairs i))) <))
(define (deck-size st) (length (cards-in st (zone st 'deck))))

;; Run one turn, collecting the log as (message . to-player-index-or-#f).
(define (play-turn st)
  (define messages '())
  (define after
    (parameterize ([current-go-fish-log
                    (λ (msg to) (set! messages (cons (cons msg (and to (player-index to))) messages)))])
      (go-fish-turn st)))
  (values after (reverse messages)))

(define (logged? messages rx [to #f])
  (for/or ([m (in-list messages)])
    (and (regexp-match? rx (car m)) (equal? (cdr m) to))))

;; ---------------------------------------------------------------------------
;; pairs-in

(test-case "pairs-in takes whole pairs of each rank"
  (define st (new-game go-fish 2))
  (define all (cards-in st (zone st 'deck)))
  (define (cards . ids) (map (λ (i) (list-ref all i)) ids))
  (define (ids cs) (sort (map card-id cs) <))
  (define sevens (cards (id 7 'hearts) (id 7 'diamonds) (id 7 'clubs) (id 7 'spades)))
  (check-equal? (pairs-in (cards (id 7 'hearts) (id 9 'hearts))) '())
  (check-equal? (length (pairs-in (take sevens 2))) 2)
  (check-equal? (length (pairs-in (take sevens 3))) 2)   ; one 7 stays in hand
  (check-equal? (length (pairs-in sevens)) 4)
  (check-equal? (ids (pairs-in (append (take sevens 3) (cards (id 9 'hearts) (id 9 'spades) (id 2 'clubs)))))
                (sort (list (id 7 'hearts) (id 7 'diamonds) (id 9 'hearts) (id 9 'spades)) <)))

;; ---------------------------------------------------------------------------
;; Asking and going again

(test-case "a successful ask lets the player go again, until an ask fails"
  ;; Ana: 7♥ 9♥ K♥   Bo: 7♦ 7♣ 2♠   Cy: 9♦ 3♥   deck top: 2♥
  (define st (start-with (list (list (id 7 'hearts) (id 9 'hearts) (id 'K 'hearts))
                               (list (id 7 'diamonds) (id 7 'clubs) (id 2 'spades))
                               (list (id 9 'diamonds) (id 3 'hearts)))
                         ;; Bo has 7s; Cy has a 9; Bo has no K
                         #:scripts '((Bo 7 Cy 9 Bo K) () ())))
  (define-values (after log) (play-turn st))
  ;; three 7s make one pair (one 7 stays), the two 9s make another
  (check-equal? (pair-ids after 0)
                (sort (list (id 7 'diamonds) (id 7 'clubs) (id 9 'diamonds) (id 9 'hearts)) <))
  ;; the failed ask for K drew the 2♥ from the top of the deck
  (check-equal? (hand-ids after 0) (list (id 2 'hearts) (id 7 'hearts) (id 'K 'hearts)))
  (check-equal? (hand-ids after 1) (list (id 2 'spades)))
  (check-equal? (hand-ids after 2) (list (id 3 'hearts)))
  (check-equal? (deck-size after) (sub1 (deck-size st)))
  (check-true (logged? log #rx"Ana asks Bo for 7s"))
  (check-true (logged? log #rx"Bo hands over 7 diamonds, 7 clubs"))
  (check-true (logged? log #rx"Ana asks Cy for 9s"))
  (check-true (logged? log #rx"Ana asks Bo for Ks"))
  (check-true (logged? log #rx"Go fish!"))
  ;; only Ana is told which card she drew
  (check-true (logged? log #rx"Ana drew the 2 hearts" 0))
  (check-false (logged? log #rx"2 hearts" #f)))

(test-case "drawing the rank you asked for doesn't let you go again"
  ;; Ana: 7♥ 9♥   Bo: 2♠   Cy: 3♥   deck top: 7♦
  (define st (start-with (list (list (id 7 'hearts) (id 9 'hearts))
                               (list (id 2 'spades))
                               (list (id 3 'hearts)))
                         #:deck-top (list (id 7 'diamonds))
                         ;; one ask only: a second one would run out of script
                         #:scripts '((Bo 7) () ())))
  (define-values (after log) (play-turn st))
  (check-equal? (pair-ids after 0) (sort (list (id 7 'hearts) (id 7 'diamonds)) <))
  (check-equal? (hand-ids after 0) (list (id 9 'hearts))))

;; ---------------------------------------------------------------------------
;; Empty deck and empty hands

(test-case "a failed ask with an empty deck draws nothing and ends the turn"
  ;; Ana: 7♥ 9♥   Bo: 2♠   Cy: 3♥ (and everything else in Cy's pairs)
  (define st (start-with (list (list (id 7 'hearts) (id 9 'hearts))
                               (list (id 2 'spades))
                               (list (id 3 'hearts)))
                         #:empty-deck #t
                         #:scripts '((Bo 7) () ())))
  (check-equal? (deck-size st) 0)
  (define-values (after log) (play-turn st))
  (for ([i (in-range 3)])
    (check-equal? (hand-ids after i) (hand-ids st i)))
  (check-equal? (pair-ids after 0) '())
  (check-true (logged? log #rx"deck is empty"))
  (check-false (logged? log #rx"Go fish")))

(test-case "a player with an empty hand and an empty deck passes"
  ;; Ana's chooser has no answers: asking her anything would raise
  (define st (start-with (list '() (list (id 7 'hearts)) (list (id 3 'hearts)))
                         #:empty-deck #t
                         #:scripts '(() () ())))
  (define-values (after log) (play-turn st))
  (check-equal? (hand-ids after 0) '())
  (check-equal? (hand-ids after 1) (list (id 7 'hearts)))
  (check-true (logged? log #rx"Ana has no cards and the deck is empty, so Ana passes")))

(test-case "a player with an empty hand draws one and then plays the turn normally"
  ;; Ana: nothing   Bo: 7♦ 2♠   Cy: 3♥   deck top: 7♥
  ;; Ana draws the 7♥, asks Bo for 7s, gets the 7♦ and puts down the pair.
  (define st (start-with (list '()
                               (list (id 7 'diamonds) (id 2 'spades))
                               (list (id 3 'hearts)))
                         #:deck-top (list (id 7 'hearts))
                         #:scripts '((Bo 7) () ())))
  (define-values (after log) (play-turn st))
  (check-equal? (pair-ids after 0) (sort (list (id 7 'hearts) (id 7 'diamonds)) <))
  (check-equal? (hand-ids after 0) '())
  (check-equal? (hand-ids after 1) (list (id 2 'spades)))
  (check-equal? (deck-size after) (sub1 (deck-size st)))
  (check-true (logged? log #rx"Ana has no cards, so Ana draws one"))
  (check-true (logged? log #rx"Ana drew the 7 hearts" 0)))

;; ---------------------------------------------------------------------------
;; Who can be asked

;; A chooser that keeps a list of every set of options it was offered.
(define (recording inner offered)
  (λ (v options)
    (set-box! offered (append (unbox offered) (list options)))
    (inner v options)))

(test-case "players with empty hands are never offered as targets"
  ;; Ana: 7♥ 9♥   Bo: nothing   Cy: 9♦ 3♥   deck top: 2♥
  ;; Ana asks Cy for 9s (gets the 9♦, pairs 9s), then Cy for 7s (none, draws)
  (define offered (box '()))
  (define st0 (start-with (list (list (id 7 'hearts) (id 9 'hearts))
                                '()
                                (list (id 9 'diamonds) (id 3 'hearts)))
                          #:scripts '(() () ())))
  (define st (set-chooser st0 0 (recording (scripted-chooser '(Cy 9 Cy 7)) offered)))
  (define-values (after log) (play-turn st))
  (define target-offers (filter (λ (os) (andmap player? os)) (unbox offered)))
  (check-equal? (length target-offers) 2)
  (for ([os (in-list target-offers)])
    (check-equal? (map player-name os) '("Cy")))
  (check-equal? (pair-ids after 0) (sort (list (id 9 'hearts) (id 9 'diamonds)) <))
  (check-equal? (hand-ids after 0) (list (id 2 'hearts) (id 7 'hearts))))

(test-case "when no other player has cards, the player draws one and the turn ends"
  ;; Ana: 7♥ 9♥   Bo and Cy: nothing   deck top: 7♦
  ;; No choices at all: the script is empty. The drawn 7♦ pairs with the 7♥.
  (define st (start-with (list (list (id 7 'hearts) (id 9 'hearts)) '() '())
                         #:deck-top (list (id 7 'diamonds))
                         #:scripts '(() () ())))
  (define-values (after log) (play-turn st))
  (check-equal? (pair-ids after 0) (sort (list (id 7 'hearts) (id 7 'diamonds)) <))
  (check-equal? (hand-ids after 0) (list (id 9 'hearts)))
  (check-equal? (deck-size after) (sub1 (deck-size st)))
  (check-true (logged? log #rx"Nobody else has cards, so Ana draws one")))

(test-case "when no other player has cards and the deck is empty, the player passes"
  ;; Ana: 7♥ 9♥   Bo and Cy: nothing (the rest of the deck is in Cy's pairs)
  (define st (start-with (list (list (id 7 'hearts) (id 9 'hearts)) '() '())
                         #:empty-deck #t
                         #:scripts '(() () ())))
  (define-values (after log) (play-turn st))
  (check-equal? (hand-ids after 0) (hand-ids st 0))
  (check-equal? (pair-ids after 0) '())
  (check-true (logged? log #rx"Nobody else has cards and the deck is empty, so Ana passes")))

(test-case "a player whose hand empties mid-turn stops asking"
  ;; Ana: 7♥   Bo: 7♦ 2♠   Cy: 3♥
  (define st (start-with (list (list (id 7 'hearts))
                               (list (id 7 'diamonds) (id 2 'spades))
                               (list (id 3 'hearts)))
                         #:scripts '((Bo 7) () ())))
  (define-values (after log) (play-turn st))
  (check-equal? (hand-ids after 0) '())
  (check-equal? (pair-ids after 0) (sort (list (id 7 'hearts) (id 7 'diamonds)) <))
  (check-equal? (hand-ids after 1) (list (id 2 'spades))))

;; ---------------------------------------------------------------------------
;; End condition and winners

(test-case "the game is over when the deck and every hand are empty"
  (check-false (go-fish-over? (go-fish-setup (new-game go-fish 3))))
  (define st (start-with (list '() '() '()) #:empty-deck #t #:scripts '(() () ())))
  (check-true (go-fish-over? st))
  (define st2 (start-with (list '() (list (id 3 'hearts)) '()) #:empty-deck #t #:scripts '(() () ())))
  (check-false (go-fish-over? st2)))

(test-case "the winners have the most cards in pairs, and ties are shared"
  ;; Ana holds two 7s, Bo two 9s, Cy one card; lay-down moves a whole hand to pairs
  (define st (start-with (list (list (id 7 'hearts) (id 7 'diamonds))
                               (list (id 9 'hearts) (id 9 'diamonds))
                               (list (id 3 'hearts)))
                         #:scripts '(() () ())))
  (define (lay-down s i)
    (move s (cards-in s (zone s 'hand i)) (zone s 'hand i) (zone s 'pairs i)))
  (define tied (lay-down (lay-down st 0) 1))
  (check-equal? (map player-name (go-fish-winners tied)) '("Ana" "Bo"))
  (define ana-only (lay-down st 0))
  (check-equal? (map player-name (go-fish-winners ana-only)) '("Ana")))

(test-case "setup deals 7 to each player from a shuffled deck"
  (define st (go-fish-setup (new-game go-fish 4)))
  (for ([i (in-range 4)])
    (check-equal? (length (hand-ids st i)) 7))
  (check-equal? (deck-size st) (- 52 28)))
