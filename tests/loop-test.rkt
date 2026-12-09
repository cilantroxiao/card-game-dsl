#lang racket
;; Example tests for run-game.

(require rackunit "../runtime/main.rkt")

;; A tiny game: deal 1 each, then each turn the current player draws a card.
;; It ends when someone has 5 cards; whoever has the most wins.
(define (draw-game #:limit [limit 50] #:vars [vars '()])
  (make-game-def 'draw-to-five standard52 2 4
                 (list (make-zone 'deck 'hidden 'shared)
                       (make-zone 'hand 'owner 'per-player))
                 '((deck . hand))
                 #:turn-limit limit
                 #:vars vars))

(define (deck-of st) (zone st 'deck))
(define (hand-size st p) (count (cards-in st (zone st 'hand p))))
(define (sizes st) (map (λ (p) (hand-size st p)) (game-state-players st)))
(define (setup st) (deal (shuffle st (deck-of st)) 1 (deck-of st) 'hand))
(define (draw-one st) (draw st 1 (deck-of st) (current-player st)))
(define (someone-has-five? st) (for/or ([p (in-list (game-state-players st))]) (>= (hand-size st p) 5)))
(define (never st) #f)
(define (most-cards st)
  (define best (apply max (sizes st)))
  (filter (λ (p) (= (hand-size st p) best)) (game-state-players st)))
(define (winner-ids r) (map player-index (game-result-winners r)))

(test-case "the game stops when the end condition holds"
  (define r (run-game (draw-game) 3 setup draw-one someone-has-five? most-cards #:seed 1))
  ;; players 0, 1, 2, 0, 1, 2, 0, 1, 2, 0: player 0 reaches 5 on turn 10
  (check-equal? (game-result-reason r) 'end-condition)
  (check-equal? (game-result-turns r) 10)
  (check-equal? (sizes (game-result-state r)) '(5 4 4))
  (check-equal? (winner-ids r) '(0))
  (check-equal? (length (all-cards (game-result-state r))) 52))

(test-case "the game stops at the turn limit, and ties are shared wins"
  (define r (run-game (draw-game #:limit 6) 3 setup draw-one someone-has-five? most-cards #:seed 1))
  (check-equal? (game-result-reason r) 'turn-limit)
  (check-equal? (game-result-turns r) 6)
  (check-equal? (sizes (game-result-state r)) '(3 3 3))
  (check-equal? (winner-ids r) '(0 1 2)))

(test-case "a game that never ends stops at the default limit of 50"
  (define r (run-game (draw-game) 2 values values never most-cards))
  (check-equal? (game-result-reason r) 'turn-limit)
  (check-equal? (game-result-turns r) 50))

(test-case "the end condition is checked right after setup"
  (define r (run-game (draw-game) 2 setup draw-one (λ (st) #t) most-cards))
  (check-equal? (game-result-reason r) 'end-condition)
  (check-equal? (game-result-turns r) 0))

(test-case "the same seed gives the same game"
  ;; 5 turns, so plenty of cards stay in the deck to compare
  (define (play seed)
    (cards-in (game-result-state (run-game (draw-game #:limit 5) 2 setup draw-one never most-cards
                                           #:seed seed))
              (zone-ref 'deck #f)))
  (check-equal? (play 42) (play 42))
  (check-not-equal? (play 42) (play 43)))

(test-case "turns can use game variables"
  (define (count-turn st) (set-var (draw-one st) 'turns-taken (add1 (get-var st 'turns-taken))))
  (define r (run-game (draw-game #:limit 7 #:vars '((turns-taken . 0)))
                      2 setup count-turn never most-cards))
  (check-equal? (get-var (game-result-state r) 'turns-taken) 7))

(test-case "turns can skip and reverse"
  ;; each turn records who played, then changes the order
  (define (logging-game) (draw-game #:limit 6 #:vars '((log . ()))))
  (define ((log-then change) st)
    (change (set-var st 'log (append (get-var st 'log) (list (player-index (current-player st)))))))
  (define (played change)
    (get-var (game-result-state (run-game (logging-game) 3 values (log-then change) never most-cards))
             'log))
  (check-equal? (played values) '(0 1 2 0 1 2))
  (check-equal? (played skip-next) '(0 2 1 0 2 1))
  (check-equal? (played reverse-order) '(0 2 0 2 0 2)))

(test-case "setup, turn and winner must return the right things"
  (check-exn exn:fail:contract? (λ () (run-game (draw-game) 2 (λ (st) 'oops) draw-one never most-cards)))
  (check-exn exn:fail:contract? (λ () (run-game (draw-game) 2 setup (λ (st) 'oops) never most-cards)))
  (check-exn exn:fail:contract? (λ () (run-game (draw-game) 2 setup draw-one (λ (st) #t) (λ (st) 'nobody)))))
