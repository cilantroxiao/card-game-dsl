#lang racket
;; Example tests for turn order.

(require rackunit "../runtime/main.rkt" "harness.rkt")

(define (start n) (new-game (turns-game) n))
(define (ids ps) (map player-index ps))
(define (cur st) (player-index (current-player st)))
(define (nxt st) (player-index (next-player st)))
(define (after st . ops) (for/fold ([s st]) ([op (in-list ops)]) (op s)))

(test-case "a new game starts with player 0, going forward"
  (define st (start 3))
  (check-equal? (cur st) 0)
  (check-equal? (nxt st) 1)
  (check-equal? (ids (others st)) '(1 2))
  (check-equal? (ids (turn-order st)) '(0 1 2))
  (check-equal? (play-direction st) 'forward)
  (check-equal? (turn-number st) 0))

(test-case "end-turn goes around the table and wraps"
  (define st (start 3))
  (define st1 (end-turn st))
  (check-equal? (cur st1) 1)
  (check-equal? (turn-number st1) 1)
  (check-equal? (ids (others st1)) '(2 0))
  (define st3 (after st end-turn end-turn end-turn))
  (check-equal? (cur st3) 0)
  (check-equal? (turn-number st3) 3))

(test-case "others never includes the current player"
  (for ([k (in-range 5)])
    (define st (for/fold ([s (start 4)]) ([_ (in-range k)]) (end-turn s)))
    (check-false (memv (cur st) (ids (others st))))
    (check-equal? (length (others st)) 3)))

(test-case "reverse with 3 players changes who goes next"
  (define st (reverse-order (start 3)))
  (check-equal? (cur st) 0)                       ; the current player doesn't change
  (check-equal? (nxt st) 2)
  (check-equal? (ids (others st)) '(2 1))
  (check-equal? (play-direction st) 'reversed)
  (check-equal? (cur (end-turn st)) 2)
  (check-equal? (cur (after st end-turn end-turn)) 1))

(test-case "reversing twice restores the original order"
  (define st (after (start 3) reverse-order reverse-order))
  (check-equal? (nxt st) 1)
  (check-equal? (ids (others st)) '(1 2))
  (check-equal? (play-direction st) 'forward))

(test-case "reverse with 2 players flips the direction but the other player still goes next"
  (define st (reverse-order (start 2)))
  (check-equal? (play-direction st) 'reversed)
  (check-equal? (nxt st) 1)
  (check-equal? (ids (others st)) '(1))
  (define st1 (end-turn st))
  (check-equal? (cur st1) 1)
  (check-equal? (nxt st1) 0)
  (check-equal? (play-direction (reverse-order st)) 'forward))

(test-case "skip when the current player is last in the order wraps around"
  (define st (after (start 3) end-turn end-turn))  ; player 2's turn
  (check-equal? (cur st) 2)
  (define skipped (skip-next st))
  (check-equal? (cur skipped) 2)                    ; still player 2's turn
  (check-equal? (nxt skipped) 1)                    ; player 0 is skipped
  (define st1 (end-turn skipped))
  (check-equal? (cur st1) 1)
  (check-equal? (nxt st1) 2)                        ; the skip is used up
  (check-equal? (turn-number st1) 3))

(test-case "skip at the end of the order with 4 players"
  (define st (after (start 4) end-turn end-turn end-turn))  ; player 3's turn
  (check-equal? (nxt (skip-next st)) 1))

(test-case "two skips with 3 players come back to the current player"
  (define st (after (start 3) skip-next skip-next))
  (check-equal? (nxt st) 0)
  (define st1 (end-turn st))
  (check-equal? (cur st1) 0)
  (check-equal? (turn-number st1) 1))

(test-case "skip with 2 players: the current player goes again"
  (define st (skip-next (start 2)))
  (check-equal? (nxt st) 0)
  (check-equal? (cur (end-turn st)) 0))

(test-case "skip and reverse together"
  ;; 4 players, player 0's turn: reversed, the next would be 3; skipping 3 gives 2
  (define st (after (start 4) reverse-order skip-next))
  (check-equal? (nxt st) 2)
  (check-equal? (cur (end-turn st)) 2))

(test-case "skip-next and reverse-order leave the old state alone"
  (define st (start 3))
  (skip-next st)
  (reverse-order st)
  (check-equal? (nxt st) 1)
  (check-equal? (play-direction st) 'forward))

(test-case "one player always goes next"
  (define st (start 1))
  (check-equal? (nxt st) 0)
  (check-equal? (others st) '())
  (check-equal? (cur (end-turn st)) 0))

(test-case "turn limit"
  (check-equal? (game-def-turn-limit (turns-game)) 50)
  (define st (new-game (turns-game 3) 2))
  (check-false (turn-limit-reached? st))
  (check-false (turn-limit-reached? (after st end-turn end-turn)))
  (check-true (turn-limit-reached? (after st end-turn end-turn end-turn)))
  (check-exn exn:card-game:definition? (λ () (turns-game 0))))
