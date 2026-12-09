#lang racket
;; Turn order: whose turn it is, who goes next, skipping and reversing.
;;
;; The state keeps the seating order, the current player, a direction and a
;; count of pending skips. skip-next and reverse-order only change those; the
;; current player changes only at end-turn, which the game loop calls after
;; each turn.
;;
;; reverse-order only flips the direction. With 2 players that doesn't change
;; who goes next; a game that wants Uno's "reverse acts as skip" rule calls
;; skip-next itself.

(require "game.rkt" "state.rkt")

(provide current-player
         others
         next-player
         skip-next
         reverse-order
         end-turn
         turn-order
         play-direction
         turn-number
         turn-limit-reached?)

(define (check-state who st)
  (unless (game-state? st) (raise-argument-error who "game-state?" st)))

(define (player-at st idx)
  (findf (λ (p) (= (player-index p) idx)) (game-state-players st)))

;; index of the player k seats from the current one, in the current direction
(define (seat-from-current st k)
  (define order (game-state-order st))
  (define pos (index-of order (game-state-current st)))
  (list-ref order (modulo (+ pos (* k (game-state-direction st))) (length order))))

;; `my` in the spec
(define (current-player st)
  (check-state 'current-player st)
  (player-at st (game-state-current st)))

;; Everyone except the current player, in play order starting from the seat
;; after the current one (pending skips don't change this list).
(define (others st)
  (check-state 'others st)
  (for/list ([k (in-range 1 (length (game-state-order st)))])
    (player-at st (seat-from-current st k))))

;; Who end-turn will hand the turn to, counting pending skips. With one player,
;; or with as many skips as other players, that can be the current player.
(define (next-player st)
  (check-state 'next-player st)
  (player-at st (seat-from-current st (add1 (game-state-skips st)))))

;; The next player loses their turn. Each call skips one more player.
(define (skip-next st)
  (check-state 'skip-next st)
  (struct-copy game-state st [skips (add1 (game-state-skips st))]))

;; Flip the direction of play.
(define (reverse-order st)
  (check-state 'reverse-order st)
  (struct-copy game-state st [direction (- (game-state-direction st))]))

;; Hand the turn to next-player, clear pending skips, count the turn.
(define (end-turn st)
  (check-state 'end-turn st)
  (struct-copy game-state st
               [current (player-index (next-player st))]
               [skips 0]
               [turn (add1 (game-state-turn st))]))

;; All players in seating order (not rotated to the current player).
(define (turn-order st)
  (check-state 'turn-order st)
  (map (λ (i) (player-at st i)) (game-state-order st)))

;; 'forward or 'reversed
(define (play-direction st)
  (check-state 'play-direction st)
  (if (= 1 (game-state-direction st)) 'forward 'reversed))

;; Number of turns completed.
(define (turn-number st)
  (check-state 'turn-number st)
  (game-state-turn st))

(define (turn-limit-reached? st)
  (check-state 'turn-limit-reached? st)
  (>= (game-state-turn st) (game-def-turn-limit (game-state-def st))))
