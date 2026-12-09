#lang racket
;; The game loop.
;;
;; (run-game def n-players setup turn end? winner #:seed #:names)
;;   setup:  state -> state, run once on the new game
;;   turn:   state -> state, one turn for (current-player st). It should not
;;           call end-turn; the loop does that after each turn.
;;   end?:   state -> boolean, checked before every turn (including right
;;           after setup)
;;   winner: state -> list of players (several for a shared win)
;;
;; First it runs check-game, so a game with static errors never starts.
;; The loop stops when end? is true or the turn limit is reached, whichever
;; comes first. With #:seed, shuffles and default random choices are
;; repeatable. #:choosers gives each player a chooser (see choose.rkt).

(require "deck-type.rkt" "game.rkt" "state.rkt" "turns.rkt" "check.rkt")

(provide (struct-out game-result) run-game)

;; state:   the final state
;; winners: list of players
;; reason:  'end-condition or 'turn-limit
;; turns:   number of turns played
(struct game-result (state winners reason turns) #:transparent)

(define (run-game def n-players setup turn end? winner
                  #:seed [seed #f] #:names [names #f] #:choosers [choosers #f])
  (define (play)
    (let loop ([st (expect-state 'setup
                                 (setup (new-game def n-players names #:choosers choosers)))])
      (cond
        [(end? st) (finish st 'end-condition)]
        [(turn-limit-reached? st) (finish st 'turn-limit)]
        [else (loop (end-turn (expect-state 'turn (turn st))))])))
  (define (finish st reason)
    (define ws (winner st))
    (unless (and (list? ws) (andmap player? ws))
      (raise-result-error 'winner "(listof player?)" ws))
    (game-result st ws reason (turn-number st)))
  (check-game def)
  ;; While the game runs, card-ref only allows the attributes #:uses declares.
  (parameterize ([current-declared-attributes
                  (let ([u (game-def-uses def)])
                    (and u (cons (game-def-name def) (map car (uses-attributes u)))))])
    (if seed
        (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
          (random-seed (modulo seed (expt 2 31)))
          (play))
        (play))))

(define (expect-state who v)
  (unless (game-state? v) (raise-result-error who "game-state?" v))
  v)
