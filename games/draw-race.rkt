#lang racket
;; Draw Race: the smallest complete game, as a first example of the language.
;; Two players take turns drawing one card until the deck is empty. Whoever
;; holds the most hearts wins (a tie is a shared win).
;;
;;   racket play.rkt draw-race

(require "../runtime/main.rkt")
(provide draw-race)

(define-game draw-race
  (players 2 2)
  (deck standard52)
  (zones [deck hidden shared]
         [hand owner per-player])
  (allowed-moves [deck -> hand])
  (turn-limit 52)
  (setup (st) (shuffle st (zone st 'deck)))
  (turn (st) (draw st 1 (zone st 'deck) (current-player st)))
  (end-when (st) (null? (cards-in st (zone st 'deck))))
  (winner (st)
    (define (hearts p)
      (count (where (cards-in st (zone st 'hand p))
                    (λ (c) (equal? (card-ref c 'suit) 'hearts)))))
    (define most (apply max (map hearts (game-state-players st))))
    (filter (λ (p) (= (hearts p) most)) (game-state-players st))))
