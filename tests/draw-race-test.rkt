#lang racket
;; Draw Race: whole games, and the winner rule on a hand-made table.

(require rackunit "../runtime/main.rkt" "../games/draw-race.rkt")

(define (hand st p) (cards-in st (zone st 'hand p)))

(define (hearts st p)
  (length (filter (λ (c) (eq? (card-ref c 'suit) 'hearts)) (hand st p))))

(for ([seed (in-range 20)])
  (test-case (format "draw race, seed ~a: 52 turns, every card in a hand, right winner" seed)
    (define r (play-game draw-race 2 #:seed seed))
    (define st (game-result-state r))
    (define ps (game-state-players st))
    (check-equal? (game-result-reason r) 'end-condition)
    (check-equal? (game-result-turns r) 52)
    (check-equal? (cards-in st (zone st 'deck)) '())
    (check-equal? (map (λ (p) (length (hand st p))) ps) '(26 26))
    (check-equal? (sort (map card-id (append-map (λ (p) (hand st p)) ps)) <) (range 52))
    ;; 13 hearts split between 2 players can't tie, so there's one winner
    (define most (apply max (map (λ (p) (hearts st p)) ps)))
    (check-equal? (game-result-winners r) (filter (λ (p) (= (hearts st p) most)) ps))
    (check-equal? (length (game-result-winners r)) 1)))

(test-case "draw race: equal hearts is a shared win"
  (define st0 (new-game (game-definition draw-race) 2))
  (define deck (zone st0 'deck))
  (define-values (p0 p1) (apply values (game-state-players st0)))
  (define hs (filter (λ (c) (eq? (card-ref c 'suit) 'hearts)) (cards-in st0 deck)))
  (define st (move (move st0 (first hs) deck (zone st0 'hand p0))
                   (second hs) deck (zone st0 'hand p1)))
  (check-equal? ((game-winner draw-race) st) (list p0 p1)))
