#lang racket
;; Property-based tests (rackcheck).
;;
;; Scenario properties: each test case picks a deck (standard52, uno, or a small
;; synthetic deck), a game (Go Fish-shaped, Uno-shaped, or free-for-all), a
;; player count within the game's bounds, and up to 150 random steps.
;; harness.rkt turns each step into an action against the current state:
;;   - plain moves (valid, and ones that must be rejected: empty source, card
;;     not in source, no such rule, card listed twice, forged card)
;;   - moving a zone to itself (reorder)
;;   - built-ins: shuffle, deal and draw (sometimes asking for more cards than
;;     there are), moves of cards chosen with where, group-by and top-of,
;;     top-of an empty zone
;;   - turn changes: skip-next, reverse-order, end-turn
;;   - choose: a random player chooses a card (face-down if hidden to them),
;;     which is then moved; choose with no options
;;
;; On failure, rackcheck prints the shrunk inputs and this file prints the
;; failing step. To replay by hand:
;;   (run-scenario (make-scenario deck-n synth game-n players-n) steps
;;                 '(conservation locality errors))

(require rackunit rackcheck "harness.rkt")

(define gen:step (gen:tuple gen:natural gen:natural gen:natural gen:natural))
(define gen:steps (gen:list gen:step #:max-length 150))
(define gen:synth (gen:tuple (gen:integer-in 1 3)
                             (gen:integer-in 1 4) (gen:integer-in 1 4) (gen:integer-in 1 4)
                             (gen:integer-in 1 3)))
(define gen:turn-ops (gen:list (gen:integer-in 0 2) #:max-length 60))

(define (check-passes config prop)
  (set-box! last-failure #f)
  (with-handlers ([exn:test? (λ (e)
                               (eprintf "\nLast failing case:\n  ~a\n" (unbox last-failure))
                               (raise e))])
    (check-property config prop)))

(define (scenario-property checks)
  (property ([deck-n gen:natural]
             [synth gen:synth]
             [game-n gen:natural]
             [players-n gen:natural]
             [steps gen:steps])
    (scenario-passes? (make-scenario deck-n synth game-n players-n) steps checks)))

;; ---------------------------------------------------------------------------
;; Moves and built-ins

(test-case "P1/P2 conservation: after any sequence of moves and built-in calls, every card is in exactly one zone and the multiset of cards is unchanged"
  (check-passes (make-config #:tests 200) (scenario-property '(conservation))))

(test-case "P3 actions that must fail raise the right error, and the rest never raise"
  (check-passes (make-config #:tests 200) (scenario-property '(errors))))

(test-case "P4 each action changes only what it should (moves: two zones, cards on top in order; shuffle: same cards; deal: n each from the top; turn changes: no zones)"
  (check-passes (make-config #:tests 200) (scenario-property '(locality))))

(test-case "views: after any sequence of actions, every player sees exactly the zones they may see, and only the size of the rest"
  (check-passes (make-config #:tests 100) (scenario-property '(views))))

;; ---------------------------------------------------------------------------
;; Turns and the game loop

(test-case "turn order matches a direct model for 1-8 players and any sequence of skip-next, reverse-order and end-turn"
  (check-passes (make-config #:tests 300)
                (property ([n (gen:integer-in 1 8)]
                           [ops gen:turn-ops])
                  (turn-model-passes? n ops))))

(test-case "run-game always stops by the turn limit, for the right reason, with every card still there"
  (check-passes (make-config #:tests 100)
                (property ([deck-n gen:natural]
                           [synth gen:synth]
                           [game-n gen:natural]
                           [players-n gen:natural]
                           [steps gen:steps]
                           [seed gen:natural])
                  (random-game-passes? (make-scenario deck-n synth game-n players-n) steps seed))))

;; ---------------------------------------------------------------------------

;; Guard against the properties passing vacuously: make sure the step
;; interpreter really produces every kind of action.
(test-case "the generator exercises every kind of action"
  (define tally (make-hash))
  (for ([seed (in-range 80)])
    (define-values (deck-n synth game-n players-n steps) (random-inputs seed))
    (run-scenario (make-scenario deck-n synth game-n players-n) steps '() #:tally tally))
  (for ([k (in-list '(valid empty-zone card-not-in-zone move-not-allowed duplicate-card
                      forged-card reorder shuffle deal deal-too-many draw draw-too-many
                      where-move group-move top-move top-of-empty
                      skip-next reverse-order end-turn chosen-move choose-none))])
    (check-true (> (hash-ref tally k 0) 0) (format "no ~a actions were generated" k))))
