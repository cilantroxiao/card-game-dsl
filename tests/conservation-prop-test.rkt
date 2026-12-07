#lang racket
;; Property-based tests (rackcheck) for move.
;;
;; Each test case picks a deck (standard52, uno, or a small synthetic deck), a
;; game (Go Fish-shaped, Uno-shaped, or free-for-all), a player count within
;; the game's bounds, and up to 150 random steps. harness.rkt turns each step
;; into a move against the current state: about 80% valid moves of a random
;; subset of a non-empty zone, about 20% moves that must be rejected (empty
;; source, card not in source, rule not allowed or zone to itself, card listed
;; twice, forged card).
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

(define config (make-config #:tests 200))

(define (scenario-property checks)
  (property ([deck-n gen:natural]
             [synth gen:synth]
             [game-n gen:natural]
             [players-n gen:natural]
             [steps gen:steps])
    (scenario-passes? (make-scenario deck-n synth game-n players-n) steps checks)))

(define (check-scenario-property checks)
  (set-box! last-failure #f)
  (with-handlers ([exn:test? (λ (e)
                               (eprintf "\nLast failing scenario:\n  ~a\n" (unbox last-failure))
                               (raise e))])
    (check-property config (scenario-property checks))))

(test-case "P1/P2 conservation: after any sequence of moves, every card is in exactly one zone and the multiset of cards is unchanged"
  (check-scenario-property '(conservation)))

(test-case "P3 invalid moves raise the right error, and valid moves never raise"
  (check-scenario-property '(errors)))

(test-case "P4 a valid move only changes its two zones, putting the cards on top in order"
  (check-scenario-property '(locality)))

;; Guard against the properties passing vacuously: make sure the step
;; interpreter really produces every kind of move.
(test-case "the generator exercises every kind of move"
  (define tally (make-hash))
  (for ([seed (in-range 60)])
    (define-values (deck-n synth game-n players-n steps) (random-inputs seed))
    (run-scenario (make-scenario deck-n synth game-n players-n) steps '() #:tally tally))
  (for ([k (in-list '(valid empty-zone card-not-in-zone move-not-allowed
                      duplicate-card forged-card))])
    (check-true (> (hash-ref tally k 0) 0) (format "no ~a moves were generated" k))))
