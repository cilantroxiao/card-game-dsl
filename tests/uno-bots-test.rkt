#lang racket
;; 1,000 seeded Simplified Uno games between random bots.
;;
;; Game k has 2 + (k mod 9) players (so 2 to 10), shuffles with seed k, and
;; gives player i (random-chooser (+ (* 10 k) i)). Every game must:
;;   - finish without raising
;;   - stop by the end condition or at the turn limit, within the limit
;;   - keep all 108 cards: each card exactly once, the same multiset as a deck
;;   - have a real color (not black, not unset) as the current color
;;   - if it stopped by the end condition, have someone with an empty hand
;;   - name as winners exactly the players with the fewest cards in hand
;; A failing game is reported with its seed, so it can be replayed:
;;   (play-uno n #:seed k #:choosers (bots k n))

(require rackunit "../runtime/main.rkt" "../games/uno.rkt"
         (only-in "harness.rkt" attr-multiset))

(define full-deck (attr-multiset (build-deck uno-deck)))

(define (bots k n)
  (for/list ([i (in-range n)]) (random-chooser (+ (* 10 k) i))))

(define (players-for k) (+ 2 (modulo k 9)))

;; -> (values failure-string-or-#f result-or-#f)
(define (check-uno-game k)
  (define n (players-for k))
  (define r (with-handlers ([exn:fail? values])
              (play-uno n #:seed k #:choosers (bots k n))))
  (define (fail fmt . args)
    (values (format "game ~a (~a players): ~a" k n (apply format fmt args)) #f))
  (cond
    [(exn? r) (fail "raised: ~a" (exn-message r))]
    [else
     (let* ([st (game-result-state r)]
            [players (game-state-players st)]
            [turns (game-result-turns r)]
            [reason (game-result-reason r)]
            [limit (game-def-turn-limit uno-def)]
            [cards (all-cards st)]
            [held (λ (p) (length (cards-in st (zone st 'hand p))))]
            [fewest (apply min (map held players))])
       (cond
         [(not (memq reason '(end-condition turn-limit))) (fail "unknown reason ~e" reason)]
         [(> turns limit) (fail "played ~a turns, past the limit of ~a" turns limit)]
         [(and (eq? reason 'turn-limit) (not (= turns limit)))
          (fail "stopped for the turn limit after ~a turns" turns)]
         [(not (equal? (sort (map card-id cards) <) (range 108)))
          (fail "cards are not each present exactly once")]
         [(not (equal? (attr-multiset cards) full-deck))
          (fail "the multiset of cards changed")]
         [(not (memq (get-var st 'current_color) '(red yellow green blue)))
          (fail "the current color is ~e" (get-var st 'current_color))]
         [(and (eq? reason 'end-condition) (not (= fewest 0)))
          (fail "stopped for the end condition, but every hand has cards")]
         [(not (equal? (game-result-winners r)
                       (filter (λ (p) (= (held p) fewest)) players)))
          (fail "wrong winners")]
         [else (values #f r)]))]))

(test-case "1,000 random-bot Uno games all end, keep every card, and don't crash"
  (define reasons (make-hash))
  (define failures
    (for/fold ([fs '()] #:result (reverse fs))
              ([k (in-range 1000)])
      (define-values (f r) (check-uno-game k))
      (when r (hash-update! reasons (game-result-reason r) add1 0))
      (if f (cons f fs) fs)))
  (printf "uno bots: ~a games ended by the end condition, ~a at the turn limit\n"
          (hash-ref reasons 'end-condition 0) (hash-ref reasons 'turn-limit 0))
  ;; show at most 10 failures, so one bug doesn't print a thousand lines
  (check-equal? (length failures) 0
                (string-join (take failures (min 10 (length failures))) "\n")))

(test-case "the same seed plays the same Uno game"
  (for ([k (in-range 5)])
    (define n (players-for k))
    (define (final) (game-result-state (play-uno n #:seed k #:choosers (bots k n))))
    (define a (final))
    (define b (final))
    (for ([r (in-list (zone-refs a))])
      (check-equal? (cards-in a r) (cards-in b r)))
    (check-equal? (get-var a 'current_color) (get-var b 'current_color))))
