#lang racket
;; 1,000 seeded Go Fish games between random bots.
;;
;; Game k has 2 + (k mod 5) players (so 2 to 6), shuffles with seed k, and
;; gives player i (random-chooser (+ (* 10 k) i)). Every game must:
;;   - finish without raising
;;   - stop by the end condition or at the turn limit, within the limit
;;   - keep all 52 cards: each card exactly once, the same multiset as a deck
;;   - only have whole pairs in pairs zones (each rank an even number of times)
;;   - if it stopped by the end condition, have the deck and every hand empty
;;   - name as winners exactly the players with the most cards in pairs
;; A failing game is reported with its seed, so it can be replayed:
;;   (play-go-fish n #:seed k #:choosers (bots k n))

(require rackunit "../runtime/main.rkt" "../games/go-fish.rkt" (only-in "harness.rkt" attr-multiset))

(define full-deck (attr-multiset (build-deck standard52)))

(define (bots k n)
  (for/list ([i (in-range n)]) (random-chooser (+ (* 10 k) i))))

(define (players-for k) (+ 2 (modulo k 5)))

;; -> (values failure-string-or-#f result-or-#f)
(define (check-bot-game k)
  (define n (players-for k))
  (define r (with-handlers ([exn:fail? values])
              (play-go-fish n #:seed k #:choosers (bots k n))))
  (define (fail fmt . args)
    (values (format "game ~a (~a players): ~a" k n (apply format fmt args)) #f))
  (cond
    [(exn? r) (fail "raised: ~a" (exn-message r))]
    [else
     (let* ([st (game-result-state r)]
            [players (game-state-players st)]
            [turns (game-result-turns r)]
            [reason (game-result-reason r)]
            [limit (game-def-turn-limit go-fish)]
            [cards (all-cards st)]
            [hand (λ (p) (cards-in st (zone st 'hand p)))]
            [pairs (λ (p) (cards-in st (zone st 'pairs p)))]
            [most (apply max (map (λ (p) (length (pairs p))) players))])
       (cond
         [(not (memq reason '(end-condition turn-limit))) (fail "unknown reason ~e" reason)]
         [(> turns limit) (fail "played ~a turns, past the limit of ~a" turns limit)]
         [(and (eq? reason 'turn-limit) (not (= turns limit)))
          (fail "stopped for the turn limit after ~a turns" turns)]
         [(not (equal? (sort (map card-id cards) <) (range 52)))
          (fail "cards are not each present exactly once")]
         [(not (equal? (attr-multiset cards) full-deck))
          (fail "the multiset of cards changed")]
         [(for/or ([p (in-list players)])
            (for/or ([g (in-list (group-by 'rank (pairs p)))]) (odd? (length g))))
          (fail "a pairs zone holds an odd number of some rank")]
         [(and (eq? reason 'end-condition)
               (or (pair? (cards-in st (zone st 'deck)))
                   (ormap (λ (p) (pair? (hand p))) players)))
          (fail "stopped for the end condition, but it doesn't hold")]
         [(not (equal? (game-result-winners r)
                       (filter (λ (p) (= (length (pairs p)) most)) players)))
          (fail "wrong winners")]
         [else (values #f r)]))]))

(test-case "1,000 random-bot games all end, keep every card, and don't crash"
  (define reasons (make-hash))
  (define failures
    (for/fold ([fs '()] #:result (reverse fs))
              ([k (in-range 1000)])
      (define-values (f r) (check-bot-game k))
      (when r (hash-update! reasons (game-result-reason r) add1 0))
      (if f (cons f fs) fs)))
  (printf "go-fish bots: ~a games ended by the end condition, ~a at the turn limit\n"
          (hash-ref reasons 'end-condition 0) (hash-ref reasons 'turn-limit 0))
  (check-equal? failures '()))

(test-case "the same seed plays the same game"
  (for ([k (in-range 5)])
    (define n (players-for k))
    (define (final) (game-result-state (play-go-fish n #:seed k #:choosers (bots k n))))
    (define a (final))
    (define b (final))
    (for ([r (in-list (zone-refs a))])
      (check-equal? (cards-in a r) (cards-in b r)))))
