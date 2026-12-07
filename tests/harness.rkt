#lang racket
;; Test harness shared by the example tests and the property tests.
;;
;; - example game definitions (Go Fish-shaped, Uno-shaped, and a free-for-all
;;   where every zone-to-zone move is allowed)
;; - small synthetic deck types, for edge cases the real decks don't hit
;; - an interpreter that turns raw random numbers into moves against the
;;   current state, and checks the properties after each one
;;
;; Nothing here depends on rackcheck, so a failing case can be replayed from
;; the REPL:
;;   (run-scenario (make-scenario deck-n synth game-n players-n) steps
;;                 '(conservation locality errors))
;; returns #f if everything held, or a string describing the first failure.

(require "../runtime/main.rkt"
         ;; the raw card constructor, only for forging cards in tests
         (only-in "../runtime/deck-type.rkt" card))

(provide go-fish-game
         uno-game
         free-for-all-game
         synthetic-deck-type
         (struct-out scenario)
         make-scenario
         (struct-out action)
         step->action
         run-scenario
         scenario-passes?
         last-failure
         random-inputs
         attr-multiset)

;; ---------------------------------------------------------------------------
;; Example games (zones and movement rules taken from spec.md)

(define (go-fish-game dt)
  (make-game-def 'go-fish dt 2 6
                 (list (make-zone 'deck 'hidden 'shared)
                       (make-zone 'hand 'owner 'per-player)
                       (make-zone 'pairs 'public 'per-player))
                 '((deck . hand) (hand . hand) (hand . pairs))))

(define (uno-game dt)
  (make-game-def 'uno dt 2 10
                 (list (make-zone 'deck 'hidden 'shared)
                       (make-zone 'discard 'public 'shared)
                       (make-zone 'hand 'owner 'per-player))
                 '((deck . hand) (hand . discard) (discard . deck))))

(define (free-for-all-game dt)
  (define names '(deck table hand pile))
  (make-game-def 'free-for-all dt 1 4
                 (list (make-zone 'deck 'hidden 'shared)
                       (make-zone 'table 'public 'shared)
                       (make-zone 'hand 'owner 'per-player)
                       (make-zone 'pile 'public 'per-player))
                 (for*/list ([a (in-list names)] [b (in-list names)]) (cons a b))))

(define templates (list go-fish-game uno-game free-for-all-game))

;; k attributes a0.. with s1, s2, s3 values each (v0 ..), every combination
;; `mult` times, plus two extra copies of the first combination so identical
;; cards always exist. Smallest possible deck: 3 cards.
(define (synthetic-deck-type k s1 s2 s3 mult)
  (define attrs
    (for/list ([i (in-range (max 1 (min 3 k)))]
               [size (in-list (list s1 s2 s3))])
      (cons (string->symbol (format "a~a" i))
            (for/list ([j (in-range (max 1 size))])
              (string->symbol (format "v~a" j))))))
  (make-deck-type 'synthetic attrs
                  (list (times (max 1 mult) (product attrs))
                        (entry (for/list ([a (in-list attrs)]) (cons (car a) (cadr a))) 2))))

;; ---------------------------------------------------------------------------
;; Scenarios

;; state: the initial game-state
;; allowed: every (from . to) zone-ref pair that move should accept
;; disallowed: every (from . to) pair it should reject (same zone, or no rule)
(struct scenario (description state allowed disallowed))

;; deck-n, game-n, players-n: any naturals (taken modulo the choices)
;; synth: list of 5 numbers for synthetic-deck-type
(define (make-scenario deck-n synth game-n players-n)
  (define dt
    (case (modulo deck-n 3)
      [(0) standard52]
      [(1) uno]
      [else (apply synthetic-deck-type synth)]))
  (define def ((list-ref templates (modulo game-n (length templates))) dt))
  (define lo (game-def-min-players def))
  (define hi (game-def-max-players def))
  (define n (+ lo (modulo players-n (add1 (- hi lo)))))
  (define st (new-game def n))
  (define refs (zone-refs st))
  (define (ok? f t)
    (and (not (equal? f t)) (move-allowed? def (zone-ref-name f) (zone-ref-name t))))
  (scenario (format "~a deck (~a cards), ~a game, ~a players"
                    (deck-type-name dt) (deck-type-size dt) (game-def-name def) n)
            st
            (for*/list ([f (in-list refs)] [t (in-list refs)] #:when (ok? f t)) (cons f t))
            (for*/list ([f (in-list refs)] [t (in-list refs)] #:unless (ok? f t)) (cons f t))))

;; ---------------------------------------------------------------------------
;; Turning random numbers into moves

;; kind: 'valid or the name of the error the move should raise
;; expect: #f for a valid move, else the predicate for the expected exn
(struct action (kind from to cards expect) #:transparent)

(define (pick lst n) (list-ref lst (modulo n (length lst))))

(define (random-subset cards k seed)
  (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
    (random-seed (modulo seed (expt 2 31)))
    (take (shuffle cards) k)))

;; step: (list kind a b c) of naturals. Returns an action, or #f when the chosen
;; kind of move is impossible in this state (e.g. no empty zone exists).
;; Roughly 80% valid moves, 20% moves that must be rejected.
(define (step->action sc st step)
  (match-define (list kind a b c) step)
  (define (nonempty? p) (pair? (cards-in st (car p))))
  (define (src-of p) (cards-in st (car p)))
  (define movable (filter nonempty? (scenario-allowed sc)))
  (case (modulo kind 10)
    [(0 1 2 3 4 5 6 7)
     ;; valid: a random non-empty subset, in random order
     (and (pair? movable)
          (let* ([p (pick movable a)]
                 [src (src-of p)])
            (action 'valid (car p) (cdr p)
                    (random-subset src (add1 (modulo b (length src))) c)
                    #f)))]
    [(8)
     ;; from an empty zone along an allowed rule
     (let ([empties (filter (negate nonempty?) (scenario-allowed sc))])
       (and (pair? empties)
            (let ([p (pick empties a)])
              (action 'empty-zone (car p) (cdr p)
                      (list (pick (all-cards st) b))
                      exn:card-game:empty-zone?))))]
    [else
     (case (modulo a 4)
       [(0)
        ;; a real card that is in some other zone
        (and (pair? movable)
             (let* ([p (pick movable b)]
                    [src-ids (list->seteqv (map card-id (src-of p)))]
                    [others (filter (λ (x) (not (set-member? src-ids (card-id x))))
                                    (all-cards st))])
               (and (pair? others)
                    (action 'card-not-in-zone (car p) (cdr p)
                            (list (pick others c))
                            exn:card-game:card-not-in-zone?))))]
       [(1)
        ;; a rule the game doesn't have, or a zone to itself
        (let ([bad (filter nonempty? (scenario-disallowed sc))])
          (and (pair? bad)
               (let ([p (pick bad b)])
                 (action 'move-not-allowed (car p) (cdr p)
                         (list (pick (src-of p) c))
                         exn:card-game:move-not-allowed?))))]
       [(2)
        ;; the same card listed twice
        (and (pair? movable)
             (let* ([p (pick movable b)]
                    [x (pick (src-of p) c)])
               (action 'duplicate-card (car p) (cdr p) (list x x)
                       exn:card-game:duplicate-card?)))]
       [else
        ;; a forged card: real id, altered attributes
        (and (pair? movable)
             (let* ([p (pick movable b)]
                    [x (pick (src-of p) c)])
               (action 'forged-card (car p) (cdr p)
                       (list (card (card-id x) (hash-set (card-attrs x) 'forged #t)))
                       exn:card-game:card-not-in-zone?)))])]))

;; ---------------------------------------------------------------------------
;; Properties

;; multiset of attribute records: hash from attrs-hash to how many cards have it
(define (attr-multiset cards)
  (for/fold ([h (hash)]) ([c (in-list cards)])
    (hash-update h (card-attrs c) add1 0)))

;; P1 + P2: every id 0..n-1 present exactly once, attribute multiset unchanged
(define (conservation-failure st ms0 n)
  (define cs (all-cards st))
  (define ids (sort (map card-id cs) <))
  (cond
    [(not (= (length cs) n))
     (format "[conservation] there are ~a cards, expected ~a" (length cs) n)]
    [(not (equal? ids (range n)))
     (format "[conservation] card ids are not each present exactly once (e.g. ~a)"
             (or (check-duplicates ids) "a missing id"))]
    [(not (equal? (attr-multiset cs) ms0))
     "[conservation] the multiset of card attributes changed"]
    [else #f]))

;; P3: invalid moves raise the expected error; valid moves don't raise
(define (error-failure act r)
  (define expect (action-expect act))
  (cond
    [(not expect)
     (and (exn? r) (format "[errors] a valid move raised: ~a" (exn-message r)))]
    [(and (exn? r) (expect r)) #f]
    [(exn? r)
     (format "[errors] expected ~a, but got a different error: ~a" (action-kind act) (exn-message r))]
    [else
     (format "[errors] expected ~a, but the move succeeded" (action-kind act))]))

;; P4: a valid move changes only `from` and `to`, and puts the cards on top of
;; `to` in the order given
(define (locality-failure st st2 act)
  (define from (action-from act))
  (define to (action-to act))
  (define moved (action-cards act))
  (define moved-ids (list->seteqv (map card-id moved)))
  (define expected-from
    (filter (λ (c) (not (set-member? moved-ids (card-id c)))) (cards-in st from)))
  (define expected-to (append moved (cards-in st to)))
  (define untouched-changed
    (for/first ([r (in-list (zone-refs st))]
                #:unless (or (equal? r from) (equal? r to))
                #:unless (equal? (cards-in st r) (cards-in st2 r)))
      r))
  (cond
    [(not (equal? (cards-in st2 from) expected-from))
     "[locality] the source zone is not the old source minus the moved cards"]
    [(not (equal? (cards-in st2 to) expected-to))
     "[locality] the moved cards are not on top of the destination in the order given"]
    [untouched-changed
     (format "[locality] ~a changed although it was not part of the move"
             (zone-ref->string untouched-changed))]
    [else #f]))

(define (describe-action act)
  (format "~a move ~a -> ~a of cards ~a"
          (action-kind act)
          (zone-ref->string (action-from act))
          (zone-ref->string (action-to act))
          (map card-id (action-cards act))))

;; Run steps against the scenario, checking the properties named in `checks`
;; (any of 'conservation 'locality 'errors) after every move. Returns #f if all
;; held, otherwise a string describing the first failure. A move that raises
;; leaves the state as it was; a move that succeeds is kept even if it should
;; have failed, so later steps still exercise conservation.
;; tally: optional mutable hash counting how many actions of each kind ran.
(define (run-scenario sc steps checks #:tally [tally #f])
  (define st0 (scenario-state sc))
  (define n (length (all-cards st0)))
  (define ms0 (attr-multiset (all-cards st0)))
  (let loop ([st st0] [steps steps] [i 0])
    (if (null? steps)
        #f
        (let ([act (step->action sc st (car steps))])
          (if (not act)
              (loop st (cdr steps) (add1 i))
              (let* ([_ (when tally (hash-update! tally (action-kind act) add1 0))]
                     [r (with-handlers ([exn:fail? values])
                          (move st (action-cards act) (action-from act) (action-to act)))]
                     [st2 (if (game-state? r) r st)]
                     [failure
                      (or (and (memq 'errors checks) (error-failure act r))
                          (and (memq 'locality checks)
                               (not (action-expect act))
                               (game-state? r)
                               (locality-failure st st2 act))
                          (and (memq 'conservation checks)
                               (conservation-failure st2 ms0 n)))])
                (if failure
                    (format "~a\n  step ~a, ~a\n  ~a"
                            (scenario-description sc) i (describe-action act) failure)
                    (loop st2 (cdr steps) (add1 i)))))))))

;; The most recent failure seen by scenario-passes?. During shrinking the last
;; failure is the smallest one, so the property tests print it on failure.
(define last-failure (box #f))

(define (scenario-passes? sc steps checks)
  (define f (run-scenario sc steps checks))
  (when f (set-box! last-failure f))
  (not f))

;; Deterministic inputs for make-scenario/run-scenario from an integer seed:
;; (values deck-n synth game-n players-n steps)
(define (random-inputs seed [n-steps 150])
  (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
    (random-seed (modulo seed (expt 2 31)))
    (define (r) (random 1000000))
    (define deck-n (r))
    (define synth (list (add1 (random 3)) (add1 (random 4)) (add1 (random 4))
                        (add1 (random 4)) (add1 (random 3))))
    (define game-n (r))
    (define players-n (r))
    (define steps (for/list ([_ (in-range n-steps)]) (list (r) (r) (r) (r))))
    (values deck-n synth game-n players-n steps)))
