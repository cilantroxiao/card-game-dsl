#lang racket
;; Test harness shared by the example tests and the property tests.
;;
;; - example game definitions (Go Fish-shaped, Uno-shaped, and a free-for-all
;;   where every zone-to-zone move is allowed)
;; - small synthetic deck types, for edge cases the real decks don't hit
;; - an interpreter that turns raw random numbers into actions (moves, built-in
;;   calls, turn changes) against the current state, and checks the
;;   properties after each one
;; - a direct model of turn order, and a random-game runner for run-game
;;
;; Nothing here depends on rackcheck, so a failing case can be replayed from
;; the REPL:
;;   (run-scenario (make-scenario deck-n synth game-n players-n) steps
;;                 '(conservation locality errors))
;; returns #f if everything held, or a string describing the first failure.

(require "../runtime/main.rkt"
         ;; Racket's shuffle, since the runtime's shuffle replaces it here
         (only-in racket/list [shuffle list-shuffle])
         ;; the raw card constructor, only for forging cards in tests
         (only-in "../runtime/deck-type.rkt" card))

(provide go-fish-game
         uno-game
         free-for-all-game
         turns-game
         synthetic-deck-type
         (struct-out scenario)
         make-scenario
         (struct-out action)
         step->action
         run-scenario
         scenario-passes?
         turn-model-failure
         turn-model-passes?
         random-game-failure
         random-game-passes?
         last-failure
         random-inputs
         attr-multiset
         with-seed)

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

;; Just players and a deck, for testing turn order with 1 to 8 players.
(define (turns-game [turn-limit 50])
  (make-game-def 'turns standard52 1 8
                 (list (make-zone 'deck 'hidden 'shared))
                 '()
                 #:turn-limit turn-limit))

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

;; state:      the initial game-state
;; refs:       every zone-ref
;; allowed:    every (from . to) pair of different zones that the game allows
;; disallowed: every (from . to) pair of different zones that it doesn't
;; routes:     allowed (shared-zone-name . per-player-zone-name) moves, for
;;             deal and draw
(struct scenario (description state refs allowed disallowed routes))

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
  (define (ok? f t) (move-allowed? def (zone-ref-name f) (zone-ref-name t)))
  (define (scope-of name)
    (zone-decl-scope (findf (λ (z) (eq? (zone-decl-name z) name)) (game-def-zones def))))
  (scenario (format "~a deck (~a cards), ~a game, ~a players"
                    (deck-type-name dt) (deck-type-size dt) (game-def-name def) n)
            st
            refs
            (for*/list ([f (in-list refs)] [t (in-list refs)]
                        #:unless (equal? f t) #:when (ok? f t))
              (cons f t))
            (for*/list ([f (in-list refs)] [t (in-list refs)]
                        #:unless (equal? f t) #:unless (ok? f t))
              (cons f t))
            (for/list ([m (in-list (game-def-allowed-moves def))]
                       #:when (and (eq? (scope-of (car m)) 'shared)
                                   (eq? (scope-of (cdr m)) 'per-player)))
              m)))

;; ---------------------------------------------------------------------------
;; Actions

;; kind:   a symbol naming what the action does (tallied for coverage)
;; desc:   human-readable description for failure messages
;; run:    state -> state (or raises)
;; expect: #f if run should succeed, else a predicate for the expected exn
;; local:  #f, or (old-state new-state) -> failure string or #f, checking that
;;         a successful run changed only what it should
(struct action (kind desc run expect local))

(define (pick lst n) (list-ref lst (modulo n (length lst))))

(define (with-seed seed thunk)
  (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
    (random-seed (modulo seed (expt 2 31)))
    (thunk)))

(define (random-subset cards k seed)
  (with-seed seed (λ () (take (list-shuffle cards) k))))

(define (move-action kind from to cards expect)
  (action kind
          (format "~a: move ~a -> ~a of cards ~a"
                  kind (zone-ref->string from) (zone-ref->string to) (map card-id cards))
          (λ (s) (move s cards from to))
          expect
          (λ (st st2) (move-locality st st2 from to cards))))

;; step: (list kind a b c) of naturals. Returns an action, or #f when the chosen
;; kind of action is impossible in this state (e.g. no empty zone exists).
(define (step->action sc st step)
  (match-define (list kind a b c) step)
  (define (nonempty? p) (pair? (cards-in st (car p))))
  (define (src-of p) (cards-in st (car p)))
  (define movable (filter nonempty? (scenario-allowed sc)))
  (define refs (scenario-refs sc))
  (define routes (scenario-routes sc))
  (define players (game-state-players st))
  (case (modulo kind 22)
    [(0 1 2 3 4 5 6 7)
     ;; a random non-empty subset of a zone, in random order, along a rule
     (and (pair? movable)
          (let* ([p (pick movable a)]
                 [src (src-of p)])
            (move-action 'valid (car p) (cdr p)
                         (random-subset src (add1 (modulo b (length src))) c)
                         #f)))]
    [(8)
     ;; from an empty zone along an allowed rule
     (let ([empties (filter (negate nonempty?) (scenario-allowed sc))])
       (and (pair? empties)
            (let ([p (pick empties a)])
              (move-action 'empty-zone (car p) (cdr p)
                           (list (pick (all-cards st) b))
                           exn:card-game:empty-zone?))))]
    [(9)
     (case (modulo a 4)
       [(0)
        ;; a real card that is in some other zone
        (and (pair? movable)
             (let* ([p (pick movable b)]
                    [src-ids (list->seteqv (map card-id (src-of p)))]
                    [others (filter (λ (x) (not (set-member? src-ids (card-id x))))
                                    (all-cards st))])
               (and (pair? others)
                    (move-action 'card-not-in-zone (car p) (cdr p)
                                 (list (pick others c))
                                 exn:card-game:card-not-in-zone?))))]
       [(1)
        ;; a rule the game doesn't have
        (let ([bad (filter nonempty? (scenario-disallowed sc))])
          (and (pair? bad)
               (let ([p (pick bad b)])
                 (move-action 'move-not-allowed (car p) (cdr p)
                              (list (pick (src-of p) c))
                              exn:card-game:move-not-allowed?))))]
       [(2)
        ;; the same card listed twice
        (and (pair? movable)
             (let* ([p (pick movable b)]
                    [x (pick (src-of p) c)])
               (move-action 'duplicate-card (car p) (cdr p) (list x x)
                            exn:card-game:duplicate-card?)))]
       [else
        ;; a forged card: real id, altered attributes
        (and (pair? movable)
             (let* ([p (pick movable b)]
                    [x (pick (src-of p) c)])
               (move-action 'forged-card (car p) (cdr p)
                            (list (card (card-id x) (hash-set (card-attrs x) 'forged #t)))
                            exn:card-game:card-not-in-zone?)))])]
    [(10)
     ;; move some cards of a zone to the top of the same zone
     (let ([full (filter (λ (r) (pair? (cards-in st r))) refs)])
       (and (pair? full)
            (let* ([z (pick full a)]
                   [src (cards-in st z)])
              (move-action 'reorder z z (random-subset src (add1 (modulo b (length src))) c) #f))))]
    [(11)
     ;; shuffle any zone (empty ones too)
     (let ([z (pick refs a)])
       (action 'shuffle
               (format "shuffle: ~a" (zone-ref->string z))
               (λ (s) (with-seed c (λ () (shuffle s z))))
               #f
               (λ (st st2) (shuffle-locality st st2 z))))]
    [(12)
     ;; deal from a shared zone; sometimes one more card each than there is
     (and (pair? routes)
          (let* ([route (pick routes a)]
                 [from (zone-ref (car route) #f)]
                 [available (length (cards-in st from))]
                 [np (length players)]
                 [n (modulo b (+ 2 (quotient available np)))]
                 [ok? (<= (* n np) available)])
            (action (if ok? 'deal 'deal-too-many)
                    (format "deal ~a from ~a into ~a (~a players, ~a cards)"
                            n (zone-ref->string from) (cdr route) np available)
                    (λ (s) (deal s n from (cdr route)))
                    (and (not ok?) exn:card-game:not-enough-cards?)
                    (λ (st st2) (deal-locality st st2 from (cdr route) n)))))]
    [(13)
     ;; draw from a shared zone to a player; sometimes one more than there is
     (and (pair? routes)
          (let* ([route (pick routes a)]
                 [from (zone-ref (car route) #f)]
                 [src (cards-in st from)]
                 [p (pick players b)]
                 [n (modulo c (+ 2 (length src)))]
                 [ok? (<= n (length src))]
                 [to (zone-ref (cdr route) (player-index p))])
            (action (if ok? 'draw 'draw-too-many)
                    (format "draw ~a from ~a to ~a (~a cards)"
                            n (zone-ref->string from) (zone-ref->string to) (length src))
                    (λ (s) (draw s n from p (cdr route)))
                    (and (not ok?) exn:card-game:not-enough-cards?)
                    (and ok? (λ (st st2) (move-locality st st2 from to (take src n)))))))]
    [(14)
     ;; move the cards `where` an attribute equals a random card's value
     (and (pair? movable)
          (let* ([p (pick movable a)]
                 [src (src-of p)]
                 [x (pick src c)]
                 [attr (pick (sort (hash-keys (card-attrs x)) symbol<?) b)]
                 [v (card-ref x attr)])
            (move-action 'where-move (car p) (cdr p)
                         (where src (λ (y) (equal? (card-ref y attr) v)))
                         #f)))]
    [(15)
     ;; move one group from group-by
     (and (pair? movable)
          (let* ([p (pick movable a)]
                 [src (src-of p)]
                 [attr (pick (sort (hash-keys (card-attrs (first src))) symbol<?) b)])
            (move-action 'group-move (car p) (cdr p) (pick (group-by attr src) c) #f)))]
    [(16)
     ;; move top-of a zone
     (and (pair? movable)
          (let ([p (pick movable a)])
            (move-action 'top-move (car p) (cdr p) (list (top-of st (car p))) #f)))]
    [(17)
     ;; top-of an empty zone
     (let ([empties (filter (λ (r) (null? (cards-in st r))) refs)])
       (and (pair? empties)
            (let ([z (pick empties a)])
              (action 'top-of-empty
                      (format "top-of-empty: top-of ~a" (zone-ref->string z))
                      (λ (s) (top-of s z) s)
                      exn:card-game:empty-zone?
                      #f))))]
    [(18 19)
     ;; turn order changes, which must not touch any zone
     (let-values ([(k op) (case (modulo a 3)
                            [(0) (values 'skip-next skip-next)]
                            [(1) (values 'reverse-order reverse-order)]
                            [else (values 'end-turn end-turn)])])
       (action k (format "~a" k) op #f (λ (st st2) (changed-zone st st2 '()))))]
    [(20)
     ;; a random player chooses a card from a zone (face-down if they can't
     ;; see it), then it is moved along a rule
     (and (pair? movable)
          (let* ([p (pick movable a)]
                 [chooser (pick players b)]
                 [picked (with-seed c (λ () (choose st chooser (src-of p))))])
            (move-action 'chosen-move (car p) (cdr p) (list picked) #f)))]
    [else
     ;; choose with no options
     (let ([p (pick players a)])
       (action 'choose-none
               (format "choose-none: ~a chooses from nothing" (player-name p))
               (λ (s) (choose s p '()) s)
               exn:card-game:no-options?
               #f))]))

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

;; P3: actions that should fail raise the expected error; others don't raise
(define (error-failure act r)
  (define expect (action-expect act))
  (cond
    [(not expect)
     (and (exn? r) (format "[errors] a valid action raised: ~a" (exn-message r)))]
    [(and (exn? r) (expect r)) #f]
    [(exn? r)
     (format "[errors] expected ~a, but got a different error: ~a" (action-kind act) (exn-message r))]
    [else
     (format "[errors] expected ~a, but the action succeeded" (action-kind act))]))

;; P4 (locality) helpers: each returns a failure string or #f

;; the first zone not in `involved` whose cards changed
(define (changed-zone st st2 involved)
  (define r
    (for/first ([r (in-list (zone-refs st))]
                #:unless (member r involved)
                #:unless (equal? (cards-in st r) (cards-in st2 r)))
      r))
  (and r (format "[locality] ~a changed although it was not involved" (zone-ref->string r))))

;; move: only `from` and `to` change; the moved cards are on top of `to` in
;; the order given (for a zone to itself: on top, rest in old order)
(define (move-locality st st2 from to moved)
  (define moved-ids (list->seteqv (map card-id moved)))
  (define rest-of-from
    (filter (λ (c) (not (set-member? moved-ids (card-id c)))) (cards-in st from)))
  (or (cond
        [(equal? from to)
         (and (not (equal? (cards-in st2 from) (append moved rest-of-from)))
              "[locality] reordering did not put the listed cards on top in order")]
        [(not (equal? (cards-in st2 from) rest-of-from))
         "[locality] the source zone is not the old source minus the moved cards"]
        [(not (equal? (cards-in st2 to) (append moved (cards-in st to))))
         "[locality] the moved cards are not on top of the destination in the order given"]
        [else #f])
      (changed-zone st st2 (list from to))))

;; shuffle: same cards in the zone, nothing else changed
(define (shuffle-locality st st2 z)
  (define (sorted-ids s) (sort (map card-id (cards-in s z)) <))
  (or (and (not (equal? (sorted-ids st) (sorted-ids st2)))
           "[locality] shuffle changed which cards are in the zone")
      (changed-zone st st2 (list z))))

;; deal: the source lost exactly its top n x players cards, every player's zone
;; gained exactly n cards on top, nothing else changed
(define (deal-locality st st2 from name n)
  (define dsts
    (for/list ([p (in-list (game-state-players st))]) (zone-ref name (player-index p))))
  (or (and (not (equal? (cards-in st2 from) (drop (cards-in st from) (* n (length dsts)))))
           "[locality] deal did not take exactly the top cards of the source")
      (for/or ([d (in-list dsts)])
        (define old (cards-in st d))
        (define new (cards-in st2 d))
        (and (not (and (= (length new) (+ n (length old)))
                       (equal? (drop new n) old)))
             (format "[locality] ~a did not get exactly ~a new cards on top"
                     (zone-ref->string d) n)))
      (changed-zone st st2 (cons from dsts))))

;; Views: for every player and zone, the player's view shows exactly the
;; zone's cards if they may see it, and only its size otherwise.
(define (view-failure st)
  (for/or ([p (in-list (game-state-players st))])
    (define v (make-view st p))
    (for/or ([r (in-list (zone-refs st))])
      (define shown (view-cards v r))
      (define cs (cards-in st r))
      (cond
        [(visible-to? st r p)
         (and (not (equal? shown cs))
              (format "[views] ~a's view of ~a is not its cards" (player-name p) (zone-ref->string r)))]
        [(not (equal? shown (hidden-zone (length cs))))
         (format "[views] ~a can see into ~a" (player-name p) (zone-ref->string r))]
        [else #f]))))

;; Run steps against the scenario, checking the properties named in `checks`
;; (any of 'conservation 'locality 'errors 'views) after every action. Returns #f if
;; all held, otherwise a string describing the first failure. An action that
;; raises leaves the state as it was; one that succeeds is kept even if it
;; should have failed, so later steps still exercise conservation.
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
                     [r (with-handlers ([exn:fail? values]) ((action-run act) st))]
                     [st2 (if (game-state? r) r st)]
                     [failure
                      (or (and (memq 'errors checks) (error-failure act r))
                          (and (memq 'locality checks)
                               (not (action-expect act))
                               (action-local act)
                               (game-state? r)
                               ((action-local act) st st2))
                          (and (memq 'conservation checks)
                               (conservation-failure st2 ms0 n))
                          (and (memq 'views checks)
                               (view-failure st2)))])
                (if failure
                    (format "~a\n  step ~a, ~a\n  ~a"
                            (scenario-description sc) i (action-desc act) failure)
                    (loop st2 (cdr steps) (add1 i)))))))))

;; The most recent failure seen by a *-passes? function. During shrinking the
;; last failure is the smallest one, so the property tests print it on failure.
(define last-failure (box #f))

(define (passes? failure)
  (when failure (set-box! last-failure failure))
  (not failure))

(define (scenario-passes? sc steps checks)
  (passes? (run-scenario sc steps checks)))

;; ---------------------------------------------------------------------------
;; Turn order against a direct model
;;
;; The model: seats 0..n-1, a current seat, a direction (+1/-1) and a skip
;; count. ops: list of 0 (skip-next), 1 (reverse-order), 2 (end-turn).

(define (turn-model-failure n ops)
  (let loop ([st (new-game (turns-game) n)] [cur 0] [dir 1] [skips 0] [turn 0] [ops ops] [done '()])
    (define (seat k) (modulo (+ cur (* dir k)) n))
    (define (ids ps) (map player-index ps))
    (define failure
      (cond
        [(not (= (player-index (current-player st)) cur)) "current-player"]
        [(not (= (player-index (next-player st)) (seat (add1 skips)))) "next-player"]
        [(not (equal? (ids (others st)) (for/list ([k (in-range 1 n)]) (seat k)))) "others"]
        [(not (= (turn-number st) turn)) "turn-number"]
        [(not (eq? (play-direction st) (if (= dir 1) 'forward 'reversed))) "play-direction"]
        [else #f]))
    (cond
      [failure
       (format "~a players, after ops ~a: wrong ~a (model: current ~a, direction ~a, skips ~a)"
               n (reverse done) failure cur dir skips)]
      [(null? ops) #f]
      [else
       (let* ([op (modulo (car ops) 3)]
              [name (vector-ref #(skip reverse end) op)])
         (case op
           [(0) (loop (skip-next st) cur dir (add1 skips) turn (cdr ops) (cons name done))]
           [(1) (loop (reverse-order st) cur (- dir) skips turn (cdr ops) (cons name done))]
           [else (loop (end-turn st) (seat (add1 skips)) dir 0 (add1 turn) (cdr ops)
                       (cons name done))]))])))

(define (turn-model-passes? n ops)
  (passes? (turn-model-failure n ops)))

;; ---------------------------------------------------------------------------
;; Random games through run-game
;;
;; setup shuffles the initial zone; each turn runs up to 3 of the steps as
;; actions (ignoring ones that raise); the game ends when the initial zone is
;; empty; the winners hold the most cards. Checks that the game stops by the
;; turn limit, for the right reason, with every card still there.

(define (random-game-failure sc steps seed)
  (define st0 (scenario-state sc))
  (define def (game-state-def st0))
  (define n (length (all-cards st0)))
  (define ms0 (attr-multiset (all-cards st0)))
  (define start-zone (zone-ref (game-def-initial-zone def) #f))
  (define per-player-names
    (for/list ([z (in-list (game-def-zones def))] #:when (eq? (zone-decl-scope z) 'per-player))
      (zone-decl-name z)))
  (define remaining steps)
  (define (take-steps! k)
    (define-values (now later) (split-at remaining (min k (length remaining))))
    (set! remaining later)
    now)
  (define (turn s)
    (for/fold ([s s]) ([step (in-list (take-steps! 3))])
      (define act (step->action sc s step))
      (if act
          (let ([r (with-handlers ([exn:fail? values]) ((action-run act) s))])
            (if (game-state? r) r s))
          s)))
  (define (held s p)
    (for/sum ([name (in-list per-player-names)])
      (length (cards-in s (zone-ref name (player-index p))))))
  (define (most-cards s)
    (define ps (game-state-players s))
    (define best (apply max (map (λ (p) (held s p)) ps)))
    (filter (λ (p) (= (held s p) best)) ps))
  (define result
    (with-handlers ([exn:fail? values])
      (run-game def (length (game-state-players st0))
                (λ (s) (shuffle s start-zone))
                turn
                (λ (s) (null? (cards-in s start-zone)))
                most-cards
                #:seed seed)))
  (cond
    [(exn? result) (format "~a\n  run-game raised: ~a" (scenario-description sc) (exn-message result))]
    [else
     (let* ([final (game-result-state result)]
            [turns (game-result-turns result)]
            [reason (game-result-reason result)]
            [limit (game-def-turn-limit def)]
            [why
             (cond
               [(> turns limit) (format "played ~a turns, past the limit of ~a" turns limit)]
               [(and (eq? reason 'turn-limit) (not (= turns limit)))
                (format "stopped for the turn limit after ~a turns, but the limit is ~a" turns limit)]
               [(and (eq? reason 'end-condition) (pair? (cards-in final start-zone)))
                "stopped for the end condition, but it doesn't hold"]
               [(not (memq reason '(end-condition turn-limit)))
                (format "unknown reason ~e" reason)]
               [(null? (game-result-winners result)) "no winners"]
               [else (conservation-failure final ms0 n)])])
       (and why (format "~a\n  ~a" (scenario-description sc) why)))]))

(define (random-game-passes? sc steps seed)
  (passes? (random-game-failure sc steps seed)))

;; ---------------------------------------------------------------------------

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
