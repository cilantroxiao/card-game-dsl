#lang racket
;; choose, and the three kinds of chooser.
;;
;; (choose st who options) asks player `who`'s chooser to pick one of
;; `options` and returns it. A chooser is a function (view options) -> option.
;; It gets a view (what that player may see), never the state, and options
;; with any cards it may not see replaced by hidden-card placeholders.
;;
;; Choosers keep their own state (a random generator, how far through a
;; script they are), so make a fresh chooser for each run of a game.

(require "errors.rkt" "deck-type.rkt" "game.rkt" "state.rkt" "turns.rkt" "view.rkt")

(provide choose
         set-chooser
         random-chooser
         scripted-chooser
         human-chooser)

;; ---------------------------------------------------------------------------
;; choose

(define (choose st who options)
  (unless (game-state? st) (raise-argument-error 'choose "game-state?" st))
  (define p (resolve-player 'choose st who))
  (unless (list? options) (raise-argument-error 'choose "list?" options))
  (when (null? options)
    (raise-card-game-error exn:card-game:no-options 'choose
                           "~a has to choose, but there are no options" (player-name p)))
  (define shown (mask-options st p options))
  (define chooser (hash-ref (game-state-choosers st) (player-index p) (λ () default-chooser)))
  (define answer (chooser (make-view st p) shown))
  (define pos (index-where shown (λ (o) (equal? o answer))))
  (unless pos
    (raise-card-game-error exn:card-game:bad-choice 'choose
                           "~a's chooser answered ~a, which is not one of the options: ~a"
                           (player-name p) (option->string answer) (options->string shown)))
  (list-ref options pos))

;; -> new state where `who` uses chooser c
(define (set-chooser st who c)
  (unless (game-state? st) (raise-argument-error 'set-chooser "game-state?" st))
  (define p (resolve-player 'set-chooser st who))
  (unless (procedure? c) (raise-argument-error 'set-chooser "procedure?" c))
  (struct-copy game-state st [choosers (hash-set (game-state-choosers st) (player-index p) c)]))

;; a player or a player index -> the player
(define (resolve-player who-called st who)
  (define players (game-state-players st))
  (cond
    [(and (player? who) (memf (λ (p) (equal? p who)) players)) who]
    [(and (exact-nonnegative-integer? who) (< who (length players))) (list-ref players who)]
    [else
     (raise-card-game-error exn:card-game:unknown-player who-called
                            "there is no player ~e (players are numbered 0 to ~a)"
                            who (sub1 (length players)))]))

(define (options->string options)
  (string-join (map option->string options) ", "))

;; ---------------------------------------------------------------------------
;; Choosers

;; For players without a chooser: picks uniformly using the current random
;; generator, the same one shuffle uses, so run-game's #:seed fixes it too.
(define (default-chooser v options)
  (list-ref options (random (length options))))

;; Picks uniformly with its own generator: the same seed gives the same picks.
(define (random-chooser seed)
  (unless (exact-nonnegative-integer? seed)
    (raise-argument-error 'random-chooser "exact-nonnegative-integer?" seed))
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng])
    (random-seed (modulo seed (expt 2 31))))
  (λ (v options)
    (list-ref options (random (length options) rng))))

;; Answers from a fixed list, in order. Each answer is matched against the
;; options: a symbol matches the player option with that name ('Bo), anything
;; else matches an option equal? to it ('K, 7, 'red). An answer that matches
;; nothing, or running out of answers, is an error; it never falls back to
;; another option.
(define (scripted-chooser answers)
  (unless (list? answers) (raise-argument-error 'scripted-chooser "list?" answers))
  (define remaining answers)
  (define choice-number 0)
  (λ (v options)
    (set! choice-number (add1 choice-number))
    (define name (player-name (view-player v)))
    (define context (format "choice ~a by ~a, on turn ~a" choice-number name (add1 (view-turn v))))
    (when (null? remaining)
      (raise-card-game-error exn:card-game:bad-choice 'scripted-chooser
                             "~a: the script ran out of answers (it had ~a: ~s). The options were: ~a"
                             context (length answers) answers (options->string options)))
    (define answer (car remaining))
    (set! remaining (cdr remaining))
    (define match (memf (λ (o) (answer-matches? answer o)) options))
    (unless match
      (raise-card-game-error exn:card-game:bad-choice 'scripted-chooser
                             "~a: answer ~s (answer ~a of ~a in the script) matches none of the options: ~a"
                             context answer (- (length answers) (length remaining)) (length answers)
                             (options->string options)))
    (car match)))

(define (answer-matches? answer option)
  (or (and (symbol? answer)
           (player? option)
           (string=? (player-name option) (symbol->string answer)))
      (equal? answer option)))

;; Prints what the player can see and the numbered options, then reads a
;; number. Asks again on anything that isn't a valid number. Reads from `in`
;; and writes to `out` (the current ports when the choice is made, by default).
(define (human-chooser [in #f] [out #f])
  (λ (v options)
    (define i (or in (current-input-port)))
    (define o (or out (current-output-port)))
    (define name (player-name (view-player v)))
    (fprintf o "\n~a, your choice (turn ~a).\n" name (add1 (view-turn v)))
    (print-view v o)
    (for ([opt (in-list options)] [k (in-naturals 1)])
      (fprintf o "  ~a) ~a\n" k (option->string opt)))
    (let loop ()
      (fprintf o "Pick 1-~a: " (length options))
      (flush-output o)
      (define line (read-line i 'any))
      (define k (and (string? line) (string->number (string-trim line))))
      (cond
        [(eof-object? line)
         (raise-card-game-error exn:card-game:bad-choice 'human-chooser
                                "no more input while ~a was choosing from: ~a"
                                name (options->string options))]
        [(and (exact-positive-integer? k) (<= k (length options)))
         (list-ref options (sub1 k))]
        [else
         (fprintf o "Please type a number from 1 to ~a.\n" (length options))
         (loop)]))))

(define (print-view v o)
  (define players (view-players v))
  (for ([z (in-list (view-zones v))])
    (define r (car z))
    (define contents (cdr z))
    (define label
      (if (zone-ref-owner r)
          (format "~a's ~a" (player-name (list-ref players (zone-ref-owner r))) (zone-ref-name r))
          (format "~a" (zone-ref-name r))))
    (fprintf o "  ~a: ~a\n" label
             (if (hidden-zone? contents)
                 (format "~a cards, hidden" (hidden-zone-count contents))
                 (string-join (map card-label contents) ", "))))
  (for ([(k val) (in-hash (view-vars v))])
    (fprintf o "  ~a = ~a\n" k val)))
