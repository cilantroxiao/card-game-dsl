#lang racket
;; Play Go Fish in the terminal against two bots that choose at random.
;;
;;   racket play-go-fish.rkt        a new deal each time
;;   racket play-go-fish.rkt 42     a particular deal (same shuffle, same bot choices)
;;
;; You are Ana. On your turn you pick who to ask and which rank to ask for,
;; by number. Everything the table can see is printed as it happens; the
;; cards you draw are shown only to you. Ctrl-D quits.

(require "runtime/main.rkt" "games/go-fish.rkt")

(module+ main
  (define seed
    (command-line
     #:program "play-go-fish"
     #:args ([seed-arg #f])
     (cond
       [(not seed-arg) (random 1000000)]
       [(exact-nonnegative-integer? (string->number seed-arg)) (string->number seed-arg)]
       [else (raise-user-error 'play-go-fish "the seed must be a whole number, got ~a" seed-arg)])))

  (define names '("Ana" "Bo" "Cy"))

  (printf "Go Fish! You are Ana; Bo and Cy are bots that choose at random.\n")
  (printf "Ask for a rank you hold. Pairs go down automatically. Most cards in pairs wins.\n")
  (printf "(Deal ~a. Run `racket play-go-fish.rkt ~a` to play it again.)\n" seed seed)

  ;; Show everything public, and private messages meant for Ana.
  (define (show-to-ana msg to)
    (when (or (not to) (= (player-index to) 0))
      (displayln msg)))

  (define result
    (with-handlers ([exn:card-game:bad-choice?
                     (λ (e) (printf "\nNo more input. Bye!\n") (exit 0))])
      (parameterize ([current-go-fish-log show-to-ana])
        (play-go-fish 3
                      #:names names
                      #:seed seed
                      #:choosers (list (human-chooser)
                                       (random-chooser (+ seed 1))
                                       (random-chooser (+ seed 2)))))))

  (define final (game-result-state result))
  (printf "\n== Game over ==\n")
  (if (eq? (game-result-reason result) 'end-condition)
      (printf "Every card is paired.\n")
      (printf "The turn limit (~a turns) was reached.\n" (game-def-turn-limit go-fish)))
  (for ([p (in-list (game-state-players final))])
    (define pairs (cards-in final (zone final 'pairs p)))
    (printf "  ~a: ~a pairs~a\n"
            (player-name p)
            (quotient (length pairs) 2)
            (if (null? pairs) "" (format " (~a)" (string-join (map option->string pairs) ", ")))))
  (define winners (map player-name (game-result-winners result)))
  (cond
    [(equal? winners '("Ana")) (printf "You win!\n")]
    [(= (length winners) 1) (printf "~a wins.\n" (first winners))]
    [else (printf "It's a tie between ~a.\n" (string-join winners " and "))]))
