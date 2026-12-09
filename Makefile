# make               compile everything
# make test          run every test
# make demo          a narrated bot game of Go Fish, then one of Simplified Uno
# make play-go-fish  play Go Fish in the terminal against two bots

.PHONY: all test demo play-go-fish

all:
	raco make -v runtime/*.rkt games/*.rkt demo.rkt play-go-fish.rkt

test: all
	raco test tests/

demo: all
	racket demo.rkt

play-go-fish: all
	racket play-go-fish.rkt
