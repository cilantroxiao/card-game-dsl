# make               compile everything

.PHONY: all test

all:
	raco make -v runtime/*.rkt games/*.rkt demo.rkt play.rkt

test: all
	raco test tests/