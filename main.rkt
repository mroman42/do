#lang racket

#| MAIN

This code is a proof-of-concept implementation of a normalized-by-construction
non-associative probabilistic semantics.

It has been tested under both Racket v8.10[cs] and Racket v9.3[cs]. When
editing, it is recommended to use the official DrRacket IDE that comes
integrated with the Racket installation. Alternatively, Emacs provides a Racket
REPL. Alternatively, `racket main.rkt` executes all of the claims.

|#

(require "normDo.rkt")
(provide (all-from-out "normDo.rkt"))

(require "example-monty-hall.rkt") 
(require "example-test-problem.rkt")
(require "example-donotation.rkt")
(require "example-frontdoor.rkt")

