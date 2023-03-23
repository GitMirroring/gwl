define stuff `(,(include "extended-example-workflow.w")
               ,(include "example-workflow.w")
               . #t)

define : foo bar baz . whatever
  whatever

define* : foo bar baz #:key whatever #:optional mama
  whatever




begin
  lambda : a . b
    load-workflow "include-test.w"


