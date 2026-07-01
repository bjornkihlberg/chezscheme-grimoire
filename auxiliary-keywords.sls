#!chezscheme

(library (auxiliary-keywords)
  (export <- -> @ ?)

  (import (chezscheme))

  (define-syntax (<- code) (syntax-error code "misplaced aux keyword"))

  (define-syntax (-> code) (syntax-error code "misplaced aux keyword"))

  (define-syntax (@ code) (syntax-error code "misplaced aux keyword"))

  (define-syntax (? code) (syntax-error code "misplaced aux keyword")))
