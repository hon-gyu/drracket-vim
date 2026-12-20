#lang info
(define collection "drracket-vim")
(define version "0.1")
(define pkg-desc "Vim editing for DrRacket")
(define deps '("base" "gui-lib" "drracket-plugin-lib"))
(define build-deps '("rackunit-lib"))
(define drracket-tools '(("tool.rkt")))
(define drracket-tool-names '("Vim keys"))
(define drracket-tool-icons '(#f))
