#lang racket/base
;; The engine inside a real DrRacket-style editor, driven by key events.
(require racket/class racket/gui/base rackunit framework
         "../private/editor.rkt" "headless.rkt")

(define old-get (preferences:low-level-get-preference))
(define old-put (preferences:low-level-put-preferences))
(preferences:low-level-get-preference (λ (_name [default (λ () #f)]) (default)))
(preferences:low-level-put-preferences void)

(preferences:set clipboard-preference #f) ; leave the real clipboard alone

(define vim-text% (vim-mixin racket:text%))

(define (key->event k)
  (define control (and (symbol? k) (regexp-match #rx"^C-(.)$" (symbol->string k))))
  (new key-event%
       [key-code (cond [control (string-ref (cadr control) 0)]
                       [(eq? k 'enter) #\return] [(eq? k 'backspace) #\backspace] [else k])]
       [control-down (and control #t)]))
(define (press! t keys)
  (for ([k (string->keys keys)]) (send t on-char (key->event k))))
(define (editor text [position 0])
  (define t (new vim-text%))
  ;; an editor takes keys only inside a canvas; the frame is never shown
  (new editor-canvas% [parent (new frame% [label "test"] [width 400] [height 300])] [editor t])
  (send t set-max-undo-history 'forever) ; as DrRacket does
  (send t insert text 0)
  (send t clear-undos)
  (send t set-position position)
  t)
(define (after text position keys)
  (define t (editor text position))
  (press! t keys)
  (list (send t get-text) (send t get-start-position)))

(check-equal? (after "foo bar baz" 4 "ciwhi<esc>") '("foo hi baz" 5))
(check-equal? (after "foo bar baz" 0 "cwhi<esc>w.") '("hi hi baz" 4))
(check-equal? (after "a b c" 0 "xxu") '(" b c" 0))

(test-case "what is typed in insert mode is one undo step, with the command that began it"
  (check-equal? (after "foo bar" 0 "cwhello you<esc>u") '("foo bar" 0))
  (check-equal? (after "foo bar" 0 "cwhello<esc>wdwuu") '("foo bar" 0))
  (check-equal? (after "foo bar" 0 "cwhello<esc>u<C-r>") '("hello bar" 0))
  (check-equal? (after "foo bar" 0 "cwhello<esc>wdwuu<C-r><C-r>") '("hello " 5)))

(test-case "the menu's undo still works"
  (define t (editor "foo bar" 0))
  (press! t "dwx")
  (send t undo)
  (send t undo)
  (check-equal? (send t get-text) "foo bar"))

(test-case "visual mode shows as the editor's selection"
  (define t (editor "foo bar" 0))
  (press! t "ve")
  (check-equal? (list (send t get-start-position) (send t get-end-position)) '(0 3))
  (press! t "<esc>")
  (check-equal? (list (send t get-start-position) (send t get-end-position)) '(2 2)))

(test-case "backspace and arrows in insert mode are repeated sensibly"
  (check-equal? (after "ab ab" 1 "a<bs>X<esc>w$.") '("aX aX" 4)))

(test-case "keys that are not for vim reach the editor"
  (define t (editor "foo" 0))
  (define pressed #f)
  (send (send t get-keymap) add-function "test" (λ _ (set! pressed #t)))
  (send (send t get-keymap) map-function (if (eq? (system-type 'os) 'macosx) "d:k" "m:k") "test")
  (send t on-char (new key-event% [key-code #\k] [meta-down #t]))
  (check-true pressed)
  (check-equal? (send t vim-current-mode) 'normal))

(test-case "switched off, it is an ordinary editor"
  (preferences:set enabled-preference #f)
  (check-equal? (after "foo" 0 "xy") '("xyfoo" 2))
  (preferences:set enabled-preference #t))

(test-case "indentation and parens follow the language"
  (check-equal? (car (after "#lang racket\n(define (f)\n  1)" 15 "oa<esc>")) "#lang racket\n(define (f)\n  a\n  1)")
  (check-equal? (car (after "#lang racket\n(list \")\" 1 2)" 24 "di(")) "#lang racket\n()"))

(test-case "a word is an identifier in Racket, not in Rhombus"
  (check-equal? (car (after "#lang racket\nfoo-bar baz" 13 "dw")) "#lang racket\nbaz")
  (check-equal? (car (after "#lang rhombus\nfoo-bar baz" 14 "dw")) "#lang rhombus\n-bar baz"))
