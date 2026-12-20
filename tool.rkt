#lang racket/base
;; Adds the vim engine to the editors of DrRacket, the mode to its status line
;; and a switch to the Edit menu.
(require racket/class racket/gui/base racket/unit drracket/tool framework
         "private/editor.rkt")
(provide tool@)

(define-unit tool@
  (import drracket:tool^)
  (export drracket:tool-exports^)

  (define repl-mixin
    (mixin (vim-text<%> text:basic<%> text:ports<%>) ()
      (inherit get-unread-start-point last-position)
      (super-new)
      ;; from an earlier line DrRacket copies the expression there instead
      (define/override (vim-submit-position p)
        (if (< p (sub1 (get-unread-start-point))) p (last-position)))
      (define/override (vim-insert-position p)
        (if (< p (get-unread-start-point)) (last-position) p))))

  (define frame-mixin
    (mixin (drracket:unit:frame<%>) (vim-status<%>)
      (inherit get-info-panel get-definitions-text get-interactions-text)

      (define/override (edit-menu:between-find-and-preferences menu)
        (super edit-menu:between-find-and-preferences menu)
        (new checkable-menu-item%
             [label "Vim Keys"]
             [parent menu]
             [checked (preferences:get enabled-preference)]
             [demand-callback (λ (item) (send item check (preferences:get enabled-preference)))]
             [callback (λ (_item _event)
                         (preferences:set enabled-preference
                                          (not (preferences:get enabled-preference))))]))

      (super-new)

      (define message
        (new message% [parent (get-info-panel)] [label ""] [auto-resize #t] [stretchable-width #f]))
      (send (get-info-panel) change-children (λ (l) (cons message (remq message l))))
      (define/public (set-vim-status str)
        (unless (equal? str (send message get-label))
          (send message set-label (if (> (string-length str) 200) (substring str 0 200) str))))

      (define stop-listening
        (preferences:add-callback
         enabled-preference
         (λ (_name _on?)
           ;; the new value is in place only after this returns
           (queue-callback
            (λ ()
              (send (get-definitions-text) vim-reset)
              (send (get-interactions-text) vim-reset))))))
      (define/augment (on-close)
        (stop-listening)
        (inner (void) on-close))))

  (define (phase1)
    (drracket:get/extend:extend-definitions-text vim-mixin)
    (drracket:get/extend:extend-interactions-text (λ (c) (repl-mixin (vim-mixin c))))
    (drracket:get/extend:extend-unit-frame frame-mixin))
  (define (phase2) (void)))
