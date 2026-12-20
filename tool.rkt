#lang racket/base
;; Adds the vim engine to the editors of DrRacket, the mode to its status line
;; and a switch to the Edit menu.
(require racket/class racket/gui/base racket/list racket/unit drracket/tool framework
         "private/editor.rkt")
(provide tool@)

(define-unit tool@
  (import drracket:tool^)
  (export drracket:tool-exports^)

  (define repl-mixin
    (mixin (vim-text<%> text:basic<%> text:ports<%>) ()
      (inherit get-unread-start-point last-position get-canvas)
      (super-new)
      ;; from an earlier line DrRacket copies the expression there instead
      (define/override (vim-submit-position p)
        (if (< p (sub1 (get-unread-start-point))) p (last-position)))
      (define/override (vim-insert-position p)
        (if (< p (get-unread-start-point)) (last-position) p))
      (define/override (vim-editable-start) (get-unread-start-point))
      ;; the REPL has no #lang line, the file above it does
      (define/override (vim-language-text)
        (define canvas (get-canvas))
        (define frame (and canvas (send canvas get-top-level-window)))
        (if (is-a? frame drracket:unit:frame<%>) (send frame get-definitions-text) this))))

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

      ;; By where the windows are on screen, so that it does not matter how DrRacket
      ;; arranges them or whether one is split. Down to a hidden REPL opens it
      ;; (ensure-rep-shown is missing from the frame's interface, hence the send to this).
      (define/public (vim-move-focus from direction)
        (when (eq? direction 'window-down)
          (send this ensure-rep-shown (get-interactions-text)))
        (define canvases
          (for*/list ([t (list (get-definitions-text) (get-interactions-text))]
                      [c (send t get-canvases)]
                      #:when (send c is-shown?))
            c))
        (define (box-of c) ; left top right bottom
          (define-values (x y) (send c client->screen 0 0))
          (define-values (w h) (send c get-client-size))
          (list x y (+ x w) (+ y h)))
        (define here (box-of from))
        ;; how far it is in that direction, or #f when it is not there
        (define (distance c)
          (define there (box-of c))
          (define-values (gap start end)
            (case direction
              [(window-left) (values (- (first here) (third there)) second fourth)]
              [(window-right) (values (- (first there) (third here)) second fourth)]
              [(window-up) (values (- (second here) (fourth there)) first third)]
              [else (values (- (second there) (fourth here)) first third)]))
          (and (>= gap 0) (< (start there) (end here)) (< (start here) (end there)) gap))
        (define to
          (cond
            [(eq? direction 'window-next)
             (define after (memq from canvases))
             (and after (if (pair? (cdr after)) (cadr after) (car canvases)))]
            [else
             (define found (filter distance (remq from canvases)))
             (and (pair? found) (argmin distance found))]))
        (when to (send to focus)))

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

  (define (add-preferences-panel!)
    (preferences:add-panel
     "Vim"
     (λ (parent)
       (define panel (new vertical-panel% [parent parent] [alignment '(left top)]))
       (preferences:add-check panel enabled-preference "Use Vim keys")
       (preferences:add-check panel clipboard-preference
                              "Copy and paste (y, d, p) with the system clipboard")
       (preferences:add-check panel shift-tabs-preference
                              "Switch tabs with Shift-H and Shift-L")
       panel)))

  (define (phase1)
    (add-preferences-panel!)
    (drracket:get/extend:extend-definitions-text vim-mixin)
    (drracket:get/extend:extend-interactions-text (λ (c) (repl-mixin (vim-mixin c))))
    (drracket:get/extend:extend-unit-frame frame-mixin))
  (define (phase2) (void)))
