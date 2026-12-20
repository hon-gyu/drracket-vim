#lang racket/base
;; The engine in a DrRacket editor: keys in, cursor and selection out.
(require racket/class racket/gui/base framework
         "buffer.rkt" "engine.rkt" "motion.rkt")
(provide vim-mixin vim-text<%> vim-status<%> enabled-preference clipboard-preference shift-tabs-preference
         event->key)

(define enabled-preference 'drracket-vim:enabled?)
(preferences:set-default enabled-preference #t boolean?)

(define clipboard-preference 'drracket-vim:system-clipboard?)
(preferences:set-default clipboard-preference #f boolean?)

(define shift-tabs-preference 'drracket-vim:shift-tabs?)
(preferences:set-default shift-tabs-preference #f boolean?)

;; a frame that can show the mode
(define vim-status<%> (interface () set-vim-status vim-move-focus))
(define vim-text<%>
  (interface () vim-enabled? vim-reset vim-current-mode vim-submit-position vim-insert-position
                vim-language-text vim-editable-start
                vim-command))

;; ---- keys ----

(define control-keys '(C-d C-u C-f C-b C-e C-y C-r C-n C-p C-h C-j C-k C-l C-w C-c |C-[|))
(define insert-control-keys '(C-r C-w C-u C-c |C-[|))
(define named-keys
  '(left right up down home end prior next escape enter backspace delete))

;; -> what the engine calls the key, or #f when it is not for vim
(define (event->key e)
  (define code (send e get-key-code))
  (define control? (send e get-control-down))
  (define alt? (send e get-alt-down))
  (define graphic? (and (char? code) (or (char-graphic? code) (eqv? code #\space))))
  (cond
    [(send e get-meta-down) #f]
    ;; some keyboards need option or AltGr for characters like [ and @
    [(and alt? graphic? (or control? (eq? (system-type 'os) 'macosx))) code]
    [alt? #f]
    [(and control? (char? code))
     (define n (char->integer code))
     (string->symbol (format "C-~a" (char-downcase (if (< 0 n 32) (integer->char (+ n 96)) code))))]
    [control? #f]
    [else (case code
            [(#\return #\newline numpad-enter) 'enter]
            [(#\backspace) 'backspace]
            [(#\rubout) 'delete]
            [else (cond [graphic? code] [(memq code named-keys) code] [else #f])])]))

(define cursor-color (make-color 90 130 190 0.55))

(define vim-mixin
  (mixin (racket:text<%> editor:keymap<%>) (vim-text<%>)
    (inherit get-text get-character last-position last-paragraph
             position-paragraph paragraph-start-position paragraph-end-position
             get-start-position get-end-position set-position scroll-to-position
             begin-edit-sequence end-edit-sequence add-undo
             forward-match backward-match is-stopped? tabify-selection
             hide-caret invalidate-bitmap-cache position-location
             get-visible-line-range position-line line-start-position line-end-position last-line
             get-canvas get-keymap get-style-list
             insert delete undo redo)

    ;; ---- undo ----
    ;; A group is the records between two markers on the editor's own undo stack, so that
    ;; Cmd-Z and the menu go on working.
    (define stepping? #f) ; inside our undo, not the menu's
    (define depth 0)
    (define steps 0)      ; what the last step of undoing met
    (define changed-at #f)
    (define group-cursor #f)

    (define (add-marker! opens? cursor)
      (add-undo
       (λ ()
         (set! steps (add1 steps))
         (set! depth (+ depth (if opens? -1 1)))
         (when (and opens? (not group-cursor)) (set! group-cursor cursor))
         (add-marker! opens? cursor)
         (not stepping?)))) ; for the menu, a marker is no step of its own

    (define (undo-group! step! direction)
      (set! stepping? #t)
      (set! depth 0)
      (set! changed-at #f)
      (set! group-cursor #f)
      (let loop ()
        (set! steps 0)
        (step!)
        (when (and (positive? steps) (or (positive? (* direction depth)) (not changed-at)))
          (loop)))
      (set! stepping? #f)
      (values changed-at group-cursor))

    (define/private (note-change! pos)
      (set! steps (add1 steps))
      (set! changed-at (if changed-at (min pos changed-at) pos)))

    ;; ---- what the engine edits ----
    (define buffer
      (let ([editor this])
        (new
         (class* object% (buffer<%>)
           (super-new)
           (define/public (size) (last-position))
           (define/public (char p)
             (and (< -1 p (last-position)) (get-character p)))
           (define/public (text s e) (get-text s e))
           (define/public (insert! p str) (insert str p))
           (define/public (delete! s e)
             (define from (vim-editable-start))
             (delete (if (< s from e) from s) e))
           (define/public (bol p)
             (define s (paragraph-start-position (position-paragraph p)))
             (if (<= s (vim-editable-start) p) (vim-editable-start) s))
           (define/public (eol p) (paragraph-end-position (position-paragraph p)))
           (define/public (line-of p) (position-paragraph p))
           (define/public (line-start n)
             (define s (paragraph-start-position n))
             (if (<= s (vim-editable-start) (paragraph-end-position n)) (vim-editable-start) s))
           (define/public (last-line) (last-paragraph))
           ;; by the colorer, which knows strings, comments and character literals
           (define/public (match-paren p)
             (define c (char p))
             (cond
               [(or (is-stopped?) (memv c '(#\< #\>))) (flat-match-paren (λ (q) (char q)) p)]
               [(memv c '(#\( #\[ #\{))
                (define after (forward-match p (last-position)))
                (and after (sub1 after))]
               [(memv c '(#\) #\] #\})) (backward-match (add1 p) 0)]
               [else #f]))
           (define/public (reindent! s e) (tabify-selection s e))
           (define/public (begin-group! cursor) (add-marker! #t cursor))
           (define/public (end-group!) (add-marker! #f #f))
           (define/public (undo!) (undo-group! (λ () (undo)) 1))
           (define/public (redo!) (undo-group! (λ () (redo)) -1))
           (define/public (clipboard) (or (send the-clipboard get-clipboard-string 0) ""))
           (define/public (set-clipboard! s) (send the-clipboard set-clipboard-string s 0))
           (define/public (scroll! how n cursor) (scroll how n cursor))
           (define/public (command! c)
             (set! went-elsewhere? #t)
             (send editor vim-command c))))))

    (define vim (make-vim buffer))
    ;; set when a command moved the cursor by itself, as jumping to a definition does
    (define went-elsewhere? #f)
    (define shown #f) ; (cons start end) of the visual selection on display

    (super-new)

    ;; ---- state ----
    (define/public (vim-enabled?) (preferences:get enabled-preference))
    (define/public (vim-current-mode) (vim-mode vim))
    ;; for the REPL: enter in normal mode runs the expression, from the position this
    ;; returns, and only text after the prompt can change
    (define/public (vim-submit-position p) #f)
    (define/public (vim-insert-position p) p)
    ;; text before this cannot change, and the line it is in starts there: after the prompt
    (define/public (vim-editable-start) 0)
    ;; the editor whose #lang line counts
    (define/public (vim-language-text) this)
    (define/public (vim-reset)
      (reset-vim! vim)
      (hide-caret (vim-enabled?))
      (refresh!))
    (define/private (normal?) (and (vim-enabled?) (not (eq? (vim-mode vim) 'insert))))

    (define/private (refresh!)
      (hide-caret (normal?))
      (invalidate-bitmap-cache)
      (show-status!))
    (define/private (frame)
      (define canvas (get-canvas))
      (and canvas (send canvas get-top-level-window)))
    (define/private (show-status!)
      (define f (frame))
      (when (is-a? f vim-status<%>)
        (send f set-vim-status (if (vim-enabled?) (status vim) ""))))

    ;; the cursor can have been moved by a click, a search or another tool
    (define/private (sync!)
      (define-values (s e) (values (get-start-position) (get-end-position)))
      (cond
        [(and (visual? vim) (equal? shown (cons s e))) (void)]
        [(eq? (vim-mode vim) 'insert) (set-vim-cursor! vim s)]
        [else
         (when (visual? vim) (reset-vim! vim))
         (set-vim-cursor! vim (clamp buffer s))])
      (set-vim-system-clipboard?! vim (preferences:get clipboard-preference))
      (set-vim-shift-tabs?! vim (preferences:get shift-tabs-preference))
      (define source (vim-language-text))
      (set-vim-keywords! vim
        (if (regexp-match? #px"^\\s*#lang\\s+(rhombus|shrubbery)"
                           (send source get-text 0 (min 200 (send source last-position))))
            'plain
            'lisp)))

    (define/private (show!)
      (define c (min (vim-cursor vim) (last-position)))
      (cond
        [(visual? vim)
         (define sp (selection vim))
         (set! shown (cons (span-start sp) (span-end sp)))
         (set-position (span-start sp) (span-end sp) #f #f)
         (scroll-to-position c)]
        [else
         (define p (if (eq? (vim-mode vim) 'insert) (vim-insert-position c) c))
         (unless (= p (get-start-position) (get-end-position)) (set-position p))]))

    ;; ---- keys ----
    (define/override (on-local-char e)
      (define key (and (vim-enabled?) (event->key e)))
      (define inserting? (eq? (vim-mode vim) 'insert))
      (define pending? (pending-keys? vim))
      (cond
        [(not (vim-enabled?)) (super on-local-char e)]
        [inserting?
         (sync!)
         (define for-vim?
           (or pending? (memq key '(escape)) (memq key insert-control-keys)))
         ;; the engine hears of the others too, but the editor types them
         (if (eq? 'pass (press! (if (or for-vim? (char? key)) key 'other) (and for-vim? #t)))
             (super on-local-char e)
             (void))]
        [(or (not key)
             (and (symbol? key) (not (memq key named-keys)) (not (memq key control-keys))))
         (super on-local-char e)]
        [(and (eq? key 'enter) (not pending?) (vim-submit-position (get-start-position)))
         => (λ (p)
              (set-position p)
              (super on-local-char e))]
        [else
         (sync!)
         (press! key #t)
         (void)]))

    (define/private (press! key edits?)
      (set! went-elsewhere? #f)
      ;; undo cannot run inside an edit sequence
      (define sequence? (and edits? (not (memv key '(#\u C-r)))))
      (define result
        (dynamic-wind
         (λ () (when sequence? (begin-edit-sequence)))
         (λ () (feed! vim key))
         (λ () (when sequence? (end-edit-sequence)))))
      (when (eq? result 'handled)
        (unless went-elsewhere? (show!))
        (refresh!))
      result)

    ;; ---- the mouse ----
    (define/override (on-local-event e)
      (super on-local-event e)
      (when (and (normal?)
                 (or (memq (send e get-event-type) '(left-down left-up))
                     (and (send e dragging?) (send e get-left-down))))
        (define-values (s end) (values (get-start-position) (get-end-position)))
        (cond
          [(< s end)
           (start-visual! vim s (sub1 end))
           (set! shown (cons s end))]
          [else
           (when (visual? vim) (reset-vim! vim))
           (define c (clamp buffer s))
           (unless (= c s) (set-position c))])
        (refresh!)))

    (define/override (on-focus on?)
      (super on-focus on?)
      (when (and on? (vim-enabled?)) (refresh!)))

    ;; ---- changes ----
    (define/augment (after-insert start len)
      (note-change! start)
      (note-insert! vim start len)
      (inner (void) after-insert start len))
    (define/augment (after-delete start len)
      (note-change! start)
      (note-delete! vim start len)
      (inner (void) after-delete start len))
    (define/augment (after-set-position)
      (when (normal?) (invalidate-bitmap-cache))
      (inner (void) after-set-position))

    ;; ---- scrolling ----
    (define/private (scroll how n cursor)
      (define-values (first-box last-box) (values (box 0) (box 0)))
      (get-visible-line-range first-box last-box #f)
      (define-values (top bottom) (values (unbox first-box) (unbox last-box)))
      (define height (max 1 (add1 (- bottom top))))
      (define line (position-line cursor))
      (define column (- cursor (line-start-position line)))
      (define (bound l) (max 0 (min (last-line) l)))
      (define (at l)
        (define s (line-start-position (bound l)))
        (clamp buffer (min (+ s column) (line-end-position (bound l)))))
      (define (reveal l) (scroll-to-position (line-start-position (bound l))))
      (define (by d)
        (reveal (if (positive? d) (+ bottom d) (+ top d)))
        (at (+ line d)))
      ;; shows as many lines as fit, from l on
      (define (from l)
        (scroll-to-position (line-start-position (bound l)) #f
                            (line-start-position (bound (+ l (max 0 (- height 2))))) 'start)
        cursor)
      (define count (or n 1))
      (case how
        [(half-down) (by (or n (quotient height 2)))]
        [(half-up) (by (- (or n (quotient height 2))))]
        [(page-down) (by (* count (max 1 (- height 2))))]
        [(page-up) (by (- (* count (max 1 (- height 2)))))]
        [(line-down) (reveal (+ bottom count)) (if (< line (+ top count)) (at (+ top count)) cursor)]
        [(line-up) (reveal (- top count)) (if (> line (- bottom count)) (at (- bottom count)) cursor)]
        [(scroll-top) (from line)]
        [(scroll-center) (from (max 0 (- line (quotient height 2))))]
        [(scroll-bottom) (from (max 0 (- line (max 0 (- height 2)))))]
        [(screen-top) (line-start-position (bound (min bottom (+ top (sub1 count)))))]
        [(screen-bottom) (line-start-position (bound (max top (- bottom (sub1 count)))))]
        [(screen-middle) (line-start-position (quotient (+ top bottom) 2))]
        [else cursor]))

    ;; ---- commands beyond editing ----
    ;; -> message or #f
    (define/public (vim-command c)
      (define f (frame))
      (define (ask method . args) ; not every frame has tabs
        (cond [(and f (object-method-arity-includes? f method (length args)))
               (apply dynamic-send f method args) #f]
              [else "Not available here"]))
      (define (close)
        (if (and f (object-method-arity-includes? f 'get-tab-count 0)
                 (> (send f get-tab-count) 1))
            (ask 'close-current-tab)
            (ask 'close)))
      (case c
        [(next-tab) (ask 'next-tab)]
        [(previous-tab) (ask 'prev-tab)]
        [(window-left window-down window-up window-right window-next)
         (ask 'vim-move-focus (get-canvas) c)]
        [(definition)
         (send (get-keymap) call-function "Jump to Binding Occurrence" this
               (new key-event%) #t)
         #f]
        [("w" "write") (ask 'save)]
        [("q" "quit") (close)]
        [("wq" "x") (or (ask 'save) (close))]
        [("set clipboard=unnamed" "set clipboard=unnamedplus")
         (preferences:set clipboard-preference #t) #f]
        [("set clipboard=") (preferences:set clipboard-preference #f) #f]
        [("noh" "nohlsearch") #f]
        [else (format "Not a command: ~a" c)]))

    ;; ---- the block cursor ----
    (define/override (on-paint before? dc left top right bottom dx dy draw-caret)
      (super on-paint before? dc left top right bottom dx dy draw-caret)
      (when (and (not before?) (normal?))
        (define p
          (min (last-position) (if (visual? vim) (vim-cursor vim) (get-start-position))))
        (define-values (x y x2 y2) (values (box 0.0) (box 0.0) (box 0.0) (box 0.0)))
        (position-location p x y #t)
        (position-location p #f y2 #f)
        (define-values (space _h _d _a) (send dc get-text-extent "x"))
        (define c (and (< p (last-position)) (get-character p)))
        (define width
          (cond [(memv c '(#f #\newline)) space]
                [else (position-location (add1 p) x2 #f #t #t)
                      (define w (- (unbox x2) (unbox x)))
                      (if (positive? w) w space)]))
        (when (and (<= top (unbox y2)) (<= (unbox y) bottom))
          (define-values (pen brush smoothing)
            (values (send dc get-pen) (send dc get-brush) (send dc get-smoothing)))
          (send dc set-smoothing 'aligned)
          (cond [(eq? draw-caret 'no-caret)
                 (send dc set-pen cursor-color 1 'solid)
                 (send dc set-brush "black" 'transparent)]
                [else
                 (send dc set-pen "black" 1 'transparent)
                 (send dc set-brush cursor-color 'solid)])
          (send dc draw-rectangle (+ dx (unbox x)) (+ dy (unbox y)) width (- (unbox y2) (unbox y)))
          (send dc set-pen pen)
          (send dc set-brush brush)
          (send dc set-smoothing smoothing))))

    (hide-caret (vim-enabled?))))
