#lang racket/base
;; Vim itself: modes, operators, registers, repeating. It edits through a
;; buffer<%> and knows nothing about DrRacket.
;;
;; The owner of the buffer
;;  - calls feed! with each key; 'pass means insert mode wants the editor to type it
;;  - calls note-insert! and note-delete! after every change, whoever made it
;;  - reads cursor, mode and selection afterwards to show them
(require racket/class racket/list racket/match racket/string
         "buffer.rkt" "motion.rkt" "parse.rkt" "search.rkt")
(provide make-vim vim? feed! note-insert! note-delete! reset-vim!
         vim-mode vim-cursor vim-anchor set-vim-cursor! set-vim-keywords! set-vim-system-clipboard?! set-vim-shift-tabs?!
         start-visual! visual? selection status pending-keys?)

(struct vim
  (buf
   [keywords #:mutable]       ; 'plain or 'lisp, see motion.rkt
   [mode #:mutable]           ; 'normal 'insert 'visual 'visual-line
   [cursor #:mutable]
   [anchor #:mutable]         ; the other end of a visual selection
   [goal #:mutable]           ; column j and k aim for: #f (the current one), nat or 'end
   [keys #:mutable]           ; typed so far of an unfinished command, latest first
   [typing-line? #:mutable]   ; are these keys a : or / line
   registers                  ; char -> reg
   marks                      ; char -> position
   [search #:mutable]         ; (cons pattern forward?) or #f
   [find #:mutable]           ; last f F t T, as mot
   [session #:mutable]        ; the insertion going on
   [last-change #:mutable]    ; what . repeats
   [replay #:mutable]         ; the change being repeated
   [last-visual #:mutable]    ; for gv : (list mode anchor cursor)
   [group? #:mutable]         ; is an undo step open
   [message #:mutable]
   [system-clipboard? #:mutable] ; do y, d and p without a register use the clipboard
   [shift-tabs? #:mutable]    ; do H and L switch tabs
   [copied #:mutable]))       ; the reg last put on the clipboard, to know its type again

(struct reg (type text)) ; type : 'char 'line
;; The text typed since insert mode began lies from start to end. erased counts
;; characters before it that were removed by backspace. open? : by o or O
(struct session (cmd count open? extent [start #:mutable] [end #:mutable] [erased #:mutable]))
;; extent : #f or the (list kind lines columns) a visual command worked on
(struct change (cmd extent text offset erased))

(define shift-width 2)

(define (make-vim buf #:keywords [keywords 'plain])
  (vim buf keywords 'normal 0 #f #f '() #f (make-hasheqv) (make-hasheqv)
       #f #f #f #f #f #f #f "" #f #f #f))

(define (visual? v) (and (memq (vim-mode v) '(visual visual-line)) #t))

;; ---- shorthands ----

(define (size v) (send (vim-buf v) size))
(define (char v p) (send (vim-buf v) char p))
(define (text v s e) (send (vim-buf v) text s e))
(define (bol v p) (send (vim-buf v) bol p))
(define (eol v p) (send (vim-buf v) eol p))
(define (line-of v p) (send (vim-buf v) line-of p))
(define (line-start v l) (send (vim-buf v) line-start l))
(define (last-line v) (send (vim-buf v) last-line))
(define (nonblank v p) (first-nonblank (vim-buf v) p))

(define (open-group! v)
  (unless (vim-group? v)
    (set-vim-group?! v #t)
    (send (vim-buf v) begin-group! (vim-cursor v))))
(define (close-group! v)
  (when (vim-group? v)
    (set-vim-group?! v #f)
    (send (vim-buf v) end-group!)))

(define (insert! v p str)
  (unless (string=? str "") (open-group! v) (send (vim-buf v) insert! p str)))
(define (delete! v s e)
  (when (< s e) (open-group! v) (send (vim-buf v) delete! s e)))
(define (reindent! v s e) (open-group! v) (send (vim-buf v) reindent! s e))

(define (move! v p)
  (set-vim-cursor! v (clamp (vim-buf v) p))
  (set-vim-goal! v #f))

;; ---- keeping up with changes ----

(define (move-marks! v f)
  (for ([(k p) (in-hash (hash-copy (vim-marks v)))]) (hash-set! (vim-marks v) k (f p))))

(define (note-insert! v pos len)
  (move-marks! v (λ (p) (if (>= p pos) (+ p len) p)))
  (define s (vim-session v))
  (when s
    (cond [(< pos (session-start s))
           (set-session-start! s (+ (session-start s) len))
           (set-session-end! s (+ (session-end s) len))]
          [(<= pos (session-end s)) (set-session-end! s (+ (session-end s) len))])))

(define (note-delete! v pos len)
  (define (moved p) (cond [(<= p pos) p] [(< p (+ pos len)) pos] [else (- p len)]))
  (move-marks! v moved)
  (define s (vim-session v))
  (when s
    (when (= (+ pos len) (max (session-start s) (min (+ pos len) (session-end s))))
      (set-session-erased! s (+ (session-erased s) (max 0 (- (session-start s) pos)))))
    (set-session-start! s (moved (session-start s)))
    (set-session-end! s (moved (session-end s)))))

;; ---- registers ----

;; "+ and "*, and no register at all when that is the setting
(define (clipboard-name? v name)
  (or (memv name '(#\+ #\*))
      (and (vim-system-clipboard? v) (memv name '(#f #\")))))
(define (clipboard-string r)
  (if (eq? (reg-type r) 'line) (string-append (reg-text r) "\n") (reg-text r)))

(define (get-register v name)
  (cond
    [(clipboard-name? v name)
     (define str (send (vim-buf v) clipboard))
     (define ours (vim-copied v))
     (if (and ours (string=? str (clipboard-string ours))) ours (reg-of-string str))]
    [else (hash-ref (vim-registers v) (char-downcase (or name #\")) #f)]))
(define (reg-of-string s)
  (if (string-suffix? s "\n") (reg 'line (substring s 0 (sub1 (string-length s)))) (reg 'char s)))

(define (put-register! v name type str)
  (define registers (vim-registers v))
  (define value
    (cond
      [(and name (char-upper-case? name) (get-register v name))
       => (λ (old)
            (define line? (or (eq? type 'line) (eq? (reg-type old) 'line)))
            (reg (if line? 'line 'char) (string-append (reg-text old) (if line? "\n" "") str)))]
      [else (reg type str)]))
  (unless (eqv? name #\_)
    (hash-set! registers #\" value)
    (when (clipboard-name? v name)
      (set-vim-copied! v value)
      (send (vim-buf v) set-clipboard! (clipboard-string value)))
    (case name
      [(#f #\" #\+ #\*) (void)]
      [else (hash-set! registers (char-downcase name) value)])))

(define (store-yank! v name type str)
  (put-register! v name type str)
  (when (memv name '(#f #\")) (hash-set! (vim-registers v) #\0 (reg type str))))

;; "1 to "9 get what is big or went to a named register too, "- the rest.
;; numbered? : some motions count as big, whatever they cover
(define (store-delete! v name type str numbered?)
  (define registers (vim-registers v))
  (put-register! v name type str)
  (unless (eqv? name #\_)
    (define big? (or numbered? (not (memv name '(#f #\"))) (eq? type 'line) (string-contains? str "\n")))
    (when big?
      (for ([i (in-range 9 1 -1)])
        (define from (hash-ref registers (integer->char (+ 47 i)) #f))
        (when from (hash-set! registers (integer->char (+ 48 i)) from)))
      (hash-set! registers #\1 (reg type str)))
    (when (and (memv name '(#f #\")) (not (and big? (not numbered?)))
               (not (string-contains? str "\n")))
      (hash-set! registers #\- (reg type str)))))

;; ---- keys ----

(define (reset-vim! v)
  (when (vim-session v) (leave-insert! v))
  (leave-visual! v)
  (cancel! v))
(define (cancel! v)
  (set-vim-keys! v '())
  (set-vim-typing-line?! v #f))

;; -> 'handled, or 'pass for the editor to act on the key
(define (feed! v key)
  (set-vim-message! v "")
  (cond
    [(eq? (vim-mode v) 'insert) (feed-insert! v key)]
    [(memq key '(escape |C-[| C-c))
     (if (pair? (vim-keys v)) (cancel! v) (leave-visual! v))
     'handled]
    [(and (vim-typing-line? v) (eq? key 'backspace))
     (set-vim-keys! v (cdr (vim-keys v)))
     (unless (eq? 'line (parse (reverse (vim-keys v)) (visual? v))) (cancel! v))
     'handled]
    [else
     (set-vim-keys! v (cons key (vim-keys v)))
     (define c (parse (reverse (vim-keys v)) (visual? v)))
     (case c
       [(more) (void)]
       [(line) (set-vim-typing-line?! v #t)]
       [else (cancel! v)
             (when c (run! v c))])
     'handled]))

(define (pending-keys? v) (pair? (vim-keys v)))

(define (status v)
  (define (show k)
    (cond [(char? k) (string k)]
          [(regexp-match #rx"^C-(.)$" (symbol->string k)) => (λ (m) (string-append "^" (cadr m)))]
          [else (format "<~a>" k)]))
  (define keys (string-append* (map show (reverse (vim-keys v)))))
  (define mode
    (case (vim-mode v)
      [(insert) "-- INSERT --"] [(visual) "-- VISUAL --"] [(visual-line) "-- VISUAL LINE --"]
      [else ""]))
  (cond [(vim-typing-line? v) keys]
        [(not (string=? (vim-message v) "")) (vim-message v)]
        [(string=? keys "") mode]
        [(string=? mode "") keys]
        [else (string-append mode " " keys)]))

;; ---- insert mode ----

(define (enter-insert! v c p #:count [count 1] #:open? [open? #f] #:extent [extent #f])
  (set-vim-mode! v 'insert)
  (set-vim-cursor! v p)
  (set-vim-goal! v #f)
  (define s (session c count open? extent p p 0))
  (set-vim-session! v s)
  (define again (vim-replay v))
  (when again
    (define back (max (bol v p) (- p (change-erased again))))
    (delete! v back p)
    (insert! v back (change-text again))
    (set-vim-cursor! v (+ back (change-offset again)))
    (leave-insert! v)))

(define (leave-insert! v)
  (define s (vim-session v))
  (define-values (start end) (values (session-start s) (session-end s)))
  (define typed (text v start end))
  (define cursor (vim-cursor v))
  (define offset (if (<= start cursor end) (- cursor start) (- end start)))
  (set-vim-session! v #f)
  (define more (sub1 (session-count s)))
  (define at
    (cond
      [(and (positive? more) (or (session-open? s) (not (string=? typed ""))))
       (define one
         (if (session-open? s) (string-append "\n" (text v (bol v start) start) typed) typed))
       (insert! v end (string-append* (make-list more one)))
       (+ end (* (sub1 more) (string-length one)) (- (string-length one) (string-length typed)) offset)]
      [(and (session-open? s) (string=? typed "") (line-blank? (vim-buf v) start))
       (delete! v (bol v start) (eol v start))
       (bol v start)]
      [else cursor]))
  (set-vim-last-change! v
    (change (session-cmd s) (session-extent s) typed offset (session-erased s)))
  (set-vim-mode! v 'normal)
  (hash-set! (vim-marks v) #\^ at)
  (set-vim-cursor! v (if (> at (bol v at)) (sub1 at) at))
  (set-vim-goal! v #f)
  (close-group! v))

(define (feed-insert! v key)
  (define (erase-to! p) (define c (vim-cursor v)) (delete! v p c) (set-vim-cursor! v p) 'handled)
  (define c (vim-cursor v))
  (cond
    [(equal? (vim-keys v) '(C-r))
     (cancel! v)
     (define r (and (char? key) (get-register v key)))
     (when r
       (define str (string-append (reg-text r) (if (eq? (reg-type r) 'line) "\n" "")))
       (insert! v c str)
       (set-vim-cursor! v (+ c (string-length str))))
     'handled]
    [else
     (case key
       [(escape |C-[| C-c) (leave-insert! v) 'handled]
       [(C-r) (set-vim-keys! v '(C-r)) 'handled]
       [(C-w) (erase-to! (if (= c (bol v c))
                             (max 0 (sub1 c))
                             (max (bol v c) (word-backward (vim-buf v) c 1 (vim-keywords v) #f))))]
       [(C-u) (erase-to! (bol v c))]
       [else
        ;; typing somewhere else, after a click or an arrow key, is a new insertion
        (define s (vim-session v))
        (unless (<= (session-start s) c (session-end s))
          (set-session-start! s c)
          (set-session-end! s c)
          (set-session-erased! s 0))
        (open-group! v)
        'pass])]))

;; ---- visual mode ----

(define (start-visual! v anchor cursor [mode 'visual])
  (set-vim-mode! v mode)
  (set-vim-anchor! v anchor)
  (set-vim-cursor! v cursor))

(define (leave-visual! v)
  (when (visual? v)
    (set-vim-last-visual! v (list (vim-mode v) (vim-anchor v) (vim-cursor v)))
    (set-vim-mode! v 'normal)
    (set-vim-cursor! v (clamp (vim-buf v) (vim-cursor v)))))

;; what is selected, as a span; the end of a line can be part of it
(define (selection v)
  (define lo (min (vim-anchor v) (vim-cursor v)))
  (define hi (max (vim-anchor v) (vim-cursor v)))
  (if (eq? (vim-mode v) 'visual-line)
      (span (bol v lo) (eol v hi) 'line)
      (span lo (min (size v) (add1 hi)) 'char)))

(define (extent-of v sp)
  (match-define (span s e kind) sp)
  (define last (if (eq? kind 'line) e (max s (sub1 e))))
  (define lines (- (line-of v last) (line-of v s)))
  (list kind lines (if (zero? lines) (- e s) (- e (bol v last)))))
(define (span-of-extent v extent)
  (match-define (list kind lines columns) extent)
  (define s (vim-cursor v))
  (define l (line-start v (min (last-line v) (+ lines (line-of v s)))))
  (if (eq? kind 'line)
      (span (bol v s) (eol v l) 'line)
      (span s (max s (min (+ (if (zero? lines) s l) columns) (min (size v) (add1 (eol v l))))) 'char)))

;; ---- motions ----

;; jumps are what `` goes back over
(define jumps '(goto-line goto-first-line match paragraph paragraph-back search-next search-previous
                search-word search-word-back screen-top screen-middle screen-bottom #\/ #\? #\' #\`))

;; -> target, span or #f; op : the operator waiting for it, or #f
(define (find-target v m count op)
  (match-define (mot name arg) m)
  (define buf (vim-buf v))
  (define kws (vim-keywords v))
  (define p (vim-cursor v))
  (define n (or count 1))
  (define (exclusive q) (and q (target q 'exclusive)))
  (define (inclusive q) (and q (target q 'inclusive)))
  (define (lines-away d)
    (define l (line-of v p))
    (define to (max 0 (min (last-line v) (+ l d))))
    (and (or (zero? d) (not (= to l))) to))
  (define (vertical d)
    (define to (lines-away d))
    (define goal (or (vim-goal v) (- p (bol v p))))
    (and to (begin0 (target (at-column buf to goal (visual? v)) 'line) (set-vim-goal! v goal))))
  (define (nonblank-of l) (and l (target (nonblank v (line-start v l)) 'line)))
  (define (goto l) (nonblank-of (max 0 (min (last-line v) l))))
  (define (search pattern forward? [from p])
    (define rx (vim-pattern->regexp pattern kws))
    (define found (and rx (search-from rx (text v 0 (size v)) from n forward?)))
    (unless found
      (set-vim-message! v (format (if rx "Pattern not found: ~a" "Invalid pattern: ~a") pattern)))
    (exclusive found))
  (define (search-again same?)
    (match (vim-search v)
      [#f (set-vim-message! v "No previous search") #f]
      [(cons pattern forward?) (search pattern (if same? forward? (not forward?)))]))
  (define (search-typed forward?)
    (define pattern (if (string=? arg "") (and (vim-search v) (car (vim-search v))) arg))
    (when pattern (set-vim-search! v (cons pattern forward?)))
    (search-again #t))
  (define (search-word forward?)
    (define (next f) (for/first ([q (in-range p (eol v p))] #:when (f q)) q))
    (define word? (next (λ (q) (keyword? (char v q) kws))))
    ;; without a word, other characters do
    (define (kw? q)
      (and (<= (bol v p) q) (< q (eol v p))
           (if word? (keyword? (char v q) kws) (not (blank? (char v q))))))
    (define on (or word? (next kw?)))
    (and on
         (let* ([s (let loop ([q on]) (if (and (> q (bol v p)) (kw? (sub1 q))) (loop (sub1 q)) q))]
                [e (let loop ([q on]) (if (kw? q) (loop (add1 q)) q))]
                [pattern (whole-word (text v s e) (and word? #t))])
           (set-vim-search! v (cons pattern forward?))
           (search pattern forward? s))))
  (define (find-on-line kind c again?)
    (define q (find-char buf p kind c n again?))
    (and q (target q (if (memv kind '(#\f #\t)) 'inclusive 'exclusive))))
  (define (mark c)
    (define q (if (memv c '(#\` #\')) (hash-ref (vim-marks v) #\' 0) (hash-ref (vim-marks v) c #f)))
    (unless q (set-vim-message! v "Mark not set"))
    (and q (min q (size v))))
  (define (screen how)
    (nonblank-of (line-of v (send buf scroll! how count p))))
  (case name
    [(left) (and (> p (bol v p)) (exclusive (max (bol v p) (- p n))))]
    [(right)
     (define end (if (or op (visual? v) (= p (eol v p))) (eol v p) (sub1 (eol v p))))
     (and (or op (< p end)) (exclusive (min end (+ p n))))]
    [(back forth)
     (define step (if (eq? name 'back) -1 1))
     (define q
       (for/fold ([q p]) ([_ (in-range n)])
         (define next (+ q step))
         (cond [(not (<= 0 next (size v))) q]
               [(and (not op) (eqv? (char v next) #\newline) (> next (bol v next)))
                (if (<= 0 (+ next step) (size v)) (+ next step) q)]
               [else next])))
     (and (not (= q p)) (exclusive q))]
    [(down) (vertical n)]
    [(up) (vertical (- n))]
    [(next-line) (nonblank-of (lines-away n))]
    [(previous-line) (nonblank-of (lines-away (- n)))]
    [(line-down-nonblank) (nonblank-of (lines-away (sub1 n)))]
    [(line-start) (exclusive (bol v p))]
    [(first-nonblank) (exclusive (nonblank v p))]
    [(line-end last-nonblank)
     (define l (lines-away (sub1 n)))
     (define end (and l (eol v (line-start v l))))
     (cond
       [(not l) #f]
       [(eq? name 'line-end)
        (begin0 (inclusive (if (or (visual? v) (= end (line-start v l))) end (sub1 end)))
                (set-vim-goal! v 'end))]
       [else
        (define s (line-start v l))
        (inclusive (let loop ([q (max s (sub1 end))])
                     (if (and (> q s) (blank? (char v q))) (loop (sub1 q)) q)))])]
    [(column) (exclusive (at-column buf (line-of v p) (sub1 n)))]
    [(word WORD)
     (define big? (eq? name 'WORD))
     (cond
       [(and (eq? op 'change) (not (blank? (char v p))))
        (inclusive (min (word-end buf p n kws big? #t) (max 0 (sub1 (size v)))))]
       [else
        (define q (word-forward buf p n kws big? (and op #t)))
        (and (or op (not (= q p))) (exclusive q))])]
    [(word-back WORD-back)
     (and (> p 0) (exclusive (word-backward buf p n kws (eq? name 'WORD-back))))]
    [(word-end WORD-end)
     (define q (word-end buf p n kws (eq? name 'WORD-end)))
     (inclusive (if (= q (size v)) (clamp buf q) q))]
    [(word-end-back WORD-end-back)
     (and (> p 0) (inclusive (word-end-backward buf p n kws (eq? name 'WORD-end-back))))]
    [(goto-line) (goto (if count (sub1 count) (last-line v)))]
    [(goto-first-line) (goto (sub1 n))]
    [(match)
     (if count
         (and (<= 1 count 100) (goto (sub1 (quotient (+ (* count (add1 (last-line v))) 99) 100))))
         (inclusive (match-on-line buf p)))]
    [(paragraph) (exclusive (paragraph-forward buf p n))]
    [(paragraph-back) (exclusive (paragraph-backward buf p n))]
    [(screen-top screen-middle screen-bottom) (screen name)]
    [(#\f #\F #\t #\T)
     (set-vim-find! v m)
     (find-on-line name arg #f)]
    [(repeat-find repeat-find-back)
     (match (vim-find v)
       [#f #f]
       [(mot kind c)
        (define other (cdr (assv kind '((#\f . #\F) (#\F . #\f) (#\t . #\T) (#\T . #\t)))))
        (find-on-line (if (eq? name 'repeat-find) kind other) c #t)])]
    [(search-next) (search-again #t)]
    [(search-previous) (search-again #f)]
    [(#\/) (search-typed #t)]
    [(#\?) (search-typed #f)]
    [(search-word) (search-word #t)]
    [(search-word-back) (search-word #f)]
    [(#\`) (exclusive (mark arg))]
    [(#\') (define q (mark arg)) (and q (nonblank-of (line-of v q)))]
    [(inner around) (text-object buf p (eq? name 'around) arg n kws)]))

(define (run-motion! v m count)
  (define vertical? (memq (mot-name m) '(up down)))
  (define was (vim-cursor v))
  (define t (find-target v m count #f))
  (when (and t (memv (mot-name m) jumps)) (hash-set! (vim-marks v) #\' was))
  (match t
    [#f (void)]
    [(span s e kind)
     ;; asking again for the same block takes the one around it
     (define now (selection v))
     (cond
       [(and (equal? (span-start now) s) (= (span-end now) e) (memv (mot-arg m) '(#\( #\[ #\{ #\<))
             (find-target v m (add1 (or count 1)) #f))
        => (λ (t) (select-span! v t))]
       [else (select-span! v t)])]
    [(target p _)
     (set-vim-cursor! v (if (and (visual? v) (memq (mot-name m) '(line-end right up down))) p (clamp (vim-buf v) p)))
     (unless (or vertical? (eq? (mot-name m) 'line-end)) (set-vim-goal! v #f))]))

(define (select-span! v sp)
  (match-define (span s e kind) sp)
  (start-visual! v s (if (eq? kind 'line) (clamp (vim-buf v) e) (max s (sub1 e))) (if (eq? kind 'line) 'visual-line 'visual))
  (set-vim-goal! v #f))

;; ---- operators ----

(define numbered-motions
  '(match search-next search-previous paragraph paragraph-back #\/ #\? #\`))

;; What an operator covers -> (values span cursor), or #f #f
(define (operand v op motion count)
  (define p (vim-cursor v))
  (define buf (vim-buf v))
  (define (indented? q) (<= q (let loop ([q (bol v q)])
                                (if (memv (char v q) '(#\space #\tab)) (loop (add1 q)) q))))
  (define (lines a b cursor)
    (values (span (bol v (min a b)) (eol v (max a b)) 'line) cursor))
  (cond
    [(eq? motion 'line)
     (define l (line-of v p))
     (define to (+ l (sub1 (or count 1))))
     (if (and (> to l) (= l (last-line v)))
         (values #f #f)
         (lines p (line-start v (min (last-line v) to)) p))]
    [else
     ;; deleting all that is on some lines takes the lines too
     (define (whole-lines? s e)
       (and (eq? op 'delete) (not (= (bol v s) (bol v e))) (indented? s)
            (for/and ([i (in-range e (eol v e))]) (blank? (char v i)))))
     (match (find-target v motion count op)
       [#f (values #f #f)]
       [(span s e 'char) #:when (whole-lines? s e) (lines s e s)]
       [(? span? s) (values s (span-start s))]
       [(target q 'line) (lines p q (min p q))]
       [(target q kind)
        (define-values (s hi) (values (min p q) (max p q)))
        (define e
          (if (and (eq? kind 'inclusive) (char v hi) (not (eqv? (char v hi) #\newline))) (add1 hi) hi))
        (define several? (not (= (bol v s) (bol v e))))
        (cond
          ;; ending at the start of a line means ending before its line break
          [(and (eq? kind 'exclusive) several? (= e (bol v e)))
           (if (indented? s)
               (lines s (sub1 e) s)
               (values (span s (sub1 e) 'char) s))]
          [(whole-lines? s e) (lines s e s)]
          [else (values (span s e 'char) s)])])]))

;; repeat? : whether . should know
(define (remember! v c extent)
  (unless (or (vim-replay v) (vim-session v) (eq? (vim-mode v) 'insert))
    (set-vim-last-change! v (change c extent "" 0 0))))

(define (run-operator! v c)
  (match-define (cmd name count _ (opr op motion)) c)
  (define replay (vim-replay v))
  (cond
    [(eq? motion 'visual)
     (define sp
       (cond [(and replay (change-extent replay)) => (λ (x) (span-of-extent v x))]
             [else (selection v)]))
     (define lines? (memq op '(delete-lines change-lines yank-lines)))
     (define whole
       (if lines?
           (span (bol v (span-start sp)) (eol v (max (span-start sp) (sub1 (span-end sp)))) 'line)
           sp))
     (define extent (extent-of v whole))
     (leave-visual! v)
     (define plain (case op [(delete-lines) 'delete] [(change-lines) 'change] [(yank-lines) 'yank]
                     [else op]))
     (set-vim-cursor! v (span-start sp))
     (apply-operator! v c plain whole (span-start (if lines? whole sp)) #:shifts (or count 1) #:extent extent)
     (unless (eq? plain 'yank) (remember! v c extent))]
    [else
     (define-values (sp cursor) (operand v op motion count))
     (when sp
       (when (and (mot? motion) (memv (mot-name motion) jumps))
         (hash-set! (vim-marks v) #\' (vim-cursor v)))
       ;; undo comes back to here
       (set-vim-cursor! v (if (eq? motion 'line) (nonblank v cursor) cursor))
       (apply-operator! v c op sp cursor
                        #:numbered? (and (mot? motion) (memv (mot-name motion) numbered-motions) #t))
       (unless (eq? op 'yank) (remember! v c #f)))]))

(define (apply-operator! v c op sp cursor
                         #:shifts [shifts 1] #:extent [extent #f] #:numbered? [numbered? #f])
  (match-define (span s e kind) sp)
  (define name (cmd-reg c))
  (define (store!) (store-delete! v name kind (text v s e) numbered?))
  (case (if (pair? op) (car op) op)
    [(surround)
     (define line? (eq? (opr-motion (cmd-arg c)) 'line)) ; yss : without the indentation
     (define-values (from to)
       (values (if line? (nonblank v s) s)
               (let loop ([e e]) (if (and (> e s) (blank? (char v (sub1 e)))) (loop (sub1 e)) e))))
     (surround! v from to (cdr op) (and (eq? kind 'line) (not line?)))]
    [(comment)
     (toggle-comments! v (line-of v s) (line-of v (if (eq? kind 'line) e (max s (sub1 e)))))
     (move! v cursor)]
    [(yank) (store-yank! v name kind (text v s e))
            (move! v cursor)]
    [(delete)
     (unless (and (= s e) (eq? kind 'char)) (store!))
     (cond [(eq? kind 'line) (delete-lines! v s e)]
           [else (delete! v s e) (move! v s)])]
    [(change)
     (unless (and (= s e) (eq? kind 'char)) (store!))
     (open-group! v)
     (delete! v s e)
     (enter-insert! v c (if (eq? kind 'line) (indented v s) s) #:extent extent)]
    [(indent outdent)
     (define by (* shifts shift-width (if (eq? op 'indent) 1 -1)))
     (define first (line-of v s)) ; s itself may lie in what is removed
     (for ([l (in-range first (add1 (line-of v (if (eq? kind 'line) e (max s (sub1 e))))))]) (shift-line! v l by))
     (move! v (nonblank v (line-start v first)))]
    [(format)
     (define l (line-of v s))
     (reindent! v s e)
     (move! v (nonblank v (line-start v l)))]
    [else
     (define f (case op [(upper) char-upcase] [(lower) char-downcase] [else toggle-case]))
     (map-chars! v s e f)
     (move! v (if (and (eq? (opr-motion (cmd-arg c)) 'line) (= (bol v s) (bol v e)))
                  (min cursor (nonblank v cursor))
                  cursor))]))

(define (delete-lines! v s e)
  (define at (cond [(< e (size v)) (delete! v s (add1 e)) s]
                   [(> s 0) (delete! v (sub1 s) e) (sub1 s)]
                   [else (delete! v s e) s]))
  (move! v (nonblank v at)))

;; gives the empty line at p its indentation -> where text goes
(define (indented v p)
  (reindent! v p p)
  (eol v p))

(define (shift-line! v l by)
  (define s (line-start v l))
  (define e (eol v s))
  (unless (= s e)
    (if (positive? by)
        (insert! v s (make-string by #\space))
        (delete! v s (let loop ([q s])
                       (if (and (< q e) (< (- q s) (- by)) (memv (char v q) '(#\space #\tab)))
                           (loop (add1 q))
                           q))))))

(define (toggle-case c) (if (char-upper-case? c) (char-downcase c) (char-upcase c)))
(define (map-chars! v s e f)
  ;; only what changes is written, so that the rest keeps its position and style
  (for ([p (in-range s e)])
    (define old (char v p))
    (define new (f old))
    (unless (eqv? old new)
      (delete! v p (add1 p))
      (insert! v p (string new)))))

;; gc : uncomments when every line is a comment, and comments otherwise
(define (toggle-comments! v first last)
  (define rhombus? (eq? (vim-keywords v) 'plain))
  (define lines
    (for/list ([l (in-range first (add1 last))]
               #:unless (line-blank? (vim-buf v) (line-start v l)))
      l))
  (define (indentation l) (- (nonblank v (line-start v l)) (line-start v l)))
  (define (marker l) ; length of the comment sign and a space, or #f
    (define s (nonblank v (line-start v l)))
    (define m (regexp-match (if rhombus? #rx"^// ?" #rx"^;+ ?") (text v s (eol v s))))
    (and m (string-length (car m))))
  (cond
    [(null? lines) (void)]
    [(andmap marker lines)
     (for ([l lines])
       (define s (nonblank v (line-start v l)))
       (delete! v s (+ s (marker l))))]
    [else
     (define column (apply min (map indentation lines)))
     (for ([l lines]) (insert! v (+ (line-start v l) column) (if rhombus? "// " ";; ")))]))

;; ---- surround ----

;; what c stands for -> (values open close); an opening paren asks for space inside
(define (delimiters c)
  (case c
    [(#\() (values "( " " )")] [(#\) #\b) (values "(" ")")]
    [(#\[) (values "[ " " ]")] [(#\] #\r) (values "[" "]")]
    [(#\{) (values "{ " " }")] [(#\} #\B) (values "{" "}")]
    [(#\<) (values "< " " >")] [(#\> #\a) (values "<" ">")]
    [else (values (string c) (string c))]))

;; own-lines? : the delimiters go on lines before and after
(define (surround! v s e c own-lines?)
  (define-values (open close) (delimiters c))
  (cond
    [own-lines?
     (define-values (first last) (values (line-of v s) (line-of v e)))
     (insert! v e (string-append "\n" (string-trim close)))
     (insert! v s (string-append (string-trim open) "\n"))
     (reindent! v s (eol v (line-start v (+ 2 last))))
     (move! v (nonblank v (line-start v first)))]
    [else (insert! v e close)
          (insert! v s open)
          (move! v s)]))

;; the delimiters c around the cursor -> (cons open close) or #f
(define (surrounding v c n)
  (define-values (open _close) (delimiters c))
  (define o (string-ref open 0))
  (define p (vim-cursor v))
  (case o
    [(#\( #\[ #\{ #\<)
     (match (text-object (vim-buf v) p #t o n (vim-keywords v))
       [(span s e _) (cons s (sub1 e))]
       [_ #f])]
    [(#\" #\' #\`)
     (match (text-object (vim-buf v) p #f o n (vim-keywords v))
       [(span s e _) (cons (sub1 s) e)]
       [_ #f])]
    [else ; any other character, such as | or *
     (define open (for/first ([q (in-range p (sub1 (bol v p)) -1)] #:when (eqv? (char v q) o)) q))
     (define close
       (and open (for/first ([q (in-range (max (add1 open) p) (eol v p))] #:when (eqv? (char v q) o)) q)))
     (and close (cons open close))]))

;; new : character or #f to only remove -> whether there was something
(define (replace-surrounding! v old new n)
  (define found (surrounding v old n))
  (when found
    (match-define (cons s e) found)
    (define-values (open close) (if new (delimiters new) (values "" "")))
    ;; named by its opening paren, the space inside goes too
    (define spaces? (memv old '(#\( #\[ #\{ #\<)))
    (define (space? q) (memv (char v q) '(#\space #\tab)))
    (define inner-end
      (if spaces? (let loop ([q e]) (if (and (> q (add1 s)) (space? (sub1 q))) (loop (sub1 q)) q)) e))
    (define inner-start
      (if spaces? (let loop ([q (add1 s)]) (if (and (< q inner-end) (space? q)) (loop (add1 q)) q)) (add1 s)))
    (delete! v inner-end (add1 e))
    (insert! v inner-end close)
    (delete! v s inner-start)
    (insert! v s open)
    (move! v s))
  (and found #t))

;; ---- other commands ----

(define (put! v name n after?)
  (match (get-register v name)
    [#f (void)]
    [(reg 'char "") (void)]
    [(reg type str)
     (define p (vim-cursor v))
     (cond
       [(eq? type 'line)
        (define one (string-append* (add-between (make-list n str) "\n")))
        (cond [after? (define end (eol v p))
                      (insert! v end (string-append "\n" one))
                      (move! v (nonblank v (add1 end)))]
              [else (define start (bol v p))
                    (insert! v start (string-append one "\n"))
                    (move! v (nonblank v start))])]
       [else
        (define at (if (and after? (< p (eol v p))) (add1 p) p))
        (define all (string-append* (make-list n str)))
        (insert! v at all)
        (move! v (if (string-contains? str "\n") at (+ at (string-length all) -1)))])]))

(define (put-over! v name n)
  (define r (get-register v name))
  (define sp (selection v))
  (match-define (span s e kind) sp)
  (leave-visual! v)
  (when r
    (define str (string-append* (add-between (make-list n (reg-text r))
                                             (if (eq? (reg-type r) 'line) "\n" ""))))
    (store-delete! v #f kind (text v s e) #f)
    (delete! v s e)
    (cond
      [(eq? kind 'line) (insert! v s str) (move! v (nonblank v s))]
      [(eq? (reg-type r) 'line)
       (insert! v s (string-append "\n" str "\n"))
       (move! v (nonblank v (add1 s)))]
      [else (insert! v s str)
            (move! v (if (string-contains? str "\n") s (max s (+ s (string-length str) -1))))])))

;; joins the n lines from the one of p on; spaced? : J, not gJ
(define (join! v p n spaced?)
  (for ([_ (in-range (max 1 (sub1 n)))])
    (define e (eol v p))
    (when (< e (size v))
      (define next
        (if spaced?
            (let loop ([q (add1 e)]) (if (memv (char v q) '(#\space #\tab)) (loop (add1 q)) q))
            (add1 e)))
      (define space?
        (and spaced? (> e (bol v p))
             (not (memv (char v (sub1 e)) '(#\space #\tab)))
             (not (memv (char v next) '(#f #\newline #\))))))
      (delete! v e next)
      (when space? (insert! v e " "))
      (set-vim-cursor! v e)))
  (move! v (vim-cursor v)))

(define (open-line! v c n below?)
  (define p (vim-cursor v))
  (open-group! v)
  (define at
    (cond [below? (insert! v (eol v p) "\n") (add1 (eol v p))]
          [else (define s (bol v p)) (insert! v s "\n") s]))
  (enter-insert! v c (indented v at) #:count n #:open? #t))

(define (undo! v redo? n)
  (for ([_ (in-range n)])
    (define-values (at before) (if redo? (send (vim-buf v) redo!) (send (vim-buf v) undo!)))
    (cond
      [(not at) (set-vim-message! v (if redo? "Already at newest change" "Already at oldest change"))]
      [(and before (= (bol v (min before (size v))) (bol v (min at (size v)))))
       (move! v before)]
      [else (move! v (nonblank v (min at (size v))))])))

(define (repeat! v count)
  (define last (vim-last-change v))
  (when last
    (define c (change-cmd last))
    (define again
      (struct-copy change last [cmd (if count (struct-copy cmd c [count count]) c)]))
    (set-vim-last-change! v again)
    (set-vim-replay! v again)
    (run! v (change-cmd again))
    (set-vim-replay! v #f)
    (set-vim-last-change! v again)))

(define (run! v c)
  (match-define (cmd name count what arg) c)
  (define n (or count 1))
  (define p (vim-cursor v))
  (define buf (vim-buf v))
  (define replay (vim-replay v))
  (define extent (and replay (change-extent replay)))
  (define (changed!) (remember! v c #f))
  ;; runs f on the selection, or on what . has to take for it
  (define (on-selection f)
    (define sp (if extent (span-of-extent v extent) (selection v)))
    (define x (extent-of v sp))
    (leave-visual! v)
    (f sp x)
    (remember! v c x))
  (define selecting? (or (visual? v) extent))
  (case what
    [(motion)
     (define tab
       (and (vim-shift-tabs? v) (not count) (not (visual? v))
            (case (mot-name arg) [(screen-top) 'previous-tab] [(screen-bottom) 'next-tab] [else #f])))
     (if tab (tell! v tab) (run-motion! v arg count))]
    [(operator) (run-operator! v c)]
    [(insert) (enter-insert! v c p #:count n)]
    [(append) (enter-insert! v c (min (eol v p) (add1 p)) #:count n)]
    [(insert-first)
     (if selecting?
         (on-selection (λ (sp x) (enter-insert! v c (bol v (span-start sp)) #:extent x)))
         (enter-insert! v c (let loop ([q (bol v p)])
                              (if (memv (char v q) '(#\space #\tab)) (loop (add1 q)) q))
                        #:count n))]
    [(append-end)
     (if selecting?
         (let ([last (max p (or (and (visual? v) (vim-anchor v)) p))])
           (on-selection
            (λ (sp x)
              (define q (if extent (max p (sub1 (span-end sp))) last))
              (enter-insert! v c (min (eol v q) (add1 q)) #:extent x))))
         (enter-insert! v c (eol v p) #:count n))]
    [(insert-last) (enter-insert! v c (min (size v) (hash-ref (vim-marks v) #\^ p)) #:count n)]
    [(open-below) (open-line! v c n #t)]
    [(open-above) (open-line! v c n #f)]
    [(unsurround) (when (replace-surrounding! v arg #f n) (changed!))]
    [(resurround) (when (replace-surrounding! v (car arg) (cdr arg) n) (changed!))]
    [(put put-before)
     (cond [(visual? v) (put-over! v name n)]
           [else (put! v name n (eq? what 'put)) (changed!)])]
    [(join join-bare)
     (define spaced? (eq? what 'join))
     (cond [selecting?
            (on-selection
             (λ (sp x)
               (define last (max (span-start sp) (sub1 (span-end sp))))
               (join! v (span-start sp) (add1 (- (line-of v last) (line-of v (span-start sp)))) spaced?)))]
           [(= (line-of v p) (last-line v)) (void)]
           [else (join! v p n spaced?) (changed!)])]
    [(replace)
     (cond [selecting?
            (on-selection
             (λ (sp x)
               (map-chars! v (span-start sp) (span-end sp) (λ (c) (if (eqv? c #\newline) c arg)))
               (move! v (span-start sp))))]
           [(<= (+ p n) (eol v p))
            (cond [(eqv? arg #\newline)
                   (delete! v p (+ p n))
                   (insert! v p "\n")
                   (reindent! v (add1 p) (add1 p))
                   (move! v (nonblank v (add1 p)))]
                  [else (map-chars! v p (+ p n) (λ (_) arg))
                        (move! v (+ p n -1))])
            (changed!)])]
    [(toggle-char)
     (define end (min (eol v p) (+ p n)))
     (map-chars! v p end toggle-case)
     (move! v end)
     (changed!)]
    [(visual visual-line)
     (cond [(eq? what (vim-mode v)) (leave-visual! v)]
           [(visual? v) (set-vim-mode! v what)]
           [else (start-visual! v p p what)])]
    [(swap-ends) (define a (vim-anchor v)) (set-vim-anchor! v p) (set-vim-cursor! v a)]
    [(reselect)
     (match (vim-last-visual v)
       [(list mode a b) (start-visual! v (min a (size v)) (min b (size v)) mode)]
       [_ (void)])]
    [(undo) (undo! v #f n)]
    [(redo) (undo! v #t n)]
    [(repeat) (repeat! v count)]
    [(mark) (hash-set! (vim-marks v) (if (eqv? arg #\`) #\' arg) p)]
    [(half-down half-up page-down page-up line-down line-up scroll-top scroll-center scroll-bottom)
     (set-vim-cursor! v (clamp buf (send buf scroll! what count p)))]
    [(next-tab previous-tab definition
      window-left window-down window-up window-right window-next) (tell! v what)]
    [(ex)
     (cond [(string->number arg)
            => (λ (l) (when (exact-nonnegative-integer? l)
                        (run-motion! v (mot 'goto-line #f) (max 1 l))))]
           [(string=? arg "$") (run-motion! v (mot 'goto-line #f) #f)]
           [(string=? (string-trim arg) "") (void)]
           [else (tell! v (string-trim arg))])])
  (unless (eq? (vim-mode v) 'insert) (close-group! v)))

(define (tell! v what)
  (set-vim-message! v (or (send (vim-buf v) command! what) "")))
