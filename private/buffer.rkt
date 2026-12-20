#lang racket/base
;; What the vim engine needs from an editor, and an implementation over a plain
;; string. The engine never touches DrRacket: see editor.rkt for the other one.
;;
;; Positions count characters from 0. The position of a newline doubles as
;; "past the end of that line", like vim's NUL column.
(require racket/class racket/string)
(provide buffer<%> string-buffer% flat-match-paren)

(define buffer<%>
  (interface ()
    size           ; -> nat
    char           ; pos -> char or #f at the end
    text           ; start end -> string
    insert!        ; pos string -> void
    delete!        ; start end -> void
    bol eol        ; pos -> pos
    line-of        ; pos -> line number from 0
    line-start     ; line number -> pos
    last-line      ; -> line number
    match-paren    ; pos -> pos of the matching paren or #f
    reindent!      ; start end -> void, by the rules of the language
    begin-group!   ; cursor -> void, start of one undo step
    end-group!     ; -> void
    undo! redo!    ; -> (values changed-pos cursor-before), both #f if nothing to do
    clipboard      ; -> string
    set-clipboard! ; string -> void
    scroll!        ; symbol (or nat #f) cursor -> new cursor
    command!))     ; symbol-or-string -> message string or #f (:w, gt, gd, ...)

(define pairs '((#\( . #\)) (#\[ . #\]) (#\{ . #\}) (#\< . #\>)))

;; Matches by counting, knowing nothing about strings or comments.
(define (flat-match-paren char-at pos)
  (define c (char-at pos))
  (define (scan other step)
    (let loop ([p (+ pos step)] [depth 0])
      (define d (and (>= p 0) (char-at p)))
      (cond [(not d) #f]
            [(eqv? d c) (loop (+ p step) (add1 depth))]
            [(not (eqv? d other)) (loop (+ p step) depth)]
            [(zero? depth) p]
            [else (loop (+ p step) (sub1 depth))])))
  (for/or ([pr (in-list pairs)])
    (cond [(eqv? c (car pr)) (scan (cdr pr) 1)]
          [(eqv? c (cdr pr)) (scan (car pr) -1)]
          [else #f])))

(define string-buffer%
  (class* object% (buffer<%>)
    (init-field [contents ""]
                [on-insert void]   ; pos length ->
                [on-delete void])
    (field [commands '()])
    (define undos '())
    (define redos '())
    (define group #f) ; (cons contents cursor)
    (define clip "")
    (super-new)
    (define/public (size) (string-length contents))
    (define/public (char p) (and (< -1 p (size)) (string-ref contents p)))
    (define/public (text s e) (substring contents s e))
    (define/public (insert! p str)
      (set! contents (string-append (text 0 p) str (text p (size))))
      (on-insert p (string-length str)))
    (define/public (delete! s e)
      (set! contents (string-append (text 0 s) (text e (size))))
      (on-delete s (- e s)))
    (define/public (bol p)
      (let loop ([p p]) (if (or (zero? p) (eqv? (char (sub1 p)) #\newline)) p (loop (sub1 p)))))
    (define/public (eol p)
      (let loop ([p p]) (if (memv (char p) '(#f #\newline)) p (loop (add1 p)))))
    (define/public (line-of p)
      (for/sum ([c (in-string contents 0 p)]) (if (eqv? c #\newline) 1 0)))
    (define/public (last-line) (line-of (size)))
    (define/public (line-start n)
      (for/fold ([p 0]) ([_ (in-range n)]) (add1 (eol p))))
    (define/public (match-paren p) (flat-match-paren (λ (q) (char q)) p))
    (define/public (reindent! s e) (void))
    (define/public (begin-group! cursor) (set! group (cons contents cursor)))
    (define/public (end-group!)
      (unless (equal? (car group) contents)
        (set! undos (cons group undos))
        (set! redos '()))
      (set! group #f))
    (define/private (first-difference a b)
      (or (for/first ([x (in-string a)] [y (in-string b)] [i (in-naturals)]
                      #:unless (char=? x y)) i)
          (min (string-length a) (string-length b))))
    (define/public (undo!)
      (cond [(null? undos) (values #f #f)]
            [else
             (define u (car undos))
             (define at (first-difference contents (car u)))
             (set! undos (cdr undos))
             (set! redos (cons (cons contents (cdr u)) redos))
             (set! contents (car u))
             (values at (cdr u))]))
    (define/public (redo!)
      (cond [(null? redos) (values #f #f)]
            [else
             (define r (car redos))
             (define at (first-difference contents (car r)))
             (set! redos (cdr redos))
             (set! undos (cons (cons contents (cdr r)) undos))
             (set! contents (car r))
             (values at (cdr r))]))
    (define/public (clipboard) clip)
    (define/public (set-clipboard! s) (set! clip s))
    (define/public (scroll! how n cursor) cursor)
    (define/public (command! c) (set! commands (cons c commands)) #f)))
