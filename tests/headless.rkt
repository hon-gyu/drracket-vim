#lang racket/base
;; Typing keys at the engine without an editor.
(require racket/class "../private/buffer.rkt" "../private/engine.rkt" "../private/motion.rkt")
(provide run string->keys)

;; "ihi<esc>" -> '(#\i #\h #\i escape)
(define (string->keys str)
  (let loop ([s str])
    (cond [(string=? s "") '()]
          [(regexp-match #rx"^<(esc|cr|bs|lt|C-.)>(.*)$" s)
           => (λ (m)
                (cons (case (cadr m)
                        [("esc") 'escape] [("cr") 'enter] [("bs") 'backspace] [("lt") #\<]
                        [else (string->symbol (cadr m))])
                      (loop (caddr m))))]
          [else (cons (string-ref s 0) (loop (substring s 1)))])))

;; what an editor does with a key in insert mode
(define (type! v buf key)
  (define p (vim-cursor v))
  (define str (cond [(char? key) (string key)] [(eq? key 'enter) "\n"] [else #f]))
  (cond [str (send buf insert! p str) (set-vim-cursor! v (add1 p))]
        [(and (eq? key 'backspace) (> p 0))
         (send buf delete! (sub1 p) p) (set-vim-cursor! v (sub1 p))]))

;; -> (list text cursor-position mode)
(define (run text cursor keys #:keywords [keywords 'plain] #:before [before ""]
             #:system-clipboard? [system-clipboard? #f] #:clipboard [clipboard ""] #:shift-tabs? [shift-tabs? #f]
             #:commands [commands void])
  (define v #f)
  (define buf
    (new string-buffer% [contents text]
         [on-insert (λ (p n) (note-insert! v p n))]
         [on-delete (λ (p n) (note-delete! v p n))]))
  (set! v (make-vim buf #:keywords keywords))
  (set-vim-system-clipboard?! v system-clipboard?)
  (send buf set-clipboard! clipboard)
  (set-vim-shift-tabs?! v shift-tabs?)
  (define (feed-all! keys)
    (for ([k (string->keys keys)])
      (when (eq? 'pass (feed! v k)) (type! v buf k))))
  (feed-all! before)
  (set-vim-cursor! v (clamp buf cursor))
  (feed-all! keys)
  (commands (reverse (get-field commands buf)))
  (list (get-field contents buf) (vim-cursor v) (vim-mode v)))
