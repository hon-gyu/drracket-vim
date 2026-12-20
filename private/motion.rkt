#lang racket/base
;; Where motions and text objects lead. Nothing here changes the buffer.
(require racket/class racket/string "buffer.rkt")
(provide (all-defined-out))

;; kind : 'exclusive 'inclusive 'line
(struct target (pos kind) #:transparent)
;; start up to, not including, end; kind : 'char 'line
(struct span (start end kind) #:transparent)

;; ---- characters that make up a word ----

;; keywords : 'plain (letters, digits, _) or 'lisp (whatever an identifier may contain)
(define (keyword? c keywords)
  (and c
       (if (eq? keywords 'lisp)
           (not (or (char-whitespace? c) (memv c (string->list "()[]{}\",'`;|\\"))))
           (or (char-alphabetic? c) (char-numeric? c) (eqv? c #\_)))))
(define (blank? c) (or (not c) (memv c '(#\newline #\space #\tab)) #f))

(define (word-class buf p keywords big?)
  (define c (send buf char p))
  (cond [(blank? c) 0] [big? 1] [(keyword? c keywords) 2] [else 1]))

;; ---- lines ----

(define (line-empty? buf p) (= (send buf bol p) (send buf eol p)))
(define (first-nonblank buf p)
  (define end (send buf eol p))
  (let loop ([q (send buf bol p)])
    (cond [(= q end) (if (= q (send buf bol p)) q (sub1 q))]
          [(blank? (send buf char q)) (loop (add1 q))]
          [else q])))
(define (line-blank? buf p)
  (for/and ([q (in-range (send buf bol p) (send buf eol p))]) (blank? (send buf char q))))
;; the cursor rests on a character unless the line is empty
(define (clamp buf p)
  (define q (max 0 (min p (send buf size))))
  (if (and (= q (send buf eol q)) (> q (send buf bol q))) (sub1 q) q))
;; past-end? : may be at the line break, as in visual mode
(define (at-column buf line column [past-end? #f])
  (define start (send buf line-start line))
  (define end (send buf eol start))
  (define p (if (eq? column 'end) end (min end (+ start column))))
  (if past-end? p (clamp buf p)))

;; ---- words ----
;; A step off the end of a line is to the position of its newline, the next one
;; to the start of the next line: the cases vim's word motions depend on.

;; stop-at-eol? : for operators, so that dw on the last word stays in the line
(define (word-forward buf start n keywords big? stop-at-eol?)
  (define (class p) (word-class buf p keywords big?))
  (define end (send buf size))
  (define (newline-at? p) (eqv? (send buf char p) #\newline))
  (let word ([start start] [n n])
    (define p start)
    (cond
      [(zero? n) p]
      [(= p end) p]
      [else
       (define last? (and stop-at-eol? (= n 1)))
       (define c (class p))
       (define after
         (if (zero? c) p (let loop ([p p]) (if (= (class p) c) (loop (add1 p)) p))))
       (word (let loop ([p after])
               (cond [(= p end) p]
                     [(positive? (class p)) p]
                     [(and last? (> p start) (newline-at? p)) p]
                     [(and (> p start) (line-empty? buf p)) p]
                     [else (loop (add1 p))]))
             (sub1 n))])))

(define (word-backward buf start n keywords big?)
  (define (class p) (word-class buf p keywords big?))
  (for/fold ([p start]) ([_ (in-range n)])
    (let skip ([p (sub1 p)])
      (cond [(<= p 0) 0]
            [(and (zero? (class p)) (line-empty? buf p)) p]
            [(zero? (class p)) (skip (sub1 p))]
            [else (define c (class p))
                  (let loop ([p p])
                    (if (and (> p 0) (= (class (sub1 p)) c)) (loop (sub1 p)) p))]))))

;; change? : cw on the last character of a word stays there
(define (word-end buf start n keywords big? [change? #f])
  (define (class p) (word-class buf p keywords big?))
  (define end (send buf size))
  (define (run-end p)
    (define c (class p))
    (let loop ([p p]) (if (and (< (add1 p) end) (= (class (add1 p)) c)) (loop (add1 p)) p)))
  (for/fold ([p start]) ([i (in-range n)])
    (cond
      [(and change? (zero? i) (positive? (class p))) (run-end p)]
      [else
       (let skip ([p (add1 p)])
         (cond [(>= p end) end]
               [(zero? (class p)) (skip (add1 p))]
               [else (run-end p)]))])))

(define (word-end-backward buf start n keywords big?)
  (define (class p) (word-class buf p keywords big?))
  (for/fold ([from start]) ([_ (in-range n)])
    (define p from)
    (define c (class p))
    (define before
      (if (zero? c) p (let loop ([p p]) (if (and (>= p 0) (= (class p) c)) (loop (sub1 p)) p))))
    (let skip ([p before])
      (cond [(<= p 0) 0]
            [(positive? (class p)) p]
            [(and (< p from) (line-empty? buf p)) p]
            [else (skip (sub1 p))]))))

;; ---- paragraphs, characters, parens ----

(define (paragraph-forward buf p n)
  (define last (send buf last-line))
  (define (empty? l) (line-empty? buf (send buf line-start l)))
  (let loop ([l (send buf line-of p)] [n n] [in-text? #f])
    (cond [(and in-text? (empty? l))
           (if (= n 1) (send buf line-start l) (loop l (sub1 n) #f))]
          [(= l last) (if (> n 1) #f (send buf size))]
          [else (loop (add1 l) n (or in-text? (not (empty? l))))])))
(define (paragraph-backward buf p n)
  (define (empty? l) (line-empty? buf (send buf line-start l)))
  (let loop ([l (send buf line-of p)] [n n] [in-text? #f])
    (cond [(and in-text? (empty? l))
           (if (= n 1) (send buf line-start l) (loop l (sub1 n) #f))]
          [(= l 0) (if (> n 1) #f 0)]
          [else (loop (sub1 l) n (or in-text? (not (empty? l))))])))

;; f F t T; again? : repeated by ; so that t does not stay where it is
(define (find-char buf start kind c n again?)
  (define step (if (memv kind '(#\f #\t)) 1 -1))
  (define till? (memv kind '(#\t #\T)))
  (define lo (send buf bol start))
  (define hi (send buf eol start))
  (define first (+ start step))
  (define from
    (if (and till? again? (= n 1) (eqv? (send buf char first) c)) (+ first step) first))
  (let loop ([p from] [n n])
    (cond [(not (and (<= lo p) (< p hi))) #f]
          [(not (eqv? (send buf char p) c)) (loop (+ p step) n)]
          [(> n 1) (loop (+ p step) (sub1 n))]
          [till? (- p step)]
          [else p])))

(define (match-on-line buf p)
  (define end (send buf eol p))
  (let loop ([q p])
    (cond [(>= q end) #f]
          [(memv (send buf char q) (string->list "()[]{}")) (send buf match-paren q)]
          [else (loop (add1 q))])))

;; -> (cons open close) around p, or #f
(define (enclosing buf p open n)
  (let loop ([q p] [n n])
    (cond [(< q 0) #f]
          [(eqv? (send buf char q) open)
           (define m (send buf match-paren q))
           (cond [(not (and m (>= m p))) (loop (sub1 q) n)]
                 [(> n 1) (loop (sub1 q) (sub1 n))]
                 [else (cons q m)])]
          [else (loop (sub1 q) n)])))

;; ---- text objects ----

(define (text-object buf p around? what n keywords)
  (case what
    [(word WORD) (word-object buf p around? n keywords (eq? what 'WORD))]
    [(paragraph) (paragraph-object buf p around? n)]
    [(#\" #\' #\`) (quote-object buf p around? what)]
    [else (paren-object buf p around? what n)]))

(define (word-object buf p around? n keywords big?)
  (define (class p) (word-class buf p keywords big?))
  (define lo (send buf bol p))
  (define hi (send buf eol p))
  (define (run-start p)
    (define c (class p))
    (let loop ([p p]) (if (and (> p lo) (= (class (sub1 p)) c)) (loop (sub1 p)) p)))
  (define (run-end p) ; exclusive
    (define c (class p))
    (let loop ([p p]) (if (and (< p hi) (= (class p) c)) (loop (add1 p)) p)))
  ;; nothing after the blanks in this line: up to the end of the next word
  (define (into-next-line start from)
    (define e (word-end buf from 1 keywords big?))
    (and (< e (send buf size)) (span start (add1 e) 'char)))
  (cond
    [(= lo hi) (if around? (into-next-line p p) (span p p 'char))]
    [else
     (define start (run-start p))
     (define on-blank? (zero? (class p)))
     ;; -> (values end blank-included?)
     (define-values (end spaced?)
       (for/fold ([e start] [spaced? #f]) ([_ (in-range n)])
         (cond [(not around?) (values (run-end e) #t)]
               [else (define one (run-end e))
                     (define two (if (< one hi)
                                     (if (or on-blank? (zero? (class one))) (run-end one) one)
                                     one))
                     (values two (> two one))])))
     (cond [(and around? on-blank? (= end (run-end start)))
            (into-next-line start (max start (sub1 end)))]
           [(or spaced? on-blank? (not around?) (= start lo)) (span start end 'char)]
           [else ; no blank after the word: take the one before, unless it is indentation
            (define before (if (zero? (class (sub1 start))) (run-start (sub1 start)) start))
            (span (if (= before lo) start before) end 'char)])]))

(define (paragraph-object buf p around? n)
  (define last (send buf last-line))
  (define (blank-line? l) (line-blank? buf (send buf line-start l)))
  (define here (send buf line-of p))
  (define on-blank? (blank-line? here))
  (define (run-last l)
    (define b (blank-line? l))
    (let loop ([l l]) (if (and (< l last) (eq? b (blank-line? (add1 l)))) (loop (add1 l)) l)))
  (define (run-first l)
    (define b (blank-line? l))
    (let loop ([l l]) (if (and (> l 0) (eq? b (blank-line? (sub1 l)))) (loop (sub1 l)) l)))
  (define first (run-first here))
  (define end
    (for/fold ([e (sub1 first)]) ([_ (in-range (if around? (* 2 n) n))])
      (and e (if (< e last) (run-last (add1 e)) (and around? (not on-blank?) e)))))
  (and end
       (let* ([spaced? (or on-blank? (blank-line? end))]
              [first (if (and around? (not spaced?) (> first 0)) (run-first (sub1 first)) first)])
         (span (send buf line-start first) (send buf eol (send buf line-start end)) 'line))))

(define (quote-object buf p around? q)
  (define lo (send buf bol p))
  (define hi (send buf eol p))
  (define quotes ; positions of the unescaped ones
    (let loop ([i lo])
      (cond [(>= i hi) '()]
            [(eqv? (send buf char i) #\\) (loop (+ i 2))]
            [(eqv? (send buf char i) q) (cons i (loop (add1 i)))]
            [else (loop (add1 i))])))
  (define pair
    (let loop ([qs quotes])
      (cond [(or (null? qs) (null? (cdr qs))) #f]
            [(<= p (cadr qs)) (cons (car qs) (cadr qs))]
            ;; between two strings: what lies there is taken as quoted, like vim does
            [(and (pair? (cddr qs)) (< (cadr qs) p (caddr qs))) (cons (cadr qs) (caddr qs))]
            [else (loop (cddr qs))])))
  (define (space? i) (memv (send buf char i) '(#\space #\tab)))
  (and pair
       (let ([open (car pair)] [close (cdr pair)])
         (cond
           [(not around?) (span (add1 open) close 'char)]
           [else
            (define after (let loop ([e (add1 close)]) (if (space? e) (loop (add1 e)) e)))
            (define before
              (if (> after (add1 close))
                  open
                  (let loop ([s open]) (if (and (> s lo) (space? (sub1 s))) (loop (sub1 s)) s))))
            (span before after 'char)]))))

;; outside of any parens, the next ones count
(define (paren-object buf p around? open n)
  (define (next-pair)
    (let loop ([q p])
      (define c (send buf char q))
      (cond [(not c) #f]
            [(and (eqv? c open) (send buf match-paren q)) => (λ (m) (cons q m))]
            [else (loop (add1 q))])))
  (define pair
    (if (memv (send buf char p) (cond [(assv open '((#\( #\)) (#\[ #\]) (#\{ #\}) (#\< #\>))) => cdr]))
        (let ([m (send buf match-paren p)])
          (and m (if (= n 1) (cons m p) (enclosing buf (sub1 m) open (sub1 n)))))
        (or (enclosing buf p open n) (next-pair))))
  (and pair
       (let ([s (car pair)] [e (cdr pair)])
         (cond
           [around? (span s (add1 e) 'char)]
           [else
            ;; a block on lines of its own loses the lines, not the line breaks around it
            (define start (if (eqv? (send buf char (add1 s)) #\newline) (+ s 2) (add1 s)))
            (define before (send buf bol e))
            (define own-line?
              (and (> before start)
                   (for/and ([i (in-range before e)]) (blank? (send buf char i)))))
            (define end (if own-line? (sub1 before) e))
            (if (and own-line? (= start (send buf bol start)))
                (span start end 'line)
                (span start (max start end) 'char))]))))
