#lang racket/base
;; Runs random commands here and in the real vim, and prints where they differ:
;;   racket tests/compare-vim.rkt [how-many] [seed]
(require racket/file racket/list racket/match racket/port racket/string racket/system
         "headless.rkt")
(provide compare vim-results)

(define vim-program (or (getenv "VIM_PROGRAM") "/usr/bin/vim"))

(define (vim-quote s) (string-append "'" (string-replace s "'" "''") "'"))
(define (vim-keys s)
  (string-append
   "\""
   (string-append*
    (for/list ([k (string->keys s)])
      (case k
        [(escape) "\\<esc>"] [(enter) "\\<cr>"] [(backspace) "\\<bs>"]
        [(#\") "\\\""] [(#\\) "\\\\"]
        [else (if (char? k) (string k) (format "\\<~a>" k))])))
   "\""))

;; cases : (list text position keys) -> (list text position)
(define (vim-results cases)
  (define dir (make-temporary-directory))
  (define script (build-path dir "run.vim"))
  (define out (build-path dir "out"))
  (with-output-to-file script
    (λ ()
      (printf "set nocp noai nosi sw=2 et ww=b,s bs=indent,eol,start ul=1000 sol ws nosmd tw=0\n")
      (printf "let g:out=[]\n")
      (for ([c cases])
        (match-define (list text pos keys) c)
        (define before (substring text 0 pos))
        (define lines-before (regexp-split #rx"\n" before))
        (define-values (line col)
          (values (length lines-before) (add1 (string-length (last lines-before)))))
        (printf "enew!\nset ul=-1\ncall setline(1,[~a])\n"
                (string-join (map vim-quote (string-split text "\n" #:trim? #f)) ","))
        (printf "let @\"='' | let @a='' | let @b='' | let @-='' | for i in range(0,9) | call setreg(i,'') | endfor\n")
        (printf "let @/='zzz'\nset ul=1000\n")
        (printf "exe \"normal! i\\<esc>yl\"\n") ; so that . has nothing left from the case before
        (printf "call cursor(~a,~a)\n" line col)
        (printf "silent! call feedkeys(~a,'xt')\n" (vim-keys keys))
        (printf "call add(g:out, json_encode([getline(1,'$'),line('.'),col('.')]))\n"))
      (printf "call writefile(g:out,~a)\nqa!\n" (vim-quote (path->string out))))
    #:exists 'truncate)
  (parameterize ([current-output-port (open-output-nowhere)]
                 [current-error-port (open-output-nowhere)]
                 [current-input-port (open-input-string "")])
    (system* vim-program "-u" "NONE" "-i" "NONE" "-n" "-es" "-S" (path->string script)))
  (define results
    (for/list ([l (file->lines out)])
      (match-define (list lines row col) (read-json-ish l))
      (define text (string-join lines "\n"))
      (list text
            (+ (for/sum ([s (take lines (sub1 row))]) (add1 (string-length s))) (max 0 (sub1 col))))))
  (delete-directory/files dir)
  results)
(define read-json-ish (dynamic-require 'json 'string->jsexpr))

;; -> cases that differ: (list case vim's ours)
(define (compare cases)
  (for/list ([c cases] [theirs (vim-results cases)]
             #:do [(define ours
                     (with-handlers ([exn:fail? (λ (e) (list 'crash (exn-message e)))])
                       (take (run (first c) (second c) (third c) #:before "i<esc>yl") 2)))]
             #:unless (equal? ours theirs))
    (list c theirs ours)))

;; ---- random cases ----

(define texts
  '("foo bar(baz, qux) end\n  second line; x\n\nlast \"one two\" here"
    "a\n\nb c\n   \n  d.e  f  \ng"
    "(one (two three) four)\n{\n  inner x\n  y\n}\ntail"
    "fn f(x) {\n  a-b [1, 2]\n}\n\n\nnew para\nmore 'q' text\n\nend"
    "single line only, no newline"
    "word\n  indented\n    more\nback"))
(define (pick . xs) (list-ref xs (random (length xs))))
(define (pick* xs) (list-ref xs (random (length xs))))
(define (count) (pick "" "" "" "" "2" "3"))
(define (motion)
  (pick* '("w" "w" "W" "b" "B" "e" "E" "ge" "gE" "h" "l" "j" "k" "0" "^" "$" "{" "}" "%" "gg" "G" "fo"
           "te" "Fe" "To" "_" "+" "-" "g_" "/o<cr>" "?e<cr>" "/e<cr>n" "?e<cr>N" "*" "#" "|" "fo;" "ta;" "To;" "Fe," "te2;")))
(define (object)
  (string-append (pick "i" "a") (pick* '("w" "w" "W" "p" "\"" "'" "(" "b" "{" "[" "B"))))
(define (op) (pick* '("d" "d" "c" "y" ">" "<lt>" "gu" "gU" "g~")))
(define (reg) (pick "" "" "" "" "\"a" "\"A" "\"_"))
(define (typed) (pick "X" "new" "" "a b" "p<bs>q" "l1<cr>l2" "<bs><bs>Z"))
(define (end-of o) (if (string=? o "c") (string-append (typed) "<esc>") ""))
;; something for . to repeat
(define (change)
  (define o (pick* '("d" "c" ">" "gU")))
  (match (random 5)
    [0 (string-append (count) o (motion) (end-of o) )]
    [1 (string-append o (object) (end-of o))]
    [2 (string-append (count) (pick "i" "a" "A" "o" "O" "s") (typed) "<esc>")]
    [3 (string-append "v" (motion) (pick "d" "U" ">" "rZ"))]
    [4 (string-append (count) (pick "x" "~" "J" "dd"))]))
(define (command)
  (define o (op))
  (match (random 14)
    [(or 0 1 2) (string-append (count) (motion))]
    [(or 3 4) (string-append (reg) (count) o (count) (motion) (end-of o))]
    [(or 5 6) (string-append (reg) o (object) (end-of o))]
    [7 (string-append (reg) (count) (pick* '("dd" "yy" ">>" "<lt><lt>" "x" "X" "D" "~" "J" "gJ" "guu" "gUU"
                                             "rZ")))]
    [8 (string-append (count) (pick* '("i" "a" "I" "A" "o" "O" "s" "cc" "C" "S")) (typed) "<esc>")]
    [9 (string-append (pick "" "" "\"a" "\"1" "\"-" "\"0") (count) (pick "p" "P"))]
    [10 (pick "u" "u" "u<C-r>" "uu")]
    [11 (string-append (change) (pick "" (motion)) ".")]
    [12 (define vo (pick* '("d" "c" "y" ">" "<lt>" "u" "U" "~" "J" "x" "D" "Y" "p" "rQ" "I" "s" "C" "o")))
        (string-append (pick "v" "v" "V") (pick (motion) (object) "") (pick (motion) "" "")
                       vo (if (member vo '("c" "I" "A" "s" "C")) (string-append (typed) "<esc>") "<esc>"))]
    [13 (pick "ma" "`a" "'a" "``" "gv<esc>" "gi+<esc>")]))

(module+ main
  (define args (current-command-line-arguments))
  (define n (if (> (vector-length args) 0) (string->number (vector-ref args 0)) 500))
  (define size (if (> (vector-length args) 2) (string->number (vector-ref args 2)) 3))
  (random-seed (if (> (vector-length args) 1) (string->number (vector-ref args 1)) 1))
;; corners where vim's own behaviour is an accident: an empty range still changes one
  ;; character (gU0 in column 0), joining past the end goes to column 0, . after v$;
  ;; visual A is left out of the commands too, it lands before or after the last character
  (define (accident? keys)
    (or (regexp-match? #rx"v[$].*[.]|g[uU~][23]?(0|\\^|{|h|[|])|3g?J" keys)))
  (define cases
    (for/list ([_ n])
      (define text (pick* texts))
      (define pos
        (let loop () ; on a character, as normal mode has it
          (define p (random (string-length text)))
          (if (char=? (string-ref text p) #\newline) (loop) p)))
      (let again ()
        (define keys (string-append* (for/list ([_ (add1 (random size))]) (command))))
        (if (accident? keys) (again) (list text pos keys)))))
  (define bad (sort (compare cases) < #:key (λ (d) (string-length (third (first d))))))
  (for ([d (take bad (min 25 (length bad)))])
    (printf "~s\n  vim  ~s\n  ours ~s\n" (first d) (second d) (third d)))
  (printf "~a of ~a differ\n" (length bad) n))
