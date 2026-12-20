#lang racket/base
;; Cases worth keeping in sight. tests/compare-vim.rkt checks far more of them
;; against the real vim; what vim does not have by itself is only here.
(require rackunit "headless.rkt")

(define-check (check-vim text cursor keys expected expected-cursor)
  (define got (run text cursor keys #:keywords 'lisp))
  (unless (equal? got (list expected expected-cursor 'normal))
    (with-check-info (['keys keys] ['got got]) (fail-check))))

(test-case "operators take any motion, object and count"
  (check-vim "a b c d e" 0 "d2w" "c d e" 0)
  (check-vim "a b c d e f g" 0 "2d2w" "e f g" 0)
  (check-vim "say \"hello you\" now" 7 "di\"" "say \"\" now" 5)
  (check-vim "(f (g x) y)" 4 "ci(z<esc>" "(f (z) y)" 4)
  (check-vim "(f (g x) y)" 4 "2di(" "()" 1)
  (check-vim "foo bar" 0 "de" " bar" 0)
  (check-vim "one\ntwo\nthree" 0 "dj" "three" 0)
  (check-vim "foo, bar" 0 "dt," ", bar" 0)
  (check-vim "a foo b foo c" 0 "d/foo<cr>" "foo b foo c" 0))

(test-case ". repeats the whole change"
  (check-vim "a b c" 0 "cwxy<esc>w.w." "xy xy xy" 7)
  (check-vim "one\ntwo" 0 "A;<esc>j." "one;\ntwo;" 8)
  (check-vim "a b c d" 0 "dw2." "d" 0)
  (check-vim "x" 0 "oy<esc>." "x\ny\ny" 4)
  (check-vim "abcdef" 0 "vld." "ef" 0))

(test-case "registers"
  (check-vim "a b" 0 "\"qyiwwviw\"qp" "a a" 2)
  (check-vim "one\ntwo" 0 "yyjddk\"0p" "one\none" 4)
  (check-vim "a b c" 0 "yiww\"_dwP" "a ac" 2)
  (check-vim "one two" 0 "\"+yiw$\"+p" "one twoone" 9)
  (check-vim "ab" 0 "ylA<C-r>\"<esc>" "aba" 2))

(test-case "searching"
  (check-vim "foo-bar foo foo-bar" 0 "*" "foo-bar foo foo-bar" 12)
  (check-vim "a (f) (f)" 0 "/(f<cr>n" "a (f) (f)" 6)
  (check-vim "a b a b" 0 "/b<cr>N" "a b a b" 6)
  (check-vim "a bc" 0 "/bx<bs>c<cr>" "a bc" 2)
  (check-vim "a b" 0 "/b<esc>x" " b" 0))

(test-case "surround"
  (check-vim "foo bar" 0 "ysiw)" "(foo) bar" 0)
  (check-vim "foo bar" 0 "ysiw(" "( foo ) bar" 0)
  (check-vim "foo bar" 0 "ysw]" "[foo] bar" 0)
  (check-vim "  foo bar" 4 "yss)" "  (foo bar)" 2)
  (check-vim "foo bar" 0 "ysiw)W." "(foo) (bar)" 6)
  (check-vim "a (b c) d" 4 "ds)" "a b c d" 2)
  (check-vim "a ( b ) d" 4 "ds(" "a b d" 2)
  (check-vim "a (b c) d" 4 "cs)]" "a [b c] d" 2)
  (check-vim "a \"b\" d" 3 "cs\"'" "a 'b' d" 2)
  (check-vim "((a) b)" 2 "2ds)" "(a) b" 0)
  (check-vim "foo bar" 0 "veS\"" "\"foo\" bar" 0)
  (check-vim "a\nb" 0 "VjS}" "{\na\nb\n}" 0)
  (check-vim "a b" 0 "ds)" "a b" 0)
  (check-vim "a |b| c" 3 "ds|" "a b c" 2)
  (check-vim "foo" 0 "ysiw)u" "foo" 0))

(test-case "comments"
  (check-vim "  a\n\n    b" 2 "gcG" "  ;; a\n\n  ;;   b" 2)
  (check-vim "  ;; a\n\n  ;;   b" 2 "gcG" "  a\n\n    b" 2)
  (check-vim "a\nb" 0 "gccj." ";; a\n;; b" 5)
  (check-vim "a\nb" 0 "Vjgc" ";; a\n;; b" 0)
  (check-equal? (car (run "a" 0 "gcc")) "// a"))

(test-case "nothing happens where a command cannot apply"
  (check-vim "" 0 "xdwp.u" "" 0)
  (check-vim "abc" 0 "dfz" "abc" 0)
  (check-vim "abc" 0 "dsqx" "bc" 0))

(test-case "with the system clipboard, plain y, d and p use it"
  (define (with clipboard text keys)
    (car (run text 0 keys #:system-clipboard? #t #:clipboard clipboard)))
  (check-equal? (with "X" "ab" "p") "aXb")
  (check-equal? (with "X\n" "ab" "p") "ab\nX")
  (check-equal? (with "X" "a b" "yiwwviwp") "a a")
  (check-equal? (with "X" "a b" "\"_dwp") "bX")
  (check-equal? (with "X" "a b" "\"qyiw$p") "a bX") ; a named register leaves the clipboard alone
  (check-equal? (with "X" "a\nb" "yyp") "a\na\nb")
  (check-equal? (with "X" "a\nb" "v$yP") "a\na\nb")
  (check-equal? (car (run "ab" 0 "p" #:clipboard "X")) "ab"))

(test-case "windows and tabs"
  (define (commands keys shift-tabs?)
    (define got #f)
    (run "a\nb" 0 keys #:shift-tabs? shift-tabs? #:commands (λ (cs) (set! got cs)))
    got)
  (check-equal? (commands "<C-h><C-j><C-k><C-l>" #f)
                '(window-left window-down window-up window-right))
  (check-equal? (commands "<C-w>j<C-w><C-w>gtgT" #f) '(window-down window-next next-tab previous-tab))
  (check-equal? (commands "HL" #f) '())
  (check-equal? (commands "HL" #t) '(previous-tab next-tab))
  (check-equal? (commands "dLvH<esc>" #t) '()))
