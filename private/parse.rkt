#lang racket/base
;; Keys to commands, as a pure function: the engine collects keys and asks
;; again after each one, so an unfinished command is just a list of keys.
;;
;; A key is a character, or a symbol: escape enter backspace left C-d ...
(require racket/list)
(provide parse (struct-out cmd) (struct-out mot) (struct-out opr))

;; count is #f when none was typed
(struct cmd (reg count name arg) #:transparent)
(struct mot (name arg) #:transparent) ; arg : char, string or #f
(struct opr (op motion) #:transparent) ; op : symbol, or (cons 'surround char)
;; motion : mot, 'line (dd) or 'visual

(define operators
  (hasheqv #\d 'delete #\c 'change #\y 'yank #\> 'indent #\< 'outdent #\= 'format))
(define g-operators (hasheqv #\u 'lower #\U 'upper #\~ 'toggle #\c 'comment))

(define motions
  (hasheqv #\h 'left 'left 'left 'backspace 'back #\l 'right 'right 'right #\space 'forth
           #\j 'down 'down 'down 'C-n 'down #\k 'up 'up 'up 'C-p 'up
           #\0 'line-start 'home 'line-start #\^ 'first-nonblank #\$ 'line-end 'end 'line-end
           #\_ 'line-down-nonblank #\+ 'next-line 'enter 'next-line #\- 'previous-line
           #\| 'column #\w 'word #\W 'WORD #\b 'word-back #\B 'WORD-back
           #\e 'word-end #\E 'WORD-end #\G 'goto-line #\% 'match
           #\{ 'paragraph-back #\} 'paragraph #\; 'repeat-find #\, 'repeat-find-back
           #\n 'search-next #\N 'search-previous #\* 'search-word #\# 'search-word-back
           #\H 'screen-top #\M 'screen-middle #\L 'screen-bottom))
(define g-motions
  (hasheqv #\g 'goto-first-line #\e 'word-end-back #\E 'WORD-end-back #\_ 'last-nonblank
           #\j 'down #\k 'up #\0 'line-start #\$ 'line-end))

(define simple
  (hasheqv #\i 'insert #\a 'append #\I 'insert-first #\A 'append-end
           #\o 'open-below #\O 'open-above #\p 'put #\P 'put-before #\J 'join
           #\u 'undo 'C-r 'redo #\. 'repeat #\~ 'toggle-char #\v 'visual #\V 'visual-line
           'C-d 'half-down 'C-u 'half-up 'C-f 'page-down 'next 'page-down
           'C-b 'page-up 'prior 'page-up 'C-e 'line-down 'C-y 'line-up
           'C-h 'window-left 'C-j 'window-down 'C-k 'window-up 'C-l 'window-right))
;; after Ctrl-w
(define windows
  (hasheqv #\h 'window-left #\j 'window-down #\k 'window-up #\l 'window-right #\w 'window-next
           'C-h 'window-left 'C-j 'window-down 'C-k 'window-up 'C-l 'window-right 'C-w 'window-next
           'left 'window-left 'down 'window-down 'up 'window-up 'right 'window-right))
(define g-simple
  (hasheqv #\J 'join-bare #\v 'reselect #\i 'insert-last #\t 'next-tab #\T 'previous-tab
           #\d 'definition))
(define z-simple (hasheqv #\t 'scroll-top #\z 'scroll-center #\b 'scroll-bottom))

;; x is dl, D is d$, and so on
(define shorthands
  (hasheqv #\x (opr 'delete (mot 'right #f)) 'delete (opr 'delete (mot 'right #f))
           #\X (opr 'delete (mot 'left #f))
           #\D (opr 'delete (mot 'line-end #f)) #\C (opr 'change (mot 'line-end #f))
           #\s (opr 'change (mot 'right #f)) #\S (opr 'change 'line) #\Y (opr 'yank (mot 'line-end #f)))) ; like neovim, not yy
;; in visual mode upper case takes whole lines
(define visual-operators
  (hasheqv #\x 'delete 'delete 'delete 'backspace 'delete #\s 'change #\u 'lower #\U 'upper #\~ 'toggle
           #\X 'delete-lines #\D 'delete-lines #\R 'change-lines
           #\C 'change-lines #\Y 'yank-lines))

(define objects
  (hasheqv #\w 'word #\W 'WORD #\p 'paragraph #\" #\" #\' #\' #\` #\`
           #\( #\( #\) #\( #\b #\( #\[ #\[ #\] #\[ #\{ #\{ #\} #\{ #\B #\{ #\< #\< #\> #\<))

(define (digit k) (and (char? k) (char<=? #\0 k #\9) (- (char->integer k) 48)))

;; -> cmd, #f (no such command), 'more, or 'line (more, and typing a : or / line)
(define (parse keys visual?)
  (let/ec return
    (define left keys)
    (define (next! [missing 'more])
      (when (null? left) (return missing))
      (begin0 (car left) (set! left (cdr left))))
    (define (char!)
      (define k (next!))
      (cond [(char? k) k] [(eq? k 'enter) #\newline] [else (return #f)]))
    (define (line!)
      (let loop ([acc '()])
        (define k (next! 'line))
        (cond [(eq? k 'enter) (list->string (reverse acc))]
              [(char? k) (loop (cons k acc))]
              [else (loop acc)])))
    ;; -> (values count key-after)
    (define (count!)
      (let loop ([n #f])
        (define k (next!))
        (define d (digit k))
        (if (and d (or n (positive? d)))
            (loop (min 999999 (+ d (* 10 (or n 0)))))
            (values n k))))
    (define (times a b) (if (or a b) (* (or a 1) (or b 1)) #f))
    (define (motion k) ; -> mot or #f
      (case k
        [(#\f #\F #\t #\T #\' #\`) (mot k (char!))]
        [(#\/ #\?) (mot k (line!))]
        [else (define name (hash-ref motions k #f)) (and name (mot name #f))]))
    (define (object k)
      (define o (hash-ref objects (next!) (λ () (return #f))))
      (mot (if (eqv? k #\i) 'inner 'around) o))
    (define (operator reg n op doubled)
      (define-values (m k) (count!))
      (define total (times n m))
      (cond [(eqv? k (car doubled)) (cmd reg total 'operator (opr op 'line))]
            [(and (eqv? k #\s) (memq op '(yank delete change))) ; ys cs ds
             (case op
               [(delete) (cmd reg total 'unsurround (char!))]
               [(change) (let* ([old (char!)] [new (char!)]) (cmd reg total 'resurround (cons old new)))]
               [else (surround reg total)])]
            [(memv k '(#\i #\a)) (cmd reg total 'operator (opr op (object k)))]
            [(eqv? k #\g)
             (define g (next!))
             (cond [(and (pair? (cdr doubled)) (eqv? g (car doubled))) ; gugu
                    (cmd reg total 'operator (opr op 'line))]
                   [(hash-ref g-motions g #f)
                    => (λ (name) (cmd reg total 'operator (opr op (mot name #f))))]
                   [else #f])]
            [(eqv? k #\_) (cmd reg total 'operator (opr op 'line))]
            [(motion k) => (λ (m) (cmd reg total 'operator (opr op m)))]
            [else #f]))

    ;; ys motion char, yss char
    (define (surround reg n)
      (define c (operator reg n 'surround '(#\s)))
      (and c (let ([o (cmd-arg c)] [with (char!)])
               (struct-copy cmd c [arg (opr (cons 'surround with) (opr-motion o))]))))

    (define-values (reg n k)
      (let loop ([reg #f] [n #f])
        (define-values (m k) (count!))
        (if (eqv? k #\")
            (loop (char!) (times n m))
            (values reg (times n m) k))))
    (define (is name [arg #f]) (cmd reg n name arg))
    (cond
      [(and visual? (memv k '(#\i #\a))) (is 'motion (object k))]
      [(and visual? (hash-ref operators k (λ () (hash-ref visual-operators k #f))))
       => (λ (op) (is 'operator (opr op 'visual)))]
      [(and visual? (eqv? k #\o)) (is 'swap-ends)]
      [(and visual? (eqv? k #\S)) (is 'operator (opr (cons 'surround (char!)) 'visual))]
      [(hash-ref operators k #f) => (λ (op) (operator reg n op (list k)))]
      [(hash-ref shorthands k #f) => (λ (o) (is 'operator o))]
      [(hash-ref simple k #f) => is]
      [(motion k) => (λ (m) (is 'motion m))]
      [else
       (case k
         [(#\r) (is 'replace (char!))]
         [(#\m) (is 'mark (char!))]
         [(C-w) (define name (hash-ref windows (next!) #f)) (and name (is name))]
         [(#\:) (is 'ex (line!))]
         [(#\Z) (case (next!) [(#\Z) (is 'ex "x")] [else #f])]
         [(#\z) (define name (hash-ref z-simple (next!) #f)) (and name (is name))]
         [(#\g)
          (define g (next!))
          (cond [(hash-ref g-operators g #f)
                 => (λ (op) (if visual?
                                (is 'operator (opr op 'visual))
                                (operator reg n op (list g #\g))))]
                [(hash-ref g-motions g #f) => (λ (name) (is 'motion (mot name #f)))]
                [(hash-ref g-simple g #f) => is]
                [else #f])]
         [else #f])])))

(module+ test
  (require rackunit)
  (define (p str [visual? #f]) (parse (string->list str) visual?))
  (check-equal? (p "2d3w") (cmd #f 6 'operator (opr 'delete (mot 'word #f))))
  (check-equal? (p "\"add") (cmd #\a #f 'operator (opr 'delete 'line)))
  (check-equal? (p "gUU") (cmd #f #f 'operator (opr 'upper 'line)))
  (check-equal? (p "gUgU") (cmd #f #f 'operator (opr 'upper 'line)))
  (check-equal? (p "0") (cmd #f #f 'motion (mot 'line-start #f)))
  (check-equal? (p "10") 'more)
  (check-equal? (p "ci") 'more)
  (check-equal? (p "d/fo") 'line)
  (check-equal? (parse '(#\/ #\a enter) #f) (cmd #f #f 'motion (mot #\/ "a")))
  (check-equal? (p "ysiw)") (cmd #f #f 'operator (opr '(surround . #\)) (mot 'inner 'word))))
  (check-equal? (p "ysiw") 'more)
  (check-equal? (p "cs([") (cmd #f #f 'resurround '(#\( . #\[)))
  (check-equal? (p "gcc") (cmd #f #f 'operator (opr 'comment 'line)))
  (check-equal? (p "dq") #f)
  (check-equal? (p "d" #t) (cmd #f #f 'operator (opr 'delete 'visual))))
