#lang racket/base
;; Vim patterns as Racket regexps, and looking for them.
(require racket/list racket/string)
(provide vim-pattern->regexp search-from whole-word)

(define (keyword-class keywords)
  (if (eq? keywords 'lisp) "[^][(){}\",'`;|\\\\\\s]" "(?:\\p{L}|\\p{N}|_)"))

;; "magic" patterns: . * [] ^ $ are special by themselves, the rest after a \
;; -> regexp, or #f when it is malformed
(define (vim-pattern->regexp pattern keywords)
  (define kw (keyword-class keywords))
  (define ignore-case? (string-contains? pattern "\\c"))
  (define out
    (let loop ([cs (string->list (string-replace pattern "\\c" ""))] [start? #t])
      (cond
        [(null? cs) ""]
        [(and (eqv? (car cs) #\\) (pair? (cdr cs)))
         (define c (cadr cs))
         (string-append
          (case c
            [(#\<) (format "(?<!~a)(?=~a)" kw kw)]
            [(#\>) (format "(?<=~a)(?!~a)" kw kw)]
            [(#\+ #\? #\| #\( #\) #\{) (string c)]
            [(#\=) "?"]
            [(#\s #\S #\d #\D #\w #\W) (string #\\ c)]
            [(#\n) "\n"]
            [(#\t) "\t"]
            [else (regexp-quote (string c))])
          (loop (cddr cs) (and (memv c '(#\( #\|)) #t)))]
        [(and start? (eqv? (car cs) #\*)) (string-append "\\*" (loop (cdr cs) #f))]
        [(memv (car cs) '(#\. #\* #\[ #\] #\^ #\$ #\\))
         (string-append (string (car cs)) (loop (cdr cs) (eqv? (car cs) #\^)))]
        [(memv (car cs) (string->list "+?|(){}"))
         (string-append "\\" (string (car cs)) (loop (cdr cs) #f))]
        [else (string-append (string (car cs)) (loop (cdr cs) #f))])))
  (with-handlers ([exn:fail? (λ (_) #f)])
    (pregexp (string-append (if ignore-case? "(?mi:" "(?m:") out ")"))))

(define (whole-word word [bounded? #t])
  (define quoted (regexp-replace* #rx"[].*^$\\[]" word "\\\\&"))
  (if bounded? (string-append "\\<" quoted "\\>") quoted))

;; The nth match after (or before) pos, going round the end. -> position or #f
(define (search-from rx text pos n forward?)
  (define starts
    (remove-duplicates (map car (regexp-match-positions* rx text))))
  (define-values (before after)
    (values (filter (λ (s) (< s pos)) starts) (filter (λ (s) (> s pos)) starts)))
  (define here (filter (λ (s) (= s pos)) starts))
  (define order
    (if forward? (append after before here) (append (reverse before) (reverse after) here)))
  (and (pair? order) (list-ref order (modulo (sub1 n) (length order)))))

(module+ test
  (require rackunit)
  (define (at pattern text [pos 0] [keywords 'lisp])
    (search-from (vim-pattern->regexp pattern keywords) text pos 1 #t))
  (check-equal? (at "(f" "a (f x)") 2)
  (check-equal? (at "\\<foo\\>" "x foo-bar foo") 10)
  (check-equal? (at "\\<foo\\>" "x foo-bar foo" 0 'plain) 2)
  (check-equal? (at "a\\+$" "ba\nbaa") 1)
  (check-equal? (at "FOO\\c" "a foo") 2)
  (check-equal? (at (whole-word "list*") "x list list*") 7)
  (check-false (vim-pattern->regexp "\\(a" 'plain)))
