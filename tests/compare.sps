;;; Reads generated RFC 3339, RFC 5322 and HTTP dates, valid and mutated,
;;; with this library and with Go's time.Parse, net/mail.ParseDate and
;;; net/http.ParseTime, and checks that every difference is one where Go
;;; departs from the RFC.
;;;
;;; Arguments: the go program and a scratch folder.

(import (chezscheme) (datetime))

(define arguments (command-line-arguments))
(define go (car arguments))
(define scratch (cadr arguments))

;; A fixed sequence, so each run makes the same inputs.
(define seed 7)
(define (next-random n)
  (set! seed (mod (+ (* seed 6364136223846793005) 1442695040888963407) (expt 2 64)))
  (mod (div seed 65536) n))
(define (chance percent) (< (next-random 100) percent))
(define (pick . choices) (list-ref choices (next-random (length choices))))
(define (pick-from list) (list-ref list (next-random (length list))))

(define (pad n width) (let ([s (number->string n)]) (string-append (make-string (max 0 (- width (string-length s))) #\0) s)))

(define month-names '("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))
(define day-names '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"))
(define long-day-names '("Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday" "Sunday"))

(define (random-date first-year last-year)
  (let* ([year (+ first-year (next-random (+ 1 (- last-year first-year))))]
         [month (+ 1 (next-random 12))]
         [day (+ 1 (next-random (days-in-month year month)))])
    (make-plain-date year month day)))

(define (random-rfc3339)
  (let ([d (random-date (pick 1900 0 1969) (pick 2100 9999 1971))])
    (string-append
      (pad (plain-date-year d) 4) "-" (pad (plain-date-month d) 2) "-" (pad (plain-date-day d) 2)
      (pick "T" "T" "T" "t" " ")
      (pad (next-random 24) 2) ":" (pad (next-random 60) 2) ":" (pad (if (chance 3) 60 (next-random 60)) 2)
      (if (chance 50) "" (string-append "." (pad (next-random 1000000000) (+ 1 (next-random 12)))))
      (if (chance 30)
          (pick "Z" "Z" "z")
          (string-append (pick "+" "-") (pad (next-random 24) 2) ":" (pad (pick 0 0 30 45 (next-random 60)) 2))))))

(define (random-case s)
  (case (next-random 6)
    [(0) (string-upcase s)]
    [(1) (string-downcase s)]
    [else s]))

(define (random-cfws)
  (case (next-random 12)
    [(0) "  "]
    [(1) "\t"]
    [(2) "\r\n "]
    [(3) " (comment) "]
    [(4) " (a (nested) comment)"]
    [(5) "(x)"]
    [else " "]))

(define obsolete-zones '("UT" "GMT" "EST" "EDT" "CST" "CDT" "MST" "MDT" "PST" "PDT" "Z" "A" "M" "N" "Y" "XT" "ABCDE"))

(define (random-rfc5322)
  (let* ([d (random-date (pick 1900 1950 2000) (pick 2049 2100 2100))]
         [days (instant-seconds (zoned-date-time-instant (plain-date->zoned-date-time d (time-zone "UTC"))))]
         [weekday (- (plain-date-weekday d) 1)]
         [year (plain-date-year d)]
         [sep random-cfws])
    (string-append
      (if (chance 30) "" (string-append (random-case (list-ref day-names weekday)) (pick "," "," " ,") (sep)))
      (if (and (< (plain-date-day d) 10) (chance 50)) (number->string (plain-date-day d)) (pad (plain-date-day d) 2))
      (sep) (random-case (list-ref month-names (- (plain-date-month d) 1))) (sep)
      (cond
        [(chance 85) (number->string year)]
        [(<= 1950 year 2049) (pad (mod year 100) 2)]
        [(>= year 2000) (number->string (- year 1900))]
        [else (number->string year)])
      (sep) (pad (next-random 24) 2) ":" (pad (next-random 60) 2)
      (if (chance 80) (string-append ":" (pad (if (chance 3) 60 (next-random 60)) 2)) "")
      (sep)
      (if (chance 70)
          (string-append (pick "+" "-") (pad (next-random 24) 2) (pad (pick 0 0 30 (next-random 60)) 2))
          (pick-from obsolete-zones))
      (if (chance 10) (string-append (sep) "(zone)") ""))))

(define (random-http)
  (let* ([d (random-date (pick 1950 1994 2000) (pick 2049 2030 9999))]
         [weekday (- (plain-date-weekday d) 1)]
         [clock (string-append (pad (next-random 24) 2) ":" (pad (next-random 60) 2) ":" (pad (next-random 60) 2))])
    (case (next-random 3)
      [(0) (string-append (list-ref day-names weekday) ", " (pad (plain-date-day d) 2) " "
             (list-ref month-names (- (plain-date-month d) 1)) " " (pad (plain-date-year d) 4) " " clock " GMT")]
      [(1) (string-append (list-ref long-day-names weekday) ", " (pad (plain-date-day d) 2) "-"
             (list-ref month-names (- (plain-date-month d) 1)) "-" (pad (mod (plain-date-year d) 100) 2) " " clock " GMT")]
      [else (string-append (list-ref day-names weekday) " " (list-ref month-names (- (plain-date-month d) 1)) " "
              (let ([day (plain-date-day d)]) (if (< day 10) (string-append " " (number->string day)) (number->string day)))
              " " clock " " (pad (plain-date-year d) 4))])))

(define (mutate s alphabet)
  (let* ([n (string-length s)] [i (next-random (+ n 1))] [c (string (string-ref alphabet (next-random (string-length alphabet))))])
    (case (next-random 5)
      [(0) (if (< i n) (string-append (substring s 0 i) (substring s (+ i 1) n)) s)]
      [(1) (string-append (substring s 0 i) c (substring s i n))]
      [(2) (if (< i n) (string-append (substring s 0 i) c (substring s (+ i 1) n)) s)]
      [(3) (substring s 0 i)]
      [else (if (< (+ i 1) n)
                (string-append (substring s 0 i) (string (string-ref s (+ i 1)) (string-ref s i)) (substring s (+ i 2) n))
                s)])))

(define formats
  (list (list "rfc3339" random-rfc3339 "0123456789-:+TtZz. x")
        (list "rfc5322" random-rfc5322 "0123456789-:+ ,()\\\tMonFriNovGMTZJx")
        (list "http" random-http "0123456789-: ,MonSundayNovGMTx")))

(define valid-count 20000)
(define mutated-count 40000)

;; Go's string syntax: a quoted ASCII string with escapes.
(define (go-quoted s)
  (call-with-string-output-port
    (lambda (port)
      (put-char port #\")
      (string-for-each
        (lambda (c)
          (cond
            [(memv c '(#\" #\\)) (put-char port #\\) (put-char port c)]
            [(or (char<? c #\space) (char=? c #\delete)) (fprintf port "\\x~2,'0x" (char->integer c))]
            [else (put-char port c)]))
        s)
      (put-char port #\"))))

(define inputs
  (apply append
    (map (lambda (f)
           (let ([make (cadr f)] [alphabet (caddr f)])
             (append
               (let loop ([k 0] [acc '()]) (if (= k valid-count) acc (loop (+ k 1) (cons (cons 'valid (make)) acc))))
               (let loop ([k 0] [acc '()])
                 (if (= k mutated-count)
                     acc
                     (loop (+ k 1) (cons (cons 'mutated (let ([s (make)]) (if (chance 20) (mutate (mutate s alphabet) alphabet) (mutate s alphabet)))) acc)))))))
         formats)))

(define labels
  (apply append (map (lambda (f) (make-list (+ valid-count mutated-count) (car f))) formats)))

(define (go-read labels texts)
  (let ([input-file (string-append scratch "/inputs.txt")])
    (call-with-output-file input-file
      (lambda (port)
        (for-each (lambda (label text) (fprintf port "~a\t~a\n" label (go-quoted text))) labels texts))
      'replace)
    (let-values ([(to-stdin from-stdout from-stderr pid)
                  (open-process-ports (format "'~a' run tests/compare/dates.go < '~a'" go input-file)
                    (buffer-mode block) (native-transcoder))])
      (close-port to-stdin)
      (let loop ([acc '()])
        (let ([line (get-line from-stdout)])
          (if (eof-object? line)
              (let ([errors (get-string-all from-stderr)])
                (unless (eof-object? errors) (display errors))
                (unless (= (length acc) (length texts)) (error 'go-read "Go gave too few answers" (length acc)))
                (reverse acc))
              (loop (cons (if (string=? line "error")
                              #f
                              (let ([p (open-input-string line)]) (let* ([s (read p)] [n (read p)] [o (read p)]) (list s n o))))
                          acc))))))))

(define (ours label s)
  (guard (c [(datetime-error? c) #f])
    (cond
      [(string=? label "rfc3339")
       (let ([i (rfc3339->instant s)]) (and i (list (instant-seconds i) (instant-nanosecond i) #f)))]
      [(string=? label "rfc5322")
       (let ([z (rfc5322->zoned-date-time s)])
         (and z (let ([i (zoned-date-time-instant z)]) (list (instant-seconds i) (instant-nanosecond i) (zoned-date-time-offset z)))))]
      [else (let ([i (http-date->instant s)]) (and i (list (instant-seconds i) (instant-nanosecond i) #f)))])))

(define (same? a b)
  (or (and (not a) (not b))
      (and a b (= (car a) (car b)) (= (cadr a) (cadr b)) (or (not (caddr a)) (= (caddr a) (caddr b))))))

(define (digit? c) (and (char? c) (char<=? #\0 c #\9)))
(define (char-at s i) (and (< -1 i (string-length s)) (string-ref s i)))

(define (replace-all s from to)
  (let ([n (string-length from)])
    (let loop ([i 0] [start 0] [parts '()])
      (cond
        [(> (+ i n) (string-length s)) (apply string-append (reverse (cons (substring s start (string-length s)) parts)))]
        [(string=? (substring s i (+ i n)) from) (loop (+ i n) (+ i n) (cons to (cons (substring s start i) parts)))]
        [else (loop (+ i 1) start parts)]))))

(define (words s)
  (let loop ([i 0] [start #f] [acc '()])
    (cond
      [(= i (string-length s)) (reverse (if start (cons (substring s start i) acc) acc))]
      [(char=? (string-ref s i) #\space) (loop (+ i 1) #f (if start (cons (substring s start i) acc) acc))]
      [else (loop (+ i 1) (or start i) acc)])))

(define (unwords ws) (if (null? ws) "" (fold-left (lambda (acc w) (string-append acc " " w)) (car ws) (cdr ws))))

(define (find-name names word)
  (find (lambda (name) (string-ci=? name word)) names))

;; Matches a shape: D is a digit, F one or more digits, and any other
;; character itself.
(define (shape? s shape)
  (let loop ([i 0] [j 0])
    (cond
      [(= j (string-length shape)) (= i (string-length s))]
      [(char=? (string-ref shape j) #\D) (and (digit? (char-at s i)) (loop (+ i 1) (+ j 1)))]
      [(char=? (string-ref shape j) #\F)
       (and (digit? (char-at s i))
            (let skip ([i i]) (if (digit? (char-at s i)) (skip (+ i 1)) (loop i (+ j 1)))))]
      [else (and (eqv? (char-at s i) (string-ref shape j)) (loop (+ i 1) (+ j 1)))])))

(define (number-at s i k) (string->number (substring s i (+ i k))))

;; Go's departures from the RFCs where Go refuses what the RFC allows or
;; reads it otherwise: each rewrites an input into the form Go reads as the
;; RFC means it. A difference is explained when Go reads the rewritten
;; input as this library read the original.
(define rfc3339-rewrites
  (list
    (cons "t or a space between date and time, which RFC 3339 section 5.6 allows"
      (lambda (s) (if (memv (char-at s 10) '(#\t #\space)) (string-append (substring s 0 10) "T" (substring s 11 (string-length s))) s)))
    (cons "z for Z, which RFC 3339 section 5.6 allows"
      (lambda (s) (replace-all s "z" "Z")))
    (cons "a leap second, which RFC 3339 allows and this library reads as 59"
      (lambda (s) (if (equal? (and (>= (string-length s) 19) (substring s 16 19)) ":60") (string-append (substring s 0 16) ":59" (substring s 19 (string-length s))) s)))))

(define (without-comments s)
  (let loop ([i 0] [depth 0] [acc '()])
    (cond
      [(= i (string-length s)) (list->string (reverse acc))]
      [(char=? (string-ref s i) #\() (loop (+ i 1) (+ depth 1) (if (= depth 0) (cons #\space acc) acc))]
      [(and (> depth 0) (char=? (string-ref s i) #\\)) (loop (+ i 2) depth acc)]
      [(and (> depth 0) (char=? (string-ref s i) #\))) (loop (+ i 1) (- depth 1) acc)]
      [(> depth 0) (loop (+ i 1) depth acc)]
      [else (loop (+ i 1) depth (cons (string-ref s i) acc))])))

(define rfc5322-zones
  '(("UT" . "+0000") ("GMT" . "+0000") ("EST" . "-0500") ("EDT" . "-0400") ("CST" . "-0600") ("CDT" . "-0500")
    ("MST" . "-0700") ("MDT" . "-0600") ("PST" . "-0800") ("PDT" . "-0700")))

(define (map-words f) (lambda (s) (unwords (map f (words s)))))

(define rfc5322-rewrites
  (list
    (cons "comments, which RFC 5322 section 3.2.2 allows between the parts"
      without-comments)
    (cons "white space folded, tabs, or space before a comma or around a colon, which section 3.2.2 allows"
      (lambda (s)
        (let* ([s (replace-all (replace-all (replace-all (replace-all s "\r\n" " ") "\n" " ") "\t" " ") "," " , ")]
               [s (replace-all (unwords (words s)) " :" ":")]
               [s (replace-all s ": " ":")])
          (replace-all s " , " ", "))))
    (cons "no white space between a number and a name, which section 4.3's obsolete forms allow"
      (lambda (s)
        (let loop ([i 0] [acc '()])
          (cond
            [(= i (string-length s)) (list->string (reverse acc))]
            [(and (> i 0)
                  (let ([a (string-ref s (- i 1))] [b (string-ref s i)])
                    (or (and (digit? a) (char-alphabetic? b)) (and (char-alphabetic? a) (digit? b)))))
             (loop (+ i 1) (cons (string-ref s i) (cons #\space acc)))]
            [else (loop (+ i 1) (cons (string-ref s i) acc))]))))
    (cons "day and month names in another case, which RFC 5234 section 2.3 allows"
      (map-words (lambda (w)
                   (or (find-name day-names w) (find-name month-names w)
                       (and (> (string-length w) 1) (char=? (string-ref w (- (string-length w) 1)) #\,)
                            (let ([d (find-name day-names (substring w 0 (- (string-length w) 1)))]) (and d (string-append d ","))))
                       w))))
    (cons "two- and three-digit years, which section 4.3 reads, and four-digit years written with more"
      (lambda (s)
        (let loop ([ws (words s)] [after-month? #f] [acc '()])
          (cond
            [(null? ws) (unwords (reverse acc))]
            [(and after-month? (for-all digit? (string->list (car ws))) (memv (string-length (car ws)) '(2 3)))
             (let* ([n (string->number (car ws))] [year (cond [(= (string-length (car ws)) 3) (+ n 1900)] [(< n 50) (+ n 2000)] [else (+ n 1900)])])
               (loop (cdr ws) #f (cons (number->string year) acc)))]
            [(and after-month? (for-all digit? (string->list (car ws))) (> (string-length (car ws)) 4)
                  (< (string->number (car ws)) 10000))
             (loop (cdr ws) #f (cons (pad (string->number (car ws)) 4) acc))]
            [else (loop (cdr ws) (and (find-name month-names (car ws)) #t) (cons (car ws) acc))]))))
    (cons "zone names, which section 4.3 gives fixed offsets, and other names of up to five letters, which it reads as -0000"
      (lambda (s)
        (let* ([ws (words s)] [zone (and (pair? ws) (car (last-pair ws)))])
          (if (and zone (for-all char-alphabetic? (string->list zone)) (<= 1 (string-length zone) 5))
              (unwords (append (list-head ws (- (length ws) 1))
                               (list (cond [(assoc (string-upcase zone) rfc5322-zones) => cdr] [else "-0000"]))))
              s))))
    (cons "a leap second, which this library reads as 59"
      (lambda (s) (replace-all s ":60 " ":59 ")))))

(define this-year (plain-date-year (zoned-date-time->plain-date (current-zoned-date-time (time-zone "UTC")))))

(define http-rewrites
  (list
    (cons "a leap second, which RFC 9110 section 5.6.7 allows and this library reads as 59"
      (lambda (s) (replace-all s ":60" ":59")))
    (cons "a two-digit year more than 50 years ahead, which RFC 9110 section 5.6.7 reads as in the past; Go reads 69 to 99 as 1969 to 1999"
      (lambda (s)
        (let ([comma (let loop ([i 0]) (cond [(= i (string-length s)) #f] [(char=? (string-ref s i) #\,) i] [else (loop (+ i 1))]))])
          (if (and comma (> comma 3) (= (string-length s) (+ comma 24)) (eqv? (char-at s (+ comma 4)) #\-)
                   (digit? (char-at s (+ comma 9))) (digit? (char-at s (+ comma 10))))
              (let* ([yy (number-at s (+ comma 9) 2)]
                     [year (+ (- this-year (mod this-year 100)) yy)]
                     [year (if (> year (+ this-year 50)) (- year 100) year)])
                (string-append (substring s 0 3) ", " (substring s (+ comma 2) (+ comma 4)) " "
                  (substring s (+ comma 5) (+ comma 8)) " " (pad year 4) (substring s (+ comma 11) (string-length s))))
              s))))))

;; Ways an input breaks the RFC that Go overlooks, where this library
;; refuses it.
(define (rfc3339-fault s)
  (cond
    [(not (or (shape? s "DDDD-DD-DDTDD:DD:DD") (shape? s "DDDD-DD-DDTDD:DD:DD.F")
              (let ([n (string-length s)])
                (and (> n 20)
                     (let ([body (string-append (substring s 0 10) "T" (substring s 11 n))])
                       (or (shape? body "DDDD-DD-DDTDD:DD:DDZ") (shape? body "DDDD-DD-DDTDD:DD:DDz")
                           (shape? body "DDDD-DD-DDTDD:DD:DD.FZ") (shape? body "DDDD-DD-DDTDD:DD:DD.Fz")
                           (and (memv (string-ref s (- n 6)) '(#\+ #\-))
                                (or (shape? body (string-append "DDDD-DD-DDTDD:DD:DD" (string (string-ref s (- n 6))) "DD:DD"))
                                    (shape? body (string-append "DDDD-DD-DDTDD:DD:DD.F" (string (string-ref s (- n 6))) "DD:DD"))))))))))
     "outside RFC 3339's grammar, as with a one-digit field"]
    [(let ([n (string-length s)])
       (and (memv (string-ref s (- n 6)) '(#\+ #\-)) (or (> (number-at s (- n 5) 2) 23) (> (number-at s (- n 2) 2) 59))))
     "an offset hour above 23 or minute above 59, which RFC 3339 section 5.6 forbids"]
    [else #f]))

(define (rfc5322-fault s)
  (let* ([plain (without-comments s)]
         [ws (words (replace-all (replace-all (replace-all plain "\r\n" " ") "\t" " ") "," " , "))])
    (cond
      [(and (pair? ws) (find-name day-names (car ws)) (pair? (cdr ws)) (string=? (cadr ws) ",")
            (rfc5322->zoned-date-time (unwords (cddr ws))))
       => (lambda (z) (if (= (plain-date-weekday (zoned-date-time->plain-date z)) (+ 1 (list-index (lambda (n) (string-ci=? n (car ws))) day-names)))
                          #f
                          "a weekday that is not the date's, which RFC 5322 section 3.3 forbids"))]
      [(exists (lambda (w) (and (for-all digit? (string->list w)) (>= (string-length w) 4) (< (string->number w) 1900))) ws)
       "a year before 1900, which section 3.3 forbids"]
      [(let ([after-time (let loop ([ws ws]) (cond [(null? ws) '()] [(memv #\: (string->list (car ws))) (cdr ws)] [else (loop (cdr ws))]))])
         (> (length after-time) 1))
       "text after the zone, which section 3.3 does not allow"]
      [(let ([zone (and (pair? ws) (car (last-pair ws)))])
         (and zone (or (shape? zone "+DDDD") (shape? zone "-DDDD")) (> (number-at zone 3 2) 59)))
       "a zone's minutes above 59"]
      [(let ([zone (and (pair? ws) (car (last-pair ws)))])
         (and zone (not (shape? zone "+DDDD")) (not (shape? zone "-DDDD"))
              (not (and (for-all char-alphabetic? (string->list zone)) (<= 1 (string-length zone) 5)))))
       "a zone that is not a sign and four digits or a name, which section 3.3 requires"]
      [(exists (lambda (w) (or (shape? w "D:DD") (shape? w "DD:D") (shape? w "D:DD:DD") (shape? w "DD:D:DD") (shape? w "DD:DD:D")
                               (shape? w "D:D") (shape? w "D:D:DD") (shape? w "DD:D:D") (shape? w "D:DD:D") (shape? w "D:D:D")))
               ws)
       "a one-digit hour, minute or second, where section 3.3 requires two"]
      [else #f])))

(define (http-fault s)
  (cond
    [(not (or (shape? s "Www, DD Mmm DDDD DD:DD:DD GMT") (shape? s "Www Mmm DD DD:DD:DD DDDD") (shape? s "Www Mmm  D DD:DD:DD DDDD")
              (exists (lambda (name) (shape? s (string-append name ", DD-Mmm-DD DD:DD:DD GMT"))) long-day-names)))
     "outside RFC 9110's three forms, as with a one-digit hour, other spacing or another zone"]
    [else #f]))

;; The shapes name the day and month by their place; the names themselves
;; must be exact.
(define (shape-names s)
  (let loop ([names (append day-names month-names long-day-names)] [s s])
    (if (null? names)
        s
        (loop (cdr names) (replace-all s (car names) (cond [(member (car names) day-names) "Www"] [(member (car names) month-names) "Mmm"] [else (car names)]))))))

(define (list-index p l) (let loop ([l l] [k 0]) (cond [(null? l) #f] [(p (car l)) k] [else (loop (cdr l) (+ k 1))])))

(define (rfc5322-beyond-go s ours)
  (and (>= (plain-date-year (zoned-date-time->plain-date (rfc5322->zoned-date-time s))) 10000)
       "a year past 9999, which RFC 5322 section 3.3 allows and Go's layout cannot read"))

(define (classify label rewrites beyond fault entries)
  (let* ([counts (make-hashtable string-hash string=?)]
         [unexplained '()]
         [to-rewrite (filter (lambda (e) (and (cadr e) (not (beyond (car e) (cadr e))))) entries)]
         [rewritten (map (lambda (e)
                           (let loop ([rs rewrites] [s (car e)] [used '()])
                             (if (null? rs)
                                 (cons s (reverse used))
                                 (let ([t ((cdar rs) s)]) (loop (cdr rs) t (if (string=? t s) used (cons (caar rs) used)))))))
                         to-rewrite)]
         [again (go-read (map (lambda (e) label) to-rewrite) (map car rewritten))])
    (define (count! reason) (hashtable-update! counts reason (lambda (n) (+ n 1)) 0))
    (for-each
      (lambda (e r theirs)
        (if (and (pair? (cdr r)) (same? (cadr e) theirs))
            (for-each (lambda (reason) (count! (string-append "Go refuses or misreads " reason))) (cdr r))
            (set! unexplained (cons (list (car e) (cadr e) (caddr e) 'rewritten (car r) theirs) unexplained))))
      to-rewrite rewritten again)
    (for-each
      (lambda (e) (count! (string-append "Go refuses " (beyond (car e) (cadr e)))))
      (filter (lambda (e) (and (cadr e) (beyond (car e) (cadr e)))) entries))
    (for-each
      (lambda (e)
        (let ([reason (fault (car e))])
          (if reason (count! (string-append "Go reads " reason)) (set! unexplained (cons e unexplained)))))
      (filter (lambda (e) (not (cadr e))) entries))
    (values counts (reverse unexplained))))

(define failures 0)

(for-each
  (lambda (f rewrites beyond fault)
    (let* ([label (car f)]
           [rows (filter (lambda (x) (string=? (car x) label)) (map list labels inputs))]
           [texts (map (lambda (x) (cdadr x)) rows)]
           [valid (map (lambda (x) (eq? (caadr x) 'valid)) rows)]
           [theirs (go-read (map car rows) texts)]
           [mine (map (lambda (t) (ours label t)) texts)]
           [entries (let loop ([ts texts] [ms mine] [gs theirs] [acc '()])
                      (if (null? ts)
                          (reverse acc)
                          (loop (cdr ts) (cdr ms) (cdr gs) (if (same? (car ms) (car gs)) acc (cons (list (car ts) (car ms) (car gs)) acc)))))]
           [refused-valid (let loop ([ts texts] [ms mine] [vs valid] [acc '()])
                            (cond [(null? ts) (reverse acc)] [(and (car vs) (not (car ms))) (loop (cdr ts) (cdr ms) (cdr vs) (cons (car ts) acc))] [else (loop (cdr ts) (cdr ms) (cdr vs) acc)]))])
      (let-values ([(counts unexplained) (classify label rewrites beyond fault entries)])
        (printf "~a: ~a inputs (~a valid, ~a mutated), ~a read by this library, ~a by Go; ~a agree, ~a differ\n"
          label (length texts) (length (filter values valid)) (length (filter not valid))
          (length (filter values mine)) (length (filter values theirs)) (- (length texts) (length entries)) (length entries))
        (printf "  inputs with each difference, of which one input may have several:\n")
        (vector-for-each
          (lambda (reason) (printf "  ~a: ~a\n" reason (hashtable-ref counts reason 0)))
          (vector-sort string<? (hashtable-keys counts)))
        (unless (null? refused-valid)
          (set! failures (+ failures (length refused-valid)))
          (printf "  FAIL ~a valid inputs refused, as ~s\n" (length refused-valid) (car refused-valid)))
        (unless (null? unexplained)
          (set! failures (+ failures (length unexplained)))
          (printf "  FAIL ~a differences unexplained\n" (length unexplained))
          (for-each (lambda (u) (printf "    ~s\n" u)) (list-head unexplained (min 20 (length unexplained))))))))
  formats
  (list rfc3339-rewrites rfc5322-rewrites http-rewrites)
  (list (lambda (s ours) #f) rfc5322-beyond-go (lambda (s ours) #f))
  (list rfc3339-fault rfc5322-fault (lambda (s) (http-fault (shape-names s)))))

(exit (if (= failures 0) 0 1))
