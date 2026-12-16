(import (chezscheme) (test) (datetime))

(define (repeat n s)
  (call-with-string-output-port
    (lambda (port) (do ([k 0 (fx+ k 1)]) ((fx= k n)) (put-string port s)))))

(define (file-bytes path) (call-with-port (open-file-input-port path) get-bytevector-all))

;; CPU time outside the collector, whose share grows with the heap and
;; would hide whether the parser's own work is linear.
(define (best-seconds thunk repeats)
  (define (seconds time) (+ (time-second time) (/ (time-nanosecond time) 1e9)))
  (let loop ([k 0] [best #f])
    (if (fx= k 3)
        best
        (begin
          (collect (collect-maximum-generation))
          (let ([before (statistics)])
            (do ([r 0 (fx+ r 1)]) ((fx= r repeats)) (thunk))
            (let* ([used (sstats-difference (statistics) before)]
                   [t (- (seconds (sstats-cpu used)) (seconds (sstats-gc-cpu used)))])
              (loop (fx+ k 1) (if best (min best t) t))))))))

;; Enough repeats that the small input takes 5 ms, well above the clock's
;; resolution.
(define (repeats-for thunk)
  (let loop ([repeats 1])
    (if (or (>= (best-seconds thunk repeats) 0.005) (fx>= repeats 4096))
        repeats
        (loop (fx* repeats 2)))))

;; A failure is #f or a &datetime condition; anything else raised, such as
;; an index out of range, is a defect.
(define (outcome thunk)
  (guard (c [(datetime-error? c) 'refused])
    (let ([v (thunk)]) (if v 'read 'refused))))

;; Input sixteen times as large takes less than 64 times as long: linear time
;; takes about 16 times, quadratic about 256, and 64 leaves a factor of four
;; each way for noise and for the large input outgrowing the processor's
;; caches.
(define (check-linear name run make-input n expected)
  (let* ([small (make-input n)]
         [large (make-input (* 16 n))])
    (check-equal? (list name expected) (list name (outcome (lambda () (run small)))))
    (check-equal? (list name expected) (list name (outcome (lambda () (run large)))))
    (let* ([attempt (lambda (input) (lambda () (outcome (lambda () (run input)))))]
           [repeats (repeats-for (attempt small))]
           [small-seconds (best-seconds (attempt small) repeats)]
           [large-seconds (best-seconds (attempt large) repeats)])
      (unless (< (/ large-seconds small-seconds) 64)
        (printf "~a: n in ~,4f s, 16n in ~,4f s, ~a times each\n" name small-seconds large-seconds repeats))
      (check-equal? (list name #t) (list name (< (/ large-seconds small-seconds) 64))))))

(define new-york (file-bytes "tests/tz/jiff/america-new-york.tzif"))
(define nuuk (file-bytes "tests/tz/go/2021a_America_Nuuk"))

(define (truncated bv n) (let ([p (make-bytevector n)]) (bytevector-copy! bv 0 p 0 n) p))

(define (with-byte bv i b) (let ([c (bytevector-copy bv)]) (bytevector-u8-set! c i b) c))

(define (exercise zone)
  (for-each
    (lambda (s)
      (let ([i (make-instant s 0)])
        (time-zone-offset zone i)
        (time-zone-abbreviation zone i)
        (time-zone-next-transition zone i)
        (time-zone-previous-transition zone i)
        (plain-date-time->zoned-date-time (zoned-date-time->plain-date-time (instant->zoned-date-time i zone)) zone)))
    '(-8640000000000 -5000000000 0 1700000000 4000000000 8640000000000))
  zone)

(test "every truncation of a zone file is refused"
  (for-each
    (lambda (bv)
      (do ([n 0 (fx+ n 1)]) ((fx= n (bytevector-length bv)))
        (check-equal? (list n 'refused) (list n (outcome (lambda () (tzif->time-zone (truncated bv n))))))))
    (list new-york nuuk))
  (check-equal? 'read (outcome (lambda () (exercise (tzif->time-zone new-york)))))
  (check-equal? 'read (outcome (lambda () (exercise (tzif->time-zone nuuk))))))

(test "a zone file with any one byte changed is read and works, or is refused"
  (for-each
    (lambda (bv)
      (do ([i 0 (fx+ i 1)]) ((fx= i (bytevector-length bv)))
        (for-each
          (lambda (b)
            (let ([result (outcome (lambda () (exercise (tzif->time-zone (with-byte bv i b)))))])
              (unless (memq result '(read refused)) (check-equal? (list i b) result))))
          '(0 1 10 44 50 52 127 128 255))))
    (list new-york nuuk)))

(define (u32-at! bv i v) (bytevector-u32-set! bv i v (endianness big)))

(define (with-count bv header-at field v)
  (let ([c (bytevector-copy bv)]) (u32-at! c (fx+ header-at (fx+ 20 (fx* 4 field))) v) c))

(define (v2-header-at bv)
  (let ([count (lambda (f) (bytevector-u32-ref bv (fx+ 20 (fx* 4 f)) (endianness big)))])
    (fx+ 44 (fx+ (fx* (count 3) 5) (fx+ (fx* (count 4) 6) (fx+ (count 5) (fx+ (fx* (count 2) 8) (fx+ (count 1) (count 0)))))))))

(test "counts that exceed the file are refused before they are used"
  (for-each
    (lambda (header-at)
      (do ([field 0 (fx+ field 1)]) ((fx= field 6))
        (for-each
          (lambda (v)
            (check-equal? (list header-at field v 'refused)
              (list header-at field v (outcome (lambda () (tzif->time-zone (with-count new-york header-at field v)))))))
          '(#xFFFFFFFF #x7FFFFFFF #x10000000 100000))))
    (list 0 (v2-header-at new-york))))

(define (footer-replaced bv footer)
  (let* ([n (bytevector-length bv)]
         [start (let loop ([i (fx- n 2)]) (if (fx= (bytevector-u8-ref bv i) 10) i (loop (fx- i 1))))]
         [text (string->utf8 footer)]
         [c (make-bytevector (fx+ start (bytevector-length text)))])
    (bytevector-copy! bv 0 c 0 start)
    (bytevector-copy! text 0 c start (bytevector-length text))
    c))

(test "bad footers are refused"
  (for-each
    (lambda (footer) (check-equal? (list footer 'refused) (list footer (outcome (lambda () (tzif->time-zone (footer-replaced new-york footer)))))))
    '("" "\n" "EST5EDT,M3.2.0,M11.1.0\n" "\nEST5EDT,M3.2.0,M11.1.0" "\nEST5EDT,M13.2.0,M11.1.0\n" "\nEST5EDT,M3.6.0,M11.1.0\n"
      "\nEST5EDT,J0,J365\n" "\nEST5EDT,M3.2.0/168,M11.1.0\n" "\nE5\n" "\n<E>5\n" "\nEST25\n" "\nEST5EDT,M3.2.0\n"
      "\nEST5EDT,M3.2.0,M11.1.0,\n" "\nEST\xe9;5\n" "\nEST5\x0;\n" "\n<EST5\n" "\nEST5EDT4,M3.2.0,M11.1.0x\n"))
  (check-equal? 'read (outcome (lambda () (exercise (tzif->time-zone (footer-replaced new-york "\nEST5EDT,M3.2.0/-167,J365/167\n"))))))
  (check-equal? 'read (outcome (lambda () (exercise (tzif->time-zone (footer-replaced new-york "\n<-03>3<-02>,M3.5.0/-2,M10.5.0/-1\n")))))))

(define (tzif-with-transitions n footer)
  (tzif-with-times (let loop ([i (- n 1)] [acc '()]) (if (< i 0) acc (loop (- i 1) (cons (+ -2000000000 (* i 3600)) acc))))
    footer))

(define (tzif-with-times times footer)
  (let* ([n (length times)]
         [text (string->utf8 footer)]
         [v1-size (fx+ 44 (fx+ 6 4))]
         [v2-size (fx+ 44 (fx+ (fx* n 9) (fx+ 12 8)))]
         [bv (make-bytevector (fx+ v1-size (fx+ v2-size (bytevector-length text))) 0)])
    (define (header at counts)
      (bytevector-copy! (string->utf8 "TZif2") 0 bv at 5)
      (for-each (lambda (k v) (u32-at! bv (fx+ at (fx+ 20 (fx* 4 k))) v)) '(0 1 2 3 4 5) counts))
    (header 0 '(0 0 0 0 1 4))
    (bytevector-copy! (string->utf8 "UTC") 0 bv (fx+ 44 6) 3)
    (let ([at v1-size])
      (header at (list 0 0 0 n 2 8))
      (let loop ([i 0] [times times])
        (unless (null? times)
          (bytevector-s64-set! bv (fx+ at (fx+ 44 (fx* i 8))) (car times) (endianness big))
          (bytevector-u8-set! bv (fx+ at (fx+ 44 (fx+ (fx* n 8) i))) (fxand i 1))
          (loop (fx+ i 1) (cdr times))))
      (let ([types (fx+ at (fx+ 44 (fx* n 9)))])
        (bytevector-s32-set! bv types -18000 (endianness big))
        (bytevector-s32-set! bv (fx+ types 6) -14400 (endianness big))
        (bytevector-u8-set! bv (fx+ types 10) 1)
        (bytevector-u8-set! bv (fx+ types 11) 4)
        (bytevector-copy! (string->utf8 "EST\x0;EDT\x0;") 0 bv (fx+ types 12) 8)))
    (bytevector-copy! text 0 bv (fx+ v1-size v2-size) (bytevector-length text))
    bv))

(test "zone files and TZ strings take time linear in their size"
  (check-linear "transitions" tzif->time-zone (lambda (n) (tzif-with-transitions n "\nEST5EDT,M3.2.0,M11.1.0\n")) 2000 'read)
  (check-linear "a long footer abbreviation" tzif->time-zone
    (lambda (n) (tzif-with-transitions 2 (string-append "\n<" (make-string n #\A) ">5\n"))) 20000 'read)
  (check-linear "a long unterminated footer" tzif->time-zone
    (lambda (n) (tzif-with-transitions 2 (string-append "\n" (make-string n #\A)))) 20000 'refused)
  (check-linear "a long TZ string" (lambda (s) (guard (c [(assertion-violation? c) #f]) (posix-time-zone s)))
    (lambda (n) (string-append (make-string n #\A) "5" (make-string n #\B) ",M3.2.0,M11.1.0")) 20000 'read)
  (check-linear "a TZ string with long digit runs" (lambda (s) (guard (c [(assertion-violation? c) #f]) (posix-time-zone s)))
    (lambda (n) (string-append "EST" (make-string n #\5))) 20000 'refused))

(test "zone names that leave the zone directory are refused"
  (for-each
    (lambda (name)
      (check-raises time-zone-not-found-error? (time-zone name)))
    (list "../../../etc/passwd" "/etc/passwd" "America/../../etc/passwd" "." ".." "" "America//New_York"
          (make-string 300 #\a) "America/New_York\x0;" "Am\xe9;rica/New_York")))

(define rfc5322 "Fri, 21 Nov 1997 09:55:06 -0600")

(test "RFC 5322 dates: long, deeply commented and folded, in linear time"
  (check-linear "nested comments" rfc5322->zoned-date-time
    (lambda (n) (string-append rfc5322 " " (make-string n #\() (make-string n #\)))) 20000 'read)
  (check-linear "an unclosed comment" rfc5322->zoned-date-time
    (lambda (n) (string-append rfc5322 " " (make-string n #\())) 20000 'refused)
  (check-linear "quoted pairs" rfc5322->zoned-date-time
    (lambda (n) (string-append rfc5322 " (" (repeat n "\\)") ")")) 20000 'read)
  (check-linear "comments between every part" rfc5322->zoned-date-time
    (lambda (n) (let ([c (string-append " " (repeat n "(x)\r\n ") " ")])
                  (string-append "Fri," c "21" c "Nov" c "1997" c "09:55:06" c "-0600" c)))
    2000 'read)
  (check-linear "long white space" rfc5322->zoned-date-time
    (lambda (n) (string-append "Fri, 21 Nov" (make-string n #\space) "1997 09:55:06 -0600")) 20000 'read)
  (check-linear "a long digit run" rfc5322->zoned-date-time
    (lambda (n) (string-append "Fri, 21 Nov " (make-string n #\1) " 09:55:06 -0600")) 20000 'refused)
  (check-linear "a long zone name" rfc5322->zoned-date-time
    (lambda (n) (string-append "Fri, 21 Nov 1997 09:55:06 " (make-string n #\A))) 20000 'refused)
  (check-linear "a long HTTP date" http-date->instant
    (lambda (n) (string-append "Sun, 06 Nov 1994 08:49:37 GMT" (make-string n #\space))) 20000 'refused))

(test "RFC 3339 and ISO 8601 text: long fractions, digit runs and suffixes, in linear time"
  (check-linear "a long fraction" rfc3339->instant
    (lambda (n) (string-append "2026-12-12T09:53:50." (make-string n #\1) "Z")) 20000 'read)
  (check-linear "a long fraction to refuse" iso8601->instant
    (lambda (n) (string-append "2026-12-12T09:53:50." (make-string n #\1) "Z")) 20000 'refused)
  (check-linear "a long digit run for a year" iso8601->plain-date
    (lambda (n) (string-append (make-string n #\2) "-12-12")) 20000 'refused)
  (check-linear "many suffixes" iso8601->instant
    (lambda (n) (string-append "2022-07-08T00:14:07Z" (repeat n "[_foo=bar]"))) 2000 'read)
  (check-linear "a long suffix value" iso8601->instant
    (lambda (n) (string-append "2022-07-08T00:14:07Z[u-ca=" (repeat n "abc-") "abc]")) 5000 'read)
  (check-linear "an unclosed suffix" iso8601->instant
    (lambda (n) (string-append "2022-07-08T00:14:07Z[" (make-string n #\a))) 20000 'refused)
  (check-linear "a long zone name" rfc9557->zoned-date-time
    (lambda (n) (string-append "2022-07-08T00:14:07Z[" (repeat n "a/") "a]")) 5000 'refused)
  (check-linear "a long duration number" iso8601->span
    (lambda (n) (string-append "P" (make-string n #\9) "D")) 20000 'refused)
  (check-linear "a long duration fraction" iso8601->span
    (lambda (n) (string-append "PT1." (make-string n #\9) "S")) 20000 'refused))

(define every-directive
  "%a %A %b %B %c %C %d %D %e %f %.f %.3f %F %g %G %h %H %I %j %k %l %m %M %n %N %p %P %q %Q %r %R %s %S %t %T %u %U %V %w %W %x %X %y %Y %z %:z %::z %:::z %Z %% %-d %_d %05d %^a %#Z")

(define every-parsed-directive
  "%a %A %b %B %C %d %e %f %.f %g %G %h %H %I %j %k %l %m %M %n %N %p %P %Q %s %S %t %u %U %V %w %W %y %Y %z %:z %::z %:::z %% %-d %_d %05d")

(test "patterns with every directive, repeated, in linear time"
  (let ([z (rfc9557->zoned-date-time "2026-03-08T03:30:00.25-04:00[America/New_York]")])
    (check-linear "formatting" (lambda (p) (format-date-time p z)) (lambda (n) (repeat n every-directive)) 100 'read)
    (check-linear "parsing" (lambda (p) (parse-date-time p (format-date-time p z)))
      (lambda (n) (repeat n every-parsed-directive)) 100 'read)
    (check-linear "parsing text that fails at its end" (lambda (t) (parse-date-time "%Y %Y" t))
      (lambda (n) (string-append "2026" (make-string n #\space) "x")) 20000 'refused)
    (check-linear "a long name" (lambda (t) (parse-date-time "%B" t)) (lambda (n) (make-string n #\J)) 20000 'refused)
    (check-linear "a long zone" (lambda (t) (guard (c [(time-zone-not-found-error? c) #f]) (parse-date-time "%F %T %Q" t)))
      (lambda (n) (string-append "2026-03-08 03:30:00 " (repeat n "a/") "a")) 5000 'refused)))

(define (allocation thunk)
  (let ([before (bytes-allocated)])
    (thunk)
    (- (bytes-allocated) before)))

(test "a zone file whose transitions end long ago is read without a table to the present"
  (for-each
    (lambda (t)
      (let ([bv (tzif-with-times (list t) "\nEST5EDT,M3.2.0,M11.1.0\n")])
        (check-equal? (list t 'read) (list t (outcome (lambda () (exercise (tzif->time-zone bv))))))
        (check-equal? (list t #t) (list t (< (allocation (lambda () (tzif->time-zone bv))) 100000)))
        (let ([zone (tzif->time-zone bv)])
          (check-equal? (list t -14400) (list t (time-zone-offset zone (make-instant 1782864000 0))))
          (check-equal? (list t -18000) (list t (time-zone-offset zone (make-instant 1767225600 0))))
          (check-equal? (list t (make-instant 1772953200 0))
            (list t (time-zone-next-transition zone (make-instant 1767225600 0)))))))
    (list (- (expt 2 59)) (- (expt 2 45)) -9000000000000 -8640000000000 -5364662401)))

(test "ISO 8601 dates beyond the range are refused, and a time beside one is read, as Temporal reads it"
  (for-each
    (lambda (s time)
      (check-equal? (list s 'refused) (list s (outcome (lambda () (iso8601->plain-date-time s)))))
      (check-equal? (list s 'refused) (list s (outcome (lambda () (iso8601->plain-date s)))))
      (check-equal? (list s time)
        (list s (let ([t (guard (c [(datetime-error? c) 'refused]) (iso8601->plain-time s))])
                  (if (plain-time? t) (plain-time->iso8601 t) t))))
      (check-equal? (list s 'refused) (list s (outcome (lambda () (rfc9557->zoned-date-time s))))))
    '("-300000-01-01T00:00" "-999999-01-01" "-272000-W01-1" "-271822-001" "+275761-01-01T00:00" "-999999-12-31T23:59[UTC]"
      "-272000-W01-1T10:00" "+999999-366T10:00")
    '("00:00:00" #f #f #f "00:00:00" "23:59:00" #f #f))
  (for-each
    (lambda (s) (check-equal? (list s 'refused) (list s (outcome (lambda () (iso8601->instant s))))))
    '("-300000-01-01T00:00Z" "-999999-01-01T00:00Z" "-826863-12-31T00:00+00:00" "+999999-01-01T00:00Z")))
