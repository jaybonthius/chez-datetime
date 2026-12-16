(library (datetime rfc5322)
  (export rfc5322->zoned-date-time zoned-date-time->rfc5322 http-date->instant instant->http-date
          http-date->instant-in-year day-names long-day-names month-names)
  (import (chezscheme) (datetime civil) (datetime values) (datetime iso8601))

  (define day-names '#("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"))
  (define long-day-names '#("Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday" "Sunday"))
  (define month-names '#("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

  (define (name-index names s i ignore-case?)
    (let ([n (string-length s)])
      (define (match? name)
        (let ([len (string-length name)])
          (and (fx<= (fx+ i len) n)
               (let loop ([j 0])
                 (or (fx= j len)
                     (and (let ([a (string-ref name j)] [b (string-ref s (fx+ i j))])
                            (if ignore-case? (char-ci=? a b) (char=? a b)))
                          (loop (fx+ j 1))))))))
      (let loop ([k 0])
        (and (fx< k (vector-length names))
             (if (match? (vector-ref names k)) k (loop (fx+ k 1)))))))

  (define (digit-at s i)
    (and (fx< i (string-length s))
         (let ([v (fx- (char->integer (string-ref s i)) 48)]) (and (fx<= 0 v 9) v))))

  ;; RFC 5322's CFWS: white space and comments, which nest and quote with a
  ;; backslash. A line break counts only before a space or tab, as folding;
  ;; a bare LF is taken as a line end besides CRLF, since stored mail often
  ;; has those. Depth is a counter, so nesting costs no stack. Returns the
  ;; index after it, or #f for an unclosed comment.
  (define (skip-cfws s i)
    (let ([n (string-length s)])
      (define (blank? j) (and (fx< j n) (memv (string-ref s j) '(#\space #\tab))))
      (let loop ([i i] [depth 0])
        (cond
          [(fx= i n) (and (fx= depth 0) i)]
          [(char=? (string-ref s i) #\() (loop (fx+ i 1) (fx+ depth 1))]
          [(and (fx> depth 0) (char=? (string-ref s i) #\))) (loop (fx+ i 1) (fx- depth 1))]
          [(and (fx> depth 0) (char=? (string-ref s i) #\\)) (and (fx< (fx+ i 1) n) (loop (fx+ i 2) depth))]
          [(fx> depth 0) (loop (fx+ i 1) depth)]
          [(blank? i) (loop (fx+ i 1) depth)]
          [(and (char=? (string-ref s i) #\newline) (blank? (fx+ i 1))) (loop (fx+ i 2) depth)]
          [(and (char=? (string-ref s i) #\return) (fx< (fx+ i 1) n) (char=? (string-ref s (fx+ i 1)) #\newline)
                (blank? (fx+ i 2)))
           (loop (fx+ i 3) depth)]
          [else i]))))

  (define (number s i most)
    (let loop ([j i] [v 0])
      (let ([d (and (fx< (fx- j i) most) (digit-at s j))])
        (if d (loop (fx+ j 1) (fx+ (fx* v 10) d)) (values (and (fx> j i) v) j)))))

  ;; The zones RFC 5322 section 4.3 keeps. A military letter, or any other
  ;; name of up to five letters, means -0000, as that section directs:
  ;; RFC 822 gave the letters' signs backwards, and other names are
  ;; ambiguous.
  (define obsolete-zones
    '(("UT" . 0) ("GMT" . 0) ("EST" . -18000) ("EDT" . -14400) ("CST" . -21600) ("CDT" . -18000)
      ("MST" . -25200) ("MDT" . -21600) ("PST" . -28800) ("PDT" . -25200)))

  (define (zone s i)
    (let ([c (and (fx< i (string-length s)) (string-ref s i))])
      (cond
        [(not c) (values #f i)]
        [(memv c '(#\+ #\-))
         (let-values ([(v j) (number s (fx+ i 1) 4)])
           (if (and v (fx= j (fx+ i 5)) (fx<= (fxremainder v 100) 59) (fx< (fxquotient v 100) 24))
               (let ([offset (fx+ (fx* 3600 (fxquotient v 100)) (fx* 60 (fxremainder v 100)))])
                 (values (if (char=? c #\-) (fx- 0 offset) offset) j))
               (values #f i)))]
        [(char-alphabetic? c)
         (let* ([end (let loop ([j i])
                       (if (and (fx< j (string-length s)) (char<? (string-ref s j) #\x80)
                                (char-alphabetic? (string-ref s j)) (fx< (fx- j i) 6))
                           (loop (fx+ j 1))
                           j))]
                [name (string-upcase (substring s i end))])
           (cond
             [(assoc name obsolete-zones) => (lambda (z) (values (cdr z) end))]
             [(or (fx= (string-length name) 0) (fx> (string-length name) 5) (string=? name "J")) (values #f i)]
             [else (values 0 end)]))]
        [else (values #f i)])))

  ;; RFC 5322 section 3.3 with the obsolete forms of section 4.3. The parts
  ;; must be separated where digits would otherwise run together.
  (define (rfc5322->zoned-date-time s)
    (unless (string? s) (assertion-violationf 'rfc5322->zoned-date-time "~s is not a string" s))
    (let ([n (string-length s)])
      (define (char? i c) (and i (fx< i n) (char=? (string-ref s i) c)))
      (define (separated i) (let ([j (skip-cfws s i)]) (and j (fx> j i) j)))
      (define (two-digits i k)
        (let-values ([(v j) (number s i 2)])
          (and v (fx= j (fx+ i 2)) (k v j))))
      (define (clock i k)
        (two-digits i
          (lambda (hour i)
            (let ([i (skip-cfws s i)])
              (and (char? i #\:)
                   (let ([i (skip-cfws s (fx+ i 1))])
                     (and i
                          (two-digits i
                            (lambda (minute i)
                              (let ([j (skip-cfws s i)])
                                (if (char? j #\:)
                                    (let ([j (skip-cfws s (fx+ j 1))])
                                      (and j (two-digits j (lambda (second j) (k hour minute second j)))))
                                    (k hour minute 0 i))))))))))))
      (let* ([i (skip-cfws s 0)]
             [weekday (and i (name-index day-names s i #t))]
             [i (if weekday
                    (let ([j (skip-cfws s (fx+ i 3))])
                      (and (char? j #\,) (skip-cfws s (fx+ j 1))))
                    i)])
        (and i
             (let-values ([(day i) (number s i 2)])
               (let* ([i (and day (skip-cfws s i))]
                      [month (and i (name-index month-names s i #t))]
                      [i (and month (separated (fx+ i 3)))])
                 (and i
                      (let*-values ([(digits j) (number s i 7)])
                        (let ([year (and digits
                                         (case (fx- j i)
                                           [(2) (if (fx< digits 50) (fx+ digits 2000) (fx+ digits 1900))]
                                           [(3) (fx+ digits 1900)]
                                           [(4 5 6) digits]
                                           [else #f]))]
                              [i (separated j)])
                          (and year i
                               (clock i
                                 (lambda (hour minute second i)
                                   (let ([i (separated i)])
                                     (and i
                                          (let-values ([(offset k) (zone s i)])
                                            (and offset (eqv? (skip-cfws s k) n)
                                                 (build year (fx+ month 1) day hour minute second offset
                                                   weekday)))))))))))))))))

  (define (build year month day hour minute second offset weekday)
    (and (fx>= year 1900) (fx<= year 275760)
         (fx<= 1 day (days-in-month year month))
         (fx<= hour 23) (fx<= minute 59) (fx<= second 60)
         (let ([days (days-from-civil year month day)])
           (and (or (not weekday) (fx= (fx+ weekday 1) (weekday-from-days days)))
                (let ([seconds (fx- (fx+ (fx* days 86400)
                                         (fx+ (fx* hour 3600) (fx+ (fx* minute 60) (fxmin second 59))))
                                    offset)])
                  (and (instant-in-range? seconds 0)
                       (make-zoned-from-seconds (%make-instant seconds 0)
                         (if (fx= offset 0) (time-zone "UTC") (fixed-time-zone offset)))))))))

  (define (zoned-date-time->rfc5322 z)
    (define who 'zoned-date-time->rfc5322)
    (check-zoned-date-time who z)
    (let* ([dt (zoned-date-time->plain-date-time z)]
           [year (%plain-date-time-year dt)]
           [offset (%zoned-date-time-offset z)])
      (unless (fx>= year 1900) (assertion-violationf who "~s is before 1900, which RFC 5322 cannot write" z))
      (unless (fx= (fxremainder offset 60) 0)
        (assertion-violationf who "~s has an offset in seconds, which RFC 5322 cannot write" z))
      (let* ([yl (let loop ([k 4] [p 10000]) (if (fx< year p) k (loop (fx+ k 1) (fx* p 10))))]
             [s (make-string (fx+ yl 27))]
             [days (days-from-civil year (%plain-date-time-month dt) (%plain-date-time-day dt))]
             [a (fxquotient (fxabs offset) 60)])
        (string-copy! (vector-ref day-names (fx- (weekday-from-days days) 1)) 0 s 0 3)
        (string-copy! ", " 0 s 3 2)
        (put-two-digits! s 5 (%plain-date-time-day dt))
        (string-set! s 7 #\space)
        (string-copy! (vector-ref month-names (fx- (%plain-date-time-month dt) 1)) 0 s 8 3)
        (string-set! s 11 #\space)
        (put-digits! s 12 yl year)
        (let ([i (fx+ 12 yl)])
          (string-set! s i #\space)
          (put-two-digits! s (fx+ i 1) (%plain-date-time-hour dt))
          (string-set! s (fx+ i 3) #\:)
          (put-two-digits! s (fx+ i 4) (%plain-date-time-minute dt))
          (string-set! s (fx+ i 6) #\:)
          (put-two-digits! s (fx+ i 7) (%plain-date-time-second dt))
          (string-set! s (fx+ i 9) #\space)
          (string-set! s (fx+ i 10) (if (fx< offset 0) #\- #\+))
          (put-two-digits! s (fx+ i 11) (fxquotient a 60))
          (put-two-digits! s (fx+ i 13) (fxremainder a 60)))
        s)))

  (define (instant->http-date i)
    (check-instant 'instant->http-date i)
    (let* ([seconds (%instant-seconds i)]
           [days (fxdiv seconds 86400)]
           [secs (fxmod seconds 86400)])
      (let-values ([(year month day) (civil-from-days days)])
        (unless (fx<= 0 year 9999)
          (assertion-violationf 'instant->http-date "~s is outside the years 0000 to 9999 that HTTP dates write" i))
        (let ([s (make-string 29)])
          (string-copy! (vector-ref day-names (fx- (weekday-from-days days) 1)) 0 s 0 3)
          (string-copy! ", " 0 s 3 2)
          (put-two-digits! s 5 day)
          (string-set! s 7 #\space)
          (string-copy! (vector-ref month-names (fx- month 1)) 0 s 8 3)
          (string-set! s 11 #\space)
          (put-digits! s 12 4 year)
          (string-set! s 16 #\space)
          (put-two-digits! s 17 (fxquotient secs 3600))
          (string-set! s 19 #\:)
          (put-two-digits! s 20 (fxremainder (fxquotient secs 60) 60))
          (string-set! s 22 #\:)
          (put-two-digits! s 23 (fxremainder secs 60))
          (string-copy! " GMT" 0 s 25 4)
          s))))

  (define (http-date->instant s)
    (unless (string? s) (assertion-violationf 'http-date->instant "~s is not a string" s))
    (let-values ([(year month day) (civil-from-days (fxdiv (time-second (current-time 'time-utc)) 86400))])
      (http-date->instant-in-year s year)))

  ;; RFC 9110 section 5.6.7's three forms, case-sensitive. A two-digit
  ;; year more than 50 years after this year is the latest past year with
  ;; those digits.
  (define (http-date->instant-in-year s this-year)
    (let ([n (string-length s)])
      (define (at? i text) (and (fx<= (fx+ i (string-length text)) n) (string=? (substring s i (fx+ i (string-length text))) text)))
      (define (two i) (let ([a (digit-at s i)] [b (digit-at s (fx+ i 1))]) (and a b (fx+ (fx* a 10) b))))
      (define (four i) (let ([a (two i)] [b (two (fx+ i 2))]) (and a b (fx+ (fx* a 100) b))))
      (define (clock i)
        (and (at? (fx+ i 2) ":") (at? (fx+ i 5) ":")
             (let ([h (two i)] [m (two (fx+ i 3))] [sec (two (fx+ i 6))])
               (and h m sec (list h m sec)))))
      (define (finish year month day time)
        (and time (fx>= year 0) (fx<= 1 day (days-in-month year month))
             (fx<= (car time) 23) (fx<= (cadr time) 59) (fx<= (caddr time) 60)
             (%make-instant
               (fx+ (fx* 86400 (days-from-civil year month day))
                    (fx+ (fx* 3600 (car time)) (fx+ (fx* 60 (cadr time)) (fxmin 59 (caddr time)))))
               0)))
      (cond
        [(and (fx= n 29) (name-index day-names s 0 #f) (at? 3 ", ") (at? 7 " ") (at? 11 " ") (at? 16 " ")
              (at? 25 " GMT"))
         (let ([day (two 5)] [month (name-index month-names s 8 #f)] [year (four 12)])
           (and day month year (finish year (fx+ month 1) day (clock 17))))]
        [(and (fx= n 24) (name-index day-names s 0 #f) (at? 3 " ") (at? 7 " ") (at? 10 " ") (at? 19 " "))
         (let ([day (if (at? 8 " ") (digit-at s 9) (two 8))] [month (name-index month-names s 4 #f)] [year (four 20)])
           (and day month year (finish year (fx+ month 1) day (clock 11))))]
        [else
         (let ([weekday (name-index long-day-names s 0 #f)])
           (and weekday
                (let ([i (string-length (vector-ref long-day-names weekday))])
                  (and (fx= n (fx+ i 24)) (at? i ", ") (at? (fx+ i 4) "-") (at? (fx+ i 8) "-")
                       (at? (fx+ i 11) " ") (at? (fx+ i 20) " GMT")
                       (let ([day (two (fx+ i 2))] [month (name-index month-names s (fx+ i 5) #f)]
                             [yy (two (fx+ i 9))])
                         (and day month yy
                              (let* ([year (fx+ (fx- this-year (fxmodulo this-year 100)) yy)]
                                     [year (if (fx> year (fx+ this-year 50)) (fx- year 100) year)])
                                (finish year (fx+ month 1) day (clock (fx+ i 12))))))))))]))))
