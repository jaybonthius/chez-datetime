(library (datetime iso8601)
  (export rfc3339->instant instant->rfc3339 instant->iso8601 zoned-date-time->rfc3339
          rfc9557->zoned-date-time zoned-date-time->rfc9557
          iso8601->instant iso8601->plain-date iso8601->plain-time iso8601->plain-date-time
          iso8601->span plain-date->iso8601 plain-time->iso8601 plain-date-time->iso8601
          span->iso8601
          put-two-digits! put-digits!
          power-of-ten)
  (import (chezscheme) (datetime civil) (datetime conditions) (datetime values)
          (datetime arithmetic))

  (define (digit-at s i)
    (let ([v (fx- (char->integer (string-ref s i)) 48)])
      (and (fx<= 0 v 9) v)))

  (define (digits-at s i k)
    (and (fx<= (fx+ i k) (string-length s))
         (let loop ([j i] [v 0])
           (if (fx= j (fx+ i k))
               v
               (let ([d (digit-at s j)]) (and d (loop (fx+ j 1) (fx+ (fx* v 10) d))))))))

  (define (char-at s i) (and (fx< i (string-length s)) (string-ref s i)))

  (define powers-of-ten '#(1 10 100 1000 10000 100000 1000000 10000000 100000000 1000000000))

  (define (power-of-ten k) (vector-ref powers-of-ten k))

  (define (put-two-digits! s i v)
    (string-set! s i (integer->char (fx+ 48 (fxquotient v 10))))
    (string-set! s (fx+ i 1) (integer->char (fx+ 48 (fxremainder v 10)))))

  (define (put-digits! s i k v)
    (let loop ([j (fx+ i (fx- k 1))] [v v])
      (unless (fx< j i)
        (string-set! s j (integer->char (fx+ 48 (fxremainder v 10))))
        (loop (fx- j 1) (fxquotient v 10)))))

  (define (year-length year) (if (fx<= 0 year 9999) 4 7))

  (define (put-year! s i year)
    (if (fx<= 0 year 9999)
        (put-digits! s i 4 year)
        (begin
          (string-set! s i (if (fx< year 0) #\- #\+))
          (put-digits! s (fx+ i 1) 6 (fxabs year)))))

  (define (fraction-length ns digits)
    (cond
      [digits (if (fx= digits 0) 0 (fx+ digits 1))]
      [(fx= ns 0) 0]
      [else (let loop ([k 9] [v ns])
              (if (fx= (fxremainder v 10) 0) (loop (fx- k 1) (fxquotient v 10)) (fx+ k 1)))]))

  (define (put-fraction! s i ns len)
    (unless (fx= len 0)
      (string-set! s i #\.)
      (put-digits! s (fx+ i 1) (fx- len 1) (fxquotient ns (power-of-ten (fx- 10 len))))))

  (define (check-digits who digits)
    (unless (or (not digits) (and (fixnum? digits) (fx<= 0 digits 9)))
      (assertion-violationf who "~s is not #f or a digit count from 0 to 9" digits)))

  (define (offset-length offset) (if (fx= (fxremainder offset 60) 0) 6 9))

  (define (put-offset! s i offset)
    (let ([a (fxabs offset)])
      (string-set! s i (if (fx< offset 0) #\- #\+))
      (put-two-digits! s (fx+ i 1) (fxquotient a 3600))
      (string-set! s (fx+ i 3) #\:)
      (put-two-digits! s (fx+ i 4) (fxremainder (fxquotient a 60) 60))
      (unless (fx= (fxremainder a 60) 0)
        (string-set! s (fx+ i 6) #\:)
        (put-two-digits! s (fx+ i 7) (fxremainder a 60)))))

  (define (date-time-string wall ns digits offset suffix)
    (let*-values ([(days) (fxdiv wall 86400)]
                  [(secs) (fxmod wall 86400)]
                  [(year month day) (civil-from-days days)])
      (let* ([yl (year-length year)]
             [fl (fraction-length ns digits)]
             [at (fx+ (fx+ yl 15) fl)]
             [ol (cond [(not offset) 0] [(eq? offset 'Z) 1] [else (offset-length offset)])]
             [s (make-string (fx+ (fx+ at ol) (string-length suffix)))])
        (put-year! s 0 year)
        (string-set! s yl #\-)
        (put-two-digits! s (fx+ yl 1) month)
        (string-set! s (fx+ yl 3) #\-)
        (put-two-digits! s (fx+ yl 4) day)
        (string-set! s (fx+ yl 6) #\T)
        (put-two-digits! s (fx+ yl 7) (fxquotient secs 3600))
        (string-set! s (fx+ yl 9) #\:)
        (put-two-digits! s (fx+ yl 10) (fxremainder (fxquotient secs 60) 60))
        (string-set! s (fx+ yl 12) #\:)
        (put-two-digits! s (fx+ yl 13) (fxremainder secs 60))
        (put-fraction! s (fx+ yl 15) ns fl)
        (cond
          [(eq? offset 'Z) (string-set! s at #\Z)]
          [offset (put-offset! s at offset)])
        (string-copy! suffix 0 s (fx+ at ol) (string-length suffix))
        s)))

  ;; RFC 3339 has four-digit years only; ISO 8601's expanded years are for
  ;; instant->iso8601 and zoned-date-time->rfc9557, as Temporal writes them.
  (define (check-rfc3339-year who wall x)
    (let-values ([(year month day) (civil-from-days (fxdiv wall 86400))])
      (unless (fx<= 0 year 9999)
        (assertion-violationf who "~s is outside the years 0000 to 9999 that RFC 3339 writes" x))))

  (define instant->rfc3339
    (case-lambda
      [(i) (instant->rfc3339 i #f)]
      [(i digits)
       (check-instant 'instant->rfc3339 i)
       (check-digits 'instant->rfc3339 digits)
       (check-rfc3339-year 'instant->rfc3339 (%instant-seconds i) i)
       (date-time-string (%instant-seconds i) (%instant-nanosecond i) digits 'Z "")]))

  (define instant->iso8601
    (case-lambda
      [(i) (instant->iso8601 i #f)]
      [(i digits)
       (check-instant 'instant->iso8601 i)
       (check-digits 'instant->iso8601 digits)
       (date-time-string (%instant-seconds i) (%instant-nanosecond i) digits 'Z "")]))

  (define zoned-date-time->rfc3339
    (case-lambda
      [(z) (zoned-date-time->rfc3339 z #f)]
      [(z digits)
       (check-zoned-date-time 'zoned-date-time->rfc3339 z)
       (check-digits 'zoned-date-time->rfc3339 digits)
       (let* ([i (%zoned-date-time-instant z)] [offset (%zoned-date-time-offset z)]
              [wall (fx+ (%instant-seconds i) offset)])
         (check-rfc3339-year 'zoned-date-time->rfc3339 wall z)
         (date-time-string wall (%instant-nanosecond i) digits offset ""))]))

  ;; Temporal rounds an offset to the minute when it writes one beside a
  ;; zone name; the name keeps the instant exact.
  (define zoned-date-time->rfc9557
    (case-lambda
      [(z) (zoned-date-time->rfc9557 z #f)]
      [(z digits)
       (define who 'zoned-date-time->rfc9557)
       (check-zoned-date-time who z)
       (check-digits who digits)
       (let ([i (%zoned-date-time-instant z)]
             [offset (%zoned-date-time-offset z)]
             [name (%time-zone-name (%zoned-date-time-time-zone z))])
         (unless name (assertion-violationf who "~s is in a zone with no name" z))
         (date-time-string (fx+ (%instant-seconds i) offset) (%instant-nanosecond i) digits
           (round-to-increment offset 60 'half-expand) (string-append "[" name "]")))]))

  (define (rfc3339->instant s)
    (unless (string? s) (assertion-violationf 'rfc3339->instant "~s is not a string" s))
    (let ([n (string-length s)])
      (and (fx>= n 20)
           (char=? (string-ref s 4) #\-) (char=? (string-ref s 7) #\-)
           (memv (string-ref s 10) '(#\T #\t #\space))
           (char=? (string-ref s 13) #\:) (char=? (string-ref s 16) #\:)
           (let ([year (digits-at s 0 4)] [month (digits-at s 5 2)] [day (digits-at s 8 2)]
                 [hour (digits-at s 11 2)] [minute (digits-at s 14 2)] [second (digits-at s 17 2)])
             (and year month day hour minute second
                  (fx<= 1 month 12) (fx<= 1 day (days-in-month year month))
                  (fx<= hour 23) (fx<= minute 59) (fx<= second 60)
                  (let-values ([(ns i) (if (char=? (string-ref s 19) #\.) (fraction s 20 #f) (values 0 19))])
                    (and ns (fx< i n)
                         (let ([offset (rfc3339-offset s i n)])
                           (and offset
                                (%make-instant
                                  (fx- (fx+ (fx* (days-from-civil year month day) 86400)
                                            (fx+ (fx* hour 3600) (fx+ (fx* minute 60) (fxmin second 59))))
                                       offset)
                                  ns))))))))))

  ;; A fraction of a second in nanoseconds: one or more digits, of which
  ;; the first nine count. Temporal allows at most nine; RFC 3339 any number.
  (define (fraction s i nine-at-most?)
    (let ([n (string-length s)])
      (let loop ([j i] [v 0])
        (let ([d (and (fx< j n) (digit-at s j))])
          (cond
            [(and d (fx< (fx- j i) 9)) (loop (fx+ j 1) (fx+ (fx* v 10) d))]
            [(and d nine-at-most?) (values #f j)]
            [d (loop (fx+ j 1) v)]
            [(fx= j i) (values #f j)]
            [else (values (fx* v (power-of-ten (fx- 9 (fxmin 9 (fx- j i))))) j)])))))

  (define (rfc3339-offset s i n)
    (let ([c (string-ref s i)])
      (cond
        [(or (char=? c #\Z) (char=? c #\z)) (and (fx= (fx+ i 1) n) 0)]
        [(and (or (char=? c #\+) (char=? c #\-)) (fx= (fx+ i 6) n) (char=? (string-ref s (fx+ i 3)) #\:))
         (let ([h (digits-at s (fx+ i 1) 2)] [m (digits-at s (fx+ i 4) 2)])
           (and h m (fx<= h 23) (fx<= m 59)
                (let ([v (fx+ (fx* h 3600) (fx* m 60))]) (if (char=? c #\-) (fx- 0 v) v))))]
        [else #f])))

  (define-record-type parsed
    (sealed #t)
    (fields year month day time offset offset-seconds? z? zone-name iso-calendar?))

  (define (date-part s i)
    (let* ([n (string-length s)]
           [c (char-at s i)])
      (let-values ([(year i) (cond
                               [(memv c '(#\+ #\-))
                                (let ([v (digits-at s (fx+ i 1) 6)])
                                  (if (and v (not (and (fx= v 0) (char=? c #\-))))
                                      (values (if (char=? c #\-) (fx- 0 v) v) (fx+ i 7))
                                      (values #f i)))]
                               [else (values (digits-at s i 4) (fx+ i 4))])])
        (cond
          [(not year) (values #f #f #f i)]
          [(and (eqv? (char-at s i) #\-) (eqv? (char-at s (fx+ i 1)) #\W))
           (week-date year s (fx+ i 2) #t)]
          [(eqv? (char-at s i) #\W) (week-date year s (fx+ i 1) #f)]
          [(eqv? (char-at s i) #\-)
           (let ([month (digits-at s (fx+ i 1) 2)])
             (if (and month (eqv? (char-at s (fx+ i 3)) #\-))
                 (calendar-date year month (digits-at s (fx+ i 4) 2) (fx+ i 6))
                 (ordinal-date year (digits-at s (fx+ i 1) 3) (fx+ i 4) s)))]
          [(and (digits-at s i 4) (not (digit-or-false (char-at s (fx+ i 4)))))
           (calendar-date year (digits-at s i 2) (digits-at s (fx+ i 2) 2) (fx+ i 4))]
          [else (ordinal-date year (digits-at s i 3) (fx+ i 3) s)]))))

  (define (digit-or-false c) (and c (char<=? #\0 c #\9)))

  (define (calendar-date year month day i)
    (if (and month day (fx<= 1 month 12) (fx<= 1 day (days-in-month year month)))
        (values year month day i)
        (values #f #f #f i)))

  ;; Temporal's grammar checks only a date's month and day, so a time read
  ;; beside a date beyond the range is a time; a week or ordinal date needs a
  ;; day count, which such a year has not.
  (define (year-in-range? year) (fx<= -271821 year 275760))

  (define (ordinal-date year ordinal i s)
    (if (and ordinal (year-in-range? year) (not (digit-or-false (char-at s i))) (fx<= 1 ordinal (days-in-year year)))
        (let-values ([(y m d) (civil-from-days (fx+ (days-from-civil year 1 1) (fx- ordinal 1)))])
          (values y m d i))
        (values #f #f #f i)))

  (define (week-date year s i extended?)
    (let ([week (digits-at s i 2)]
          [weekday (if extended?
                       (and (eqv? (char-at s (fx+ i 2)) #\-) (digits-at s (fx+ i 3) 1))
                       (digits-at s (fx+ i 2) 1))])
      (if (and week weekday (year-in-range? year) (fx<= 1 week (weeks-in-iso-year year)) (fx<= 1 weekday 7))
          (let-values ([(y m d) (civil-from-days (days-from-iso-week year week weekday))])
            (values y m d (fx+ i (if extended? 4 3))))
          (values #f #f #f i))))

  ;; Temporal allows a fraction only on seconds, and colons throughout or
  ;; not at all.
  (define (time-part s i)
    (let ([hour (digits-at s i 2)])
      (if (not (and hour (fx<= hour 23)))
          (values #f i)
          (let* ([extended? (eqv? (char-at s (fx+ i 2)) #\:)]
                 [step (if extended? 1 0)]
                 [minute-at (fx+ (fx+ i 2) step)]
                 [minute (and (or extended? (digit-or-false (char-at s minute-at))) (digits-at s minute-at 2))])
            (cond
              [(not minute) (if extended? (values #f i) (values (* hour 3600000000000) (fx+ i 2)))]
              [(fx> minute 59) (values #f i)]
              [else
               (let* ([after-minute (fx+ minute-at 2)]
                      [second-at (fx+ after-minute step)]
                      [has-second? (if extended?
                                       (eqv? (char-at s after-minute) #\:)
                                       (digit-or-false (char-at s after-minute)))]
                      [second (and has-second? (digits-at s second-at 2))])
                 (cond
                   [(not has-second?)
                    (values (* (fx+ (fx* hour 3600) (fx* minute 60)) 1000000000) after-minute)]
                   [(not (and second (fx<= second 60))) (values #f i)]
                   [else
                    (let-values ([(ns j) (if (memv (char-at s (fx+ second-at 2)) '(#\. #\,))
                                             (fraction s (fx+ second-at 3) #t)
                                             (values 0 (fx+ second-at 2)))])
                      (if ns
                          (values (+ (* (fx+ (fx* hour 3600) (fx+ (fx* minute 60) (fxmin second 59))) 1000000000)
                                     ns)
                                  j)
                          (values #f i)))]))])))))

  (define (offset-part s i sub-minute?)
    (let ([c (char-at s i)] [hour (digits-at s (fx+ i 1) 2)])
      (if (not (and (memv c '(#\+ #\-)) hour (fx<= hour 23)))
          (values #f #f i)
          (let* ([sign (if (char=? c #\-) -1 1)]
                 [extended? (eqv? (char-at s (fx+ i 3)) #\:)]
                 [minute-at (if extended? (fx+ i 4) (fx+ i 3))]
                 [minute (and (or extended? (digit-or-false (char-at s minute-at))) (digits-at s minute-at 2))])
            (cond
              [(not minute) (if extended? (values #f #f i) (values (* sign hour 3600000000000) #f (fx+ i 3)))]
              [(fx> minute 59) (values #f #f i)]
              [else
               (let* ([after (fx+ minute-at 2)]
                      [has-second? (and sub-minute?
                                        (if extended?
                                            (eqv? (char-at s after) #\:)
                                            (digit-or-false (char-at s after))))]
                      [second-at (if extended? (fx+ after 1) after)]
                      [second (and has-second? (digits-at s second-at 2))])
                 (cond
                   [(not has-second?)
                    (values (* sign (fx+ (fx* hour 3600) (fx* minute 60)) 1000000000) #f after)]
                   [(not (and second (fx<= second 59))) (values #f #f i)]
                   [else
                    (let-values ([(ns j) (if (memv (char-at s (fx+ second-at 2)) '(#\. #\,))
                                             (fraction s (fx+ second-at 3) #t)
                                             (values 0 (fx+ second-at 2)))])
                      (if ns
                          (values (* sign (+ (* (fx+ (fx* hour 3600) (fx+ (fx* minute 60) second)) 1000000000) ns))
                                  #t j)
                          (values #f #f i)))]))])))))

  (define (tz-leading? c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char=? c #\.) (char=? c #\_)))

  (define (tz-char? c) (or (tz-leading? c) (char<=? #\0 c #\9) (char=? c #\-) (char=? c #\+)))

  (define (zone-identifier? id)
    (let ([n (string-length id)])
      (and (fx> n 0)
           (if (memv (string-ref id 0) '(#\+ #\-))
               (let-values ([(offset seconds? j) (offset-part id 0 #f)]) (and offset (fx= j n)))
               (let loop ([i 0] [start? #t])
                 (cond
                   [(fx= i n) (not start?)]
                   [start? (and (tz-leading? (string-ref id i)) (loop (fx+ i 1) #f))]
                   [(char=? (string-ref id i) #\/) (loop (fx+ i 1) #t)]
                   [else (and (tz-char? (string-ref id i)) (loop (fx+ i 1) #f))]))))))

  (define (annotation-key? k)
    (and (fx> (string-length k) 0)
         (let ([c (string-ref k 0)]) (or (char<=? #\a c #\z) (char=? c #\_)))
         (for-all (lambda (c) (or (char<=? #\a c #\z) (char=? c #\_) (char<=? #\0 c #\9) (char=? c #\-)))
           (string->list k))))

  (define (annotation-value? v)
    (let ([n (string-length v)])
      (and (fx> n 0)
           (let loop ([i 0] [after-dash? #t])
             (if (fx= i n)
                 (not after-dash?)
                 (let ([c (string-ref v i)])
                   (cond
                     [(or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9)) (loop (fx+ i 1) #f)]
                     [(and (char=? c #\-) (not after-dash?)) (loop (fx+ i 1) #t)]
                     [else #f])))))))

  ;; RFC 9557's suffixes: at most one zone, then keys and values. A critical
  ;; key this library does not know makes the string one it cannot read.
  (define (annotations s i)
    (let ([n (string-length s)])
      (let loop ([i i] [zone ""] [first? #t] [calendar #f] [calendar-critical? #f])
        (cond
          [(fx= i n) (cons zone (or calendar ""))]
          [(not (char=? (string-ref s i) #\[)) #f]
          [else
           (let ([close (let find ([j (fx+ i 1)])
                          (cond [(fx= j n) #f] [(char=? (string-ref s j) #\]) j] [else (find (fx+ j 1))]))])
             (and close
                  (let* ([critical? (eqv? (char-at s (fx+ i 1)) #\!)]
                         [body (substring s (if critical? (fx+ i 2) (fx+ i 1)) close)]
                         [eq (let find ([j 0])
                               (cond [(fx= j (string-length body)) #f]
                                     [(char=? (string-ref body j) #\=) j]
                                     [else (find (fx+ j 1))]))])
                    (cond
                      [(not eq)
                       (and first? (zone-identifier? body) (loop (fx+ close 1) body #f calendar calendar-critical?))]
                      [else
                       (let ([key (substring body 0 eq)] [value (substring body (fx+ eq 1) (string-length body))])
                         (and (annotation-key? key) (annotation-value? value)
                              (cond
                                [(string=? key "u-ca")
                                 (cond
                                   [(not calendar) (loop (fx+ close 1) zone #f value critical?)]
                                   [(or critical? calendar-critical?) #f]
                                   [else (loop (fx+ close 1) zone #f calendar calendar-critical?)])]
                                [critical? #f]
                                [else (loop (fx+ close 1) zone #f calendar calendar-critical?)])))]))))]))))

  (define (parse-temporal s)
    (let*-values ([(n) (string-length s)]
                  [(year month day i) (date-part s 0)])
      (and year
           (let*-values ([(time i) (if (memv (char-at s i) '(#\T #\t #\space))
                                       (time-part s (fx+ i 1))
                                       (values 'none i))]
                         [(offset seconds? z? i)
                          (cond
                            [(not time) (values #f #f #f #f)]
                            [(eq? time 'none) (values #f #f #f i)]
                            [(memv (char-at s i) '(#\Z #\z)) (values #f #f #t (fx+ i 1))]
                            [(memv (char-at s i) '(#\+ #\-))
                             (let-values ([(offset seconds? j) (offset-part s i #t)])
                               (if offset (values offset seconds? #f j) (values #f #f #f #f)))]
                            [else (values #f #f #f i)])])
             (and i time
                  (let ([suffixes (annotations s i)])
                    (and suffixes
                         (make-parsed year month day (and (not (eq? time 'none)) time) offset seconds? z?
                           (and (not (string=? (car suffixes) "")) (car suffixes))
                           (iso-calendar? (cdr suffixes))))))))))

  ;; This library has only ISO 8601's calendar; instants and times have
  ;; none, so a string for one may name any.
  (define (iso-calendar? calendar)
    (or (string=? calendar "") (string-ci=? calendar "iso8601")))

  (define (parsed-wall p)
    (fx+ (fx* 86400 (days-from-civil (parsed-year p) (parsed-month p) (parsed-day p)))
         (fxquotient (or (parsed-time p) 0) 1000000000)))

  (define (parsed-nanosecond p) (fxremainder (or (parsed-time p) 0) 1000000000))

  (define (check-string who s) (unless (string? s) (assertion-violationf who "~s is not a string" s)))

  (define (offset-instant wall ns offset)
    (let-values ([(seconds ns) (div-and-mod (- (+ (* wall 1000000000) ns) offset) 1000000000)])
      (and (instant-in-range? seconds ns) (%make-instant seconds ns))))

  (define (iso8601->instant s)
    (check-string 'iso8601->instant s)
    (let ([p (parse-temporal s)])
      (and p (year-in-range? (parsed-year p)) (parsed-time p) (or (parsed-z? p) (parsed-offset p))
           (offset-instant (parsed-wall p) (parsed-nanosecond p) (or (parsed-offset p) 0)))))

  (define (iso8601->plain-date s)
    (check-string 'iso8601->plain-date s)
    (let ([p (parse-temporal s)])
      (and p (year-in-range? (parsed-year p)) (not (parsed-z? p)) (parsed-iso-calendar? p)
           (days-in-range? (days-from-civil (parsed-year p) (parsed-month p) (parsed-day p)))
           (%make-plain-date (parsed-year p) (parsed-month p) (parsed-day p)))))

  (define (iso8601->plain-date-time s)
    (check-string 'iso8601->plain-date-time s)
    (let ([p (parse-temporal s)])
      (and p (year-in-range? (parsed-year p)) (not (parsed-z? p)) (parsed-iso-calendar? p)
           (wall-in-range? (parsed-wall p) (parsed-nanosecond p))
           (wall-seconds->plain-date-time (parsed-wall p) (parsed-nanosecond p)))))

  (define (month-day-or-year-month? s)
    (let ([n (string-length s)])
      (define (month? i) (let ([m (digits-at s i 2)]) (and m (fx<= 1 m 12) m)))
      (define (day-of? m i) (let ([d (digits-at s i 2)]) (and d (fx<= 1 d (days-in-month 2000 m)))))
      (define (ends? i) (or (fx= i n) (char=? (string-ref s i) #\[)))
      (or (let* ([i (if (and (fx>= n 2) (string=? (substring s 0 2) "--")) 2 0)]
                 [m (month? i)])
            (and m (or (and (eqv? (char-at s (fx+ i 2)) #\-) (day-of? m (fx+ i 3)) (ends? (fx+ i 5)))
                       (and (day-of? m (fx+ i 2)) (ends? (fx+ i 4))))))
          (let ([i (if (memv (char-at s 0) '(#\+ #\-)) 7 4)])
            (and (if (fx= i 7) (digits-at s 1 6) (digits-at s 0 4))
                 (or (and (eqv? (char-at s i) #\-) (month? (fx+ i 1)) (ends? (fx+ i 3)))
                     (and (month? i) (ends? (fx+ i 2)))))))))

  ;; A time alone, with or without T; without T it must not also read as a
  ;; month and day or a year and month.
  (define (iso8601->plain-time s)
    (check-string 'iso8601->plain-time s)
    (let ([n (string-length s)])
      (define (time-only i)
        (let-values ([(time j) (time-part s i)])
          (and time
               (let-values ([(j ok?) (cond
                                       [(memv (char-at s j) '(#\Z #\z)) (values j #f)]
                                       [(memv (char-at s j) '(#\+ #\-))
                                        (let-values ([(offset seconds? k) (offset-part s j #t)])
                                          (values k (and offset #t)))]
                                       [else (values j #t)])])
                 (and ok? (annotations s j) (nanoseconds->plain-time time))))))
      (or (and (fx> n 0) (memv (string-ref s 0) '(#\T #\t)) (time-only 1))
          (let ([p (parse-temporal s)])
            (and p (parsed-time p) (not (parsed-z? p)) (nanoseconds->plain-time (parsed-time p))))
          (and (not (month-day-or-year-month? s)) (time-only 0)))))

  ;; Temporal's CheckISODaysRange, which a date given with both an offset
  ;; and a zone must pass before the zone is consulted.
  (define (days-in-temporal-range? days) (fx<= -100000000 days 100000000))

  ;; Temporal's offset option for a string that gives both an offset and a
  ;; zone; an offset given only to the minute also matches a zone offset
  ;; that rounds to it.
  (define (resolve-offset who zone wall ns offset seconds? choice conflict)
    (define (by-offset)
      (or (offset-instant wall ns offset) (raise-datetime-error who "instant out of range")))
    (define (matches? zone-offset)
      (or (= (* zone-offset 1000000000) offset)
          (and (not seconds?) (= (* 1000000000 (round-to-increment zone-offset 60 'half-expand)) offset))))
    (case conflict
      [(use) (by-offset)]
      [(ignore) (wall->instant who zone wall ns choice)]
      [else
       (unless (days-in-temporal-range? (fxdiv wall 86400))
         (raise-datetime-error who "date out of range" wall))
       (let-values ([(kind before after) (zone-possible-offsets zone wall)])
         (cond
           [(and (not (eq? kind 'gap)) (matches? before)) (wall->instant who zone wall ns 'earlier)]
           [(and (not (eq? kind 'gap)) (matches? after)) (wall->instant who zone wall ns 'later)]
           [(eq? conflict 'reject) (raise-datetime-error who "offset does not match the zone" offset)]
           [else (wall->instant who zone wall ns choice)]))]))

  (define rfc9557->zoned-date-time
    (case-lambda
      [(s) (rfc9557->zoned-date-time s 'compatible 'reject)]
      [(s choice conflict)
       (define who 'rfc9557->zoned-date-time)
       (check-string who s)
       (check-disambiguation who choice)
       (check-offset-conflict who conflict)
       (let ([p (parse-temporal s)])
         (and p (year-in-range? (parsed-year p)) (parsed-zone-name p) (parsed-iso-calendar? p)
              (let ([zone (time-zone (parsed-zone-name p))])
                (if (not (parsed-time p))
                    (plain-date->zoned-date-time
                      (%make-plain-date (parsed-year p) (parsed-month p) (parsed-day p)) zone)
                    (let ([wall (parsed-wall p)] [ns (parsed-nanosecond p)])
                      (and (wall-in-range? wall ns)
                           (make-zoned-from-seconds
                             (cond
                               [(parsed-z? p) (resolve-offset who zone wall ns 0 #t choice 'use)]
                               [(parsed-offset p)
                                (resolve-offset who zone wall ns (parsed-offset p) (parsed-offset-seconds? p)
                                  choice conflict)]
                               [else (wall->instant who zone wall ns choice)])
                             zone)))))))]))

  (define plain-date->iso8601
    (lambda (d)
      (check-plain-date 'plain-date->iso8601 d)
      (let* ([year (%plain-date-year d)] [yl (year-length year)] [s (make-string (fx+ yl 6))])
        (put-year! s 0 year)
        (string-set! s yl #\-)
        (put-two-digits! s (fx+ yl 1) (%plain-date-month d))
        (string-set! s (fx+ yl 3) #\-)
        (put-two-digits! s (fx+ yl 4) (%plain-date-day d))
        s)))

  (define plain-time->iso8601
    (case-lambda
      [(t) (plain-time->iso8601 t #f)]
      [(t digits)
       (check-plain-time 'plain-time->iso8601 t)
       (check-digits 'plain-time->iso8601 digits)
       (let* ([ns (%plain-time-nanosecond t)] [fl (fraction-length ns digits)] [s (make-string (fx+ 8 fl))])
         (put-two-digits! s 0 (%plain-time-hour t))
         (string-set! s 2 #\:)
         (put-two-digits! s 3 (%plain-time-minute t))
         (string-set! s 5 #\:)
         (put-two-digits! s 6 (%plain-time-second t))
         (put-fraction! s 8 ns fl)
         s)]))

  (define plain-date-time->iso8601
    (case-lambda
      [(dt) (plain-date-time->iso8601 dt #f)]
      [(dt digits)
       (check-plain-date-time 'plain-date-time->iso8601 dt)
       (check-digits 'plain-date-time->iso8601 digits)
       (date-time-string (plain-date-time-wall-seconds dt) (%plain-date-time-nanosecond dt) digits #f "")]))

  (define (span->iso8601 s)
    (check-span 'span->iso8601 s)
    (let ([out (open-output-string)])
      (define (part n designator)
        (unless (zero? n) (put-string out (number->string (abs n))) (put-char out designator)))
      (when (fx< (span-sign s) 0) (put-char out #\-))
      (put-char out #\P)
      (part (%span-years s) #\Y)
      (part (%span-months s) #\M)
      (part (%span-weeks s) #\W)
      (part (%span-days s) #\D)
      (let* ([seconds-ns (abs (+ (* (%span-seconds s) 1000000000) (* (%span-milliseconds s) 1000000)
                                 (* (%span-microseconds s) 1000) (%span-nanoseconds s)))]
             [write-seconds? (or (not (zero? seconds-ns))
                                 (memq (span-default-largest-unit s) '(second millisecond microsecond nanosecond)))])
        (when (or (not (zero? (%span-hours s))) (not (zero? (%span-minutes s))) write-seconds?)
          (put-char out #\T)
          (part (%span-hours s) #\H)
          (part (%span-minutes s) #\M)
          (when write-seconds?
            (let-values ([(whole ns) (div-and-mod seconds-ns 1000000000)])
              (put-string out (number->string whole))
              (unless (zero? ns)
                (let* ([fl (fraction-length ns #f)] [f (make-string fl)])
                  (put-fraction! f 0 ns fl)
                  (put-string out f)))
              (put-char out #\S)))))
      (get-output-string out)))

  ;; A number of more than 30 digits is out of range for every field, so
  ;; reading stops there rather than building ever larger integers.
  (define (iso8601->span s)
    (check-string 'iso8601->span s)
    (let ([n (string-length s)])
      (define (number i)
        (let loop ([j i] [v 0])
          (let ([d (and (fx< j n) (fx< (fx- j i) 31) (digit-at s j))])
            (if d (loop (fx+ j 1) (+ (* v 10) d)) (values (and (fx< i j (fx+ i 31)) v) j)))))
      (define (unit-at i units)
        (and (fx< i n) (assv (char-upcase (string-ref s i)) units)))
      (define (date-units i units fields)
        (cond
          [(fx= i n) (and (pair? fields) (duration-span s fields #f 0))]
          [(char-ci=? (string-ref s i) #\T)
           (time-units (fx+ i 1) '((#\H . hours) (#\M . minutes) (#\S . seconds)) fields #f)]
          [else
           (let-values ([(v j) (number i)])
             (let ([unit (and v (unit-at j units))])
               (and unit (date-units (fx+ j 1) (cdr (memq unit units)) (cons (cons (cdr unit) v) fields)))))]))
      (define (time-units i units fields any?)
        (if (fx= i n)
            (and any? (duration-span s fields #f 0))
            (let-values ([(v j) (number i)])
              (and v
                   (let-values ([(frac k) (if (memv (char-at s j) '(#\. #\,))
                                              (fraction s (fx+ j 1) #t)
                                              (values #f j))])
                     (and (or frac (fx= k j))
                          (let ([unit (unit-at k units)])
                            (and unit
                                 (let ([fields (cons (cons (cdr unit) v) fields)])
                                   (if frac
                                       (and (fx= (fx+ k 1) n) (duration-span s fields (cdr unit) frac))
                                       (time-units (fx+ k 1) (cdr (memq unit units)) fields #t)))))))))))
      (let ([i (if (memv (char-at s 0) '(#\+ #\-)) 1 0)])
        (and (fx< i n) (char-ci=? (string-ref s i) #\P)
             (date-units (fx+ i 1) '((#\Y . years) (#\M . months) (#\W . weeks) (#\D . days)) '())))))

  (define (duration-span s fields fraction-unit fraction)
    (let* ([sign (if (char=? (string-ref s 0) #\-) -1 1)]
           [f (lambda (u) (cond [(assq u fields) => cdr] [else 0]))]
           [excess (* fraction (case fraction-unit [(hours) 3600] [(minutes) 60] [else 1]))]
           [years (* sign (f 'years))] [months (* sign (f 'months))] [weeks (* sign (f 'weeks))]
           [days (* sign (f 'days))] [hours (* sign (f 'hours))]
           [minutes (* sign (+ (f 'minutes) (quotient excess 60000000000)))]
           [seconds (* sign (+ (f 'seconds) (remainder (quotient excess 1000000000) 60)))]
           [milliseconds (* sign (remainder (quotient excess 1000000) 1000))]
           [microseconds (* sign (remainder (quotient excess 1000) 1000))]
           [nanoseconds (* sign (remainder excess 1000))])
      (and (span-valid? years months weeks days hours minutes seconds milliseconds microseconds nanoseconds)
           (%make-span years months weeks days hours minutes seconds milliseconds microseconds nanoseconds)))))
