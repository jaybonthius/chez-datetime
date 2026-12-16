(library (datetime strftime)
  (export format-date-time parse-date-time)
  (import (chezscheme) (datetime civil) (datetime conditions) (datetime values) (datetime iso8601)
          (datetime rfc5322))

  (define long-month-names
    '#("January" "February" "March" "April" "May" "June" "July" "August" "September" "October"
       "November" "December"))

  ;; What a value gives a pattern; #f marks a field the value does not
  ;; have.
  (define-record-type parts
    (sealed #t)
    (fields year month day weekday day-of-year hour minute second nanosecond
            offset zone-name abbreviation epoch-seconds))

  (define (date-fields year month day)
    (let ([days (days-from-civil year month day)])
      (values (weekday-from-days days) (day-of-year year month day))))

  (define (value->fields who x)
    (cond
      [(zoned-date-time? x)
       (let* ([dt (zoned-date-time->plain-date-time x)]
              [zone (zoned-date-time-time-zone x)]
              [i (zoned-date-time-instant x)])
         (let-values ([(weekday doy) (date-fields (plain-date-time-year dt) (plain-date-time-month dt)
                                       (plain-date-time-day dt))])
           (make-parts (plain-date-time-year dt) (plain-date-time-month dt) (plain-date-time-day dt)
             weekday doy (plain-date-time-hour dt) (plain-date-time-minute dt) (plain-date-time-second dt)
             (plain-date-time-nanosecond dt) (zoned-date-time-offset x) (time-zone-name zone)
             (time-zone-abbreviation zone i) (instant-seconds i))))]
      [(instant? x) (value->fields who (instant->zoned-date-time x (time-zone "UTC")))]
      [(plain-date-time? x)
       (let-values ([(weekday doy) (date-fields (plain-date-time-year x) (plain-date-time-month x)
                                     (plain-date-time-day x))])
         (make-parts (plain-date-time-year x) (plain-date-time-month x) (plain-date-time-day x)
           weekday doy (plain-date-time-hour x) (plain-date-time-minute x) (plain-date-time-second x)
           (plain-date-time-nanosecond x) #f #f #f #f))]
      [(plain-date? x)
       (let-values ([(weekday doy) (date-fields (plain-date-year x) (plain-date-month x) (plain-date-day x))])
         (make-parts (plain-date-year x) (plain-date-month x) (plain-date-day x) weekday doy
           #f #f #f #f #f #f #f #f))]
      [(plain-time? x)
       (make-parts #f #f #f #f #f (plain-time-hour x) (plain-time-minute x) (plain-time-second x)
         (plain-time-nanosecond x) #f #f #f #f)]
      [else (assertion-violationf who "~s is not a date, time, date-time, zoned date-time or instant" x)]))

  ;; A directive: flags, then a width, then colons or a dot, then a letter.
  (define-record-type directive
    (sealed #t)
    (fields pad letter-case width colons dot? letter end))

  (define (read-directive who pattern i)
    (let ([n (string-length pattern)])
      (let flags ([i i] [pad #f] [letter-case #f])
        (let ([c (and (fx< i n) (string-ref pattern i))])
          (case c
            [(#\_) (flags (fx+ i 1) #\space letter-case)]
            [(#\-) (flags (fx+ i 1) 'none letter-case)]
            [(#\0) (flags (fx+ i 1) #\0 letter-case)]
            [(#\^) (flags (fx+ i 1) pad 'upper)]
            [(#\#) (flags (fx+ i 1) pad 'swap)]
            [else
             (let width ([i i] [w #f])
               (let ([c (and (fx< i n) (string-ref pattern i))])
                 (if (and c (char<=? #\0 c #\9) (fx< (or w 0) 1000))
                     (width (fx+ i 1) (fx+ (fx* 10 (or w 0)) (fx- (char->integer c) 48)))
                     (let colons ([i i] [k 0])
                       (let ([c (and (fx< i n) (string-ref pattern i))])
                         (cond
                           [(and c (char=? c #\:) (fx< k 3)) (colons (fx+ i 1) (fx+ k 1))]
                           [(and c (char=? c #\.) (fx= k 0) (fx< (fx+ i 1) n))
                            (make-directive pad letter-case (and w (fxmin w 20)) 0 #t (string-ref pattern (fx+ i 1)) (fx+ i 2))]
                           [c (make-directive pad letter-case (and w (fxmin w 20)) k #f c (fx+ i 1))]
                           [else (assertion-violationf who "~s ends inside a directive" pattern)]))))))])))))

  (define (expansion letter)
    (case letter
      [(#\c) "%a %b %e %H:%M:%S %Y"]
      [(#\D) "%m/%d/%y"]
      [(#\F) "%Y-%m-%d"]
      [(#\R) "%H:%M"]
      [(#\r) "%I:%M:%S %p"]
      [(#\T) "%H:%M:%S"]
      [(#\X) "%H:%M:%S"]
      [(#\x) "%m/%d/%y"]
      [else #f]))

  (define (put-padded out v default-pad default-width d)
    (let* ([pad (or (directive-pad d) default-pad)]
           [width (or (directive-width d) default-width)]
           [digits (number->string (abs v))]
           [fill (fx- width (fx+ (string-length digits) (if (< v 0) 1 0)))])
      (when (< v 0) (put-char out #\-))
      (when (and (char? pad) (fx> fill 0))
        (put-string out (make-string fill pad)))
      (put-string out digits)))

  (define (put-text out s d)
    (put-string out
      (case (directive-letter-case d)
        [(upper) (string-upcase s)]
        [(swap) (cond
                  [(string=? s (string-upcase s)) (string-downcase s)]
                  [(string=? s (string-downcase s)) (string-upcase s)]
                  [else s])]
        [else s])))

  (define (offset-text offset colons)
    (let* ([a (fxabs offset)] [h (fxquotient a 3600)] [m (fxremainder (fxquotient a 60) 60)] [s (fxremainder a 60)]
           [two (lambda (v) (if (fx< v 10) (string-append "0" (number->string v)) (number->string v)))]
           [sign (if (fx< offset 0) "-" "+")])
      (case colons
        [(0) (string-append sign (two h) (two m) (if (fx= s 0) "" (two s)))]
        [(1) (string-append sign (two h) ":" (two m) (if (fx= s 0) "" (string-append ":" (two s))))]
        [(2) (string-append sign (two h) ":" (two m) ":" (two s))]
        [else (string-append sign (two h)
                (cond [(fx> s 0) (string-append ":" (two m) ":" (two s))]
                      [(fx> m 0) (string-append ":" (two m))]
                      [else ""]))])))

  (define (fraction-text ns width)
    (let ([digits (let ([s (number->string (fx+ ns 1000000000))]) (substring s 1 10))])
      (if width
          (if (fx<= width 9) (substring digits 0 width) (string-append digits (make-string (fx- width 9) #\0)))
          (let loop ([k 9]) (if (and (fx> k 1) (char=? (string-ref digits (fx- k 1)) #\0)) (loop (fx- k 1)) (substring digits 0 k))))))

  (define (week-number doy weekday first-day)
    (fxquotient (fx+ (fx- doy 1) (fx- 7 (fxmodulo (fx- weekday first-day) 7))) 7))

  (define (format-date-time pattern x)
    (define who 'format-date-time)
    (unless (string? pattern) (assertion-violationf who "~s is not a string" pattern))
    (let ([f (value->fields who x)] [out (open-output-string)])
      (define (need v what) (or v (assertion-violationf who "~s has no ~a for ~s" x what pattern)))
      (let run ([pattern pattern] [depth 0])
        (let ([n (string-length pattern)])
          (let loop ([i 0])
            (when (fx< i n)
              (let ([c (string-ref pattern i)])
                (if (not (char=? c #\%))
                    (begin (put-char out c) (loop (fx+ i 1)))
                    (let* ([d (read-directive who pattern (fx+ i 1))] [letter (directive-letter d)])
                      (define (number v pad width) (put-padded out v pad width d))
                      (define (year) (need (parts-year f) "date"))
                      (define (hour) (need (parts-hour f) "time"))
                      (define (iso-week)
                        (iso-week-from-days (days-from-civil (year) (parts-month f) (parts-day f))))
                      (cond
                        [(directive-dot? d)
                         (unless (char=? letter #\f) (assertion-violationf who "~s has an unknown directive" pattern))
                         (let ([ns (need (parts-nanosecond f) "time")])
                           (unless (and (fx= ns 0) (not (directive-width d)))
                             (put-char out #\.)
                             (put-string out (fraction-text ns (directive-width d)))))]
                        [(expansion letter) => (lambda (e) (run e (fx+ depth 1)))]
                        [else
                         (case letter
                           [(#\%) (put-char out #\%)]
                           [(#\a) (put-text out (vector-ref day-names (fx- (need (parts-weekday f) "date") 1)) d)]
                           [(#\A) (put-text out (vector-ref long-day-names (fx- (need (parts-weekday f) "date") 1)) d)]
                           [(#\b #\h) (put-text out (vector-ref month-names (fx- (need (parts-month f) "date") 1)) d)]
                           [(#\B) (put-text out (vector-ref long-month-names (fx- (need (parts-month f) "date") 1)) d)]
                           [(#\C) (number (div (year) 100) #\0 2)]
                           [(#\d) (number (need (parts-day f) "date") #\0 2)]
                           [(#\e) (number (need (parts-day f) "date") #\space 2)]
                           [(#\f) (put-string out (fraction-text (need (parts-nanosecond f) "time") (directive-width d)))]
                           [(#\N) (put-string out (fraction-text (need (parts-nanosecond f) "time") (or (directive-width d) 9)))]
                           [(#\G) (number (let-values ([(y w) (iso-week)]) y) #\0 4)]
                           [(#\g) (number (let-values ([(y w) (iso-week)]) (mod y 100)) #\0 2)]
                           [(#\H) (number (hour) #\0 2)]
                           [(#\I) (number (let ([h (fxmodulo (hour) 12)]) (if (fx= h 0) 12 h)) #\0 2)]
                           [(#\j) (number (need (parts-day-of-year f) "date") #\0 3)]
                           [(#\k) (number (hour) #\space 2)]
                           [(#\l) (number (let ([h (fxmodulo (hour) 12)]) (if (fx= h 0) 12 h)) #\space 2)]
                           [(#\M) (number (need (parts-minute f) "time") #\0 2)]
                           [(#\m) (number (need (parts-month f) "date") #\0 2)]
                           [(#\n) (put-char out #\newline)]
                           [(#\t) (put-char out #\tab)]
                           [(#\p) (put-text out (if (fx< (hour) 12) "AM" "PM") d)]
                           [(#\P) (put-text out (if (fx< (hour) 12) "am" "pm") d)]
                           [(#\Q) (put-string out (or (parts-zone-name f)
                                                      (offset-text (need (parts-offset f) "zone")
                                                        (if (fx= (directive-colons d) 0) 0 1))))]
                           [(#\q) (number (fx+ (fxquotient (fx- (need (parts-month f) "date") 1) 3) 1) #\0 1)]
                           [(#\S) (number (need (parts-second f) "time") #\0 2)]
                           [(#\s) (number (need (parts-epoch-seconds f) "instant") #\0 1)]
                           [(#\U) (number (week-number (need (parts-day-of-year f) "date") (parts-weekday f) 7) #\0 2)]
                           [(#\u) (number (need (parts-weekday f) "date") #\0 1)]
                           [(#\V) (number (let-values ([(y w) (iso-week)]) w) #\0 2)]
                           [(#\W) (number (week-number (need (parts-day-of-year f) "date") (parts-weekday f) 1) #\0 2)]
                           [(#\w) (number (fxmodulo (need (parts-weekday f) "date") 7) #\0 1)]
                           [(#\Y) (number (year) #\0 4)]
                           [(#\y) (number (mod (year) 100) #\0 2)]
                           [(#\Z) (put-text out (need (parts-abbreviation f) "zone") d)]
                           [(#\z) (put-string out (offset-text (need (parts-offset f) "offset") (directive-colons d)))]
                           [else (assertion-violationf who "~s has an unknown directive %~a" pattern letter)])])
                      (loop (directive-end d)))))))))
      (get-output-string out)))

  (define-record-type parse-state
    (sealed #t)
    (fields (mutable year) (mutable century) (mutable short-year) (mutable month) (mutable day)
            (mutable day-of-year) (mutable weekday) (mutable week-year) (mutable short-week-year)
            (mutable week) (mutable hour) (mutable pm?) (mutable minute) (mutable second)
            (mutable nanosecond) (mutable offset) (mutable zone) (mutable epoch-seconds)))

  (define (new-parse-state) (make-parse-state #f #f #f #f #f #f #f #f #f #f #f #f #f #f #f #f #f #f))

  ;; Reads the text against the pattern; numbers may have fewer digits
  ;; than their width and leading spaces, a width given in the pattern is
  ;; the most digits read, and names, full or abbreviated as POSIX allows,
  ;; match in any case. Returns the value the fields make, or #f.
  (define (parse-date-time pattern text)
    (define who 'parse-date-time)
    (unless (string? pattern) (assertion-violationf who "~s is not a string" pattern))
    (unless (string? text) (assertion-violationf who "~s is not a string" text))
    (let ([st (new-parse-state)] [tn (string-length text)] [width #f])
      (define (skip-spaces j) (if (and (fx< j tn) (char=? (string-ref text j) #\space)) (skip-spaces (fx+ j 1)) j))
      (define (unsigned j most)
        (let loop ([k j] [v 0])
          (if (and (fx< k tn) (fx< (fx- k j) most) (char<=? #\0 (string-ref text k) #\9))
              (loop (fx+ k 1) (+ (* v 10) (fx- (char->integer (string-ref text k)) 48)))
              (values (and (fx> k j) v) k))))
      (define (signed j most)
        (if (and (fx< j tn) (memv (string-ref text j) '(#\+ #\-)))
            (let-values ([(v k) (unsigned (fx+ j 1) most)])
              (values (and v (if (char=? (string-ref text j) #\-) (- v) v)) k))
            (unsigned j most)))
      (define (names j long short)
        (let loop ([k 0])
          (and (fx< k (vector-length long))
               (let ([try (lambda (name)
                            (let ([end (fx+ j (string-length name))])
                              (and (fx<= end tn) (string-ci=? name (substring text j end)) end)))])
                 (cond
                   [(try (vector-ref long k)) => (lambda (end) (cons k end))]
                   [(try (vector-ref short k)) => (lambda (end) (cons k end))]
                   [else (loop (fx+ k 1))])))))
      (define (offset j colons)
        (cond
          [(and (fx< j tn) (memv (string-ref text j) '(#\Z #\z))) (cons 0 (fx+ j 1))]
          [(and (fx< j tn) (memv (string-ref text j) '(#\+ #\-)))
           (let* ([sign (if (char=? (string-ref text j) #\-) -1 1)]
                  [two (lambda (k) (and (fx<= (fx+ k 2) tn)
                                        (char<=? #\0 (string-ref text k) #\9) (char<=? #\0 (string-ref text (fx+ k 1)) #\9)
                                        (fx+ (fx* 10 (fx- (char->integer (string-ref text k)) 48))
                                             (fx- (char->integer (string-ref text (fx+ k 1))) 48))))]
                  [colon? (lambda (k) (and (fx< k tn) (char=? (string-ref text k) #\:)))]
                  [h (two (fx+ j 1))])
             (and h (fx<= h 23)
                  (let*-values ([(sep) (if (fx= colons 0) 0 1)]
                                [(m k) (let ([k (fx+ j 3)])
                                         (cond
                                           [(and (fx= sep 1) (colon? k) (two (fx+ k 1))) => (lambda (m) (values m (fx+ k 3)))]
                                           [(and (fx= sep 0) (two k)) => (lambda (m) (values m (fx+ k 2)))]
                                           [else (values #f k)]))]
                                [(s k) (if m
                                           (cond
                                             [(and (fx= sep 1) (colon? k) (two (fx+ k 1))) => (lambda (s) (values s (fx+ k 3)))]
                                             [(and (fx= sep 0) (two k)) => (lambda (s) (values s (fx+ k 2)))]
                                             [else (values 0 k)])
                                           (values 0 k))])
                    (and (or m (fx= colons 3) (fx= colons 0))
                         (not (and (fx= colons 2) (fx= k (fx+ j 6))))
                         (fx<= (or m 0) 59) (fx<= s 59)
                         (cons (* sign (+ (* h 3600) (* (or m 0) 60) s)) k)))))]
          [else #f]))
      (define (zone-name j)
        (let loop ([k j])
          (if (and (fx< k tn) (let ([c (string-ref text k)])
                                (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\_ #\/ #\+ #\- #\.)))))
              (loop (fx+ k 1))
              (and (fx> k j) (cons (substring text j k) k)))))
      (define (set-number! j most setter low high)
        (let-values ([(v k) (unsigned (skip-spaces j) (or width most))])
          (and v (<= low v high) (begin (setter st v) k))))
      (let ([end
             (let run ([pattern pattern] [j 0])
        (let ([n (string-length pattern)])
          (let loop ([i 0] [j j])
            (cond
              [(not j) #f]
              [(fx= i n) j]
              [(not (char=? (string-ref pattern i) #\%))
               (loop (fx+ i 1) (and (fx< j tn) (char=? (string-ref text j) (string-ref pattern i)) (fx+ j 1)))]
              [else
               (let* ([d (read-directive who pattern (fx+ i 1))] [letter (directive-letter d)] [next (directive-end d)])
                 (set! width (directive-width d))
                 (cond
                   [(directive-dot? d)
                    (unless (char=? letter #\f) (assertion-violationf who "~s has an unknown directive" pattern))
                    (loop next
                      (if (and (fx< j tn) (char=? (string-ref text j) #\.))
                          (let-values ([(v k) (unsigned (fx+ j 1) 9)])
                            (and v (begin (parse-state-nanosecond-set! st (* v (expt 10 (fx- 9 (fx- k (fx+ j 1)))))) k)))
                          j))]
                   [(expansion letter) => (lambda (e) (loop next (run e j)))]
                   [else
                    (loop next
                      (case letter
                        [(#\%) (and (fx< j tn) (char=? (string-ref text j) #\%) (fx+ j 1))]
                        [(#\a #\A)
                         (let ([m (names j long-day-names day-names)])
                           (and m (begin (parse-state-weekday-set! st (fx+ (car m) 1)) (cdr m))))]
                        [(#\b #\B #\h)
                         (let ([m (names j long-month-names month-names)])
                           (and m (begin (parse-state-month-set! st (fx+ (car m) 1)) (cdr m))))]
                        [(#\C) (set-number! j 2 parse-state-century-set! 0 99)]
                        [(#\d #\e) (set-number! j 2 parse-state-day-set! 1 31)]
                        [(#\f #\N)
                         (let-values ([(v k) (unsigned j 9)])
                           (and v (begin (parse-state-nanosecond-set! st (* v (expt 10 (fx- 9 (fx- k j))))) k)))]
                        [(#\G)
                         (let-values ([(v k) (signed (skip-spaces j) 6)])
                           (and v (begin (parse-state-week-year-set! st v) k)))]
                        [(#\g) (set-number! j 2 parse-state-short-week-year-set! 0 99)]
                        [(#\H #\k) (set-number! j 2 parse-state-hour-set! 0 23)]
                        [(#\I #\l) (set-number! j 2 parse-state-hour-set! 1 12)]
                        [(#\j) (set-number! j 3 parse-state-day-of-year-set! 1 366)]
                        [(#\M) (set-number! j 2 parse-state-minute-set! 0 59)]
                        [(#\m) (set-number! j 2 parse-state-month-set! 1 12)]
                        [(#\n #\t)
                         (let skip ([k j])
                           (if (and (fx< k tn) (char-whitespace? (string-ref text k))) (skip (fx+ k 1)) k))]
                        [(#\p #\P)
                         (and (fx<= (fx+ j 2) tn)
                              (let ([s (string-downcase (substring text j (fx+ j 2)))])
                                (cond
                                  [(string=? s "am") (parse-state-pm?-set! st 'am) (fx+ j 2)]
                                  [(string=? s "pm") (parse-state-pm?-set! st 'pm) (fx+ j 2)]
                                  [else #f])))]
                        [(#\Q)
                         (let ([m (or (offset j 1) (zone-name j))])
                           (and m (begin (if (string? (car m))
                                             (parse-state-zone-set! st (car m))
                                             (parse-state-offset-set! st (car m)))
                                         (cdr m))))]
                        [(#\S) (set-number! j 2 parse-state-second-set! 0 60)]
                        [(#\s)
                         (let-values ([(v k) (signed j 15)])
                           (and v (begin (parse-state-epoch-seconds-set! st v) k)))]
                        [(#\u) (set-number! j 1 parse-state-weekday-set! 1 7)]
                        [(#\w)
                         (let-values ([(v k) (unsigned j 1)])
                           (and v (fx<= v 6) (begin (parse-state-weekday-set! st (if (fx= v 0) 7 v)) k)))]
                        [(#\V) (set-number! j 2 parse-state-week-set! 1 53)]
                        [(#\Y)
                         (let-values ([(v k) (let ([j (skip-spaces j)])
                                               (if (and (fx< j tn) (memv (string-ref text j) '(#\+ #\-)))
                                                   (signed j 6)
                                                   (unsigned j 4)))])
                           (and v (begin (parse-state-year-set! st v) k)))]
                        [(#\y) (set-number! j 2 parse-state-short-year-set! 0 99)]
                        [(#\z)
                         (let ([m (offset j (directive-colons d))])
                           (and m (begin (parse-state-offset-set! st (car m)) (cdr m))))]
                        [(#\Z #\U #\W #\q)
                         (assertion-violationf who "%~a in ~s cannot be parsed" letter pattern)]
                        [else (assertion-violationf who "~s has an unknown directive %~a" pattern letter)]))]))]))))])
        (and end (fx= end tn) (resolve who st)))))

  ;; POSIX's rule for two-digit years: 69 to 99 are 1969 to 1999, 00 to 68
  ;; are 2000 to 2068.
  (define (full-year century short)
    (cond
      [century (+ (* century 100) (or short 0))]
      [(fx< short 69) (fx+ short 2000)]
      [else (fx+ short 1900)]))

  (define (resolve who st)
    (let* ([year (or (parse-state-year st)
                     (and (or (parse-state-short-year st) (parse-state-century st))
                          (full-year (parse-state-century st) (parse-state-short-year st))))]
           [week-year (or (parse-state-week-year st)
                          (and (parse-state-short-week-year st) (full-year #f (parse-state-short-week-year st))))]
           [days (cond
                   [(and year (parse-state-month st) (parse-state-day st))
                    (and (fx<= -271821 year 275760)
                         (fx<= (parse-state-day st) (days-in-month year (parse-state-month st)))
                         (days-from-civil year (parse-state-month st) (parse-state-day st)))]
                   [(and year (parse-state-day-of-year st))
                    (and (fx<= -271821 year 275760) (fx<= (parse-state-day-of-year st) (days-in-year year))
                         (fx+ (days-from-civil year 1 1) (fx- (parse-state-day-of-year st) 1)))]
                   [(and week-year (parse-state-week st) (parse-state-weekday st))
                    (and (fx<= -271821 week-year 275760) (fx<= (parse-state-week st) (weeks-in-iso-year week-year))
                         (days-from-iso-week week-year (parse-state-week st) (parse-state-weekday st)))]
                   [else 'none])]
           [hour (let ([h (parse-state-hour st)])
                   (case (parse-state-pm? st)
                     [(am) (and h (fxmodulo h 12))]
                     [(pm) (and h (fx+ (fxmodulo h 12) 12))]
                     [else h]))]
           [time (and hour
                      (+ (* (+ (* hour 3600) (* (or (parse-state-minute st) 0) 60)
                               (min 59 (or (parse-state-second st) 0)))
                            1000000000)
                         (or (parse-state-nanosecond st) 0)))])
      (cond
        [(not days) #f]
        [(and (eq? days 'none) (or year (parse-state-month st) (parse-state-day st) (parse-state-day-of-year st)
                                  (parse-state-week st)))
         #f]
        [(and (number? days) (not (days-in-range? days))) #f]
        [(and (number? days) (parse-state-weekday st) (not (fx= (parse-state-weekday st) (weekday-from-days days)))) #f]
        [(and (not hour) (or (parse-state-minute st) (parse-state-second st) (parse-state-nanosecond st))) #f]
        [(parse-state-epoch-seconds st)
         => (lambda (seconds)
              (and (instant-in-range? seconds 0)
                   (let ([i (%make-instant seconds 0)])
                     (cond
                       [(parse-state-zone st) (instant->zoned-date-time i (time-zone (parse-state-zone st)))]
                       [(parse-state-offset st) (instant->zoned-date-time i (offset-zone (parse-state-offset st)))]
                       [else i]))))]
        [(or (parse-state-zone st) (parse-state-offset st))
         (and (number? days) time
              (let* ([wall (+ (* days 86400) (quotient time 1000000000))] [ns (remainder time 1000000000)]
                     [zone (if (parse-state-zone st) (time-zone (parse-state-zone st)) (offset-zone (parse-state-offset st)))])
                (and (wall-in-range? wall ns)
                     (make-zoned-from-seconds
                       (if (and (parse-state-zone st) (not (parse-state-offset st)))
                           (wall->instant who zone wall ns 'compatible)
                           (let ([seconds (- wall (parse-state-offset st))])
                             (unless (= (time-zone-offset-seconds zone seconds) (parse-state-offset st))
                               (raise-datetime-error who "offset does not match the zone" (parse-state-offset st)))
                             (check-instant-range who seconds ns)
                             (%make-instant seconds ns)))
                       zone))))]
        [(and (number? days) time)
         (let ([wall (+ (* days 86400) (quotient time 1000000000))])
           (and (wall-in-range? wall (remainder time 1000000000))
                (wall-seconds->plain-date-time wall (remainder time 1000000000))))]
        [(number? days) (days->plain-date days)]
        [time (nanoseconds->plain-time time)]
        [else #f])))

  (define (offset-zone offset)
    (if (fx= offset 0) (time-zone "UTC") (fixed-time-zone offset))))
