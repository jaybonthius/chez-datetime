(library (datetime strftime)
  (export format-date-time parse-date-time)
  (import (chezscheme) (datetime civil) (datetime conditions) (datetime values) (datetime iso8601)
          (datetime rfc5322))

  (define long-month-names
    '#("January" "February" "March" "April" "May" "June" "July" "August" "September" "October"
       "November" "December"))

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
              [zone (%zoned-date-time-time-zone x)]
              [i (%zoned-date-time-instant x)])
         (let-values ([(weekday doy) (date-fields (%plain-date-time-year dt) (%plain-date-time-month dt)
                                       (%plain-date-time-day dt))])
           (make-parts (%plain-date-time-year dt) (%plain-date-time-month dt) (%plain-date-time-day dt)
             weekday doy (%plain-date-time-hour dt) (%plain-date-time-minute dt) (%plain-date-time-second dt)
             (%plain-date-time-nanosecond dt) (%zoned-date-time-offset x) (%time-zone-name zone)
             (time-zone-abbreviation zone i) (%instant-seconds i))))]
      [(instant? x) (value->fields who (instant->zoned-date-time x (time-zone "UTC")))]
      [(plain-date-time? x)
       (let-values ([(weekday doy) (date-fields (%plain-date-time-year x) (%plain-date-time-month x)
                                     (%plain-date-time-day x))])
         (make-parts (%plain-date-time-year x) (%plain-date-time-month x) (%plain-date-time-day x)
           weekday doy (%plain-date-time-hour x) (%plain-date-time-minute x) (%plain-date-time-second x)
           (%plain-date-time-nanosecond x) #f #f #f #f))]
      [(plain-date? x)
       (let-values ([(weekday doy) (date-fields (%plain-date-year x) (%plain-date-month x) (%plain-date-day x))])
         (make-parts (%plain-date-year x) (%plain-date-month x) (%plain-date-day x) weekday doy
           #f #f #f #f #f #f #f #f))]
      [(plain-time? x)
       (make-parts #f #f #f #f #f (%plain-time-hour x) (%plain-time-minute x) (%plain-time-second x)
         (%plain-time-nanosecond x) #f #f #f #f)]
      [else (assertion-violationf who "~s is not a date, time, date-time, zoned date-time or instant" x)]))

  (define-record-type directive
    (sealed #t)
    (fields pad letter-case width colons dot? precision letter end))

  ;; Widths and precisions follow jiff: below 256, and padding to at most
  ;; 20 characters, so a pattern cannot ask for unbounded output.
  (define (read-directive who pattern i)
    (let ([n (string-length pattern)])
      (define (char-at i) (and (fx< i n) (string-ref pattern i)))
      (define (number i k)
        (let loop ([j i] [v 0])
          (let ([c (char-at j)])
            (cond
              [(and c (char<=? #\0 c #\9))
               (let ([v (fx+ (fx* 10 v) (fx- (char->integer c) 48))])
                 (when (fx> v 255) (assertion-violationf who "~s has a width or precision above 255" pattern))
                 (loop (fx+ j 1) v))]
              [(fx= j i) (k #f j)]
              [else (k v j)]))))
      (define (letter-at i)
        (or (char-at i) (assertion-violationf who "~s ends inside a directive" pattern)))
      (let flags ([i i] [pad #f] [letter-case #f])
        (case (char-at i)
          [(#\_) (flags (fx+ i 1) #\space letter-case)]
          [(#\-) (flags (fx+ i 1) 'none letter-case)]
          [(#\0) (flags (fx+ i 1) #\0 letter-case)]
          [(#\^) (flags (fx+ i 1) pad 'upper)]
          [(#\#) (flags (fx+ i 1) pad 'swap)]
          [else
           (number i
             (lambda (width i)
               (let ([width (and width (fxmin width 20))])
                 (if (eqv? (char-at i) #\.)
                     (number (fx+ i 1)
                       (lambda (precision i)
                         (make-directive pad letter-case width 0 #t precision (letter-at i) (fx+ i 1))))
                     (let colons ([i i] [k 0])
                       (if (and (eqv? (char-at i) #\:) (fx< k 3))
                           (colons (fx+ i 1) (fx+ k 1))
                           (make-directive pad letter-case width k #f #f (letter-at i) (fx+ i 1))))))))]))))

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

  (define (digit-count v) (if (fx< v 10) 1 (fx+ 1 (digit-count (fxquotient v 10)))))

  ;; number->string takes some 180 ns for a four-digit year, most of a
  ;; directive's cost; digits go to the port one at a time instead.
  (define (put-natural out v)
    (when (fx>= v 10) (put-natural out (fxquotient v 10)))
    (put-char out (integer->char (fx+ 48 (fxremainder v 10)))))

  (define (put-repeated out c k)
    (when (fx> k 0) (put-char out c) (put-repeated out c (fx- k 1))))

  (define (put-two out v)
    (put-char out (integer->char (fx+ 48 (fxquotient v 10))))
    (put-char out (integer->char (fx+ 48 (fxremainder v 10)))))

  (define (put-padded out v default-pad default-width d)
    (put-number out v (or (directive-pad d) default-pad) (or (directive-width d) default-width)))

  (define (put-number out v pad width) (put-signed out (fx< v 0) (fxabs v) pad width))

  (define (put-signed out negative? a pad width)
    (let ([fill (fx- width (fx+ (digit-count a) (if negative? 1 0)))])
      (when (eqv? pad #\space) (put-repeated out #\space fill))
      (when negative? (put-char out #\-))
      (when (eqv? pad #\0) (put-repeated out #\0 fill))
      (put-natural out a)))

  ;; Flags, widths and years as GNU's strftime, and so Emacs and date(1),
  ;; have them: # puts names in capitals and AM, PM and zone abbreviations
  ;; in small letters, ^ leaves %P alone, and a width pads text on the left.
  ;; %F is %+4Y-%m-%d unless a width or a padding flag sets its year's
  ;; width. A year before 0 gives %y and %g from its magnitude, and %C as
  ;; its sign and the magnitude's century, so -0 for years -1 to -99.
  (define (put-text out s d)
    (put-padded-text out
      (case (directive-letter-case d)
        [(upper) (if (char=? (directive-letter d) #\P) s (string-upcase s))]
        [(swap) (if (memv (directive-letter d) '(#\a #\A #\b #\B #\h)) (string-upcase s) (string-downcase s))]
        [else s])
      d))

  (define (put-padded-text out s d)
    (let ([width (directive-width d)])
      (when (and width (not (eq? (directive-pad d) 'none)))
        (put-repeated out (if (eqv? (directive-pad d) #\0) #\0 #\space) (fx- width (string-length s))))
      (put-string out s)))

  ;; GNU writes an offset as a signed number of hours and minutes, padded
  ;; like any number, and its seconds only for %::z and %:::z.
  (define (put-offset out offset colons d)
    (let* ([a (fxabs offset)] [h (fxquotient a 3600)] [m (fxremainder (fxquotient a 60) 60)] [s (fxremainder a 60)]
           [suffix (case colons
                     [(0) ""]
                     [(1) (string #\: (digit (fxquotient m 10)) (digit (fxremainder m 10)))]
                     [(2) (string #\: (digit (fxquotient m 10)) (digit (fxremainder m 10))
                            #\: (digit (fxquotient s 10)) (digit (fxremainder s 10)))]
                     [else (cond
                             [(fx> s 0) (string #\: (digit (fxquotient m 10)) (digit (fxremainder m 10))
                                          #\: (digit (fxquotient s 10)) (digit (fxremainder s 10)))]
                             [(fx> m 0) (string #\: (digit (fxquotient m 10)) (digit (fxremainder m 10)))]
                             [else ""])])]
           [lead (if (fx= colons 0) (fx+ (fx* h 100) m) h)]
           [width (fx- (or (directive-width d) (if (fx= colons 0) 5 (fx+ 3 (string-length suffix))))
                       (string-length suffix))]
           [fill (fx- width (fx+ 1 (digit-count lead)))])
      (case (directive-pad d)
        [(#\space) (put-repeated out #\space fill)])
      (put-char out (if (fx< offset 0) #\- #\+))
      (case (directive-pad d)
        [(#\space none) (void)]
        [else (put-repeated out #\0 fill)])
      (put-natural out lead)
      (put-string out suffix)))

  (define (digit v) (integer->char (fx+ 48 v)))

  (define (put-fraction out ns digits)
    (let ([k (or (and digits (fxmin digits 9))
                 (let loop ([k 9] [v ns])
                   (if (and (fx> k 1) (fx= (fxremainder v 10) 0)) (loop (fx- k 1) (fxquotient v 10)) k)))])
      (do ([j 0 (fx+ j 1)]) ((fx= j k))
        (put-char out (integer->char (fx+ 48 (fxremainder (fxquotient ns (power-of-ten (fx- 8 j))) 10)))))))

  ;; GNU's _ turns %N's trailing zeros into spaces, and - with a width
  ;; drops them.
  (define (put-nanoseconds out ns d)
    (let* ([digits (fxmin 9 (or (directive-width d) 9))]
           [s (call-with-string-output-port (lambda (port) (put-fraction port ns digits)))]
           [kept (let loop ([k digits])
                   (if (and (fx> k 1) (char=? (string-ref s (fx- k 1)) #\0)) (loop (fx- k 1)) k))])
      (case (directive-pad d)
        [(none) (put-string out (if (directive-width d) (substring s 0 kept) s))]
        [(#\space)
         (put-string out (substring s 0 kept))
         (put-repeated out #\space (fx- (or (directive-width d) 9) kept))]
        [else (put-string out s)])))

  (define (week-number doy weekday first-day)
    (fxquotient (fx+ (fx- doy 1) (fx- 7 (fxmodulo (fx- weekday first-day) 7))) 7))

  (define (format-date-time pattern x)
    (define who 'format-date-time)
    (unless (string? pattern) (assertion-violationf who "~s is not a string" pattern))
    (let ([f (value->fields who x)] [out (open-output-string)])
      (define (need v what) (or v (assertion-violationf who "~s has no ~a for ~s" x what pattern)))
      (define (year) (need (parts-year f) "date"))
      (define (hour) (need (parts-hour f) "time"))
      (define (iso-week) (iso-week-from-days (days-from-civil (year) (parts-month f) (parts-day f))))
      (let ([n (string-length pattern)])
        (let loop ([i 0])
          (when (fx< i n)
            (let ([c (string-ref pattern i)])
              (if (not (char=? c #\%))
                  (begin (put-char out c) (loop (fx+ i 1)))
                  (let* ([d (read-directive who pattern (fx+ i 1))] [letter (directive-letter d)])
                    (define (number v pad width) (put-padded out v pad width d))
                    (cond
                      [(directive-dot? d)
                       (unless (char=? letter #\f) (assertion-violationf who "~s has an unknown directive" pattern))
                       (let ([ns (need (parts-nanosecond f) "time")] [precision (directive-precision d)])
                         (unless (if precision (fx= precision 0) (fx= ns 0))
                           (put-char out #\.)
                           (put-fraction out ns precision)))]
                      [(expansion letter)
                       => (lambda (e)
                            (let ([s (format-date-time e x)])
                              (cond
                                [(and (char=? letter #\F) (or (directive-pad d) (directive-width d)))
                                 (put-number out (year) (or (directive-pad d) #\0)
                                   (if (directive-width d) (fx- (directive-width d) 6) 0))
                                 (put-string out (substring s (fx- (string-length s) 6) (string-length s)))]
                                [(and (char=? letter #\F) (fx> (year) 9999)) (put-char out #\+) (put-string out s)]
                                [(eq? (directive-letter-case d) 'swap) (put-padded-text out s d)]
                                [else (put-text out s d)])))]
                      [else
                       (case letter
                         [(#\%) (put-char out #\%)]
                         [(#\a) (put-text out (vector-ref day-names (fx- (need (parts-weekday f) "date") 1)) d)]
                         [(#\A) (put-text out (vector-ref long-day-names (fx- (need (parts-weekday f) "date") 1)) d)]
                         [(#\b #\h) (put-text out (vector-ref month-names (fx- (need (parts-month f) "date") 1)) d)]
                         [(#\B) (put-text out (vector-ref long-month-names (fx- (need (parts-month f) "date") 1)) d)]
                         [(#\C) (let ([y (year)])
                                  (put-signed out (fx< y 0) (fxquotient (fxabs y) 100) (or (directive-pad d) #\0)
                                    (or (directive-width d) 2)))]
                         [(#\d) (number (need (parts-day f) "date") #\0 2)]
                         [(#\e) (number (need (parts-day f) "date") #\space 2)]
                         [(#\f) (put-fraction out (need (parts-nanosecond f) "time") (directive-width d))]
                         [(#\N) (put-nanoseconds out (need (parts-nanosecond f) "time") d)]
                         [(#\G) (number (let-values ([(y w) (iso-week)]) y) #\0 4)]
                         [(#\g) (number (let-values ([(y w) (iso-week)]) (fxremainder (fxabs y) 100)) #\0 2)]
                         [(#\H) (number (hour) #\0 2)]
                         [(#\I) (number (let ([h (fxmodulo (hour) 12)]) (if (fx= h 0) 12 h)) #\0 2)]
                         [(#\j) (number (need (parts-day-of-year f) "date") #\0 3)]
                         [(#\k) (number (hour) #\space 2)]
                         [(#\l) (number (let ([h (fxmodulo (hour) 12)]) (if (fx= h 0) 12 h)) #\space 2)]
                         [(#\M) (number (need (parts-minute f) "time") #\0 2)]
                         [(#\m) (number (need (parts-month f) "date") #\0 2)]
                         [(#\n) (put-text out "\n" d)]
                         [(#\t) (put-text out "\t" d)]
                         [(#\p) (put-text out (if (fx< (hour) 12) "AM" "PM") d)]
                         [(#\P) (put-text out (if (fx< (hour) 12) "am" "pm") d)]
                         [(#\Q) (if (parts-zone-name f)
                                    (put-string out (parts-zone-name f))
                                    (put-offset out (need (parts-offset f) "zone")
                                      (if (fx= (directive-colons d) 0) 0 1) d))]
                         [(#\q) (number (fx+ (fxquotient (fx- (need (parts-month f) "date") 1) 3) 1) #\0 1)]
                         [(#\S) (number (need (parts-second f) "time") #\0 2)]
                         [(#\s) (number (need (parts-epoch-seconds f) "instant") #\0 1)]
                         [(#\U) (number (week-number (need (parts-day-of-year f) "date") (parts-weekday f) 7) #\0 2)]
                         [(#\u) (number (need (parts-weekday f) "date") #\0 1)]
                         [(#\V) (number (let-values ([(y w) (iso-week)]) w) #\0 2)]
                         [(#\W) (number (week-number (need (parts-day-of-year f) "date") (parts-weekday f) 1) #\0 2)]
                         [(#\w) (number (fxmodulo (need (parts-weekday f) "date") 7) #\0 1)]
                         [(#\Y) (number (year) #\0 4)]
                         [(#\y) (number (fxremainder (fxabs (year)) 100) #\0 2)]
                         [(#\Z) (put-text out (need (parts-abbreviation f) "zone") d)]
                         [(#\z) (put-offset out (need (parts-offset f) "offset") (directive-colons d) d)]
                         [else (assertion-violationf who "~s has an unknown directive %~a" pattern letter)])])
                    (loop (directive-end d))))))))
      (get-output-string out)))

  (define-record-type parse-state
    (sealed #t)
    (fields (mutable year) (mutable century) (mutable short-year) (mutable month) (mutable day)
            (mutable day-of-year) (mutable weekday) (mutable week-year) (mutable short-week-year)
            (mutable iso-week) (mutable sunday-week) (mutable monday-week) (mutable hour) (mutable pm?)
            (mutable minute) (mutable second) (mutable nanosecond) (mutable offset) (mutable zone)
            (mutable epoch-seconds) (mutable negative-century?)))

  (define (new-parse-state)
    (make-parse-state #f #f #f #f #f #f #f #f #f #f #f #f #f #f #f #f #f #f #f #f #f))

  ;; Reads the text against the pattern as POSIX's strptime and jiff do:
  ;; white space in the pattern matches any run of it, including none; a
  ;; number may follow white space and have fewer digits than its
  ;; directive's, and a width above that allows more; names, full or
  ;; abbreviated, match in any case. Returns the value the fields make, or
  ;; #f.
  (define (parse-date-time pattern text)
    (define who 'parse-date-time)
    (unless (string? pattern) (assertion-violationf who "~s is not a string" pattern))
    (unless (string? text) (assertion-violationf who "~s is not a string" text))
    (let ([st (new-parse-state)] [tn (string-length text)])
      (define (text-char j) (and (fx< j tn) (string-ref text j)))
      (define (skip-white j) (if (and (fx< j tn) (char-whitespace? (string-ref text j))) (skip-white (fx+ j 1)) j))
      (define (unsigned j most)
        (let loop ([k j] [v 0])
          (let ([c (text-char k)])
            (if (and c (fx< (fx- k j) most) (char<=? #\0 c #\9))
                (loop (fx+ k 1) (+ (* v 10) (fx- (char->integer c) 48)))
                (values (and (fx> k j) v) k)))))
      (define (signed j most)
        (let ([c (text-char j)])
          (if (memv c '(#\+ #\-))
              (let-values ([(v k) (unsigned (fx+ j 1) most)])
                (values (and v (if (char=? c #\-) (- v) v)) k))
              (unsigned j most))))
      (define (digits-for d most) (fxmax most (or (directive-width d) 0)))
      (define (number! j d most setter low high)
        (let-values ([(v k) (unsigned (skip-white j) (digits-for d most))])
          (and v (<= low v high) (begin (setter st v) k))))
      (define (signed! j d most setter low high)
        (let-values ([(v k) (signed (skip-white j) (digits-for d most))])
          (and v (<= low v high) (begin (setter st v) k))))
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
      (define (two k)
        (let ([a (text-char k)] [b (text-char (fx+ k 1))])
          (and a b (char<=? #\0 a #\9) (char<=? #\0 b #\9)
               (fx+ (fx* 10 (fx- (char->integer a) 48)) (fx- (char->integer b) 48)))))
      (define (offset-part k colon?)
        (if colon?
            (let ([v (and (eqv? (text-char k) #\:) (two (fx+ k 1)))]) (values v (if v (fx+ k 3) k)))
            (let ([v (two k)]) (values v (if v (fx+ k 2) k)))))
      (define (offset j colons)
        (let ([c (text-char j)])
          (cond
            [(memv c '(#\Z #\z)) (cons 0 (fx+ j 1))]
            [(memv c '(#\+ #\-))
             (let ([h (two (fx+ j 1))] [colon? (fx> colons 0)])
               (and h (fx<= h 23)
                    (let*-values ([(m k) (offset-part (fx+ j 3) colon?)]
                                  [(s k) (if m (offset-part k colon?) (values #f k))])
                      (and (or m (fx= colons 3))
                           (or s (not (fx= colons 2)))
                           (fx<= (or m 0) 59) (fx<= (or s 0) 59)
                           (cons (* (if (char=? c #\-) -1 1) (+ (* h 3600) (* (or m 0) 60) (or s 0))) k)))))]
            [else #f])))
      (define (zone-name j)
        (let loop ([k j])
          (let ([c (text-char k)])
            (if (and c (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\_ #\/ #\+ #\- #\.))))
                (loop (fx+ k 1))
                (and (fx> k j) (cons (substring text j k) k))))))
      (define (fraction! j)
        (let-values ([(v k) (unsigned j 9)])
          (and v (begin (parse-state-nanosecond-set! st (* v (power-of-ten (fx- 9 (fx- k j))))) k))))
      (define (directive j d)
        (case (directive-letter d)
          [(#\%) (and (eqv? (text-char j) #\%) (fx+ j 1))]
          [(#\a #\A)
           (let ([m (names j long-day-names day-names)])
             (and m (begin (parse-state-weekday-set! st (fx+ (car m) 1)) (cdr m))))]
          [(#\b #\B #\h)
           (let ([m (names j long-month-names month-names)])
             (and m (begin (parse-state-month-set! st (fx+ (car m) 1)) (cdr m))))]
          [(#\C)
           (let ([k (signed! j d 2 parse-state-century-set! -99 99)])
             (when k (parse-state-negative-century?-set! st (eqv? (text-char (skip-white j)) #\-)))
             k)]
          [(#\d #\e) (number! j d 2 parse-state-day-set! 1 31)]
          [(#\f #\N) (fraction! j)]
          [(#\G) (signed! j d 4 parse-state-week-year-set! -271821 275760)]
          [(#\g) (number! j d 2 parse-state-short-week-year-set! 0 99)]
          [(#\H #\k) (number! j d 2 parse-state-hour-set! 0 23)]
          [(#\I #\l) (number! j d 2 parse-state-hour-set! 1 12)]
          [(#\j) (number! j d 3 parse-state-day-of-year-set! 1 366)]
          [(#\M) (number! j d 2 parse-state-minute-set! 0 59)]
          [(#\m) (number! j d 2 parse-state-month-set! 1 12)]
          [(#\n #\t) (skip-white j)]
          [(#\p #\P)
           (let ([m (names j '#("am" "pm") '#("am" "pm"))])
             (and m (begin (parse-state-pm?-set! st (if (fx= (car m) 0) 'am 'pm)) (cdr m))))]
          [(#\Q)
           (let ([m (or (offset j (if (fx= (directive-colons d) 0) 0 1)) (zone-name j))])
             (and m (begin (if (string? (car m))
                               (parse-state-zone-set! st (car m))
                               (parse-state-offset-set! st (car m)))
                           (cdr m))))]
          [(#\S) (number! j d 2 parse-state-second-set! 0 60)]
          [(#\s) (signed! j d 15 parse-state-epoch-seconds-set! (- max-instant-seconds) max-instant-seconds)]
          [(#\U) (number! j d 2 parse-state-sunday-week-set! 0 53)]
          [(#\u) (number! j d 1 parse-state-weekday-set! 1 7)]
          [(#\V) (number! j d 2 parse-state-iso-week-set! 1 53)]
          [(#\W) (number! j d 2 parse-state-monday-week-set! 0 53)]
          [(#\w)
           (let-values ([(v k) (unsigned (skip-white j) 1)])
             (and v (fx<= v 6) (begin (parse-state-weekday-set! st (if (fx= v 0) 7 v)) k)))]
          [(#\Y) (signed! j d 4 parse-state-year-set! -271821 275760)]
          [(#\y) (number! j d 2 parse-state-short-year-set! 0 99)]
          [(#\z)
           (let ([m (offset j (directive-colons d))])
             (and m (begin (parse-state-offset-set! st (car m)) (cdr m))))]
          [(#\Z #\q)
           (assertion-violationf who "%~a in ~s cannot be parsed" (directive-letter d) pattern)]
          [else (assertion-violationf who "~s has an unknown directive %~a" pattern (directive-letter d))]))
      (let ([end
             (let run ([pattern pattern] [j 0])
               (let ([n (string-length pattern)])
                 (let loop ([i 0] [j j])
                   (cond
                     [(not j) #f]
                     [(fx= i n) j]
                     [(char-whitespace? (string-ref pattern i)) (loop (fx+ i 1) (skip-white j))]
                     [(not (char=? (string-ref pattern i) #\%))
                      (loop (fx+ i 1) (and (eqv? (text-char j) (string-ref pattern i)) (fx+ j 1)))]
                     [else
                      (let* ([d (read-directive who pattern (fx+ i 1))] [next (directive-end d)])
                        (cond
                          [(directive-dot? d)
                           (unless (char=? (directive-letter d) #\f)
                             (assertion-violationf who "~s has an unknown directive" pattern))
                           (loop next (if (eqv? (text-char j) #\.) (fraction! (fx+ j 1)) j))]
                          [(expansion (directive-letter d)) => (lambda (e) (loop next (run e j)))]
                          [else (loop next (directive j d))]))]))))])
        (and end (fx= end tn) (resolve who st)))))

  ;; POSIX's rule for two-digit years: 69 to 99 are 1969 to 1999, 00 to 68
  ;; are 2000 to 2068.
  (define (full-year century negative? short)
    (cond
      [century (let ([y (+ (* (abs century) 100) (or short 0))]) (if negative? (- y) y))]
      [(fx< short 69) (fx+ short 2000)]
      [else (fx+ short 1900)]))

  (define (days-from-week-number year week weekday first-weekday)
    (let* ([january-1 (days-from-civil year 1 1)]
           [offset (lambda (wd) (fxmodulo (fx- wd first-weekday) 7))]
           [first-week-start (fx+ january-1 (fxmodulo (fx- 7 (offset (weekday-from-days january-1))) 7))]
           [days (fx+ first-week-start (fx+ (fx* 7 (fx- week 1)) (offset weekday)))])
      (and (fx<= january-1 days (fx+ january-1 (fx- (days-in-year year) 1))) days)))

  (define (resolve who st)
    (let* ([year (or (parse-state-year st)
                     (and (or (parse-state-short-year st) (parse-state-century st))
                          (full-year (parse-state-century st) (parse-state-negative-century? st)
                            (parse-state-short-year st))))]
           [year (and year (<= -271821 year 275760) year)]
           [week-year (or (parse-state-week-year st)
                          (and (parse-state-short-week-year st) (full-year #f #f (parse-state-short-week-year st))))]
           [weekday (parse-state-weekday st)]
           [days (cond
                   [(and year (parse-state-month st) (parse-state-day st))
                    (and (fx<= (parse-state-day st) (days-in-month year (parse-state-month st)))
                         (days-from-civil year (parse-state-month st) (parse-state-day st)))]
                   [(and year (parse-state-day-of-year st))
                    (and (fx<= (parse-state-day-of-year st) (days-in-year year))
                         (fx+ (days-from-civil year 1 1) (fx- (parse-state-day-of-year st) 1)))]
                   [(and week-year (parse-state-iso-week st) weekday)
                    (and (fx<= (parse-state-iso-week st) (weeks-in-iso-year week-year))
                         (days-from-iso-week week-year (parse-state-iso-week st) weekday))]
                   [(and year (parse-state-sunday-week st) weekday)
                    (days-from-week-number year (parse-state-sunday-week st) weekday 7)]
                   [(and year (parse-state-monday-week st) weekday)
                    (days-from-week-number year (parse-state-monday-week st) weekday 1)]
                   [(or (parse-state-year st) (parse-state-century st) (parse-state-short-year st)
                        (parse-state-week-year st) (parse-state-short-week-year st) (parse-state-month st)
                        (parse-state-day st) (parse-state-day-of-year st) (parse-state-iso-week st)
                        (parse-state-sunday-week st) (parse-state-monday-week st) weekday)
                    #f]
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
        [(and (number? days) (not (days-in-range? days))) #f]
        [(and (number? days) weekday (not (fx= weekday (weekday-from-days days)))) #f]
        [(and (not hour) (or (parse-state-minute st) (parse-state-second st) (parse-state-nanosecond st))) #f]
        [(and (not (parse-state-minute st)) (parse-state-second st)) #f]
        [(parse-state-epoch-seconds st)
         => (lambda (seconds)
              (let ([i (%make-instant seconds 0)])
                (cond
                  [(parse-state-zone st) (instant->zoned-date-time i (time-zone (parse-state-zone st)))]
                  [(parse-state-offset st) (instant->zoned-date-time i (offset-zone (parse-state-offset st)))]
                  [else i])))]
        [(or (parse-state-zone st) (parse-state-offset st))
         (and (number? days) time
              (let* ([wall (+ (* days 86400) (quotient time 1000000000))] [ns (remainder time 1000000000)]
                     [zone (if (parse-state-zone st)
                               (time-zone (parse-state-zone st))
                               (offset-zone (parse-state-offset st)))])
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
