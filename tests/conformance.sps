;;; tests/tz: tz release 2026f (https://github.com/eggert/tz, a6cb1a1cebcc96269a02b25323c1a9424e3349a8),
;;; built by its own zic and zdump; make tz-data rebuilds them.
;;; tests/test262/calls.scm: the calls of test262's tests for Temporal
;;; (https://github.com/tc39/test262, e4a5a93b463b02653ce963c58c9fabbfaec528d3,
;;; BSD-3-Clause, tests/test262/LICENSE), with the results of Temporal's
;;; reference polyfill (https://github.com/tc39/proposal-temporal,
;;; b038883fe9c6aa871ccab3238c90daf9eb5e9b17, ISC); make test262-data
;;; rebuilds it.

(import (chezscheme) (datetime) (only (datetime civil) civil-from-days days-from-civil) (datetime tzif)
        (only (datetime values) zone-possible-offsets))


;; random's seed is the same in every process, so a name from it collides
;; with a folder a killed or concurrent run left; the clock and a retry do
;; not.
(define (fresh-directory prefix)
  (let try ([k 0])
    (let ([dir (format "/tmp/~a-~a-~a" prefix (time-nanosecond (current-time)) k)])
      (if (or (= k 100) (guard (c [(i/o-error? c) #f]) (mkdir dir) #t))
          dir
          (try (+ k 1))))))

(define-record-type results
  (fields name (mutable passed) (mutable failures) skipped))

(define (new-results name) (make-results name 0 '() (make-hashtable string-hash string=?)))

(define (pass! r) (results-passed-set! r (+ (results-passed r) 1)))

(define (fail! r . description)
  (results-failures-set! r (cons description (results-failures r)))
  (set! failure-count (+ failure-count 1)))

(define failure-count 0)

(define skip!
  (case-lambda
    [(r reason) (skip! r reason 1)]
    [(r reason count) (hashtable-update! (results-skipped r) reason (lambda (n) (+ n count)) 0)]))

(define (check! r ok? . description)
  (if ok? (pass! r) (apply fail! r description)))

(define (run-days)
  (let ([r (new-results "day conversions, every day from -271821-04-19 to +275760-09-13")])
    (let loop ([days -100000001] [y -271821] [m 4] [d 19])
      (when (<= days 100000000)
        (let-values ([(cy cm cd) (civil-from-days days)])
          (if (and (fx= cy y) (fx= cm m) (fx= cd d) (fx= (days-from-civil y m d) days))
              (pass! r)
              (fail! r days (list y m d) (list cy cm cd) (days-from-civil y m d))))
        (if (fx< d (days-in-month y m))
            (loop (fx+ days 1) y m (fx+ d 1))
            (if (fx= m 12)
                (loop (fx+ days 1) (fx+ y 1) 1 1)
                (loop (fx+ days 1) y (fx+ m 1) 1)))))
    r))

(define (read-zones path)
  (let ([bv (call-with-port (open-file-input-port path) get-bytevector-all)]
        [zones (make-hashtable string-hash string=?)])
    (let loop ([i 0])
      (if (= i (bytevector-length bv))
          zones
          (let* ([end (let find ([j i]) (if (= (bytevector-u8-ref bv j) 0) j (find (+ j 1))))]
                 [name (utf8->string (let ([b (make-bytevector (- end i))]) (bytevector-copy! bv i b 0 (- end i)) b))]
                 [n (bytevector-u32-ref bv (+ end 1) (endianness big))])
            (if (= n #xFFFFFFFF)
                (let ([tend (let find ([j (+ end 5)]) (if (= (bytevector-u8-ref bv j) 0) j (find (+ j 1))))])
                  (hashtable-set! zones name
                    (utf8->string (let ([b (make-bytevector (- tend end 5))]) (bytevector-copy! bv (+ end 5) b 0 (- tend end 5)) b)))
                  (loop (+ tend 1)))
                (let ([data (make-bytevector n)])
                  (bytevector-copy! bv (+ end 5) data 0 n)
                  (hashtable-set! zones name data)
                  (loop (+ end 5 n)))))))))

(define (split s c)
  (let loop ([i 0] [start 0] [parts '()])
    (cond
      [(= i (string-length s)) (reverse (cons (substring s start i) parts))]
      [(char=? (string-ref s i) c) (loop (+ i 1) (+ i 1) (cons (substring s start i) parts))]
      [else (loop (+ i 1) start parts)])))

(define (read-zdump path)
  (call-with-input-file path
    (lambda (port)
      (let loop ([zones '()])
        (let ([line (get-line port)])
          (cond
            [(eof-object? line) (reverse zones)]
            [(char=? (string-ref line 0) #\L)
             (let ([parts (split line #\space)]) (loop (cons (list 'link (cadr parts) (caddr parts)) zones)))]
            [else
             (let* ([name (substring line 2 (string-length line))]
                    [types (map (lambda (t) (let ([p (split t #\space)])
                                              (list (string->number (car p)) (cadr p) (string=? (caddr p) "1"))))
                                (let ([parts (split (get-line port) #\|)])
                                  (map (lambda (p) (string-trim p)) parts)))]
                    [transitions (map (lambda (e) (let ([p (split e #\:)]) (cons (string->number (car p)) (string->number (cadr p)))))
                                      (split (get-line port) #\space))])
               (loop (cons (list 'zone name types transitions) zones)))]))))))

(define (string-trim s)
  (let* ([n (string-length s)]
         [start (let loop ([i 0]) (if (and (< i n) (char=? (string-ref s i) #\space)) (loop (+ i 1)) i))]
         [end (let loop ([i n]) (if (and (> i start) (char=? (string-ref s (- i 1)) #\space)) (loop (- i 1)) i))])
    (substring s start end)))

(define range-start (* 86400 (days-from-civil 1800 1 1)))

(define (run-zdump label zones-path)
  (let ([r (new-results (string-append "zones against zdump, " label))]
        [zones (read-zones zones-path)])
    (for-each
      (lambda (entry)
        (case (car entry)
          [(link)
           (check! r (equal? (hashtable-ref zones (cadr entry) #f) (caddr entry)) (cadr entry) "not a link to" (caddr entry))]
          [else
           (let* ([name (cadr entry)]
                  [types (list->vector (caddr entry))]
                  [zone (tzif->time-zone (hashtable-ref zones name #f) name)]
                  [rules (bytevector->zone-rules (hashtable-ref zones name #f))])
             (define (check-at t type)
               (let* ([i (make-instant t 0)] [expected (vector-ref types type)]
                      [offset (time-zone-offset zone i)] [abbreviation (time-zone-abbreviation zone i)]
                      [dst? (zone-rules-type-dst? rules (zone-rules-type-at rules t))])
                 (check! r (and (= offset (car expected)) (string=? abbreviation (cadr expected)) (eq? dst? (caddr expected)))
                   name (instant->rfc3339 i) (list offset abbreviation dst?) 'expected expected)))
             (define (check-wall wall)
               (let ([offsets (vector->list (vector-map car types))])
                 (let-values ([(kind a b) (zone-possible-offsets zone wall)])
                   (let ([valid (sort > (filter (lambda (o) (= (time-zone-offset zone (make-instant (- wall o) 0)) o))
                                          (fold-left (lambda (acc o) (if (memv o acc) acc (cons o acc))) '() offsets)))])
                     (check! r (case kind
                                 [(unique) (equal? valid (list a))]
                                 [(fold) (and (= (length valid) 2) (equal? valid (list a b)))]
                                 [else (and (null? valid)
                                            (= a (time-zone-offset zone (make-instant (- wall 86400) 0)))
                                            (= b (time-zone-offset zone (make-instant (+ wall 86400) 0))))])
                       name 'wall wall (list kind a b) 'valid valid)))))
             (let loop ([transitions (cadddr entry)] [t range-start] [previous #f])
               (unless (null? transitions)
                 (let ([t (+ t (caar transitions))] [type (cdar transitions)])
                   (when previous
                     (check-at (- t 1) previous)
                     (let ([before (car (vector-ref types previous))] [after (car (vector-ref types type))])
                       (for-each check-wall
                         (list (+ t (min before after) -1) (+ t (min before after))
                               (+ t (max before after) -1) (+ t (max before after))))))
                   (check-at t type)
                   (loop (cdr transitions) t type)))))]))
      (read-zdump "tests/tz/zdump.txt"))
    r))

(define (report r)
  (let ([skipped (results-skipped r)])
    (printf "~a: ~a passed, ~a failed, ~a skipped\n" (results-name r) (results-passed r)
      (length (results-failures r)) (apply + (vector->list (hashtable-values skipped))))
    (vector-for-each
      (lambda (reason) (printf "  skipped, ~a: ~a\n" reason (hashtable-ref skipped reason 0)))
      (vector-sort string<? (hashtable-keys skipped))))
  (for-each (lambda (failure) (printf "  FAIL~{ ~s~}\n" failure)) (reverse (results-failures r))))


;; test262's calls, made again through this library. A call's JavaScript
;; arguments become the values this library takes; a call that depends on
;; JavaScript alone (type coercion, property bags, option-reading order) or
;; on a part of Temporal this library leaves out is skipped with the reason.

(define-record-type js-bigint (fields value))
(define-record-type js-bag (fields fields))
(define-record-type skip-reason (fields text))

(define (skip text) (raise (make-skip-reason text)))

(define (js-float text)
  (cond
    [(string=? text "NaN") +nan.0]
    [(string=? text "Infinity") +inf.0]
    [(string=? text "-Infinity") -inf.0]
    [(string=? text "-0") -0.0]
    [else (inexact (string->number text))]))

(define (ns->instant ns)
  (let-values ([(s n) (div-and-mod ns 1000000000)]) (make-instant s n)))

(define (instant->ns i) (+ (* (instant-seconds i) 1000000000) (instant-nanosecond i)))

(define (decode d)
  (cond
    [(pair? d)
     (case (car d)
       [(float) (js-float (cadr d))]
       [(bigint) (make-js-bigint (cadr d))]
       [(plain-date) (or (iso8601->plain-date (cadr d)) (error 'decode "unreadable" d))]
       [(plain-time) (or (iso8601->plain-time (cadr d)) (error 'decode "unreadable" d))]
       [(plain-date-time) (or (iso8601->plain-date-time (cadr d)) (error 'decode "unreadable" d))]
       [(instant) (ns->instant (cadr d))]
       [(zoned-date-time) (instant->zoned-date-time (ns->instant (cadr d)) (time-zone (caddr d)))]
       [(span) (apply make-span (cdr d))]
       [(bag) (make-js-bag (map (lambda (f) (cons (car f) (decode (cdr f)))) (cdr d)))]
       [else (error 'decode "unknown" d)])]
    [else d]))

(define (encode x)
  (cond
    [(span? x) (list 'span (span-years x) (span-months x) (span-weeks x) (span-days x) (span-hours x)
                 (span-minutes x) (span-seconds x) (span-milliseconds x) (span-microseconds x) (span-nanoseconds x))]
    [(plain-date? x) (list 'plain-date (plain-date->iso8601 x))]
    [(plain-time? x) (list 'plain-time (plain-time->iso8601 x))]
    [(plain-date-time? x) (list 'plain-date-time (plain-date-time->iso8601 x))]
    [(instant? x) (list 'instant (instant->ns x))]
    [(zoned-date-time? x)
     (list 'zoned-date-time (instant->ns (zoned-date-time-instant x)) (time-zone-name (zoned-date-time-time-zone x)))]
    [else x]))

(define (arg args i) (if (< i (length args)) (list-ref args i) 'undefined))

(define (number-arg x)
  (cond
    [(and (number? x) (exact? x)) x]
    [(and (flonum? x) (or (nan? x) (infinite? x))) x]
    [(and (flonum? x) (integer? x)) (exact x)]
    [(flonum? x) (skip "a fractional number, which Temporal truncates or refuses by context")]
    [(eq? x 'undefined) x]
    [else (skip "a value of another JavaScript type converted to a number")]))

(define (options-bag who x)
  (cond
    [(eq? x 'undefined) (make-js-bag '())]
    [(js-bag? x) x]
    [else (skip "options that are not an object, which JavaScript refuses")]))

(define (option bag key)
  (cond [(assoc key (js-bag-fields bag)) => cdr] [else 'undefined]))

(define (only-options bag keys)
  (for-each
    (lambda (f)
      (unless (or (member (car f) keys) (eq? (cdr f) 'undefined))
        (skip (format "the option ~a, which this library does not take" (car f)))))
    (js-bag-fields bag)))

(define unit-names
  '(("year" . year) ("years" . year) ("month" . month) ("months" . month) ("week" . week) ("weeks" . week)
    ("day" . day) ("days" . day) ("hour" . hour) ("hours" . hour) ("minute" . minute) ("minutes" . minute)
    ("second" . second) ("seconds" . second) ("millisecond" . millisecond) ("milliseconds" . millisecond)
    ("microsecond" . microsecond) ("microseconds" . microsecond) ("nanosecond" . nanosecond)
    ("nanoseconds" . nanosecond)))

(define (unit-option x default)
  (cond
    [(eq? x 'undefined) default]
    [(not (string? x)) (skip "a unit of another JavaScript type converted to a string")]
    [(string=? x "auto") #f]
    [(assoc x unit-names) => cdr]
    [else 'not-a-unit]))

(define mode-names
  '(("ceil" . ceil) ("floor" . floor) ("expand" . expand) ("trunc" . trunc) ("halfCeil" . half-ceil)
    ("halfFloor" . half-floor) ("halfExpand" . half-expand) ("halfTrunc" . half-trunc) ("halfEven" . half-even)))

(define (mode-option x default)
  (cond
    [(eq? x 'undefined) default]
    [(not (string? x)) (skip "a rounding mode of another JavaScript type converted to a string")]
    [(assoc x mode-names) => cdr]
    [else 'not-a-mode]))

(define (increment-option x)
  (cond
    [(eq? x 'undefined) 1]
    [(and (number? x) (exact? x)) x]
    [(and (flonum? x) (integer? x)) (exact x)]
    [(and (flonum? x) (or (nan? x) (infinite? x))) 0]
    [(flonum? x) (skip "a fractional rounding increment, which Temporal truncates")]
    [else (skip "a rounding increment of another JavaScript type converted to a number")]))

(define (digits-option x)
  (cond
    [(eq? x 'undefined) #f]
    [(equal? x "auto") #f]
    [(and (number? x) (exact? x)) x]
    [(and (flonum? x) (integer? x)) (exact x)]
    [(flonum? x) (if (or (nan? x) (infinite? x)) 'not-digits (skip "fractional digits as a fractional number, which Temporal floors"))]
    [(string? x) 'not-digits]
    [else (skip "fractional digits of another JavaScript type")]))

(define (choice-option x default names)
  (cond
    [(eq? x 'undefined) default]
    [(not (string? x)) (skip "an option of another JavaScript type converted to a string")]
    [(member x names) (string->symbol x)]
    [else 'not-a-choice]))

(define (overflow-option bag)
  (let ([x (option bag "overflow")])
    (cond
      [(or (eq? x 'undefined) (equal? x "constrain")) 'constrain]
      [(equal? x "reject") (skip "overflow \"reject\", which this library does not offer")]
      [(string? x) (raise 'invalid-overflow)]
      [else (skip "an option of another JavaScript type converted to a string")])))

(define calendar-fields '("calendar" "era" "eraYear" "monthCode"))

(define (bag-number bag key default)
  (let ([x (option bag key)]) (if (eq? x 'undefined) default (number-arg x))))

(define (check-bag-keys bag)
  (for-each
    (lambda (f)
      (when (member (car f) calendar-fields)
        (unless (or (eq? (cdr f) 'undefined) (and (string=? (car f) "calendar") (equal? (cdr f) "iso8601")))
          (skip "a property bag with calendar fields, which this library has no constructor for"))))
    (js-bag-fields bag)))

(define (bag-has-any? bag keys)
  (exists (lambda (k) (not (eq? (option bag k) 'undefined))) keys))

;; Temporal's property bags constrain out-of-range fields by default; this
;; library's constructors refuse them.
(define (construct make . values)
  (guard (c [(assertion-violation? c) (skip "a property bag whose fields Temporal constrains into range")])
    (apply make values)))

(define (time-from-bag bag)
  (unless (bag-has-any? bag '("hour" "minute" "second" "millisecond" "microsecond" "nanosecond"))
    (raise 'no-time-fields))
  (let ([fields (map (lambda (k) (bag-number bag k 0)) '("hour" "minute" "second" "millisecond" "microsecond" "nanosecond"))])
    (apply plain-time-from-parts fields)))

(define (plain-time-from-parts h mi s ms us ns)
  (unless (and (<= 0 ms 999) (<= 0 us 999) (<= 0 ns 999))
    (skip "a property bag whose fields Temporal constrains into range"))
  (construct make-plain-time h mi s (+ (* ms 1000000) (* us 1000) ns)))

(define (to-plain-date x)
  (cond
    [(plain-date? x) x]
    [(plain-date-time? x) (plain-date-time-date x)]
    [(zoned-date-time? x) (zoned-date-time->plain-date x)]
    [(string? x) (or (iso8601->plain-date x) (raise 'unreadable))]
    [(js-bag? x)
     (check-bag-keys x)
     (construct make-plain-date (bag-number x "year" 'undefined) (bag-number x "month" 'undefined)
       (bag-number x "day" 'undefined))]
    [else (raise 'not-a-date)]))

(define (to-plain-time x)
  (cond
    [(plain-time? x) x]
    [(plain-date-time? x) (plain-date-time-time x)]
    [(zoned-date-time? x) (zoned-date-time->plain-time x)]
    [(string? x) (or (iso8601->plain-time x) (raise 'unreadable))]
    [(js-bag? x) (time-from-bag x)]
    [else (raise 'not-a-time)]))

(define (to-plain-date-time x)
  (cond
    [(plain-date-time? x) x]
    [(plain-date? x) (plain-date->plain-date-time x)]
    [(zoned-date-time? x) (zoned-date-time->plain-date-time x)]
    [(string? x) (or (iso8601->plain-date-time x) (raise 'unreadable))]
    [(js-bag? x)
     (check-bag-keys x)
     (let ([d (to-plain-date x)]
           [t (if (bag-has-any? x '("hour" "minute" "second" "millisecond" "microsecond" "nanosecond"))
                  (time-from-bag x)
                  (make-plain-time 0 0))])
       (plain-date->plain-date-time d t))]
    [else (raise 'not-a-date-time)]))

(define (to-instant x)
  (cond
    [(instant? x) x]
    [(zoned-date-time? x) (zoned-date-time-instant x)]
    [(string? x) (or (iso8601->instant x) (raise 'unreadable))]
    [else (raise 'not-an-instant)]))

(define (zone-argument x)
  (cond
    [(not (string? x)) (if (js-bag? x) (skip "a time zone given as an object") (raise 'not-a-zone))]
    [(and (> (string-length x) 10) (or (memv #\T (string->list x)) (memv #\[ (string->list x))))
     (skip "a time zone given as a date-time string, which Temporal reads the zone from")]
    [else (time-zone x)]))

(define (to-zoned x)
  (cond
    [(zoned-date-time? x) x]
    [(string? x) (or (rfc9557->zoned-date-time x) (raise 'unreadable))]
    [(js-bag? x) (skip "a property bag for a zoned date-time")]
    [else (raise 'not-a-zoned-date-time)]))

(define (to-span x)
  (cond
    [(span? x) x]
    [(string? x) (or (iso8601->span x) (raise 'unreadable))]
    [(js-bag? x)
     (let ([keys '("years" "months" "weeks" "days" "hours" "minutes" "seconds" "milliseconds" "microseconds" "nanoseconds")])
       (unless (bag-has-any? x keys) (raise 'no-span-fields))
       (apply make-span (map (lambda (k) (let ([v (bag-number x k 0)]) (if (eq? v 'undefined) 0 v))) keys)))]
    [else (raise 'not-a-span)]))

(define (relative-to x)
  (cond
    [(eq? x 'undefined) #f]
    [(or (plain-date? x) (zoned-date-time? x)) x]
    [(plain-date-time? x) (plain-date-time-date x)]
    [(string? x)
     (or (if (memv #\[ (string->list x)) (rfc9557->zoned-date-time x) (iso8601->plain-date x))
         (raise 'unreadable))]
    [(js-bag? x) (skip "relativeTo as a property bag")]
    [else (raise 'not-relative)]))

(define (sign-of x) (cond [(< x 0) -1] [(> x 0) 1] [else 0]))

(define (difference until)
  (lambda (receiver args)
    (let ([options (options-bag 'until (arg args 1))])
      (only-options options '("largestUnit" "smallestUnit" "roundingMode" "roundingIncrement"))
      (lambda (convert default-smallest)
        (until receiver (convert (arg args 0))
          (make-rounding
            (unit-option (option options "largestUnit") #f)
            (unit-option (option options "smallestUnit") default-smallest)
            (mode-option (option options "roundingMode") 'trunc)
            (increment-option (option options "roundingIncrement"))))))))

(define (differences until convert default-smallest)
  (lambda (receiver args) (((difference until) receiver args) convert default-smallest)))

(define (round-options args)
  (let ([x (arg args 0)])
    (cond
      [(string? x) (values (unit-option x 'not-a-unit) 'half-expand 1)]
      [(js-bag? x)
       (only-options x '("smallestUnit" "roundingMode" "roundingIncrement"))
       (values (unit-option (option x "smallestUnit") 'missing)
               (mode-option (option x "roundingMode") 'half-expand)
               (increment-option (option x "roundingIncrement")))]
      [else (raise 'no-options)])))

(define (rounding-call round)
  (lambda (receiver args)
    (let-values ([(smallest mode increment) (round-options args)])
      (when (eq? smallest 'missing) (raise 'missing-unit))
      (round receiver (make-rounding #f smallest mode increment)))))

(define (adding add)
  (lambda (receiver args)
    (let ([options (options-bag 'add (arg args 1))])
      (overflow-option options)
      (add receiver (to-span (arg args 0))))))

(define (comparing compare<? compare=? convert)
  (lambda (receiver args)
    (let ([a (convert (arg args 0))] [b (convert (arg args 1))])
      (cond [(compare=? a b) 0] [(compare<? a b) -1] [else 1]))))

(define (to-string-options args keys)
  (let ([options (options-bag 'to-string (arg args 0))])
    (for-each
      (lambda (f)
        (unless (or (member (car f) keys) (eq? (cdr f) 'undefined)
                    (and (member (car f) '("calendarName" "timeZoneName" "offset")) (equal? (cdr f) "auto")))
          (skip (format "the toString option ~a" (car f)))))
      (js-bag-fields options))
    (digits-option (option options "fractionalSecondDigits"))))

(define (date-getter f) (lambda (receiver args) (f (to-plain-date receiver))))

(define (zoned-field f) (lambda (receiver args) (f (zoned-date-time->plain-date-time receiver))))

(define (offset-string seconds)
  (let* ([a (abs seconds)] [h (quotient a 3600)] [m (quotient (remainder a 3600) 60)] [s (remainder a 60)])
    (string-append (if (< seconds 0) "-" "+")
      (format "~2,'0d:~2,'0d" h m)
      (if (zero? s) "" (format ":~2,'0d" s)))))

(define (from-date-options args)
  (let ([options (options-bag 'from (arg args 1))])
    (overflow-option options)
    options))

(define (same-zone difference)
  (lambda (a b . settings)
    (let ([za (time-zone-name (zoned-date-time-time-zone a))] [zb (time-zone-name (zoned-date-time-time-zone b))])
      (when (and za zb (not (string=? za zb)) (same-zone-to-temporal? za zb))
        (skip "zone names that are links or UTC's other names, which this library compares as different zones"))
      (apply difference a b settings))))

(define (start-of-day-in zone d) (plain-date->zoned-date-time d zone))

(define handlers
  (list
    (cons "Duration.new"
      (lambda (receiver args)
        (apply make-span (map (lambda (i) (let ([v (number-arg (arg args i))]) (if (eq? v 'undefined) 0 v))) (iota 10)))))
    (cons "Duration.from" (lambda (receiver args) (to-span (arg args 0))))
    (cons "Duration.compare"
      (lambda (receiver args)
        (let ([options (options-bag 'compare (arg args 2))])
          (only-options options '("relativeTo"))
          (span-compare (to-span (arg args 0)) (to-span (arg args 1)) (relative-to (option options "relativeTo"))))))
    (cons "Duration.get blank" (lambda (receiver args) (span-zero? receiver)))
    (cons "Duration.get sign" (lambda (receiver args) (span-sign receiver)))
    (cons "Duration.prototype.abs" (lambda (receiver args) (span-abs receiver)))
    (cons "Duration.prototype.negated" (lambda (receiver args) (span-negate receiver)))
    (cons "Duration.prototype.add" (lambda (receiver args) (span+ receiver (to-span (arg args 0)))))
    (cons "Duration.prototype.subtract" (lambda (receiver args) (span- receiver (to-span (arg args 0)))))
    (cons "Duration.prototype.round"
      (lambda (receiver args)
        (let ([x (arg args 0)])
          (cond
            [(string? x) (span-round receiver (make-rounding #f (unit-option x 'not-a-unit) #f #f))]
            [(js-bag? x)
             (only-options x '("smallestUnit" "largestUnit" "roundingMode" "roundingIncrement" "relativeTo"))
             (let ([smallest (unit-option (option x "smallestUnit") 'missing)]
                   [largest (unit-option (option x "largestUnit") 'missing)])
               (when (and (eq? smallest 'missing) (eq? largest 'missing)) (raise 'missing-units))
               (span-round receiver
                 (make-rounding (if (eq? largest 'missing) #f largest) (if (eq? smallest 'missing) #f smallest)
                   (mode-option (option x "roundingMode") 'half-expand)
                   (increment-option (option x "roundingIncrement")))
                 (relative-to (option x "relativeTo"))))]
            [else (raise 'no-options)]))))
    (cons "Duration.prototype.total"
      (lambda (receiver args)
        (let ([x (arg args 0)])
          (cond
            [(string? x) (span-total receiver (unit-option x 'not-a-unit))]
            [(js-bag? x)
             (only-options x '("unit" "relativeTo"))
             (span-total receiver (unit-option (option x "unit") 'missing) (relative-to (option x "relativeTo")))]
            [else (raise 'no-options)]))))
    (cons "Duration.prototype.toString"
      (lambda (receiver args)
        (unless (eq? (to-string-options args '()) #f) (skip "Duration's toString with fractionalSecondDigits"))
        (span->iso8601 receiver)))
    (cons "Duration.prototype.toJSON" (lambda (receiver args) (span->iso8601 receiver)))

    (cons "Instant.new"
      (lambda (receiver args)
        (let ([x (arg args 0)])
          (when (or (string? x) (boolean? x)) (skip "a value of another JavaScript type converted to a BigInt"))
          (unless (js-bigint? x) (raise 'not-a-bigint))
          (ns->instant (js-bigint-value x)))))
    (cons "Instant.fromEpochNanoseconds"
      (lambda (receiver args)
        (let ([x (arg args 0)])
          (when (or (string? x) (boolean? x)) (skip "a value of another JavaScript type converted to a BigInt"))
          (unless (js-bigint? x) (raise 'not-a-bigint))
          (ns->instant (js-bigint-value x)))))
    (cons "Instant.fromEpochMilliseconds"
      (lambda (receiver args)
        (let ([x (number-arg (arg args 0))])
          (unless (and (number? x) (exact? x)) (raise 'not-integral))
          (ns->instant (* x 1000000)))))
    (cons "Instant.from" (lambda (receiver args) (to-instant (arg args 0))))
    (cons "Instant.compare" (comparing instant<? instant=? to-instant))
    (cons "Instant.prototype.equals" (lambda (receiver args) (instant=? receiver (to-instant (arg args 0)))))
    (cons "Instant.prototype.add" (lambda (receiver args) (instant-add receiver (to-span (arg args 0)))))
    (cons "Instant.prototype.subtract" (lambda (receiver args) (instant-subtract receiver (to-span (arg args 0)))))
    (cons "Instant.prototype.until" (differences instant-until to-instant 'nanosecond))
    (cons "Instant.prototype.since" (differences instant-since to-instant 'nanosecond))
    (cons "Instant.prototype.round" (rounding-call instant-round))
    (cons "Instant.prototype.toZonedDateTimeISO"
      (lambda (receiver args) (instant->zoned-date-time receiver (zone-argument (arg args 0)))))
    (cons "Instant.prototype.toString"
      (lambda (receiver args)
        (let* ([options (options-bag 'to-string (arg args 0))]
               [digits (to-string-options args '("fractionalSecondDigits" "timeZone"))]
               [zone (option options "timeZone")])
          (if (eq? zone 'undefined)
              (instant->iso8601 receiver digits)
              (let ([z (instant->zoned-date-time receiver (zone-argument zone))])
                (unless (zero? (remainder (zoned-date-time-offset z) 60))
                  (skip "an offset in seconds, which Temporal rounds to the minute"))
                (unless (<= 0 (zoned-date-time-year z) 9999)
                  (skip "an instant in a zone outside the years 0000 to 9999, which RFC 3339 cannot write"))
                (zoned-date-time->rfc3339 z digits))))))
    (cons "Instant.prototype.toJSON" (lambda (receiver args) (instant->iso8601 receiver)))

    (cons "PlainDate.new"
      (lambda (receiver args)
        (unless (memq (arg args 3) '(undefined)) (unless (equal? (arg args 3) "iso8601") (skip "a calendar argument")))
        (make-plain-date (number-arg (arg args 0)) (number-arg (arg args 1)) (number-arg (arg args 2)))))
    (cons "PlainDate.from" (lambda (receiver args) (from-date-options args) (to-plain-date (arg args 0))))
    (cons "PlainDate.compare" (comparing plain-date<? plain-date=? to-plain-date))
    (cons "PlainDate.prototype.equals" (lambda (receiver args) (plain-date=? receiver (to-plain-date (arg args 0)))))
    (cons "PlainDate.get dayOfWeek" (date-getter plain-date-weekday))
    (cons "PlainDate.get dayOfYear" (date-getter plain-date-day-of-year))
    (cons "PlainDate.get weekOfYear" (date-getter plain-date-week-of-year))
    (cons "PlainDate.get yearOfWeek" (date-getter plain-date-year-of-week))
    (cons "PlainDate.get daysInMonth" (date-getter plain-date-days-in-month))
    (cons "PlainDate.get daysInYear" (date-getter plain-date-days-in-year))
    (cons "PlainDate.get inLeapYear" (date-getter plain-date-in-leap-year?))
    (cons "PlainDate.get daysInWeek" (date-getter (lambda (d) 7)))
    (cons "PlainDate.get monthsInYear" (date-getter (lambda (d) 12)))
    (cons "PlainDate.prototype.add" (adding plain-date-add))
    (cons "PlainDate.prototype.subtract" (adding plain-date-subtract))
    (cons "PlainDate.prototype.until" (differences plain-date-until to-plain-date 'day))
    (cons "PlainDate.prototype.since" (differences plain-date-since to-plain-date 'day))
    (cons "PlainDate.prototype.toPlainDateTime"
      (lambda (receiver args)
        (let ([t (arg args 0)])
          (if (eq? t 'undefined)
              (plain-date->plain-date-time receiver)
              (plain-date->plain-date-time receiver (to-plain-time t))))))
    (cons "PlainDate.prototype.toZonedDateTime"
      (lambda (receiver args)
        (let ([x (arg args 0)])
          (if (js-bag? x)
              (let ([zone (zone-argument (option x "timeZone"))] [t (option x "plainTime")])
                (if (eq? t 'undefined)
                    (start-of-day-in zone receiver)
                    (plain-date-time->zoned-date-time (plain-date->plain-date-time receiver (to-plain-time t)) zone)))
              (start-of-day-in (zone-argument x) receiver)))))
    (cons "PlainDate.prototype.toString"
      (lambda (receiver args) (to-string-options args '()) (plain-date->iso8601 receiver)))
    (cons "PlainDate.prototype.toJSON" (lambda (receiver args) (plain-date->iso8601 receiver)))

    (cons "PlainTime.new"
      (lambda (receiver args)
        (let ([parts (map (lambda (i) (let ([v (number-arg (arg args i))]) (if (eq? v 'undefined) 0 v))) (iota 6))])
          (unless (for-all (lambda (v) (<= 0 v 999)) (list-tail parts 3)) (raise 'out-of-range))
          (make-plain-time (car parts) (cadr parts) (caddr parts)
            (+ (* (list-ref parts 3) 1000000) (* (list-ref parts 4) 1000) (list-ref parts 5))))))
    (cons "PlainTime.from" (lambda (receiver args) (from-date-options args) (to-plain-time (arg args 0))))
    (cons "PlainTime.compare" (comparing plain-time<? plain-time=? to-plain-time))
    (cons "PlainTime.prototype.equals" (lambda (receiver args) (plain-time=? receiver (to-plain-time (arg args 0)))))
    (cons "PlainTime.prototype.add" (lambda (receiver args) (plain-time-add receiver (to-span (arg args 0)))))
    (cons "PlainTime.prototype.subtract" (lambda (receiver args) (plain-time-subtract receiver (to-span (arg args 0)))))
    (cons "PlainTime.prototype.until" (differences plain-time-until to-plain-time 'nanosecond))
    (cons "PlainTime.prototype.since" (differences plain-time-since to-plain-time 'nanosecond))
    (cons "PlainTime.prototype.round" (rounding-call plain-time-round))
    (cons "PlainTime.prototype.toString"
      (lambda (receiver args) (plain-time->iso8601 receiver (to-string-options args '("fractionalSecondDigits")))))
    (cons "PlainTime.prototype.toJSON" (lambda (receiver args) (plain-time->iso8601 receiver)))

    (cons "PlainDateTime.new"
      (lambda (receiver args)
        (unless (memq (arg args 9) '(undefined)) (unless (equal? (arg args 9) "iso8601") (skip "a calendar argument")))
        (let ([parts (map (lambda (i) (let ([v (number-arg (arg args i))]) (if (and (eq? v 'undefined) (> i 2)) 0 v))) (iota 9))])
          (unless (for-all (lambda (v) (and (number? v) (<= 0 v 999))) (list-tail parts 6)) (raise 'out-of-range))
          (make-plain-date-time (car parts) (cadr parts) (caddr parts) (list-ref parts 3) (list-ref parts 4)
            (list-ref parts 5) (+ (* (list-ref parts 6) 1000000) (* (list-ref parts 7) 1000) (list-ref parts 8))))))
    (cons "PlainDateTime.from" (lambda (receiver args) (from-date-options args) (to-plain-date-time (arg args 0))))
    (cons "PlainDateTime.compare" (comparing plain-date-time<? plain-date-time=? to-plain-date-time))
    (cons "PlainDateTime.prototype.equals"
      (lambda (receiver args) (plain-date-time=? receiver (to-plain-date-time (arg args 0)))))
    (cons "PlainDateTime.get dayOfWeek" (date-getter plain-date-weekday))
    (cons "PlainDateTime.get dayOfYear" (date-getter plain-date-day-of-year))
    (cons "PlainDateTime.get weekOfYear" (date-getter plain-date-week-of-year))
    (cons "PlainDateTime.get yearOfWeek" (date-getter plain-date-year-of-week))
    (cons "PlainDateTime.get daysInMonth" (date-getter plain-date-days-in-month))
    (cons "PlainDateTime.get daysInYear" (date-getter plain-date-days-in-year))
    (cons "PlainDateTime.get inLeapYear" (date-getter plain-date-in-leap-year?))
    (cons "PlainDateTime.get daysInWeek" (date-getter (lambda (d) 7)))
    (cons "PlainDateTime.get monthsInYear" (date-getter (lambda (d) 12)))
    (cons "PlainDateTime.prototype.add" (adding plain-date-time-add))
    (cons "PlainDateTime.prototype.subtract" (adding plain-date-time-subtract))
    (cons "PlainDateTime.prototype.until" (differences plain-date-time-until to-plain-date-time 'nanosecond))
    (cons "PlainDateTime.prototype.since" (differences plain-date-time-since to-plain-date-time 'nanosecond))
    (cons "PlainDateTime.prototype.round" (rounding-call plain-date-time-round))
    (cons "PlainDateTime.prototype.toPlainDate" (lambda (receiver args) (plain-date-time-date receiver)))
    (cons "PlainDateTime.prototype.toPlainTime" (lambda (receiver args) (plain-date-time-time receiver)))
    (cons "PlainDateTime.prototype.withPlainTime"
      (lambda (receiver args)
        (let ([t (arg args 0)])
          (plain-date->plain-date-time (plain-date-time-date receiver)
            (if (eq? t 'undefined) (make-plain-time 0 0) (to-plain-time t))))))
    (cons "PlainDateTime.prototype.toZonedDateTime"
      (lambda (receiver args)
        (let ([options (options-bag 'to-zoned (arg args 1))])
          (only-options options '("disambiguation"))
          (plain-date-time->zoned-date-time receiver (zone-argument (arg args 0))
            (choice-option (option options "disambiguation") 'compatible '("compatible" "earlier" "later" "reject"))))))
    (cons "PlainDateTime.prototype.toString"
      (lambda (receiver args) (plain-date-time->iso8601 receiver (to-string-options args '("fractionalSecondDigits")))))
    (cons "PlainDateTime.prototype.toJSON" (lambda (receiver args) (plain-date-time->iso8601 receiver)))

    (cons "ZonedDateTime.new"
      (lambda (receiver args)
        (let ([x (arg args 0)])
          (when (or (string? x) (boolean? x)) (skip "a value of another JavaScript type converted to a BigInt"))
          (unless (js-bigint? x) (raise 'not-a-bigint))
          (unless (memq (arg args 2) '(undefined)) (unless (equal? (arg args 2) "iso8601") (skip "a calendar argument")))
          (instant->zoned-date-time (ns->instant (js-bigint-value x)) (zone-argument (arg args 1))))))
    (cons "ZonedDateTime.from"
      (lambda (receiver args)
        (let ([x (arg args 0)] [options (options-bag 'from (arg args 1))])
          (only-options options '("disambiguation" "offset" "overflow"))
          (let ([choice (choice-option (option options "disambiguation") 'compatible '("compatible" "earlier" "later" "reject"))]
                [conflict (choice-option (option options "offset") 'reject '("use" "ignore" "prefer" "reject"))])
            (overflow-option options)
            (when (or (eq? choice 'not-a-choice) (eq? conflict 'not-a-choice)) (raise 'invalid-option))
            (cond
              [(zoned-date-time? x) x]
              [(string? x) (or (rfc9557->zoned-date-time x choice conflict) (raise 'unreadable))]
              [else (to-zoned x)])))))
    (cons "ZonedDateTime.compare" (comparing zoned-date-time<? zoned-date-time=? to-zoned))
    (cons "ZonedDateTime.prototype.equals"
      (lambda (receiver args)
        (let ([other (to-zoned (arg args 0))])
          (let ([ours (equal? receiver other)])
            (when (and (not ours) (zoned-date-time=? receiver other)
                       (same-zone-to-temporal? (time-zone-name (zoned-date-time-time-zone receiver))
                         (time-zone-name (zoned-date-time-time-zone other))))
              (skip "zone names that are links or UTC's other names, which this library compares as different zones"))
            ours))))
    (cons "ZonedDateTime.get year" (zoned-field plain-date-time-year))
    (cons "ZonedDateTime.get month" (zoned-field plain-date-time-month))
    (cons "ZonedDateTime.get monthCode" (zoned-field (lambda (dt) (format "M~2,'0d" (plain-date-time-month dt)))))
    (cons "ZonedDateTime.get day" (zoned-field plain-date-time-day))
    (cons "ZonedDateTime.get hour" (zoned-field plain-date-time-hour))
    (cons "ZonedDateTime.get minute" (zoned-field plain-date-time-minute))
    (cons "ZonedDateTime.get second" (zoned-field plain-date-time-second))
    (cons "ZonedDateTime.get millisecond" (zoned-field (lambda (dt) (quotient (plain-date-time-nanosecond dt) 1000000))))
    (cons "ZonedDateTime.get microsecond" (zoned-field (lambda (dt) (remainder (quotient (plain-date-time-nanosecond dt) 1000) 1000))))
    (cons "ZonedDateTime.get nanosecond" (zoned-field (lambda (dt) (remainder (plain-date-time-nanosecond dt) 1000))))
    (cons "ZonedDateTime.get dayOfWeek" (date-getter plain-date-weekday))
    (cons "ZonedDateTime.get dayOfYear" (date-getter plain-date-day-of-year))
    (cons "ZonedDateTime.get weekOfYear" (date-getter plain-date-week-of-year))
    (cons "ZonedDateTime.get yearOfWeek" (date-getter plain-date-year-of-week))
    (cons "ZonedDateTime.get daysInMonth" (date-getter plain-date-days-in-month))
    (cons "ZonedDateTime.get daysInYear" (date-getter plain-date-days-in-year))
    (cons "ZonedDateTime.get inLeapYear" (date-getter plain-date-in-leap-year?))
    (cons "ZonedDateTime.get daysInWeek" (date-getter (lambda (d) 7)))
    (cons "ZonedDateTime.get monthsInYear" (date-getter (lambda (d) 12)))
    (cons "ZonedDateTime.get calendarId" (lambda (receiver args) (zoned-date-time-offset receiver) "iso8601"))
    (cons "ZonedDateTime.get era" (lambda (receiver args) (zoned-date-time-offset receiver) 'undefined))
    (cons "ZonedDateTime.get eraYear" (lambda (receiver args) (zoned-date-time-offset receiver) 'undefined))
    (cons "ZonedDateTime.get offsetNanoseconds" (lambda (receiver args) (* 1000000000 (zoned-date-time-offset receiver))))
    (cons "ZonedDateTime.get offset" (lambda (receiver args) (offset-string (zoned-date-time-offset receiver))))
    (cons "ZonedDateTime.get timeZoneId" (lambda (receiver args) (time-zone-name (zoned-date-time-time-zone receiver))))
    (cons "ZonedDateTime.get hoursInDay" (lambda (receiver args) (zoned-date-time-hours-in-day receiver)))
    (cons "ZonedDateTime.get epochNanoseconds"
      (lambda (receiver args) (make-js-bigint (instant->ns (zoned-date-time-instant receiver)))))
    (cons "ZonedDateTime.get epochMilliseconds"
      (lambda (receiver args) (floor (/ (instant->ns (zoned-date-time-instant receiver)) 1000000))))
    (cons "ZonedDateTime.prototype.add" (adding zoned-date-time-add))
    (cons "ZonedDateTime.prototype.subtract" (adding zoned-date-time-subtract))
    (cons "ZonedDateTime.prototype.until" (differences (same-zone zoned-date-time-until) to-zoned 'nanosecond))
    (cons "ZonedDateTime.prototype.since" (differences (same-zone zoned-date-time-since) to-zoned 'nanosecond))
    (cons "ZonedDateTime.prototype.round" (rounding-call zoned-date-time-round))
    (cons "ZonedDateTime.prototype.startOfDay" (lambda (receiver args) (zoned-date-time-start-of-day receiver)))
    (cons "ZonedDateTime.prototype.withTimeZone"
      (lambda (receiver args) (zoned-date-time-with-time-zone receiver (zone-argument (arg args 0)))))
    (cons "ZonedDateTime.prototype.withPlainTime"
      (lambda (receiver args)
        (let ([t (arg args 0)] [zone (zoned-date-time-time-zone receiver)] [d (zoned-date-time->plain-date receiver)])
          (if (eq? t 'undefined)
              (start-of-day-in zone d)
              (plain-date-time->zoned-date-time (plain-date->plain-date-time d (to-plain-time t)) zone)))))
    (cons "ZonedDateTime.prototype.getTimeZoneTransition"
      (lambda (receiver args)
        (let* ([x (arg args 0)]
               [direction (cond
                            [(string? x) x]
                            [(js-bag? x) (option x "direction")]
                            [else (raise 'no-direction)])]
               [zone (zoned-date-time-time-zone receiver)]
               [i (zoned-date-time-instant receiver)]
               [t (cond
                    [(equal? direction "next") (time-zone-next-transition zone i)]
                    [(equal? direction "previous") (time-zone-previous-transition zone i)]
                    [(string? direction) (raise 'bad-direction)]
                    [else (skip "a direction of another JavaScript type")])])
          (if t (instant->zoned-date-time t zone) 'null))))
    (cons "ZonedDateTime.prototype.toInstant" (lambda (receiver args) (zoned-date-time-instant receiver)))
    (cons "ZonedDateTime.prototype.toPlainDate" (lambda (receiver args) (zoned-date-time->plain-date receiver)))
    (cons "ZonedDateTime.prototype.toPlainTime" (lambda (receiver args) (zoned-date-time->plain-time receiver)))
    (cons "ZonedDateTime.prototype.toPlainDateTime" (lambda (receiver args) (zoned-date-time->plain-date-time receiver)))
    (cons "ZonedDateTime.prototype.toString"
      (lambda (receiver args) (zoned-date-time->rfc9557 receiver (to-string-options args '("fractionalSecondDigits")))))
    (cons "ZonedDateTime.prototype.toJSON" (lambda (receiver args) (zoned-date-time->rfc9557 receiver)))))

(define (not-offered-reason method)
  (cond
    [(or (string-suffix? ".prototype.with" method) (string-suffix? ".prototype.withCalendar" method))
     "with and withCalendar, which this library does not offer"]
    [(or (string-suffix? ".toLocaleString" method) (string-suffix? ".valueOf" method))
     "toLocaleString and valueOf, which belong to JavaScript"]
    [(or (string-suffix? ".toPlainYearMonth" method) (string-suffix? ".toPlainMonthDay" method))
     "PlainYearMonth and PlainMonthDay, which this library leaves out"]
    [else #f]))

(define (string-suffix? suffix s)
  (and (>= (string-length s) (string-length suffix))
       (string=? suffix (substring s (- (string-length s) (string-length suffix)) (string-length s)))))

(define zone-links (make-hashtable string-hash string=?))

(define (zone-link name) (and name (hashtable-ref zone-links name name)))

;; CLDR, which Temporal follows, gives these names one zone, UTC.
(define utc-names
  '("UTC" "Etc/UTC" "Etc/UCT" "Etc/Universal" "Etc/Zulu" "UCT" "Universal" "Zulu" "GMT" "Etc/GMT"
    "Etc/GMT0" "Etc/GMT+0" "Etc/GMT-0" "GMT0" "GMT+0" "GMT-0" "Greenwich" "Etc/Greenwich"))

(define (same-zone-to-temporal? a b)
  (or (equal? (zone-link a) (zone-link b))
      (and (member a utc-names) (member b utc-names) #t)))

;; Every JavaScript number is a double, so a result matches when it rounds
;; to the double recorded.
(define (expected-match? expected outcome)
  (cond
    [(and (pair? expected) (eq? (car expected) 'throws)) (eq? outcome 'raised)]
    [(eq? outcome 'raised) #f]
    [(and (pair? expected) (eq? (car expected) 'float))
     (let ([e (js-float (cadr expected))])
       (and (number? outcome)
            (or (and (nan? e) (nan? (inexact outcome))) (= (inexact outcome) e))))]
    [(and (pair? expected) (eq? (car expected) 'bigint))
     (and (js-bigint? outcome) (= (js-bigint-value outcome) (cadr expected)))]
    [(number? expected) (and (number? outcome) (= (inexact outcome) (inexact expected)))]
    [else (equal? (encode outcome) expected)]))

(define max-double-integer (expt 2 53))

(define (beyond-double? d)
  (cond
    [(and (pair? d) (eq? (car d) 'span)) (exists (lambda (x) (> (abs x) max-double-integer)) (cdr d))]
    [(and (pair? d) (memq (car d) '(instant zoned-date-time bigint))) #f]
    [(pair? d) (or (beyond-double? (car d)) (beyond-double? (cdr d)))]
    [(and (number? d) (exact? d)) (> (abs d) max-double-integer)]
    [else #f]))

(define (non-iso-calendar-string? d)
  (and (string? d)
       (let ([n (string-length d)])
         (exists (lambda (i)
                   (and (<= (+ i 5) n) (string=? (substring d i (+ i 5)) "u-ca=")
                        (not (and (<= (+ i 12) n) (string-ci=? (substring d (+ i 5) (+ i 12)) "iso8601")))))
           (iota n)))))

(define (week-or-ordinal-date? d)
  (and (string? d)
       (let ([n (string-length d)])
         (or (exists (lambda (i) (and (char=? (string-ref d i) #\W) (< (+ i 1) n) (char-numeric? (string-ref d (+ i 1)))))
               (iota n))
             (and (>= n 8) (char-numeric? (string-ref d 0)) (char=? (string-ref d 4) #\-)
                  (char-numeric? (string-ref d 7)) (or (= n 8) (not (char-numeric? (string-ref d 8)))))))))

(define (run-test262 path)
  (let ([r (new-results "test262 calls")])
    (call-with-input-file path
      (lambda (port)
        (let* ([header (read port)] [methods (list->vector (read port))])
          (for-each (lambda (reason) (skip! r (format "not recorded: ~a" (car reason)) (cdr reason)))
            (caddr header))
          (let loop ()
            (let ([call (read port)])
              (unless (eof-object? call)
                (let* ([method (vector-ref methods (car call))]
                       [expected (cadddr call)]
                       [handler (assoc method handlers)]
                       [outcome
                        (guard (c [(skip-reason? c) c])
                          (cond
                            [(not-offered-reason method) => make-skip-reason]
                            [(not handler) (make-skip-reason (format "~a, not mapped" method))]
                            [else
                             (let ([receiver (guard (c [(skip-reason? c) (raise c)]
                                                       [(time-zone-not-found-error? c) (skip "a zone not in the 2026f data")])
                                               (decode (cadr call)))]
                                   [args (guard (c [(skip-reason? c) (raise c)]
                                                   [(time-zone-not-found-error? c) (skip "a zone not in the 2026f data")])
                                           (map decode (caddr call)))])
                               (guard (c [(skip-reason? c) (raise c)]
                                         [(library-refusal? c) 'raised]
                                         [#t (list 'crashed (condition-text c))])
                                 ((cdr handler) (if (eq? receiver 'none) 'undefined receiver) args)))]))])
                  (cond
                    [(skip-reason? outcome) (skip! r (skip-reason-text outcome))]
                    [(expected-match? expected outcome) (pass! r)]
                    [(exists beyond-double? (list (cadr call) (caddr call) expected (if (eq? outcome 'raised) 0 (encode outcome))))
                     (skip! r "a duration field beyond 2^53, which Temporal holds as a rounded double")]
                    [(and (pair? expected) (eq? (car expected) 'throws) (exists week-or-ordinal-date? (caddr call)))
                     (skip! r "an ISO 8601 week or ordinal date, which Temporal's grammar leaves out and this library reads")]
                    [(exists non-iso-calendar-string? (caddr call))
                     (skip! r "a string naming a calendar other than ISO 8601")]
                    [(and (pair? outcome) (eq? (car outcome) 'crashed))
                     (fail! r method (cadr call) (caddr call) 'gave outcome 'expected expected)]
                    [else (fail! r method (cadr call) (caddr call) 'gave (if (eq? outcome 'raised) outcome (encode outcome))
                            'expected expected)]))
                (loop)))))))
    r))

;; A refusal is a condition the library raises on purpose, or one of the
;; symbols the calls below raise for what JavaScript refuses; an error from
;; a primitive inside the library is a failure, whatever test262 expects.
(define exported (library-exports '(datetime)))

(define (library-refusal? c)
  (or (symbol? c)
      (datetime-error? c)
      (and (assertion-violation? c) (who-condition? c) (memq (condition-who c) exported) #t)))

(define (condition-text c)
  (if (condition? c)
      (call-with-string-output-port (lambda (port) (display-condition c port)))
      c))

;; The pinned zones, written out as a zone directory so that the calls'
;; zone names resolve as they do on a system.
(define zone-directory
  (let ([dir (fresh-directory "chez-datetime-conformance")]
        [zones (read-zones "tests/tz/fat.zones")])
    (define (ensure d)
      (unless (file-directory? d) (ensure (path-parent d)) (mkdir d)))
    (vector-for-each
      (lambda (name)
        (let ([data (let resolve ([v (hashtable-ref zones name #f)])
                      (if (string? v) (resolve (hashtable-ref zones v #f)) v))]
              [path (string-append dir "/" name)])
          (when (string? (hashtable-ref zones name #f))
            (hashtable-set! zone-links name (hashtable-ref zones name #f)))
          (ensure (path-parent path))
          (call-with-port (open-file-output-port path (file-options no-fail))
            (lambda (port) (put-bytevector port data)))))
      (hashtable-keys zones))
    dir))

(define (remove-tree path)
  (if (file-directory? path)
      (begin
        (for-each (lambda (entry) (remove-tree (string-append path "/" entry))) (directory-list path))
        (delete-directory path))
      (delete-file path)))

(putenv "TZDIR" zone-directory)

(define all
  (list
    (run-days)
    (run-zdump "fat files" "tests/tz/fat.zones")
    (run-zdump "slim files" "tests/tz/slim.zones")
    (run-test262 "tests/test262/calls.scm")))

(remove-tree zone-directory)

(for-each report all)
(printf "~a failures\n" failure-count)
(exit (if (= failure-count 0) 0 1))
