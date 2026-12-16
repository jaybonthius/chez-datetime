(library (datetime values)
  (export time-unit time-unit? unit-index unit-nanoseconds check-unit
          rounding-mode check-rounding-mode
          disambiguation check-disambiguation
          offset-conflict check-offset-conflict

          instant? make-instant %make-instant instant-seconds %instant-seconds
          instant-nanosecond %instant-nanosecond
          current-instant time-utc->instant instant->time-utc
          instant=? instant<? instant<=? instant>? instant>=? check-instant
          max-instant-seconds instant-in-range? check-instant-range

          plain-date? make-plain-date %make-plain-date plain-date-year %plain-date-year
          plain-date-month %plain-date-month plain-date-day %plain-date-day
          plain-date-weekday plain-date-day-of-year plain-date-week-of-year plain-date-year-of-week
          plain-date-days-in-month plain-date-days-in-year plain-date-in-leap-year?
          iso-week-date->plain-date days->plain-date days-in-range?
          plain-date=? plain-date<? plain-date<=? plain-date>? plain-date>=? check-plain-date

          plain-time? make-plain-time plain-time-hour %plain-time-hour
          plain-time-minute %plain-time-minute
          plain-time-second %plain-time-second plain-time-nanosecond %plain-time-nanosecond
          plain-time->nanoseconds nanoseconds->plain-time
          plain-time=? plain-time<? plain-time<=? plain-time>? plain-time>=? check-plain-time

          plain-date-time? make-plain-date-time
          plain-date-time-year %plain-date-time-year plain-date-time-month
          %plain-date-time-month plain-date-time-day %plain-date-time-day
          plain-date-time-hour %plain-date-time-hour
          plain-date-time-minute %plain-date-time-minute plain-date-time-second
          %plain-date-time-second plain-date-time-nanosecond %plain-date-time-nanosecond
          plain-date-time-date plain-date-time-time plain-date->plain-date-time
          plain-date-time=? plain-date-time<? plain-date-time<=? plain-date-time>?
          plain-date-time>=?
          check-plain-date-time plain-date-time-wall-seconds wall-seconds->plain-date-time
          wall-in-range?

          duration? make-duration %make-duration duration-seconds %duration-seconds
          duration-nanosecond %duration-nanosecond
          duration->nanoseconds nanoseconds->duration check-duration
          duration->time-duration time-duration->duration

          span? make-span %make-span span-years %span-years span-months %span-months
          span-weeks %span-weeks span-days %span-days span-hours %span-hours
          span-minutes %span-minutes span-seconds %span-seconds span-milliseconds
          %span-milliseconds span-microseconds %span-microseconds span-nanoseconds
          %span-nanoseconds
          span-sign span-zero? check-span span-time-nanoseconds span-valid? span-calendar?

          time-zone? time-zone time-zone-name %time-zone-name fixed-time-zone
          posix-time-zone tzif->time-zone
          local-time-zone local-time-zone-from check-time-zone
          time-zone-offset time-zone-abbreviation time-zone-offset-seconds
          time-zone-next-transition time-zone-previous-transition
          zone-possible-offsets zone-transition-after wall->instant

          zoned-date-time? zoned-date-time-instant %zoned-date-time-instant
          zoned-date-time-time-zone %zoned-date-time-time-zone zoned-date-time-offset
          %zoned-date-time-offset
          zoned-date-time->plain-date-time zoned-date-time->plain-date zoned-date-time->plain-time
          zoned-date-time-year zoned-date-time-month zoned-date-time-day zoned-date-time-hour
          zoned-date-time-minute zoned-date-time-second zoned-date-time-nanosecond
          instant->zoned-date-time plain-date-time->zoned-date-time current-zoned-date-time
          zoned-date-time=? zoned-date-time<? zoned-date-time<=? zoned-date-time>?
          zoned-date-time>=?
          check-zoned-date-time make-zoned-from-seconds)
  (import (chezscheme) (datetime civil) (datetime conditions) (datetime tzif))

  (define-enumeration time-unit
    (year month week day hour minute second millisecond microsecond nanosecond)
    time-units)

  (define-enumeration rounding-mode
    (ceil floor expand trunc half-ceil half-floor half-expand half-trunc half-even)
    rounding-modes)

  (define-enumeration disambiguation (compatible earlier later reject) disambiguations)

  (define-enumeration offset-conflict (use ignore prefer reject) offset-conflicts)

  (define unit-names '(year month week day hour minute second millisecond microsecond nanosecond))

  (define (time-unit? x) (and (memq x unit-names) #t))

  (define (unit-index unit)
    (case unit
      [(year) 0] [(month) 1] [(week) 2] [(day) 3] [(hour) 4] [(minute) 5] [(second) 6]
      [(millisecond) 7] [(microsecond) 8] [else 9]))

  (define (unit-nanoseconds unit)
    (case unit
      [(week) 604800000000000] [(day) 86400000000000] [(hour) 3600000000000]
      [(minute) 60000000000] [(second) 1000000000] [(millisecond) 1000000]
      [(microsecond) 1000] [(nanosecond) 1] [else #f]))

  (define (check-unit who x)
    (unless (time-unit? x) (assertion-violationf who "~s is not a time unit" x)))

  (define (rounding-mode? x)
    (and (memq x '(ceil floor expand trunc half-ceil half-floor half-expand half-trunc half-even)) #t))

  (define (check-rounding-mode who x)
    (unless (rounding-mode? x) (assertion-violationf who "~s is not a rounding mode" x)))

  (define (check-disambiguation who x)
    (unless (memq x '(compatible earlier later reject))
      (assertion-violationf who "~s is not a disambiguation" x)))

  (define (check-offset-conflict who x)
    (unless (memq x '(use ignore prefer reject))
      (assertion-violationf who "~s is not an offset conflict choice" x)))

  (define (hash-combine . hashes)
    (fold-left (lambda (h v) (fxlogxor (fx* (fxlogand h #xFFFFFF) 31) v)) 17 hashes))

  (define-syntax define-equality
    (syntax-rules ()
      [(_ type accessor ...)
       (begin
         (record-type-equal-procedure (record-type-descriptor type)
           (lambda (a b equal?) (and (equal? (accessor a) (accessor b)) ...)))
         (record-type-hash-procedure (record-type-descriptor type)
           (lambda (x hash) (hash-combine (hash (accessor x)) ...))))]))

  (define-syntax define-comparisons
    (syntax-rules ()
      [(_ compare check =? <? <=? >? >=?)
       (begin
         (define (=? a b) (check '=? a) (check '=? b) (fx= (compare a b) 0))
         (define (<? a b) (check '<? a) (check '<? b) (fx< (compare a b) 0))
         (define (<=? a b) (check '<=? a) (check '<=? b) (fx<= (compare a b) 0))
         (define (>? a b) (check '>? a) (check '>? b) (fx> (compare a b) 0))
         (define (>=? a b) (check '>=? a) (check '>=? b) (fx>= (compare a b) 0)))]))

  (define (compare-fixnums a b) (cond [(fx< a b) -1] [(fx> a b) 1] [else 0]))

  ;; Temporal's range: 10^8 days either side of 1970-01-01.
  (define max-instant-seconds 8640000000000)

  (define-record-type (instant %make-instant instant?)
    (sealed #t)
    (fields (immutable seconds %instant-seconds) (immutable nanosecond %instant-nanosecond)))


  (define (check-instant who x)
    (unless (instant? x) (assertion-violationf who "~s is not an instant" x)))

  (define (instant-in-range? seconds nanosecond)
    (and (fixnum? seconds)
         (fx<= (fx- 0 max-instant-seconds) seconds max-instant-seconds)
         (or (fx< seconds max-instant-seconds) (fx= nanosecond 0))))

  (define (check-instant-range who seconds nanosecond)
    (unless (instant-in-range? seconds nanosecond)
      (raise-datetime-error who "instant out of range" seconds nanosecond)))

  (define (check-nanosecond who ns)
    (unless (and (fixnum? ns) (fx<= 0 ns 999999999))
      (assertion-violationf who "~s is not a nanosecond from 0 to 999999999" ns)))

  (define (make-instant seconds nanosecond)
    (unless (and (integer? seconds) (exact? seconds))
      (assertion-violationf 'make-instant "~s is not an exact integer" seconds))
    (check-nanosecond 'make-instant nanosecond)
    (unless (instant-in-range? seconds nanosecond)
      (assertion-violationf 'make-instant "~s seconds is out of range" seconds))
    (%make-instant seconds nanosecond))

  (define (compare-instants a b)
    (let ([c (compare-fixnums (%instant-seconds a) (%instant-seconds b))])
      (if (fx= c 0) (compare-fixnums (%instant-nanosecond a) (%instant-nanosecond b)) c)))

  (define-comparisons compare-instants check-instant
    instant=? instant<? instant<=? instant>? instant>=?)

  (define (current-instant)
    (let ([t (current-time 'time-utc)])
      (%make-instant (time-second t) (time-nanosecond t))))

  (define (time-utc->instant t)
    (unless (and (time? t) (eq? (time-type t) 'time-utc))
      (assertion-violationf 'time-utc->instant "~s is not a time-utc" t))
    (unless (instant-in-range? (time-second t) (time-nanosecond t))
      (assertion-violationf 'time-utc->instant "~s is out of range" t))
    (%make-instant (time-second t) (time-nanosecond t)))

  (define (instant->time-utc i)
    (check-instant 'instant->time-utc i)
    (make-time 'time-utc (%instant-nanosecond i) (%instant-seconds i)))

  (define-record-type (plain-date %make-plain-date plain-date?)
    (sealed #t)
    (fields (immutable year %plain-date-year) (immutable month %plain-date-month)
            (immutable day %plain-date-day)))


  (define (check-plain-date who x)
    (unless (plain-date? x) (assertion-violationf who "~s is not a plain date" x)))

  (define min-days -100000001)
  (define max-days 100000000)

  (define (days-in-range? days) (and (fixnum? days) (fx<= min-days days max-days)))

  (define (plain-date->days d)
    (days-from-civil (%plain-date-year d) (%plain-date-month d) (%plain-date-day d)))

  (define (days->plain-date days)
    (let-values ([(year month day) (civil-from-days days)]) (%make-plain-date year month day)))

  (define (valid-date? year month day)
    (and (fixnum? year) (fixnum? month) (fixnum? day)
         (fx<= -271821 year 275760) (fx<= 1 month 12) (fx<= 1 day (days-in-month year month))
         (days-in-range? (days-from-civil year month day))))

  (define (make-plain-date year month day)
    (unless (valid-date? year month day)
      (assertion-violationf 'make-plain-date "~s-~s-~s is not a date in range" year month day))
    (%make-plain-date year month day))

  (define (plain-date-weekday d) (check-plain-date 'plain-date-weekday d) (weekday-from-days (plain-date->days d)))

  (define (plain-date-day-of-year d)
    (check-plain-date 'plain-date-day-of-year d)
    (day-of-year (%plain-date-year d) (%plain-date-month d) (%plain-date-day d)))

  (define (plain-date-week-of-year d)
    (check-plain-date 'plain-date-week-of-year d)
    (let-values ([(year week) (iso-week-from-days (plain-date->days d))]) week))

  (define (plain-date-year-of-week d)
    (check-plain-date 'plain-date-year-of-week d)
    (let-values ([(year week) (iso-week-from-days (plain-date->days d))]) year))

  (define (plain-date-days-in-month d)
    (check-plain-date 'plain-date-days-in-month d)
    (days-in-month (%plain-date-year d) (%plain-date-month d)))

  (define (plain-date-days-in-year d)
    (check-plain-date 'plain-date-days-in-year d)
    (days-in-year (%plain-date-year d)))

  (define (plain-date-in-leap-year? d)
    (check-plain-date 'plain-date-in-leap-year? d)
    (leap-year? (%plain-date-year d)))

  (define (iso-week-date->plain-date year week weekday)
    (define who 'iso-week-date->plain-date)
    (unless (and (fixnum? year) (fx<= -271821 year 275760))
      (assertion-violationf who "~s is not a year in range" year))
    (unless (and (fixnum? week) (fx<= 1 week (weeks-in-iso-year year)))
      (assertion-violationf who "~s is not a week of ~s" week year))
    (unless (and (fixnum? weekday) (fx<= 1 weekday 7))
      (assertion-violationf who "~s is not a weekday from 1 to 7" weekday))
    (let ([days (days-from-iso-week year week weekday)])
      (unless (days-in-range? days) (assertion-violationf who "~s-W~s-~s is out of range" year week weekday))
      (days->plain-date days)))

  (define (compare-dates a b)
    (let ([c (compare-fixnums (%plain-date-year a) (%plain-date-year b))])
      (if (fx= c 0)
          (let ([c (compare-fixnums (%plain-date-month a) (%plain-date-month b))])
            (if (fx= c 0) (compare-fixnums (%plain-date-day a) (%plain-date-day b)) c))
          c)))

  (define-comparisons compare-dates check-plain-date
    plain-date=? plain-date<? plain-date<=? plain-date>? plain-date>=?)

  (define-record-type (plain-time %make-plain-time plain-time?)
    (sealed #t)
    (fields (immutable hour %plain-time-hour) (immutable minute %plain-time-minute)
            (immutable second %plain-time-second) (immutable nanosecond %plain-time-nanosecond)))


  (define (check-plain-time who x)
    (unless (plain-time? x) (assertion-violationf who "~s is not a plain time" x)))

  (define (check-clock who hour minute second nanosecond)
    (unless (and (fixnum? hour) (fx<= 0 hour 23)) (assertion-violationf who "~s is not an hour from 0 to 23" hour))
    (unless (and (fixnum? minute) (fx<= 0 minute 59))
      (assertion-violationf who "~s is not a minute from 0 to 59" minute))
    (unless (and (fixnum? second) (fx<= 0 second 59))
      (assertion-violationf who "~s is not a second from 0 to 59" second))
    (check-nanosecond who nanosecond))

  (define make-plain-time
    (case-lambda
      [(hour minute) (make-plain-time hour minute 0 0)]
      [(hour minute second) (make-plain-time hour minute second 0)]
      [(hour minute second nanosecond)
       (check-clock 'make-plain-time hour minute second nanosecond)
       (%make-plain-time hour minute second nanosecond)]))

  (define (plain-time->nanoseconds t)
    (+ (* (fx+ (fx* (fx+ (fx* (%plain-time-hour t) 60) (%plain-time-minute t)) 60)
    (%plain-time-second t))
          1000000000)
       (%plain-time-nanosecond t)))

  (define (nanoseconds->plain-time ns)
    (let-values ([(seconds nanosecond) (div-and-mod ns 1000000000)])
      (%make-plain-time (fxquotient seconds 3600) (fxremainder (fxquotient seconds 60) 60)
        (fxremainder seconds 60) nanosecond)))

  (define (compare-times a b)
    (let ([c (compare-fixnums
               (fx+ (fx* (fx+ (fx* (%plain-time-hour a) 60) (%plain-time-minute a)) 60) (%plain-time-second a))
               (fx+ (fx* (fx+ (fx* (%plain-time-hour b) 60) (%plain-time-minute b)) 60) (%plain-time-second b)))])
      (if (fx= c 0) (compare-fixnums (%plain-time-nanosecond a) (%plain-time-nanosecond b)) c)))

  (define-comparisons compare-times check-plain-time
    plain-time=? plain-time<? plain-time<=? plain-time>? plain-time>=?)

  (define-record-type (plain-date-time %make-plain-date-time plain-date-time?)
    (sealed #t)
    (fields (immutable year %plain-date-time-year) (immutable month %plain-date-time-month)
            (immutable day %plain-date-time-day) (immutable hour %plain-date-time-hour)
            (immutable minute %plain-date-time-minute) (immutable second %plain-date-time-second)
            (immutable nanosecond %plain-date-time-nanosecond)))


  (define (check-plain-date-time who x)
    (unless (plain-date-time? x) (assertion-violationf who "~s is not a plain date-time" x)))

  ;; A date-time is in range when it is less than a day outside the range of
  ;; instants, so that every instant has a date-time in every offset.
  (define min-wall-seconds (fx- (fx- 0 max-instant-seconds) 86400))
  (define max-wall-seconds (fx+ max-instant-seconds 86399))

  (define (wall-in-range? seconds nanosecond)
    (and (fixnum? seconds)
         (fx<= min-wall-seconds seconds max-wall-seconds)
         (or (fx> seconds min-wall-seconds) (fx> nanosecond 0))))

  (define (check-wall-range who seconds nanosecond)
    (unless (wall-in-range? seconds nanosecond) (raise-datetime-error who "date-time out of range")))

  (define (plain-date-time-wall-seconds dt)
    (fx+ (fx* 86400 (days-from-civil (%plain-date-time-year dt) (%plain-date-time-month dt)
                      (%plain-date-time-day dt)))
         (fx+ (fx* 3600 (%plain-date-time-hour dt))
              (fx+ (fx* 60 (%plain-date-time-minute dt)) (%plain-date-time-second dt)))))

  (define (wall-seconds->plain-date-time seconds nanosecond)
    (let ([days (fxdiv seconds 86400)] [s (fxmod seconds 86400)])
      (let-values ([(year month day) (civil-from-days days)])
        (%make-plain-date-time year month day (fxquotient s 3600) (fxremainder (fxquotient s 60) 60)
          (fxremainder s 60) nanosecond))))

  (define make-plain-date-time
    (case-lambda
      [(year month day) (make-plain-date-time year month day 0 0 0 0)]
      [(year month day hour minute) (make-plain-date-time year month day hour minute 0 0)]
      [(year month day hour minute second) (make-plain-date-time year month day hour minute second 0)]
      [(year month day hour minute second nanosecond)
       (define who 'make-plain-date-time)
       (unless (and (fixnum? year) (fixnum? month) (fixnum? day)
                    (fx<= -271821 year 275760) (fx<= 1 month 12) (fx<= 1 day (days-in-month year month)))
         (assertion-violationf who "~s-~s-~s is not a date" year month day))
       (check-clock who hour minute second nanosecond)
       (let ([dt (%make-plain-date-time year month day hour minute second nanosecond)])
         (unless (wall-in-range? (plain-date-time-wall-seconds dt) nanosecond)
           (assertion-violationf who "~s is out of range" dt))
         dt)]))

  (define (plain-date-time-date dt)
    (check-plain-date-time 'plain-date-time-date dt)
    (%make-plain-date (%plain-date-time-year dt) (%plain-date-time-month dt)
    (%plain-date-time-day dt)))

  (define (plain-date-time-time dt)
    (check-plain-date-time 'plain-date-time-time dt)
    (%make-plain-time (%plain-date-time-hour dt) (%plain-date-time-minute dt)
    (%plain-date-time-second dt)
      (%plain-date-time-nanosecond dt)))

  (define plain-date->plain-date-time
    (case-lambda
      [(d) (plain-date->plain-date-time d (%make-plain-time 0 0 0 0))]
      [(d t)
       (check-plain-date 'plain-date->plain-date-time d)
       (check-plain-time 'plain-date->plain-date-time t)
       (let ([dt (%make-plain-date-time (%plain-date-year d) (%plain-date-month d) (%plain-date-day d)
                   (%plain-time-hour t) (%plain-time-minute t) (%plain-time-second t) (%plain-time-nanosecond t))])
         (check-wall-range 'plain-date->plain-date-time (plain-date-time-wall-seconds dt)
           (%plain-date-time-nanosecond dt))
         dt)]))

  (define (compare-date-times a b)
    (let ([c (compare-fixnums (plain-date-time-wall-seconds a) (plain-date-time-wall-seconds b))])
      (if (fx= c 0) (compare-fixnums (%plain-date-time-nanosecond a) (%plain-date-time-nanosecond b)) c)))

  (define-comparisons compare-date-times check-plain-date-time
    plain-date-time=? plain-date-time<? plain-date-time<=? plain-date-time>? plain-date-time>=?)

  ;; Temporal bounds a duration's time to less than 2^53 seconds, which
  ;; keeps the seconds a fixnum.
  (define max-duration-nanoseconds (- (* (expt 2 53) 1000000000) 1))

  (define-record-type (duration %make-duration duration?)
    (sealed #t)
    (fields (immutable seconds %duration-seconds) (immutable nanosecond %duration-nanosecond)))


  (define (check-duration who x)
    (unless (duration? x) (assertion-violationf who "~s is not a duration" x)))

  (define (duration-in-range? seconds nanosecond)
    (and (fixnum? seconds) (<= (abs (+ (* seconds 1000000000) nanosecond)) max-duration-nanoseconds)))

  (define (make-duration seconds nanosecond)
    (check-nanosecond 'make-duration nanosecond)
    (unless (duration-in-range? seconds nanosecond)
      (assertion-violationf 'make-duration "~s is not a number of seconds in range" seconds))
    (%make-duration seconds nanosecond))

  (define (duration->time-duration d)
    (check-duration 'duration->time-duration d)
    (make-time 'time-duration (%duration-nanosecond d) (%duration-seconds d)))

  (define (time-duration->duration t)
    (unless (and (time? t) (eq? (time-type t) 'time-duration))
      (assertion-violationf 'time-duration->duration "~s is not a time-duration" t))
    (unless (duration-in-range? (time-second t) (time-nanosecond t))
      (assertion-violationf 'time-duration->duration "~s is out of range" t))
    (%make-duration (time-second t) (time-nanosecond t)))

  (define (duration->nanoseconds d)
    (+ (* (%duration-seconds d) 1000000000) (%duration-nanosecond d)))

  (define (nanoseconds->duration who ns)
    (unless (<= (abs ns) max-duration-nanoseconds) (raise-datetime-error who "duration out of range"))
    (let-values ([(seconds nanosecond) (div-and-mod ns 1000000000)])
      (%make-duration seconds nanosecond)))

  (define-record-type (span %make-span span?)
    (sealed #t)
    (fields (immutable years %span-years) (immutable months %span-months) (immutable weeks
    %span-weeks)
            (immutable days %span-days) (immutable hours %span-hours) (immutable minutes %span-minutes)
            (immutable seconds %span-seconds) (immutable milliseconds %span-milliseconds)
            (immutable microseconds %span-microseconds) (immutable nanoseconds %span-nanoseconds)))


  (define (check-span who x)
    (unless (span? x) (assertion-violationf who "~s is not a span" x)))

  (define (span-fields s)
    (list (%span-years s) (%span-months s) (%span-weeks s) (%span-days s) (%span-hours s)
    (%span-minutes s)
          (%span-seconds s) (%span-milliseconds s) (%span-microseconds s) (%span-nanoseconds s)))

  (define (span-time-nanoseconds s)
    (+ (* (+ (* (+ (* (+ (* (%span-days s) 24) (%span-hours s)) 60) (%span-minutes s)) 60)
    (%span-seconds s))
          1000000000)
       (* (%span-milliseconds s) 1000000) (* (%span-microseconds s) 1000) (%span-nanoseconds s)))


  ;; Temporal's limits: every field has one sign, the calendar fields are
  ;; below 2^32, and the days and time fields total less than 2^53 seconds.
  (define (span-valid? years months weeks days hours minutes seconds milliseconds microseconds nanoseconds)
    (let ([fields (list years months weeks days hours minutes seconds milliseconds microseconds nanoseconds)])
      (and (for-all (lambda (x) (and (integer? x) (exact? x))) fields)
           (or (for-all (lambda (x) (>= x 0)) fields) (for-all (lambda (x) (<= x 0)) fields))
           (< (abs years) (expt 2 32)) (< (abs months) (expt 2 32)) (< (abs weeks) (expt 2 32))
           (<= (abs (+ (* (+ (* (+ (* (+ (* days 24) hours) 60) minutes) 60) seconds) 1000000000)
                       (* milliseconds 1000000) (* microseconds 1000) nanoseconds))
               max-duration-nanoseconds))))

  (define (make-span years months weeks days hours minutes seconds milliseconds microseconds nanoseconds)
    (unless (span-valid? years months weeks days hours minutes seconds milliseconds microseconds nanoseconds)
      (assertion-violationf 'make-span "~s is not a span: mixed signs, inexact or out of range"
        (list years months weeks days hours minutes seconds milliseconds microseconds nanoseconds)))
    (%make-span years months weeks days hours minutes seconds milliseconds microseconds
    nanoseconds))

  (define (span-sign s)
    (check-span 'span-sign s)
    (let loop ([fields (span-fields s)])
      (cond
        [(null? fields) 0]
        [(positive? (car fields)) 1]
        [(negative? (car fields)) -1]
        [else (loop (cdr fields))])))

  (define (span-zero? s) (check-span 'span-zero? s) (fx= (span-sign s) 0))

  (define (span-calendar? s)
    (not (and (eqv? (%span-years s) 0) (eqv? (%span-months s) 0) (eqv? (%span-weeks s) 0))))

  (define-record-type (zone %make-zone time-zone?)
    (sealed #t)
    (fields (immutable name %time-zone-name) (immutable rules time-zone-rules)
            (immutable fixed-offset time-zone-fixed-offset)))


  (define (check-time-zone who x)
    (unless (time-zone? x) (assertion-violationf who "~s is not a time zone" x)))

  (define (offset->identifier offset)
    (let* ([a (fxabs offset)]
           [seconds (fxremainder a 60)]
           [s (make-string (if (fx= seconds 0) 6 9) #\:)])
      (define (two! i v)
        (string-set! s i (integer->char (fx+ 48 (fxquotient v 10))))
        (string-set! s (fx+ i 1) (integer->char (fx+ 48 (fxremainder v 10)))))
      (string-set! s 0 (if (fx< offset 0) #\- #\+))
      (two! 1 (fxquotient a 3600))
      (two! 4 (fxremainder (fxquotient a 60) 60))
      (unless (fx= seconds 0) (two! 7 seconds))
      s))

  ;; The cache shares a zone between callers, so a caller's string, which it
  ;; may change later, is never kept as a name.
  (define (%make-time-zone name rules fixed-offset)
    (%make-zone (and name (string->immutable-string name)) rules fixed-offset))

  (define utc (%make-time-zone "UTC" #f 0))

  (define (fixed-time-zone offset)
    (unless (and (fixnum? offset) (fx< -86400 offset 86400))
      (assertion-violationf 'fixed-time-zone "~s is not an offset in seconds within a day" offset))
    (%make-time-zone (offset->identifier offset) #f offset))

  (define (posix-time-zone s)
    (unless (string? s) (assertion-violationf 'posix-time-zone "~s is not a string" s))
    (let ([rules (posix-string->zone-rules s)])
      (unless rules (assertion-violationf 'posix-time-zone "~s is not a POSIX TZ string" s))
      (%make-time-zone s rules #f)))

  (define tzif->time-zone
    (case-lambda
      [(bv) (tzif->time-zone bv #f)]
      [(bv name)
       (unless (bytevector? bv) (assertion-violationf 'tzif->time-zone "~s is not a bytevector" bv))
       (unless (or (not name) (string? name)) (assertion-violationf 'tzif->time-zone "~s is not a name" name))
       (%make-time-zone name (bytevector->zone-rules bv) #f)]))

  (define (parse-offset-identifier s)
    (let ([n (string-length s)])
      (define (digit i) (let ([c (string-ref s i)]) (and (char<=? #\0 c #\9) (fx- (char->integer c) 48))))
      (define (two i) (let ([a (digit i)] [b (digit (fx+ i 1))]) (and a b (fx+ (fx* a 10) b))))
      (and (fx>= n 3)
           (memv (string-ref s 0) '(#\+ #\-))
           (let ([hours (two 1)]
                 [minutes (case n
                            [(3) 0]
                            [(5) (two 3)]
                            [(6) (and (char=? (string-ref s 3) #\:) (two 4))]
                            [else #f])])
             (and hours minutes (fx<= hours 23) (fx<= minutes 59)
                  (let ([offset (fx+ (fx* hours 3600) (fx* minutes 60))])
                    (if (char=? (string-ref s 0) #\-) (fx- 0 offset) offset)))))))

  (define (iana-name? s)
    (let ([n (string-length s)])
      (and (fx< 0 n 256)
           (let loop ([i 0] [start 0])
             (if (fx= i n)
                 (component? s start n)
                 (let ([c (string-ref s i)])
                   (cond
                     [(char=? c #\/) (and (component? s start i) (loop (fx+ i 1) (fx+ i 1)))]
                     [(or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (memv c '(#\. #\_ #\- #\+)))
                      (loop (fx+ i 1) start)]
                     [else #f])))))))

  (define (component? s start end)
    (and (fx< start end)
         (not (string=? (substring s start end) "."))
         (not (string=? (substring s start end) ".."))))

  (define default-zone-directories
    '("/usr/share/zoneinfo" "/usr/share/lib/zoneinfo" "/usr/lib/locale/TZ" "/etc/zoneinfo"))

  (define (zone-directories)
    (let ([tzdir (getenv "TZDIR")])
      (if (and tzdir (not (string=? tzdir ""))) (list tzdir) default-zone-directories)))

  ;; Files larger than this are not zone data; the largest TZif file in the
  ;; database is about 4 KB.
  (define largest-zone-file 1048576)

  (define (read-zone-file who path)
    (let ([bv (call-with-port (open-file-input-port path)
                (lambda (p) (get-bytevector-n p (fx+ largest-zone-file 1))))])
      (when (or (eof-object? bv) (fx> (bytevector-length bv) largest-zone-file))
        (raise-datetime-error who "not a zone file" path))
      bv))

  (define-record-type cached-zone
    (sealed #t)
    (fields zone path modified (mutable checked)))

  (define zone-cache (make-hashtable string-hash string=?))
  (define zone-cache-mutex (make-mutex))

  (define (monotonic-seconds) (time-second (current-time 'time-monotonic)))

  ;; A cached zone is checked against its file at most once a second, so a
  ;; system's update of its zone files reaches running programs.
  (define (fresh-cached-zone key)
    (let ([entry (with-mutex zone-cache-mutex (hashtable-ref zone-cache key #f))]
          [now (monotonic-seconds)])
      (and entry
           (or (fx= (cached-zone-checked entry) now)
               (and (file-exists? (cached-zone-path entry))
                    (time=? (file-modification-time (cached-zone-path entry)) (cached-zone-modified entry))
                    (begin (with-mutex zone-cache-mutex (cached-zone-checked-set! entry now)) #t)))
           (cached-zone-zone entry))))

  (define (cached-file-zone key load)
    (or (fresh-cached-zone key)
        (let-values ([(zone path) (load)])
          (with-mutex zone-cache-mutex
            (hashtable-set! zone-cache key
              (make-cached-zone zone path (file-modification-time path) (monotonic-seconds))))
          zone)))

  ;; The name as the directory spells it, so that the cache holds one entry
  ;; per file however callers spell its name. The lookup lists directories
  ;; even when the path exists, as a file system that ignores case finds
  ;; every spelling.
  (define (find-zone-file name)
    (let try ([dirs (zone-directories)])
      (and (pair? dirs)
           (or (find-zone-file-in (car dirs) name) (try (cdr dirs))))))

  (define (split-name name)
    (let loop ([i 0] [start 0] [parts '()])
      (cond
        [(fx= i (string-length name)) (reverse (cons (substring name start i) parts))]
        [(char=? (string-ref name i) #\/) (loop (fx+ i 1) (fx+ i 1) (cons (substring name start i) parts))]
        [else (loop (fx+ i 1) start parts)])))

  (define (find-zone-file-in dir name)
    (let loop ([dir dir] [parts (split-name name)] [found '()])
      (and (file-directory? dir)
           (let* ([entries (directory-list dir)]
                  [match (or (find (lambda (entry) (string=? entry (car parts))) entries)
                             (find (lambda (entry) (string-ci=? entry (car parts))) entries))])
             (and match
                  (let ([path (string-append dir "/" match)])
                    (if (null? (cdr parts))
                        (and (file-regular? path)
                             (cons path (fold-left (lambda (acc part) (string-append part "/" acc))
                                          match found)))
                        (loop path (cdr parts) (cons match found)))))))))

  (define (named-zone who name)
    (let ([directory-key (zone-directory-key)])
      (or (fresh-cached-zone (string-append directory-key name))
          (let ([found (find-zone-file name)])
            (unless found
              (raise-time-zone-not-found who name
                (format "no zone file for ~a in ~{~a~^, ~}" name (zone-directories))))
            (cached-file-zone (string-append directory-key (cdr found))
              (lambda ()
                (values (%make-time-zone (cdr found) (bytevector->zone-rules (read-zone-file who (car found))) #f)
                        (car found))))))))

  (define (time-zone name)
    (unless (string? name) (assertion-violationf 'time-zone "~s is not a string" name))
    (cond
      [(string-ci=? name "UTC") utc]
      [(parse-offset-identifier name) => (lambda (offset) (%make-time-zone (offset->identifier offset) #f offset))]
      [(iana-name? name) (named-zone 'time-zone name)]
      [else (raise-time-zone-not-found 'time-zone name "not a time zone identifier")]))

  (define (zone-directory-key)
    (let ([tzdir (getenv "TZDIR")]) (if tzdir (string-append tzdir "\x0;") "\x0;")))

  (define readlink
    (begin
      (load-shared-object #f)
      (foreign-procedure "readlink" (string u8* size_t) ssize_t)))

  (define (link-target path)
    (and (file-symbolic-link? path)
         (let* ([buffer (make-bytevector 4096)] [n (readlink path buffer 4096)])
           (and (fx< 0 n 4096)
                (let ([target (make-bytevector n)])
                  (bytevector-copy! buffer 0 target 0 n)
                  (utf8->string target))))))

  ;; A zone's name is what follows "zoneinfo/" in its path, as on Linux and
  ;; macOS, where /etc/localtime links into the zone directory.
  (define (zone-name-in-path path)
    (let loop ([i (fx- (string-length path) 9)])
      (cond
        [(fx< i 0) #f]
        [(string=? (substring path i (fx+ i 9)) "zoneinfo/")
         (let ([name (substring path (fx+ i 9) (string-length path))])
           (and (iana-name? name) name))]
        [else (loop (fx- i 1))])))

  (define (zone-name-from-link path)
    (let ([target (link-target path)])
      (and target (zone-name-in-path target))))

  ;; TZ as POSIX and glibc read it: unset means /etc/localtime, empty means
  ;; UTC, a leading colon or slash names a file, and anything else is a zone
  ;; name or a POSIX TZ string. A TZ that names no zone, or a zone file that
  ;; cannot be read, gives UTC, as glibc and Go's time.Local do, so that a
  ;; program shows times wherever it runs.
  ;; Returns the zone and, when it was found by name in the zone directory,
  ;; that name.
  (define (find-local-time-zone tz localtime)
    (define who 'local-time-zone)
    (define (file-zone-or-utc path name)
      (guard (c [(or (datetime-error? c) (i/o-error? c)) utc])
        (%make-time-zone name (bytevector->zone-rules (read-zone-file who path)) #f)))
    (define (named name) (guard (c [(time-zone-not-found-error? c) #f]) (time-zone name)))
    (cond
      [(not tz)
       (if (file-exists? localtime)
           (let* ([name (zone-name-from-link localtime)] [zone (and name (named name))])
             (if zone (values zone name) (values (file-zone-or-utc localtime name) #f)))
           (values utc #f))]
      [(string=? tz "") (values utc #f)]
      [else
       (let ([spec (if (char=? (string-ref tz 0) #\:) (substring tz 1 (string-length tz)) tz)])
         (cond
           [(and (fx> (string-length spec) 0) (char=? (string-ref spec 0) #\/))
            (values (file-zone-or-utc spec (or (zone-name-in-path spec) (zone-name-from-link spec))) #f)]
           [(named spec) => (lambda (zone) (values zone spec))]
           [(posix-string->zone-rules spec) => (lambda (rules) (values (%make-time-zone spec rules #f) #f))]
           [else (values utc #f)]))]))

  (define-record-type local-zone
    (sealed #t)
    (fields tz localtime stamp zone name))

  (define local-zone-cache #f)
  (define local-zone-mutex (make-mutex))

  ;; A new link, or a file written in place of the local time file, has a
  ;; new change time; Chez gives no inode number, which glibc compares. The
  ;; file a link names is checked too unless the link names a zone in the
  ;; zone directory, whose file the zone cache follows.
  (define (localtime-stamp path named?)
    (guard (c [(i/o-error? c) #f])
      (cons (file-change-time path #f) (and (not named?) (file-change-time path #t)))))

  (define (same-stamp? a b)
    (if (and a b)
        (and (time=? (car a) (car b))
             (if (cdr a) (and (cdr b) (time=? (cdr a) (cdr b))) (not (cdr b))))
        (eq? a b)))

  ;; As glibc's tzset: the zone is kept while TZ keeps its value, and with TZ
  ;; unset the local time file is checked on every call, so a change of
  ;; either is seen at once without finding the zone again each time.
  (define (local-time-zone-from localtime)
    (let ([tz (getenv "TZ")] [cached (with-mutex local-zone-mutex local-zone-cache)])
      (define (kept)
        (and cached
             (equal? tz (local-zone-tz cached))
             (string=? localtime (local-zone-localtime cached))
             (or tz (same-stamp? (localtime-stamp localtime (local-zone-name cached)) (local-zone-stamp cached)))
             (let ([name (local-zone-name cached)])
               (if name
                   (guard (c [(time-zone-not-found-error? c) #f]) (time-zone name))
                   (local-zone-zone cached)))))
      (or (kept)
          (let ([stamp (and (not tz) (localtime-stamp localtime #f))])
            (let-values ([(zone name) (find-local-time-zone tz localtime)])
              (let ([stamp (if (and stamp name) (cons (car stamp) #f) stamp)])
                (with-mutex local-zone-mutex (set! local-zone-cache (make-local-zone tz localtime stamp zone name))))
              zone)))))

  (define (local-time-zone) (local-time-zone-from "/etc/localtime"))

  (define (time-zone-offset-seconds zone seconds)
    (let ([rules (time-zone-rules zone)])
      (if rules
          (zone-rules-type-offset rules (zone-rules-type-at rules seconds))
          (time-zone-fixed-offset zone))))

  (define (time-zone-offset zone i)
    (check-time-zone 'time-zone-offset zone)
    (check-instant 'time-zone-offset i)
    (time-zone-offset-seconds zone (%instant-seconds i)))

  (define (time-zone-abbreviation zone i)
    (check-time-zone 'time-zone-abbreviation zone)
    (check-instant 'time-zone-abbreviation i)
    (let ([rules (time-zone-rules zone)])
      (if rules
          (zone-rules-type-abbreviation rules (zone-rules-type-at rules (%instant-seconds i)))
          (%time-zone-name zone))))

  (define (time-zone-next-transition zone i)
    (check-time-zone 'time-zone-next-transition zone)
    (check-instant 'time-zone-next-transition i)
    (let* ([rules (time-zone-rules zone)]
           [t (and rules (zone-rules-next-transition rules (%instant-seconds i)))])
      (and t (instant-in-range? t 0) (%make-instant t 0))))

  (define (time-zone-previous-transition zone i)
    (check-time-zone 'time-zone-previous-transition zone)
    (check-instant 'time-zone-previous-transition i)
    (let* ([rules (time-zone-rules zone)]
           [bound (if (fx> (%instant-nanosecond i) 0) (%instant-seconds i) (fx- (%instant-seconds i) 1))]
           [t (and rules (zone-rules-previous-transition rules bound))])
      (and t (instant-in-range? t 0) (%make-instant t 0))))

  (define (zone-transition-after zone seconds)
    (zone-rules-next-transition (time-zone-rules zone) seconds))

  (define (zone-possible-offsets zone wall)
    (let ([rules (time-zone-rules zone)])
      (if rules
          (zone-rules-local rules wall)
          (let ([offset (time-zone-fixed-offset zone)]) (values 'unique offset offset)))))

  ;; Temporal's GetEpochNanosecondsFor: a time in a gap moves by the gap's
  ;; length, later for compatible and later, earlier for earlier; a time in
  ;; a fold takes the earlier instant for compatible and earlier.
  (define (wall->instant who zone wall nanosecond choice)
    (let-values ([(kind before after) (zone-possible-offsets zone wall)])
      (define (in-gap shifted pick)
        (let-values ([(kind earlier later) (zone-possible-offsets zone shifted)])
          (if (eq? kind 'gap) #f (fx- shifted (pick earlier later)))))
      (let ([seconds
             (case kind
               [(unique) (fx- wall after)]
               [(gap)
                (case choice
                  [(reject) (raise-datetime-error who "wall-clock time in a gap" wall)]
                  [(earlier) (or (in-gap (fx- wall (fx- after before)) (lambda (e l) e)) (fx- wall after))]
                  [else (or (in-gap (fx+ wall (fx- after before)) (lambda (e l) l)) (fx- wall before))])]
               [else
                (case choice
                  [(later) (fx- wall after)]
                  [(reject) (raise-datetime-error who "wall-clock time in a fold" wall)]
                  [else (fx- wall before)])])])
        (check-instant-range who seconds nanosecond)
        (%make-instant seconds nanosecond))))

  (define-record-type (zoned-date-time %make-zoned-date-time zoned-date-time?)
    (sealed #t)
    (fields (immutable instant %zoned-date-time-instant) (immutable time-zone
    %zoned-date-time-time-zone)
            (immutable offset %zoned-date-time-offset) (immutable date-time zoned-date-time-date-time)))


  (define (check-zoned-date-time who x)
    (unless (zoned-date-time? x) (assertion-violationf who "~s is not a zoned date-time" x)))

  (define (make-zoned-from-seconds i zone)
    (let ([offset (time-zone-offset-seconds zone (%instant-seconds i))])
      (%make-zoned-date-time i zone offset
        (wall-seconds->plain-date-time (fx+ (%instant-seconds i) offset) (%instant-nanosecond i)))))

  (define (instant->zoned-date-time i zone)
    (check-instant 'instant->zoned-date-time i)
    (check-time-zone 'instant->zoned-date-time zone)
    (make-zoned-from-seconds i zone))

  (define plain-date-time->zoned-date-time
    (case-lambda
      [(dt zone) (plain-date-time->zoned-date-time dt zone 'compatible)]
      [(dt zone choice)
       (define who 'plain-date-time->zoned-date-time)
       (check-plain-date-time who dt)
       (check-time-zone who zone)
       (check-disambiguation who choice)
       (make-zoned-from-seconds
         (wall->instant who zone (plain-date-time-wall-seconds dt) (%plain-date-time-nanosecond dt) choice)
         zone)]))

  (define current-zoned-date-time
    (case-lambda
      [() (make-zoned-from-seconds (current-instant) (local-time-zone))]
      [(zone)
       (check-time-zone 'current-zoned-date-time zone)
       (make-zoned-from-seconds (current-instant) zone)]))

  (define (zoned-date-time->plain-date-time z)
    (check-zoned-date-time 'zoned-date-time->plain-date-time z)
    (zoned-date-time-date-time z))

  (define (zoned-date-time->plain-date z)
    (check-zoned-date-time 'zoned-date-time->plain-date z)
    (let ([dt (zoned-date-time-date-time z)])
      (%make-plain-date (%plain-date-time-year dt) (%plain-date-time-month dt) (%plain-date-time-day dt))))

  (define (zoned-date-time->plain-time z)
    (check-zoned-date-time 'zoned-date-time->plain-time z)
    (let ([dt (zoned-date-time-date-time z)])
      (%make-plain-time (%plain-date-time-hour dt) (%plain-date-time-minute dt) (%plain-date-time-second dt)
        (%plain-date-time-nanosecond dt))))

  (define-syntax define-zoned-field
    (syntax-rules ()
      [(_ name field)
       (define (name z) (check-zoned-date-time 'name z) (field (zoned-date-time-date-time z)))]))

  (define-zoned-field zoned-date-time-year %plain-date-time-year)
  (define-zoned-field zoned-date-time-month %plain-date-time-month)
  (define-zoned-field zoned-date-time-day %plain-date-time-day)
  (define-zoned-field zoned-date-time-hour %plain-date-time-hour)
  (define-zoned-field zoned-date-time-minute %plain-date-time-minute)
  (define-zoned-field zoned-date-time-second %plain-date-time-second)
  (define-zoned-field zoned-date-time-nanosecond %plain-date-time-nanosecond)

  (define (compare-zoned a b)
    (compare-instants (%zoned-date-time-instant a) (%zoned-date-time-instant b)))

  (define-comparisons compare-zoned check-zoned-date-time
    zoned-date-time=? zoned-date-time<? zoned-date-time<=? zoned-date-time>? zoned-date-time>=?)

  ;; Record accessors check their argument only below optimize-level 3;
  ;; these check it at every level.
  (define-syntax define-checked-accessors
    (syntax-rules ()
      [(_ check (name raw) ...)
       (begin (define (name x) (check 'name x) (raw x)) ...)]))

  (define-checked-accessors check-instant
    (instant-seconds %instant-seconds) (instant-nanosecond %instant-nanosecond))

  (define-checked-accessors check-plain-date
    (plain-date-year %plain-date-year) (plain-date-month %plain-date-month) (plain-date-day
    %plain-date-day))

  (define-checked-accessors check-plain-time
    (plain-time-hour %plain-time-hour) (plain-time-minute %plain-time-minute) (plain-time-second
    %plain-time-second) (plain-time-nanosecond %plain-time-nanosecond))

  (define-checked-accessors check-plain-date-time
    (plain-date-time-year %plain-date-time-year) (plain-date-time-month %plain-date-time-month)
    (plain-date-time-day %plain-date-time-day) (plain-date-time-hour %plain-date-time-hour)
    (plain-date-time-minute %plain-date-time-minute) (plain-date-time-second
    %plain-date-time-second) (plain-date-time-nanosecond %plain-date-time-nanosecond))

  (define-checked-accessors check-duration
    (duration-seconds %duration-seconds) (duration-nanosecond %duration-nanosecond))

  (define-checked-accessors check-span
    (span-years %span-years) (span-months %span-months) (span-weeks %span-weeks) (span-days
    %span-days) (span-hours %span-hours) (span-minutes %span-minutes) (span-seconds
    %span-seconds) (span-milliseconds %span-milliseconds) (span-microseconds %span-microseconds)
    (span-nanoseconds %span-nanoseconds))

  (define-checked-accessors check-time-zone
    (time-zone-name %time-zone-name))

  (define-checked-accessors check-zoned-date-time
    (zoned-date-time-instant %zoned-date-time-instant) (zoned-date-time-time-zone
    %zoned-date-time-time-zone) (zoned-date-time-offset %zoned-date-time-offset))

  (define (write-date-time port year month day hour minute second nanosecond)
    (if (fx<= 0 year 9999)
        (fprintf port "~4,'0d" year)
        (fprintf port "~a~6,'0d" (if (fx< year 0) "-" "+") (fxabs year)))
    (fprintf port "-~2,'0d-~2,'0d" month day)
    (when hour (fprintf port "T~2,'0d:~2,'0d:~2,'0d" hour minute second))
    (when nanosecond (write-fraction port nanosecond)))

  (define (write-fraction port nanosecond)
    (unless (fx= nanosecond 0)
      (let loop ([digits (number->string (fx+ nanosecond 1000000000))] [end 10])
        (if (char=? (string-ref digits (fx- end 1)) #\0)
            (loop digits (fx- end 1))
            (fprintf port ".~a" (substring digits 1 end))))))

  (define (write-wall port wall nanosecond)
    (let ([dt (wall-seconds->plain-date-time wall nanosecond)])
      (write-date-time port (%plain-date-time-year dt) (%plain-date-time-month dt) (%plain-date-time-day dt)
        (%plain-date-time-hour dt) (%plain-date-time-minute dt) (%plain-date-time-second dt) nanosecond)))

  (define-syntax define-writer
    (syntax-rules ()
      [(_ type name (x port) body ...)
       (record-writer (record-type-descriptor type)
         (lambda (x port write)
           (put-string port "#<")
           (put-string port name)
           body ...
           (put-string port ">")))]))

  (define-writer instant "instant" (i port)
    (put-char port #\space)
    (write-wall port (%instant-seconds i) (%instant-nanosecond i))
    (put-char port #\Z))

  (define-writer plain-date "plain-date" (d port)
    (put-char port #\space)
    (write-date-time port (%plain-date-year d) (%plain-date-month d) (%plain-date-day d) #f #f
    #f #f))

  (define-writer plain-time "plain-time" (t port)
    (fprintf port " ~2,'0d:~2,'0d:~2,'0d" (%plain-time-hour t) (%plain-time-minute t) (%plain-time-second t))
    (write-fraction port (%plain-time-nanosecond t)))

  (define-writer plain-date-time "plain-date-time" (dt port)
    (put-char port #\space)
    (write-date-time port (%plain-date-time-year dt) (%plain-date-time-month dt)
    (%plain-date-time-day dt)
      (%plain-date-time-hour dt) (%plain-date-time-minute dt) (%plain-date-time-second dt)
      (%plain-date-time-nanosecond dt)))

  (define-writer duration "duration" (d port)
    (let-values ([(seconds nanosecond) (div-and-mod (abs (duration->nanoseconds d)) 1000000000)])
      (fprintf port " ~a~a" (if (negative? (%duration-seconds d)) "-" "") seconds)
      (write-fraction port nanosecond)
      (put-char port #\s)))

  (define-writer span "span" (s port)
    (for-each
      (lambda (name value) (unless (zero? value) (fprintf port " [~a ~a]" name value)))
      '(years months weeks days hours minutes seconds milliseconds microseconds nanoseconds)
      (span-fields s)))

  (define-writer zone "time-zone" (z port)
    (fprintf port " ~a" (or (%time-zone-name z) "unnamed")))

  (define-writer zoned-date-time "zoned-date-time" (z port)
    (let ([i (%zoned-date-time-instant z)] [offset (%zoned-date-time-offset z)])
      (put-char port #\space)
      (write-wall port (fx+ (%instant-seconds i) offset) (%instant-nanosecond i))
      (put-string port (offset->identifier offset))
      (fprintf port "[~a]" (or (%time-zone-name (%zoned-date-time-time-zone z)) "unnamed"))))

  (define-equality instant %instant-seconds %instant-nanosecond)

  (define-equality plain-date %plain-date-year %plain-date-month %plain-date-day)

  (define-equality plain-time %plain-time-hour %plain-time-minute %plain-time-second %plain-time-nanosecond)

  (define-equality plain-date-time %plain-date-time-year %plain-date-time-month %plain-date-time-day
    %plain-date-time-hour %plain-date-time-minute %plain-date-time-second %plain-date-time-nanosecond)

  (define-equality duration %duration-seconds %duration-nanosecond)

  (define-equality span %span-years %span-months %span-weeks %span-days %span-hours %span-minutes
    %span-seconds %span-milliseconds %span-microseconds %span-nanoseconds)

  (define-equality zoned-date-time %zoned-date-time-instant %zoned-date-time-time-zone)

  (record-type-equal-procedure (record-type-descriptor zone)
    (lambda (a b equal?)
      (and (%time-zone-name a) (%time-zone-name b) (string=? (%time-zone-name a) (%time-zone-name b)))))

  (record-type-hash-procedure (record-type-descriptor zone)
    (lambda (z hash) (if (%time-zone-name z) (string-hash (%time-zone-name z)) 0))))
