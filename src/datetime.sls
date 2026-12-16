(library (datetime)
  (export &datetime datetime-error? &time-zone-not-found time-zone-not-found-error?
          time-zone-not-found-name

          time-unit rounding-mode disambiguation offset-conflict rounding make-rounding rounding?

          instant? make-instant instant-seconds instant-nanosecond current-instant
          time-utc->instant instant->time-utc
          instant=? instant<? instant<=? instant>? instant>=?
          instant-add instant-subtract instant-difference instant-until instant-since instant-round

          plain-date? make-plain-date plain-date-year plain-date-month plain-date-day
          plain-date-weekday plain-date-day-of-year plain-date-week-of-year plain-date-year-of-week
          plain-date-days-in-month plain-date-days-in-year plain-date-in-leap-year?
          iso-week-date->plain-date leap-year? days-in-month
          plain-date=? plain-date<? plain-date<=? plain-date>? plain-date>=?
          plain-date-add plain-date-subtract plain-date-until plain-date-since
          plain-date->plain-date-time plain-date->zoned-date-time

          plain-time? make-plain-time plain-time-hour plain-time-minute plain-time-second
          plain-time-nanosecond
          plain-time=? plain-time<? plain-time<=? plain-time>? plain-time>=?
          plain-time-add plain-time-subtract plain-time-until plain-time-since plain-time-round

          plain-date-time? make-plain-date-time plain-date-time-year plain-date-time-month
          plain-date-time-day plain-date-time-hour plain-date-time-minute plain-date-time-second
          plain-date-time-nanosecond plain-date-time-date plain-date-time-time
          plain-date-time=? plain-date-time<? plain-date-time<=? plain-date-time>? plain-date-time>=?
          plain-date-time-add plain-date-time-subtract plain-date-time-until plain-date-time-since
          plain-date-time-round plain-date-time->zoned-date-time

          duration? make-duration duration-seconds duration-nanosecond
          duration=? duration<? duration<=? duration>? duration>=?
          duration+ duration- duration-negate duration-abs span->duration duration->span
          duration->time-duration time-duration->duration

          span span? make-span span-years span-months span-weeks span-days span-hours span-minutes
          span-seconds span-milliseconds span-microseconds span-nanoseconds span-sign span-zero?
          span-negate span-abs span+ span- span-round span-total span-compare

          time-zone? time-zone time-zone-name fixed-time-zone posix-time-zone tzif->time-zone
          local-time-zone time-zone-offset time-zone-abbreviation
          time-zone-next-transition time-zone-previous-transition

          zoned-date-time? instant->zoned-date-time current-zoned-date-time zoned-date-time-instant
          zoned-date-time-time-zone zoned-date-time-offset zoned-date-time->plain-date-time
          zoned-date-time->plain-date zoned-date-time->plain-time zoned-date-time-year
          zoned-date-time-month zoned-date-time-day zoned-date-time-hour zoned-date-time-minute
          zoned-date-time-second zoned-date-time-nanosecond
          zoned-date-time=? zoned-date-time<? zoned-date-time<=? zoned-date-time>? zoned-date-time>=?
          zoned-date-time-add zoned-date-time-subtract zoned-date-time-until zoned-date-time-since
          zoned-date-time-round zoned-date-time-start-of-day zoned-date-time-hours-in-day
          zoned-date-time-with-time-zone

          rfc3339->instant instant->rfc3339 zoned-date-time->rfc3339
          rfc9557->zoned-date-time zoned-date-time->rfc9557
          iso8601->instant iso8601->plain-date iso8601->plain-time iso8601->plain-date-time
          iso8601->span instant->iso8601 plain-date->iso8601 plain-time->iso8601 plain-date-time->iso8601
          span->iso8601

          rfc5322->zoned-date-time zoned-date-time->rfc5322 http-date->instant instant->http-date

          format-date-time parse-date-time)
  (import (chezscheme) (prefix (datetime civil) civil:) (datetime conditions) (datetime values)
          (datetime arithmetic) (datetime iso8601) (datetime rfc5322) (datetime strftime))

  (define (leap-year? year)
    (unless (and (fixnum? year) (fx<= -271821 year 275760))
      (assertion-violationf 'leap-year? "~s is not a year in range" year))
    (civil:leap-year? year))

  (define (days-in-month year month)
    (unless (and (fixnum? year) (fx<= -271821 year 275760))
      (assertion-violationf 'days-in-month "~s is not a year in range" year))
    (unless (and (fixnum? month) (fx<= 1 month 12))
      (assertion-violationf 'days-in-month "~s is not a month from 1 to 12" month))
    (civil:days-in-month year month))

  ;; (span [days 1] [hours 12]) names each field it sets, and a misspelt
  ;; unit fails where the form is written.
  (define-syntax span
    (lambda (x)
      (define units '(years months weeks days hours minutes seconds milliseconds microseconds nanoseconds))
      (syntax-case x ()
        [(k [unit value] ...)
         (let ([names (map syntax->datum #'(unit ...))])
           (for-each
             (lambda (u name)
               (unless (memq name units)
                 (syntax-violation 'span (format "~s is not one of ~s" name units) x u)))
             #'(unit ...) names)
           (let loop ([names names])
             (when (pair? names)
               (when (memq (car names) (cdr names))
                 (syntax-violation 'span (format "~s appears twice" (car names)) x))
               (loop (cdr names))))
           (with-syntax ([(t ...) (generate-temporaries #'(unit ...))])
             (with-syntax ([(field ...)
                            (map (lambda (u)
                                   (let ([match (assq u (map cons names #'(t ...)))])
                                     (if match (cdr match) 0)))
                                 units)])
               #'(let* ([t value] ...) (make-span field ...)))))]
        [_ (syntax-violation 'span "expected (span [unit value] ...)" x)])))

  ;; (rounding [smallest day] [mode half-even]) names units and modes as
  ;; written, so a misspelt one fails where the form is written; the
  ;; increment is an expression.
  (define-syntax rounding
    (lambda (x)
      (define fields '(largest smallest mode increment))
      (define units '(year month week day hour minute second millisecond microsecond nanosecond))
      (define modes '(ceil floor expand trunc half-ceil half-floor half-expand half-trunc half-even))
      (syntax-case x ()
        [(k [field value] ...)
         (let ([names (map syntax->datum #'(field ...))])
           (for-each
             (lambda (f name v)
               (unless (memq name fields)
                 (syntax-violation 'rounding (format "~s is not one of ~s" name fields) x f))
               (when (memq name '(largest smallest))
                 (unless (and (identifier? v) (memq (syntax->datum v) units))
                   (syntax-violation 'rounding (format "expected one of ~s" units) x v)))
               (when (eq? name 'mode)
                 (unless (and (identifier? v) (memq (syntax->datum v) modes))
                   (syntax-violation 'rounding (format "expected one of ~s" modes) x v))))
             #'(field ...) names #'(value ...))
           (let loop ([names names])
             (when (pair? names)
               (when (memq (car names) (cdr names))
                 (syntax-violation 'rounding (format "~s appears twice" (car names)) x))
               (loop (cdr names))))
           (let ([setting (lambda (name)
                            (let ([match (assq name (map cons names #'(value ...)))])
                              (cond
                                [(not match) #'#f]
                                [(eq? name 'increment) (cdr match)]
                                [else (with-syntax ([v (cdr match)]) #''v)])))])
             (with-syntax ([largest (setting 'largest)] [smallest (setting 'smallest)]
                           [mode (setting 'mode)] [increment (setting 'increment)])
               #'(make-rounding largest smallest mode increment))))]
        [_ (syntax-violation 'rounding "expected (rounding [setting value] ...)" x)]))))
