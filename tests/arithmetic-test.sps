;;; Expected values were computed with Temporal's reference polyfill
;;; (proposal-temporal b038883fe9c6aa871ccab3238c90daf9eb5e9b17).

(import (chezscheme) (test) (datetime))

(define (date s) (iso8601->plain-date s))
(define (date-time s) (iso8601->plain-date-time s))
(define (iso x) (if (span? x) (span->iso8601 x) x))

(test "adding months clamps the day to the month's end"
  (check-equal? (date "2019-02-28") (plain-date-add (date "2019-01-31") (span [months 1])))
  (check-equal? (date "2020-02-29") (plain-date-add (date "2020-01-31") (span [months 1])))
  (check-equal? (date "2020-02-29") (plain-date-subtract (date "2020-03-31") (span [months 1])))
  (check-equal? (date "2021-02-28") (plain-date-add (date "2020-02-29") (span [years 1])))
  (check-equal? (date "2024-02-29") (plain-date-add (date "2020-02-29") (span [years 4]))))

(test "a plain date takes time units as whole days, truncated"
  (check-equal? (date "2020-01-02") (plain-date-add (date "2020-01-01") (span [hours 25])))
  (check-equal? (date "2019-12-31") (plain-date-subtract (date "2020-01-01") (span [hours 25])))
  (check-equal? (date "2020-01-01") (plain-date-add (date "2020-01-01") (make-duration 86399 0))))

(test "differences across month ends and leap days"
  (check-equal? "P28D" (iso (plain-date-until (date "2019-01-31") (date "2019-02-28") (rounding [largest month]))))
  (check-equal? "P1M1D" (iso (plain-date-until (date "2019-01-31") (date "2019-03-01") (rounding [largest month]))))
  (check-equal? "P11M30D" (iso (plain-date-until (date "2020-02-29") (date "2021-02-28") (rounding [largest year]))))
  (check-equal? "P1Y1D" (iso (plain-date-until (date "2020-02-29") (date "2021-03-01") (rounding [largest year]))))
  (check-equal? "P11M28D" (iso (plain-date-since (date "2021-02-28") (date "2020-02-29") (rounding [largest year]))))
  (check-equal? "P10W4D" (iso (plain-date-until (date "2020-01-01") (date "2020-03-15") (rounding [largest week]))))
  (check-equal? "P74D" (iso (plain-date-until (date "2020-01-01") (date "2020-03-15")))))

(test "differences round to the smallest unit relative to the start"
  (check-equal? "P3M"
    (iso (plain-date-until (date "2020-01-01") (date "2020-03-17")
           (rounding [largest year] [smallest month] [mode half-expand]))))
  (check-equal? "P3M"
    (iso (plain-date-since (date "2020-03-17") (date "2020-01-01") (rounding [smallest month] [mode half-expand]))))
  (check-equal? "P4Y"
    (iso (plain-date-until (date "2020-01-01") (date "2023-06-01")
           (rounding [largest year] [smallest year] [mode half-expand] [increment 2]))))
  (check-equal? "P1Y2M2DT23H"
    (iso (plain-date-time-until (date-time "2020-01-01T10:00") (date-time "2021-03-04T09:00") (rounding [largest year]))))
  (check-equal? "P14M3D"
    (iso (plain-date-time-since (date-time "2021-03-04T09:00") (date-time "2020-01-01T10:00")
           (rounding [largest month] [smallest day] [mode half-expand]))))
  (check-equal? "-PT22H" (iso (plain-time-until (make-plain-time 23 0) (make-plain-time 1 0))))
  (check-equal? "PT25H30M"
    (iso (instant-until (rfc3339->instant "2026-01-01T00:00:00Z") (rfc3339->instant "2026-01-02T01:30:00.5Z")
           (rounding [largest hour] [smallest minute] [mode half-expand])))))

(test "settings that do not fit together are refused"
  (check-raises assertion-violation? (rounding [largest day] [smallest month]))
  (check-raises assertion-violation? (plain-date-until (date "2020-01-01") (date "2021-01-01") (rounding [largest hour])))
  (check-raises assertion-violation?
    (plain-time-until (make-plain-time 0 0) (make-plain-time 1 0) (rounding [smallest minute] [increment 7])))
  (check-raises assertion-violation?
    (plain-time-until (make-plain-time 0 0) (make-plain-time 1 0) (rounding [smallest minute] [increment 60])))
  (check (rounding? (rounding [smallest minute] [increment 60])))
  (check-raises assertion-violation? (make-rounding #f 'minute 'nearest 1))
  (check-raises assertion-violation? (make-rounding 'days #f #f #f))
  (check-raises assertion-violation? (make-rounding #f #f #f 0))
  (check-raises assertion-violation? (plain-time-until (make-plain-time 0 0) (make-plain-time 1 0) 'minute))
  (check-raises assertion-violation? (instant-until (make-instant 0 0) (make-instant 1 0) (rounding [largest day])))
  (check-raises assertion-violation? (instant-round (make-instant 0 0) (rounding [largest hour] [smallest minute])))
  (check-raises assertion-violation? (instant-round (make-instant 0 0) (rounding [mode floor])))
  (check-equal? (span [hours 25]) (span-round (span [hours 25]) (rounding [mode floor])))
  (check-equal? (make-rounding 'year 'month 'half-even 1) (rounding [smallest month] [largest year] [mode half-even] [increment 1]))
  (check-equal? (equal-hash (make-rounding 'year 'month #f #f)) (equal-hash (rounding [largest year] [smallest month])))
  (check-equal? "#<rounding [largest year] [smallest month]>"
    (with-output-to-string (lambda () (write (rounding [largest year] [smallest month]))))))

(test "rounding modes against units"
  (for-each
    (lambda (mode expected)
      (check-equal? (cons mode expected)
        (cons mode
          (map (lambda (minutes)
                 (span-hours (span-round (span [minutes minutes]) (make-rounding #f 'hour mode #f))))
               '(90 150 72 108 -90 -150 -72 -108)))))
    '(ceil floor expand trunc half-ceil half-floor half-expand half-trunc half-even)
    '((2 3 2 2 -1 -2 -1 -1) (1 2 1 1 -2 -3 -2 -2) (2 3 2 2 -2 -3 -2 -2) (1 2 1 1 -1 -2 -1 -1)
      (2 3 1 2 -1 -2 -1 -2) (1 2 1 2 -2 -3 -1 -2) (2 3 1 2 -2 -3 -1 -2) (1 2 1 2 -1 -2 -1 -2)
      (2 2 1 2 -2 -2 -1 -2))))

(test "instants round as if counted from the earliest time"
  (for-each
    (lambda (mode positive negative)
      (check-equal? (list mode positive negative)
        (list mode
          (instant->rfc3339 (instant-round (rfc3339->instant "2026-01-01T00:00:00.5Z") (make-rounding #f 'second mode #f)))
          (instant->rfc3339 (instant-round (rfc3339->instant "1969-12-31T23:59:58.5Z") (make-rounding #f 'second mode #f))))))
    '(ceil floor half-expand half-even trunc)
    '("2026-01-01T00:00:01Z" "2026-01-01T00:00:00Z" "2026-01-01T00:00:01Z" "2026-01-01T00:00:00Z" "2026-01-01T00:00:00Z")
    '("1969-12-31T23:59:59Z" "1969-12-31T23:59:58Z" "1969-12-31T23:59:59Z" "1969-12-31T23:59:58Z" "1969-12-31T23:59:58Z"))
  (check-raises assertion-violation? (instant-round (make-instant 0 0) (rounding [smallest minute] [increment 7])))
  (check-raises assertion-violation? (instant-round (make-instant 0 0) (rounding [smallest day])))
  (check-equal? (make-instant 0 0) (instant-round (make-instant 3600 0) (rounding [smallest hour] [increment 24]))))

(test "times and date-times round with increments"
  (for-each
    (lambda (mode expected)
      (check-equal? expected
        (plain-time->iso8601 (plain-time-round (make-plain-time 10 22 30) (make-rounding #f 'minute mode 15)))))
    '(ceil floor half-expand half-even trunc)
    '("10:30:00" "10:15:00" "10:30:00" "10:30:00" "10:15:00"))
  (check-equal? (date-time "2027-01-01T00:00") (plain-date-time-round (date-time "2026-12-31T12:00") (rounding [smallest day])))
  (check-equal? (make-plain-time 0 0) (plain-time-round (make-plain-time 23 59 59) (rounding [smallest minute]))))

(test "times wrap around midnight"
  (check-equal? (make-plain-time 2 0) (plain-time-add (make-plain-time 23 0) (span [hours 3])))
  (check-equal? (make-plain-time 23 0) (plain-time-subtract (make-plain-time 1 0) (make-duration 7200 0))))

(test "spans add and round without a date only in exact units"
  (check-equal? "PT25H" (iso (span+ (span [hours 20]) (span [hours 5]))))
  (check-equal? "PT2H5M" (iso (span-round (span [minutes 125]) (rounding [largest hour]))))
  (check-equal? "P1DT1H" (iso (span-round (span [hours 25]) (rounding [smallest hour] [largest day]))))
  (check-raises assertion-violation? (span+ (span [months 1]) (span [days 1])))
  (check-raises assertion-violation? (span-round (span [months 1]) (rounding [smallest day])))
  (check-raises assertion-violation? (span-total (span [days 1]) (time-unit month)))
  (check-equal? 49/24 (span-total (span [hours 49]) (time-unit day))))

(test "spans relative to a date"
  (check-equal? "P2D" (iso (span-round (span [hours 47]) (rounding [smallest day]) (date "2026-03-07"))))
  (check-equal? 3/2 (span-total (span [days 45]) (time-unit month) (date "2026-01-15")))
  (check-equal? -1 (span-compare (span [months 1]) (span [days 30]) (date "2026-02-01")))
  (check-equal? 1 (span-compare (span [months 1]) (span [days 30]) (date "2026-01-01")))
  (check-equal? 0 (span-compare (span [hours 24]) (span [days 1])))
  (check-raises assertion-violation? (span-compare (span [months 1]) (span [days 30]))))

(test "results beyond the range raise &datetime"
  (check-raises datetime-error? (instant-add (make-instant 8640000000000 0) (span [nanoseconds 1])))
  (check-raises datetime-error? (instant-subtract (make-instant -8640000000000 0) (make-duration 0 1)))
  (check-raises datetime-error? (plain-date-add (date "+275760-09-13") (span [days 1])))
  (check-raises datetime-error? (plain-date-subtract (date "-271821-04-19") (span [days 1])))
  (check-raises datetime-error? (plain-date-add (date "2026-01-01") (span [years 300000])))
  (check-raises datetime-error? (plain-date-time-add (date-time "+275760-09-13T23:59:59.999999999") (span [nanoseconds 1])))
  (check-equal? (date "+275760-09-13") (plain-date-add (date "-271821-04-19") (span [days 200000001])))
  (check-raises datetime-error? (duration+ (make-duration (- (expt 2 53) 1) 0) (make-duration 1 0))))

(test "instants add exact amounts and refuse calendar units"
  (check-equal? (make-instant 3600 0) (instant-add (make-instant 0 0) (span [hours 1])))
  (check-equal? (make-instant 0 999999999) (instant-subtract (make-instant 1 0) (make-duration 0 1)))
  (check-equal? (make-duration -1 999999999) (instant-difference (make-instant 0 0) (make-instant 0 1)))
  (check-raises assertion-violation? (instant-add (make-instant 0 0) (span [days 1]))))

(test "rounding a time counts half-even's increments from the next larger unit"
  (check-equal? (make-plain-time 0 1 40) (plain-time-round (make-plain-time 0 1 50) (rounding [smallest second] [mode half-even] [increment 20])))
  (check-equal? (make-plain-time 1 40) (plain-time-round (make-plain-time 1 30) (rounding [smallest minute] [mode half-even] [increment 20])))
  (check-equal? (make-plain-time 17 13 17 639873048)
    (plain-time-round (make-plain-time 17 13 17 639873052) (rounding [smallest nanosecond] [mode half-even] [increment 8])))
  (check-equal? (date-time "2026-01-01T01:40")
    (plain-date-time-round (date-time "2026-01-01T01:30") (rounding [smallest minute] [mode half-even] [increment 20])))
  (check-equal? (date-time "2026-01-02T00:00")
    (plain-date-time-round (date-time "2026-01-01T23:59:50") (rounding [smallest minute] [mode half-even] [increment 20])))
  (check-equal? (make-instant 100 0)
    (zoned-date-time-instant
      (zoned-date-time-round (instant->zoned-date-time (make-instant 110 0) (time-zone "UTC"))
        (rounding [smallest second] [mode half-even] [increment 20])))))

(test "errors from inside a difference name the procedure called"
  (let ([max-dt (date-time "+275760-09-13T00:00")] [min-dt (date-time "-271821-04-19T00:00:00.000000001")])
    (check-equal? 'plain-date-time-until
      (guard (c [(datetime-error? c) (condition-who c)])
        (plain-date-time-until max-dt min-dt (rounding [largest year] [smallest month] [mode ceil]))))
    (check-equal? 'span-round
      (guard (c [(datetime-error? c) (condition-who c)])
        (span-round (span [years 1]) (rounding [smallest month] [largest year] [mode ceil]) (date "+275760-09-13"))))))
