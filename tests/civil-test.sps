(import (chezscheme) (test) (datetime civil))

(define (civil days) (call-with-values (lambda () (civil-from-days days)) list))

(test "day counts from 1970-01-01"
  (check-equal? 0 (days-from-civil 1970 1 1))
  (check-equal? '(1970 1 1) (civil 0))
  (check-equal? -1 (days-from-civil 1969 12 31))
  (check-equal? 11016 (days-from-civil 2000 2 29))
  (check-equal? '(2000 2 29) (civil 11016))
  (check-equal? -719162 (days-from-civil 1 1 1))
  (check-equal? -719528 (days-from-civil 0 1 1))
  (check-equal? '(-1 12 31) (civil -719529)))

(test "the ends of the range"
  (check-equal? -100000001 (days-from-civil -271821 4 19))
  (check-equal? 100000000 (days-from-civil 275760 9 13))
  (check-equal? '(-271821 4 19) (civil -100000001))
  (check-equal? '(275760 9 13) (civil 100000000)))

(test "leap years"
  (check (leap-year? 2000))
  (check (leap-year? 2024))
  (check (not (leap-year? 1900)))
  (check (not (leap-year? 2023)))
  (check (leap-year? 0))
  (check (leap-year? -4))
  (check (not (leap-year? -100)))
  (check-equal? 29 (days-in-month 2024 2))
  (check-equal? 28 (days-in-month 2100 2))
  (check-equal? 30 (days-in-month 2024 4))
  (check-equal? 366 (days-in-year 2024))
  (check-equal? 365 (days-in-year 2023)))

(test "weekdays count from Monday as 1"
  (check-equal? 4 (weekday-from-days 0))
  (check-equal? 6 (weekday-from-days (days-from-civil 2026 12 12)))
  (check-equal? 7 (weekday-from-days (days-from-civil 2026 12 13)))
  (check-equal? 1 (weekday-from-days (days-from-civil 2026 12 14)))
  (check-equal? 3 (weekday-from-days -1)))

(test "day of year"
  (check-equal? 1 (day-of-year 2026 1 1))
  (check-equal? 60 (day-of-year 2024 2 29))
  (check-equal? 366 (day-of-year 2024 12 31))
  (check-equal? 365 (day-of-year 2023 12 31)))

(define (iso-week days) (call-with-values (lambda () (iso-week-from-days days)) list))

;; Each pair from ISO 8601's and Python's isocalendar for the same dates.
(test "ISO week dates at year boundaries"
  (check-equal? '(2004 53) (iso-week (days-from-civil 2005 1 1)))
  (check-equal? '(2004 53) (iso-week (days-from-civil 2005 1 2)))
  (check-equal? '(2005 52) (iso-week (days-from-civil 2005 12 31)))
  (check-equal? '(2007 1) (iso-week (days-from-civil 2007 1 1)))
  (check-equal? '(2008 1) (iso-week (days-from-civil 2007 12 31)))
  (check-equal? '(2009 1) (iso-week (days-from-civil 2008 12 29)))
  (check-equal? '(2009 53) (iso-week (days-from-civil 2010 1 3)))
  (check-equal? '(2010 1) (iso-week (days-from-civil 2010 1 4)))
  (check-equal? (days-from-civil 2008 12 29) (days-from-iso-week 2009 1 1))
  (check-equal? (days-from-civil 2010 1 3) (days-from-iso-week 2009 53 7))
  (check-equal? 53 (weeks-in-iso-year 2020))
  (check-equal? 52 (weeks-in-iso-year 2021))
  (check-equal? 53 (weeks-in-iso-year 2026)))
