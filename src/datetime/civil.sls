(library (datetime civil)
  (export days-from-civil civil-from-days
          leap-year? days-in-month days-in-year day-of-year
          weekday-from-days iso-week-from-days days-from-iso-week weeks-in-iso-year)
  (import (chezscheme))

  ;; Cassio Neri and Lorenz Schneider, "Euclidean affine functions and their
  ;; application to calendar algorithms" (2021). The counts are shifted by
  ;; 680 eras of 400 years so that they stay non-negative down to year
  ;; -272000, below the earliest date in range; the divisions by powers of
  ;; two are then shifts.
  (define era-shift 680)
  (define day-shift (+ 719468 (* 146097 era-shift)))
  (define year-shift (* 400 era-shift))

  (define (civil-from-days days)
    (let* ([n (fx+ days day-shift)]
           [n1 (fx+ (fx* 4 n) 3)]
           [century (fxquotient n1 146097)]
           [n2 (fx+ (fx* 4 (fxsrl (fxremainder n1 146097) 2)) 3)]
           [p2 (fx* 2939745 n2)]
           [year-of-century (fxsrl p2 32)]
           [day-of-march-year (fxquotient (fxquotient (fxand p2 #xFFFFFFFF) 2939745) 4)]
           [n3 (fx+ (fx* 2141 day-of-march-year) 197913)]
           [month (fxsrl n3 16)]
           [day (fx+ (fxquotient (fxand n3 #xFFFF) 2141) 1)]
           [january-or-february? (fx>= day-of-march-year 306)])
      (values (fx+ (fx- (fx+ (fx* 100 century) year-of-century) year-shift)
                   (if january-or-february? 1 0))
              (if january-or-february? (fx- month 12) month)
              day)))

  (define (days-from-civil year month day)
    (let* ([january-or-february? (fx<= month 2)]
           [y (fx- (fx+ year year-shift) (if january-or-february? 1 0))]
           [m (if january-or-february? (fx+ month 12) month)]
           [century (fxquotient y 100)]
           [year-days (fx+ (fx- (fxsrl (fx* 1461 y) 2) century) (fxsrl century 2))]
           [month-days (fxsrl (fx- (fx* 979 m) 2919) 5)])
      (fx- (fx+ (fx+ year-days month-days) (fx- day 1)) day-shift)))

  (define (leap-year? year)
    (and (fx= 0 (fxand year 3))
         (or (not (fx= 0 (fxremainder year 100))) (fx= 0 (fxremainder year 400)))))

  (define (days-in-month year month)
    (case month
      [(2) (if (leap-year? year) 29 28)]
      [(4 6 9 11) 30]
      [else 31]))

  (define (days-in-year year) (if (leap-year? year) 366 365))

  (define (day-of-year year month day)
    (fx+ (fx- (days-from-civil year month day) (days-from-civil year 1 1)) 1))

  ;; 1970-01-01 was a Thursday; Monday is 1 and Sunday 7, as ISO 8601 numbers
  ;; them.
  (define (weekday-from-days days) (fx+ (fxmodulo (fx+ days 3) 7) 1))

  ;; An ISO week belongs to the year that holds its Thursday.
  (define (iso-week-from-days days)
    (let ([thursday (fx+ days (fx- 4 (weekday-from-days days)))])
      (let-values ([(year month day) (civil-from-days thursday)])
        (values year (fx+ (fxquotient (fx- thursday (days-from-civil year 1 1)) 7) 1)))))

  (define (days-from-iso-week year week weekday)
    (let* ([january-4 (days-from-civil year 1 4)]
           [week-1-monday (fx- january-4 (fx- (weekday-from-days january-4) 1))])
      (fx+ week-1-monday (fx+ (fx* 7 (fx- week 1)) (fx- weekday 1)))))

  (define (weeks-in-iso-year year)
    (let-values ([(week-year week) (iso-week-from-days (days-from-civil year 12 28))])
      week)))
