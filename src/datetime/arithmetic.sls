(library (datetime arithmetic)
  (export make-rounding rounding?
          instant-add instant-subtract instant-until instant-since instant-round instant-difference
          plain-date-add plain-date-subtract plain-date-until plain-date-since
          plain-time-add plain-time-subtract plain-time-until plain-time-since plain-time-round
          plain-date-time-add plain-date-time-subtract plain-date-time-until plain-date-time-since
          plain-date-time-round
          plain-date->zoned-date-time
          zoned-date-time-add zoned-date-time-subtract zoned-date-time-until zoned-date-time-since
          zoned-date-time-round zoned-date-time-start-of-day zoned-date-time-hours-in-day
          zoned-date-time-with-time-zone
          span-negate span-abs span+ span- span-round span-total span-compare
          span->duration duration->span
          duration+ duration- duration-negate duration-abs
          duration=? duration<? duration<=? duration>? duration>=?
          round-to-increment span-default-largest-unit)
  (import (chezscheme) (datetime civil) (datetime conditions) (datetime values))

  (define day-ns 86400000000000)
  (define second-ns 1000000000)

  (define (sign x) (cond [(positive? x) 1] [(negative? x) -1] [else 0]))

  (define (larger-unit a b) (if (fx<= (unit-index a) (unit-index b)) a b))
  (define (calendar-unit? u) (fx<= (unit-index u) 2))
  (define (date-unit? u) (fx<= (unit-index u) 3))
  (define (clock-unit? u) (fx>= (unit-index u) 4))

  (define (unsigned-mode mode negative?)
    (case mode
      [(ceil) (if negative? 'zero 'infinity)]
      [(floor) (if negative? 'infinity 'zero)]
      [(expand) 'infinity]
      [(trunc) 'zero]
      [(half-ceil) (if negative? 'half-zero 'half-infinity)]
      [(half-floor) (if negative? 'half-infinity 'half-zero)]
      [(half-expand) 'half-infinity]
      [(half-trunc) 'half-zero]
      [else 'half-even]))

  (define (apply-unsigned-mode r1 r2 cmp even? mode)
    (cond
      [(eq? mode 'zero) r1]
      [(eq? mode 'infinity) r2]
      [(negative? cmp) r1]
      [(positive? cmp) r2]
      [(eq? mode 'half-zero) r1]
      [(eq? mode 'half-infinity) r2]
      [even? r1]
      [else r2]))

  (define (negate-mode mode)
    (case mode
      [(ceil) 'floor] [(floor) 'ceil] [(half-ceil) 'half-floor] [(half-floor) 'half-ceil] [else mode]))

  (define (round-to-increment quantity increment mode)
    (let*-values ([(q r) (let ([q (quotient quantity increment)]) (values q (- quantity (* q increment))))])
      (if (zero? r)
          quantity
          (let* ([negative? (negative? quantity)]
                 [r1 (abs q)]
                 [rounded (apply-unsigned-mode r1 (+ r1 1) (- (* 2 (abs r)) increment) (even? r1)
                            (unsigned-mode mode negative?))])
            (* increment (if negative? (- rounded) rounded))))))

  (define (round-as-if-positive quantity increment mode)
    (let*-values ([(q r) (div-and-mod quantity increment)])
      (if (zero? r)
          quantity
          (* increment (apply-unsigned-mode q (+ q 1) (- (* 2 r) increment) (even? q)
                         (unsigned-mode mode #f))))))

  (define-record-type internal
    (sealed #t)
    (fields years months weeks days time))

  (define (internal-date-sign d)
    (let loop ([fields (list (internal-years d) (internal-months d) (internal-weeks d) (internal-days d))])
      (cond [(null? fields) 0] [(zero? (car fields)) (loop (cdr fields))] [else (sign (car fields))])))

  (define (internal-sign d)
    (let ([s (internal-date-sign d)]) (if (fx= s 0) (sign (internal-time d)) s)))

  (define (span->internal s)
    (make-internal (%span-years s) (%span-months s) (%span-weeks s) (%span-days s)
      (- (span-time-nanoseconds s) (* (%span-days s) day-ns))))

  (define (span->internal-24h s)
    (make-internal (%span-years s) (%span-months s) (%span-weeks s) 0 (span-time-nanoseconds s)))

  (define (duration->internal d) (make-internal 0 0 0 0 (duration->nanoseconds d)))

  (define (span-default-largest-unit s)
    (cond
      [(not (zero? (%span-years s))) 'year]
      [(not (zero? (%span-months s))) 'month]
      [(not (zero? (%span-weeks s))) 'week]
      [(not (zero? (%span-days s))) 'day]
      [(not (zero? (%span-hours s))) 'hour]
      [(not (zero? (%span-minutes s))) 'minute]
      [(not (zero? (%span-seconds s))) 'second]
      [(not (zero? (%span-milliseconds s))) 'millisecond]
      [(not (zero? (%span-microseconds s))) 'microsecond]
      [else 'nanosecond]))

  (define (checked-span who years months weeks days hours minutes seconds milliseconds microseconds nanoseconds)
    (unless (span-valid? years months weeks days hours minutes seconds milliseconds microseconds nanoseconds)
      (raise-datetime-error who "span out of range"))
    (%make-span years months weeks days hours minutes seconds milliseconds microseconds nanoseconds))

  (define (internal->span who d largest)
    (let* ([time (internal-time d)]
           [s (sign time)]
           [a (abs time)])
      (define (split n unit) (let-values ([(q r) (div-and-mod n unit)]) (values q r)))
      (let-values ([(days hours minutes seconds milliseconds microseconds nanoseconds)
                    (case (if (date-unit? largest) 'day largest)
                      [(day hour minute second)
                       (let*-values ([(rest ns) (split a 1000)] [(rest us) (split rest 1000)]
                                     [(rest ms) (split rest 1000)])
                         (case (if (date-unit? largest) 'day largest)
                           [(second) (values 0 0 0 rest ms us ns)]
                           [(minute) (let-values ([(m sec) (split rest 60)]) (values 0 0 m sec ms us ns))]
                           [(hour) (let*-values ([(m sec) (split rest 60)] [(h m) (split m 60)])
                                     (values 0 h m sec ms us ns))]
                           [else (let*-values ([(m sec) (split rest 60)] [(h m) (split m 60)]
                                               [(days h) (split h 24)])
                                   (values days h m sec ms us ns))]))]
                      [(millisecond) (let*-values ([(rest ns) (split a 1000)] [(ms us) (split rest 1000)])
                                       (values 0 0 0 0 ms us ns))]
                      [(microsecond) (let-values ([(us ns) (split a 1000)]) (values 0 0 0 0 0 us ns))]
                      [else (values 0 0 0 0 0 0 a)])])
        (checked-span who (internal-years d) (internal-months d) (internal-weeks d)
          (+ (internal-days d) (* s days)) (* s hours) (* s minutes) (* s seconds)
          (* s milliseconds) (* s microseconds) (* s nanoseconds)))))

  (define (negate-span s)
    (%make-span (- (%span-years s)) (- (%span-months s)) (- (%span-weeks s)) (- (%span-days s))
      (- (%span-hours s)) (- (%span-minutes s)) (- (%span-seconds s)) (- (%span-milliseconds s))
      (- (%span-microseconds s)) (- (%span-nanoseconds s))))

  (define (span-negate s) (check-span 'span-negate s) (negate-span s))
  (define (span-abs s) (check-span 'span-abs s) (if (fx< (span-sign s) 0) (negate-span s) s))

  ;; Dates outside the fast conversion's range still convert, by whole
  ;; 400-year cycles, so that an addition may pass through them.
  (define (days-from-any-civil year month day)
    (if (and (fixnum? year) (fx<= -271900 year 275900))
        (days-from-civil year month day)
        (let ([cycles (div (- year 2000) 400)])
          (+ (days-from-civil (- year (* 400 cycles)) month day) (* cycles 146097)))))

  (define (date-days d) (days-from-civil (%plain-date-year d) (%plain-date-month d) (%plain-date-day d)))

  (define (date-plus-days who d days)
    (let ([n (+ (date-days d) days)])
      (unless (days-in-range? n) (raise-datetime-error who "date out of range"))
      (days->plain-date n)))

  (define (add-date who d years months weeks days)
    (let* ([month0 (+ (%plain-date-month d) months -1)]
           [year (+ (%plain-date-year d) years (div month0 12))]
           [month (+ (mod month0 12) 1)]
           [day (min (%plain-date-day d) (days-in-month (if (fixnum? year) year (mod year 400)) month))]
           [n (+ (days-from-any-civil year month day) (* 7 weeks) days)])
      (unless (days-in-range? n) (raise-datetime-error who "date out of range"))
      (days->plain-date n)))

  (define (compare-date a b)
    (let ([x (date-days a)] [y (date-days b)]) (cond [(fx< x y) -1] [(fx> x y) 1] [else 0])))

  (define (surpasses? s year month day target)
    (cond
      [(not (= year (%plain-date-year target))) (positive? (* s (- year (%plain-date-year target))))]
      [(not (= month (%plain-date-month target))) (positive? (* s (- month (%plain-date-month target))))]
      [(not (= day (%plain-date-day target))) (positive? (* s (- day (%plain-date-day target))))]
      [else #f]))

  (define (date-surpasses? s base years months target)
    (let ([y0 (+ (%plain-date-year base) years)])
      (or (surpasses? s y0 (%plain-date-month base) (%plain-date-day base) target)
          (and (not (zero? months))
               (let ([m0 (+ (%plain-date-month base) months -1)])
                 (surpasses? s (+ y0 (div m0 12)) (+ (mod m0 12) 1) (%plain-date-day base) target))))))

  (define (date-until one two largest)
    (let ([s (- (compare-date one two))])
      (if (fx= s 0)
          (values 0 0 0 0)
          (let-values ([(years months)
                        (if (memq largest '(year month))
                            (let* ([years (let loop ([candidate (let ([c (- (%plain-date-year two)
                                                                            (%plain-date-year one))])
                                                                  (if (zero? c) 0 (- c s)))]
                                                     [years 0])
                                            (if (date-surpasses? s one candidate 0 two)
                                                years
                                                (loop (+ candidate s) candidate)))]
                                   [months (let loop ([candidate s] [months 0])
                                             (if (date-surpasses? s one years candidate two)
                                                 months
                                                 (loop (+ candidate s) candidate)))])
                              (if (eq? largest 'month) (values 0 (+ months (* 12 years))) (values years months)))
                            (values 0 0))])
            (let* ([m0 (+ (%plain-date-month one) months -1)]
                   [year (+ (%plain-date-year one) years (div m0 12))]
                   [month (+ (mod m0 12) 1)]
                   [day (min (%plain-date-day one) (days-in-month year month))]
                   [days (- (date-days two) (days-from-civil year month day))])
              (if (eq? largest 'week)
                  (values years months (quotient days 7) (remainder days 7))
                  (values years months 0 days)))))))

  (define (time-of-day-ns t) (plain-time->nanoseconds t))

  (define (utc-ns d time) (+ (* (date-days d) day-ns) time))

  (define (instant-ns i) (+ (* (%instant-seconds i) second-ns) (%instant-nanosecond i)))

  (define (ns->instant who ns)
    (let-values ([(s n) (div-and-mod ns second-ns)])
      (unless (instant-in-range? s n) (raise-datetime-error who "instant out of range"))
      (%make-instant s n)))

  (define (zone-epoch-nanoseconds who zone d time choice)
    (let-values ([(s n) (div-and-mod time second-ns)])
      (let ([wall (+ (* (date-days d) 86400) s)])
        (unless (wall-in-range? wall n) (raise-datetime-error who "date-time out of range"))
        (instant-ns (wall->instant who zone wall n choice)))))

  (define (zone-date-time zone ns)
    (let*-values ([(s n) (div-and-mod ns second-ns)]
                  [(wall) (+ s (time-zone-offset-seconds zone s))])
      (values (days->plain-date (div wall 86400)) (+ (* (mod wall 86400) second-ns) n))))

  (define (difference-date-time who d1 t1 d2 t2 largest)
    (let* ([time (- t2 t1)]
           [time-sign (sign time)]
           [date-sign (compare-date d1 d2)]
           [adjusted (if (= date-sign time-sign) (date-plus-days who d2 time-sign) d2)]
           [time (if (= date-sign time-sign) (- time (* time-sign day-ns)) time)]
           [date-largest (larger-unit 'day largest)])
      (let-values ([(years months weeks days) (date-until d1 adjusted date-largest)])
        (if (eq? largest date-largest)
            (make-internal years months weeks days time)
            (make-internal years months weeks 0 (+ time (* days day-ns)))))))

  (define (difference-zoned who ns1 ns2 zone largest)
    (let ([diff (- ns2 ns1)])
      (if (zero? diff)
          (make-internal 0 0 0 0 0)
          (let ([s (if (negative? diff) 1 -1)])
            (let-values ([(d1 t1) (zone-date-time zone ns1)] [(d2 t2) (zone-date-time zone ns2)])
              (if (plain-date=? d1 d2)
                  (make-internal 0 0 0 0 diff)
                  (let loop ([correction (if (= (sign (- t2 t1)) s) 1 0)])
                    (let* ([intermediate (date-plus-days who d2 (* correction s))]
                           [time (- ns2 (zone-epoch-nanoseconds who zone intermediate t1 'compatible))])
                      (if (or (not (= (sign time) s)) (>= correction (if (= s -1) 2 1)))
                          (let-values ([(years months weeks days)
                                        (date-until d1 intermediate (larger-unit 'day largest))])
                            (make-internal years months weeks days time))
                          (loop (+ correction 1)))))))))))

  (define (date-time-ns who zone d time)
    (if zone (zone-epoch-nanoseconds who zone d time 'compatible) (utc-ns d time)))

  (define (adjust-date d days weeks months)
    (make-internal (internal-years d) (or months (internal-months d)) (or weeks (internal-weeks d)) days 0))

  (define (nudge-window who s d origin-ns d0 t0 zone increment unit shift?)
    (let-values ([(r1 start end)
                  (case unit
                    [(year)
                     (let* ([years (round-to-increment (internal-years d) increment 'trunc)]
                            [r1 (if shift? (+ years (* increment s)) years)])
                       (values r1 (make-internal r1 0 0 0 0) (make-internal (+ r1 (* increment s)) 0 0 0 0)))]
                    [(month)
                     (let* ([months (round-to-increment (internal-months d) increment 'trunc)]
                            [r1 (if shift? (+ months (* increment s)) months)])
                       (values r1 (adjust-date d 0 0 r1) (adjust-date d 0 0 (+ r1 (* increment s)))))]
                    [(week)
                     (let* ([weeks-start (add-date who d0 (internal-years d) (internal-months d) 0 0)]
                            [weeks-end (date-plus-days who weeks-start (internal-days d))])
                       (let-values ([(y m w days) (date-until weeks-start weeks-end 'week)])
                         (let ([r1 (round-to-increment (+ (internal-weeks d) w) increment 'trunc)])
                           (values r1 (adjust-date d 0 r1 #f) (adjust-date d 0 (+ r1 (* increment s)) #f)))))]
                    [else
                     (let ([r1 (round-to-increment (internal-days d) increment 'trunc)])
                       (values r1 (adjust-date d r1 #f #f) (adjust-date d (+ r1 (* increment s)) #f #f)))])])
      (values r1 (+ r1 (* increment s))
        (if (fx= (internal-date-sign start) 0)
            origin-ns
            (date-time-ns who zone (add-date who d0 (internal-years start) (internal-months start)
                                         (internal-weeks start) (internal-days start))
              t0))
        (date-time-ns who zone (add-date who d0 (internal-years end) (internal-months end)
                                    (internal-weeks end) (internal-days end))
          t0)
        start end)))

  (define (nudge-to-calendar-unit who s d origin-ns dest-ns d0 t0 zone increment unit mode)
    (define (inside? start end) (if (= s 1) (<= start dest-ns end) (<= end dest-ns start)))
    (let*-values ([(r1 r2 start-ns end-ns start end) (nudge-window who s d origin-ns d0 t0 zone increment unit #f)]
                  [(expanded? r1 r2 start-ns end-ns start end)
                   (if (inside? start-ns end-ns)
                       (values #f r1 r2 start-ns end-ns start end)
                       (let-values ([(r1 r2 start-ns end-ns start end)
                                     (nudge-window who s d origin-ns d0 t0 zone increment unit #t)])
                         (values #t r1 r2 start-ns end-ns start end)))])
      (let* ([numerator (- dest-ns start-ns)]
             [denominator (- end-ns start-ns)]
             [rounded (cond
                        [(zero? denominator)
                         (raise-datetime-error who "time zone skips the whole unit to round to" start-ns)]
                        [(zero? numerator) (abs r1)]
                        [(= numerator denominator) (abs r2)]
                        [else (apply-unsigned-mode (abs r1) (abs r2)
                                (- (abs (* 2 numerator)) (abs denominator))
                                (even? (quotient (abs r1) increment))
                                (unsigned-mode mode (< s 0)))])]
             [total (+ r1 (* s (/ numerator denominator)))]
             [expanded? (or expanded? (= rounded (abs r2)))])
        (values (if (= rounded (abs r2)) end start) (if expanded? end-ns start-ns) expanded? total))))

  (define (nudge-to-zoned-time who s d d0 t0 zone increment unit mode)
    (let* ([start (add-date who d0 (internal-years d) (internal-months d) (internal-weeks d) (internal-days d))]
           [start-ns (zone-epoch-nanoseconds who zone start t0 'compatible)]
           [end-ns (zone-epoch-nanoseconds who zone (date-plus-days who start s) t0 'compatible)]
           [day-span (- end-ns start-ns)]
           [unit-increment (* (unit-nanoseconds unit) increment)]
           [rounded (round-to-increment (internal-time d) unit-increment mode)]
           [beyond (- rounded day-span)])
      (unless (= (sign day-span) s) (raise-datetime-error who "time zone gave inconsistent instants"))
      (if (not (= (sign beyond) (- s)))
          (let ([rounded (round-to-increment beyond unit-increment mode)])
            (values (make-internal (internal-years d) (internal-months d) (internal-weeks d) (+ (internal-days d) s)
                      rounded)
                    (+ end-ns rounded) #t))
          (values (make-internal (internal-years d) (internal-months d) (internal-weeks d) (internal-days d) rounded)
                  (+ start-ns rounded) #f))))

  (define (nudge-to-day-or-time d dest-ns largest increment smallest mode)
    (let* ([time (+ (internal-time d) (* (internal-days d) day-ns))]
           [rounded (round-to-increment time (* increment (unit-nanoseconds smallest)) mode)]
           [whole-days (quotient time day-ns)]
           [rounded-days (quotient rounded day-ns)]
           [expanded? (= (sign (- rounded-days whole-days)) (sign time))])
      (if (date-unit? largest)
          (values (make-internal (internal-years d) (internal-months d) (internal-weeks d) rounded-days
                    (- rounded (* rounded-days day-ns)))
                  (+ dest-ns (- rounded time)) expanded?)
          (values (make-internal (internal-years d) (internal-months d) (internal-weeks d) 0 rounded)
                  (+ dest-ns (- rounded time)) expanded?))))

  (define (bubble who s d nudged-ns d0 t0 zone largest smallest)
    (if (eq? smallest largest)
        d
        (let loop ([index (fx- (unit-index smallest) 1)] [d d])
          (if (fx< index (unit-index largest))
              d
              (let ([unit (list-ref '(year month week) index)])
                (if (and (eq? unit 'week) (not (eq? largest 'week)))
                    (loop (fx- index 1) d)
                    (let* ([end (case unit
                                  [(year) (make-internal (+ (internal-years d) s) 0 0 0 0)]
                                  [(month) (adjust-date d 0 0 (+ (internal-months d) s))]
                                  [else (adjust-date d 0 (+ (internal-weeks d) s) #f)])]
                           [end-ns (date-time-ns who zone
                                     (add-date who d0 (internal-years end) (internal-months end)
                                       (internal-weeks end) (internal-days end))
                                     t0)])
                      (if (not (= (sign (- nudged-ns end-ns)) (- s)))
                          (loop (fx- index 1) end)
                          d))))))))

  (define (round-relative who d origin-ns dest-ns d0 t0 zone largest increment smallest mode)
    (let ([s (if (negative? (internal-sign d)) -1 1)])
      (let-values ([(d nudged-ns expanded?)
                    (cond
                      [(or (calendar-unit? smallest) (and zone (eq? smallest 'day)))
                       (let-values ([(d nudged-ns expanded? total)
                                     (nudge-to-calendar-unit who s d origin-ns dest-ns d0 t0 zone increment smallest
                                       mode)])
                         (values d nudged-ns expanded?))]
                      [zone (nudge-to-zoned-time who s d d0 t0 zone increment smallest mode)]
                      [else (nudge-to-day-or-time d dest-ns largest increment smallest mode)])])
        (if (and expanded? (not (eq? smallest 'week)))
            (bubble who s d nudged-ns d0 t0 zone largest (larger-unit smallest 'day))
            d))))

  (define (total-relative who d origin-ns dest-ns d0 t0 zone unit)
    (if (or (calendar-unit? unit) (and zone (eq? unit 'day)))
        (let-values ([(d nudged-ns expanded? total)
                      (nudge-to-calendar-unit who (if (negative? (internal-sign d)) -1 1) d origin-ns dest-ns d0 t0
                        zone 1 unit 'trunc)])
          total)
        (/ (+ (internal-time d) (* (internal-days d) day-ns)) (unit-nanoseconds unit))))

  ;; Temporal's DifferencePlainDateTimeWithRounding: equal date-times differ
  ;; by nothing even at the ends of the range; others must both be in range.
  (define (difference-date-time-rounded who d1 t1 d2 t2 largest increment smallest mode)
    (if (and (plain-date=? d1 d2) (= t1 t2))
        (make-internal 0 0 0 0 0)
        (let ([d (begin
                   (make-date-time who d1 t1)
                   (make-date-time who d2 t2)
                   (difference-date-time who d1 t1 d2 t2 largest))])
          (if (and (eq? smallest 'nanosecond) (= increment 1))
              d
              (round-relative who d (utc-ns d1 t1) (utc-ns d2 t2) d1 t1 #f largest increment smallest mode)))))

  (define (difference-zoned-rounded who ns1 ns2 zone largest increment smallest mode)
    (if (clock-unit? largest)
        (make-internal 0 0 0 0 (round-to-increment (- ns2 ns1) (* increment (unit-nanoseconds smallest)) mode))
        (let ([d (difference-zoned who ns1 ns2 zone largest)])
          (if (and (eq? smallest 'nanosecond) (= increment 1))
              d
              (let-values ([(d0 t0) (zone-date-time zone ns1)])
                (round-relative who d ns1 ns2 d0 t0 zone largest increment smallest mode))))))

  (define (check-increment who increment)
    (unless (and (fixnum? increment) (fx<= 1 increment 1000000000))
      (assertion-violationf who "~s is not a rounding increment from 1 to 10^9" increment)))

  (define (unit-in-group? unit group)
    (case group
      [(date) (date-unit? unit)]
      [(time) (clock-unit? unit)]
      [else #t]))

  (define (increment-dividing who increment maximum inclusive?)
    (unless (and (if inclusive? (<= increment maximum) (< increment maximum))
                 (zero? (remainder maximum increment)))
      (assertion-violationf who "rounding increment ~s does not divide ~s evenly" increment maximum)))

  (define (unit-maximum unit)
    (case unit
      [(hour) 24] [(minute second) 60] [(millisecond microsecond nanosecond) 1000] [else #f]))

  ;; A largest unit of #f is Temporal's "auto".
  (define (difference-settings who group largest smallest mode increment default-largest since?)
    (unless (or (not largest) (and (time-unit? largest) (unit-in-group? largest group)))
      (assertion-violationf who "~s is not a largest unit here" largest))
    (unless (and (time-unit? smallest) (unit-in-group? smallest group))
      (assertion-violationf who "~s is not a smallest unit here" smallest))
    (check-rounding-mode who mode)
    (check-increment who increment)
    (let ([largest (or largest (larger-unit default-largest smallest))])
      (unless (eq? (larger-unit largest smallest) largest)
        (assertion-violationf who "largest unit ~s is smaller than smallest unit ~s" largest smallest))
      (let ([maximum (unit-maximum smallest)])
        (when maximum (increment-dividing who increment maximum #f)))
      (values largest (if since? (negate-mode mode) mode))))

  ;; A field of #f takes the default of the procedure the settings are
  ;; given to, as Temporal's options do: until and since truncate, round
  ;; rounds half away from zero.
  (define-record-type (rounding-settings %make-rounding rounding?)
    (sealed #t)
    (fields (immutable largest %rounding-largest) (immutable smallest %rounding-smallest)
            (immutable mode %rounding-mode) (immutable increment %rounding-increment)))

  ;; Checks that hold whatever the settings are given to. An increment's
  ;; bound depends on the procedure: instant-round takes 864 seconds, which
  ;; divide a day, where plain-time-round takes only divisors of a minute.
  (define (make-rounding largest smallest mode increment)
    (define who 'make-rounding)
    (unless (or (not largest) (time-unit? largest))
      (assertion-violationf who "~s is not a time unit or #f" largest))
    (unless (or (not smallest) (time-unit? smallest))
      (assertion-violationf who "~s is not a time unit or #f" smallest))
    (when mode (check-rounding-mode who mode))
    (when increment (check-increment who increment))
    (when (and largest smallest (not (eq? (larger-unit largest smallest) largest)))
      (assertion-violationf who "largest unit ~s is smaller than smallest unit ~s" largest smallest))
    (%make-rounding largest smallest mode increment))

  (define default-rounding (%make-rounding #f #f #f #f))

  (define (check-rounding who r)
    (unless (rounding? r) (assertion-violationf who "~s is not rounding settings" r)))

  (define-syntax define-difference
    (syntax-rules ()
      [(_ (until since) check smallest-default compute)
       (begin
         (define (settings who r k)
           (check-rounding who r)
           (k (%rounding-largest r) (or (%rounding-smallest r) smallest-default) (or (%rounding-mode r) 'trunc)
              (or (%rounding-increment r) 1)))
         (define until
           (case-lambda
             [(a b) (until a b default-rounding)]
             [(a b r)
              (check 'until a) (check 'until b)
              (settings 'until r
                (lambda (largest smallest mode increment)
                  (compute 'until a b largest smallest mode increment #f)))]))
         (define since
           (case-lambda
             [(a b) (since a b default-rounding)]
             [(a b r)
              (check 'since a) (check 'since b)
              (settings 'since r
                (lambda (largest smallest mode increment)
                  (negate-span (compute 'since a b largest smallest mode increment #t))))])))]))

  (define (round-arguments who r k)
    (check-rounding who r)
    (when (%rounding-largest r) (assertion-violationf who "~s gives a largest unit, which rounding does not take" r))
    (unless (%rounding-smallest r) (assertion-violationf who "~s gives no smallest unit" r))
    (k (%rounding-smallest r) (or (%rounding-mode r) 'half-expand) (or (%rounding-increment r) 1)))

  (define-syntax define-subtract
    (syntax-rules ()
      [(_ subtract add check)
       (define (subtract x amount)
         (check 'subtract x)
         (add x (cond
                  [(span? amount) (negate-span amount)]
                  [(duration? amount) (duration-negate amount)]
                  [else (assertion-violationf 'subtract "~s is not a span or a duration" amount)])))]))

  (define (amount->internal who amount with-24-hour-days?)
    (cond
      [(span? amount) (if with-24-hour-days? (span->internal-24h amount) (span->internal amount))]
      [(duration? amount) (duration->internal amount)]
      [else (assertion-violationf who "~s is not a span or a duration" amount)]))

  (define (instant-add i amount)
    (check-instant 'instant-add i)
    (let ([d (amount->internal 'instant-add amount #t)])
      (when (and (span? amount) (date-unit? (span-default-largest-unit amount)))
        (assertion-violationf 'instant-add "~s has units of days or larger" amount))
      (if (duration? amount)
          (let-values ([(carry ns) (fxdiv-and-mod (fx+ (%instant-nanosecond i) (%duration-nanosecond amount))
                                     second-ns)])
            (let ([s (fx+ (fx+ (%instant-seconds i) (%duration-seconds amount)) carry)])
              (check-instant-range 'instant-add s ns)
              (%make-instant s ns)))
          (ns->instant 'instant-add (+ (instant-ns i) (internal-time d))))))

  (define-subtract instant-subtract instant-add check-instant)

  (define (instant-difference a b)
    (check-instant 'instant-difference a)
    (check-instant 'instant-difference b)
    (let-values ([(carry ns) (fxdiv-and-mod (fx- (%instant-nanosecond a) (%instant-nanosecond b)) second-ns)])
      (%make-duration (fx+ (fx- (%instant-seconds a) (%instant-seconds b)) carry) ns)))

  (define-difference (instant-until instant-since) check-instant 'nanosecond
    (lambda (who a b largest smallest mode increment since?)
      (let-values ([(largest mode) (difference-settings who 'time largest smallest mode increment 'second since?)])
        (internal->span who
          (make-internal 0 0 0 0
            (round-to-increment (- (instant-ns b) (instant-ns a)) (* increment (unit-nanoseconds smallest)) mode))
          largest))))

  (define (instant-round i r)
    (define who 'instant-round)
    (check-instant who i)
    (round-arguments who r
      (lambda (smallest mode increment)
        (unless (clock-unit? smallest)
          (assertion-violationf who "~s is not a unit from hour to nanosecond" smallest))
        (increment-dividing who increment (quotient day-ns (unit-nanoseconds smallest)) #t)
        (ns->instant who (round-as-if-positive (instant-ns i) (* increment (unit-nanoseconds smallest)) mode)))))

  (define (plain-date-add d amount)
    (define who 'plain-date-add)
    (check-plain-date who d)
    (let* ([i (amount->internal who amount #t)]
           [days (quotient (internal-time i) day-ns)])
      (unless (span-valid? (internal-years i) (internal-months i) (internal-weeks i) days 0 0 0 0 0 0)
        (raise-datetime-error who "span out of range"))
      (add-date who d (internal-years i) (internal-months i) (internal-weeks i) days)))

  (define-subtract plain-date-subtract plain-date-add check-plain-date)

  (define-difference (plain-date-until plain-date-since) check-plain-date 'day
    (lambda (who a b largest smallest mode increment since?)
      (let-values ([(largest mode) (difference-settings who 'date largest smallest mode increment 'day since?)])
        (if (plain-date=? a b)
            (%make-span 0 0 0 0 0 0 0 0 0 0)
            (let-values ([(years months weeks days) (date-until a b largest)])
              (let ([d (make-internal years months weeks days 0)])
                (internal->span who
                  (if (and (eq? smallest 'day) (= increment 1))
                      d
                      (round-relative who d (utc-ns a 0) (utc-ns b 0) a 0 #f largest increment smallest mode))
                  'day)))))))

  (define (plain-time-add t amount)
    (check-plain-time 'plain-time-add t)
    (nanoseconds->plain-time
      (mod (+ (time-of-day-ns t) (internal-time (amount->internal 'plain-time-add amount #t))) day-ns)))

  (define-subtract plain-time-subtract plain-time-add check-plain-time)

  (define-difference (plain-time-until plain-time-since) check-plain-time 'nanosecond
    (lambda (who a b largest smallest mode increment since?)
      (let-values ([(largest mode) (difference-settings who 'time largest smallest mode increment 'hour since?)])
        (internal->span who
          (make-internal 0 0 0 0
            (round-to-increment (- (time-of-day-ns b) (time-of-day-ns a))
              (* increment (unit-nanoseconds smallest)) mode))
          largest))))

  (define (round-settings who smallest increment allow-day?)
    (unless (or (clock-unit? smallest) (and allow-day? (eq? smallest 'day)))
      (assertion-violationf who "~s is not a unit to round to here" smallest))
    (if (eq? smallest 'day)
        (increment-dividing who increment 1 #t)
        (increment-dividing who increment (unit-maximum smallest) #f)))

  ;; Temporal rounds only the unit's field and those below it, so that
  ;; half-even counts increments from the start of the next larger unit, not
  ;; from midnight.
  (define (round-time ns-of-day unit increment mode)
    (let* ([larger (case unit
                     [(minute) (unit-nanoseconds 'hour)]
                     [(second) (unit-nanoseconds 'minute)]
                     [(millisecond) (unit-nanoseconds 'second)]
                     [(microsecond) (unit-nanoseconds 'millisecond)]
                     [(nanosecond) (unit-nanoseconds 'microsecond)]
                     [else #f])]
           [higher (if larger (* (quotient ns-of-day larger) larger) 0)])
      (+ higher (round-to-increment (- ns-of-day higher) (* increment (unit-nanoseconds unit)) mode))))

  (define (plain-time-round t r)
    (define who 'plain-time-round)
    (check-plain-time who t)
    (round-arguments who r
      (lambda (smallest mode increment)
        (round-settings who smallest increment #f)
        (nanoseconds->plain-time (mod (round-time (time-of-day-ns t) smallest increment mode) day-ns)))))

  (define (date-time-date dt)
    (%make-plain-date (%plain-date-time-year dt) (%plain-date-time-month dt) (%plain-date-time-day dt)))

  (define (date-time-ns-of-day dt)
    (+ (* (fx+ (fx* 3600 (%plain-date-time-hour dt))
               (fx+ (fx* 60 (%plain-date-time-minute dt)) (%plain-date-time-second dt)))
          second-ns)
       (%plain-date-time-nanosecond dt)))

  (define (make-date-time who d time)
    (let-values ([(s n) (div-and-mod time second-ns)])
      (let ([wall (+ (* (date-days d) 86400) s)])
        (unless (wall-in-range? wall n) (raise-datetime-error who "date-time out of range"))
        (wall-seconds->plain-date-time wall n))))

  (define (plain-date-time-add dt amount)
    (define who 'plain-date-time-add)
    (check-plain-date-time who dt)
    (let*-values ([(i) (amount->internal who amount #t)]
                  [(days time) (div-and-mod (+ (date-time-ns-of-day dt) (internal-time i)) day-ns)])
      (unless (span-valid? (internal-years i) (internal-months i) (internal-weeks i) days 0 0 0 0 0 0)
        (raise-datetime-error who "span out of range"))
      (make-date-time who
        (add-date who (date-time-date dt) (internal-years i) (internal-months i) (internal-weeks i) days)
        time)))

  (define-subtract plain-date-time-subtract plain-date-time-add check-plain-date-time)

  (define-difference (plain-date-time-until plain-date-time-since) check-plain-date-time 'nanosecond
    (lambda (who a b largest smallest mode increment since?)
      (let-values ([(largest mode) (difference-settings who 'datetime largest smallest mode increment 'day since?)])
        (internal->span who
          (difference-date-time-rounded who (date-time-date a) (date-time-ns-of-day a)
            (date-time-date b) (date-time-ns-of-day b) largest increment smallest mode)
          largest))))

  (define (plain-date-time-round dt r)
    (define who 'plain-date-time-round)
    (check-plain-date-time who dt)
    (round-arguments who r
      (lambda (smallest mode increment)
        (round-settings who smallest increment #t)
        (make-date-time who (date-time-date dt) (round-time (date-time-ns-of-day dt) smallest increment mode)))))

  (define (zoned who ns zone) (make-zoned-from-seconds (ns->instant who ns) zone))

  (define (zoned-ns z) (instant-ns (%zoned-date-time-instant z)))

  ;; Temporal's GetStartOfDay: the first instant of the day, which is the
  ;; first transition after the day before when midnight falls in a gap.
  (define (start-of-day-ns who zone d)
    (let ([wall (* (date-days d) 86400)])
      (unless (wall-in-range? wall 0) (raise-datetime-error who "date-time out of range"))
      (let-values ([(kind before after) (zone-possible-offsets zone wall)])
        (let ([s (case kind
                   [(gap) (zone-transition-after zone (- wall 86400))]
                   [(fold) (- wall before)]
                   [else (- wall after)])])
          (unless (instant-in-range? s 0) (raise-datetime-error who "instant out of range"))
          (* s second-ns)))))

  (define (plain-date->zoned-date-time d zone)
    (define who 'plain-date->zoned-date-time)
    (check-plain-date who d)
    (check-time-zone who zone)
    (zoned who (start-of-day-ns who zone d) zone))

  (define (add-zoned who ns zone d)
    (instant-ns
      (ns->instant who
        (if (fx= (internal-date-sign d) 0)
            (+ ns (internal-time d))
            (let-values ([(d0 t0) (zone-date-time zone ns)])
              (+ (zone-epoch-nanoseconds who zone
                   (add-date who d0 (internal-years d) (internal-months d) (internal-weeks d) (internal-days d))
                   t0 'compatible)
                 (internal-time d)))))))

  (define (zoned-date-time-add z amount)
    (define who 'zoned-date-time-add)
    (check-zoned-date-time who z)
    (let ([zone (%zoned-date-time-time-zone z)])
      (zoned who (add-zoned who (zoned-ns z) zone (amount->internal who amount #f)) zone)))

  (define-subtract zoned-date-time-subtract zoned-date-time-add check-zoned-date-time)

  (define-difference (zoned-date-time-until zoned-date-time-since) check-zoned-date-time 'nanosecond
    (lambda (who a b largest smallest mode increment since?)
      (let-values ([(largest mode) (difference-settings who 'datetime largest smallest mode increment 'hour since?)])
        (if (clock-unit? largest)
            (internal->span who
              (make-internal 0 0 0 0
                (round-to-increment (- (zoned-ns b) (zoned-ns a)) (* increment (unit-nanoseconds smallest)) mode))
              largest)
            (let ([zone (%zoned-date-time-time-zone a)])
              (unless (equal? zone (%zoned-date-time-time-zone b))
                (assertion-violationf who "~s and ~s are in different zones; days vary between zones" a b))
              (if (= (zoned-ns a) (zoned-ns b))
                  (%make-span 0 0 0 0 0 0 0 0 0 0)
                  (internal->span who
                    (difference-zoned-rounded who (zoned-ns a) (zoned-ns b) zone largest increment smallest mode)
                    'hour)))))))

  (define (zoned-date-time-start-of-day z)
    (define who 'zoned-date-time-start-of-day)
    (check-zoned-date-time who z)
    (let ([zone (%zoned-date-time-time-zone z)])
      (zoned who (start-of-day-ns who zone (zoned-date-time->plain-date z)) zone)))

  (define (zoned-date-time-hours-in-day z)
    (define who 'zoned-date-time-hours-in-day)
    (check-zoned-date-time who z)
    (let* ([zone (%zoned-date-time-time-zone z)] [today (zoned-date-time->plain-date z)])
      (/ (- (start-of-day-ns who zone (date-plus-days who today 1)) (start-of-day-ns who zone today))
         (unit-nanoseconds 'hour))))

  (define (zoned-date-time-with-time-zone z zone)
    (check-zoned-date-time 'zoned-date-time-with-time-zone z)
    (check-time-zone 'zoned-date-time-with-time-zone zone)
    (make-zoned-from-seconds (%zoned-date-time-instant z) zone))

  (define (zoned-date-time-round z r)
    (define who 'zoned-date-time-round)
    (check-zoned-date-time who z)
    (round-arguments who r
      (lambda (smallest mode increment)
        (round-settings who smallest increment #t)
        (let ([zone (%zoned-date-time-time-zone z)] [ns (zoned-ns z)])
          (if (and (eq? smallest 'nanosecond) (= increment 1))
              z
              (let ([dt (zoned-date-time->plain-date-time z)])
                (zoned who
                  (if (eq? smallest 'day)
                      (let* ([today (date-time-date dt)]
                             [start (start-of-day-ns who zone today)]
                             [end (start-of-day-ns who zone (date-plus-days who today 1))]
                             [ns (if (>= ns end) (- end 1) ns)])
                        (+ start (round-to-increment (- ns start) (- end start) mode)))
                      (let ([rounded (make-date-time who (date-time-date dt)
                                       (round-time (date-time-ns-of-day dt) smallest increment mode))])
                        (prefer-offset who zone rounded (%zoned-date-time-offset z))))
                  zone)))))))

  ;; Temporal's InterpretISODateTimeOffset with offset "prefer" and
  ;; disambiguation "compatible": keep the offset when the zone allows it.
  (define (prefer-offset who zone dt offset)
    (let ([wall (plain-date-time-wall-seconds dt)] [n (%plain-date-time-nanosecond dt)])
      (let-values ([(kind before after) (zone-possible-offsets zone wall)])
        (if (and (not (eq? kind 'gap)) (or (= offset before) (= offset after)))
            (let ([s (- wall offset)])
              (unless (instant-in-range? s n) (raise-datetime-error who "instant out of range"))
              (+ (* s second-ns) n))
            (instant-ns (wall->instant who zone wall n 'compatible))))))

  (define (relative-to? x) (or (plain-date? x) (zoned-date-time? x)))

  (define (check-relative-to who x)
    (unless (or (not x) (relative-to? x))
      (assertion-violationf who "~s is not a plain date or a zoned date-time" x)))

  (define (span+ a b)
    (check-span 'span+ a)
    (check-span 'span+ b)
    (add-spans 'span+ a b))

  (define (add-spans who a b)
    (let ([largest (larger-unit (span-default-largest-unit a) (span-default-largest-unit b))])
      (when (calendar-unit? largest)
        (assertion-violationf who "~s and ~s have years, months or weeks, which need a date to add" a b))
      (internal->span who (make-internal 0 0 0 0 (+ (span-time-nanoseconds a) (span-time-nanoseconds b)))
        largest)))

  (define (span- a b)
    (check-span 'span- a)
    (check-span 'span- b)
    (add-spans 'span- a (negate-span b)))

  (define (plain-target who s relative)
    (let*-values ([(i) (span->internal-24h s)]
                  [(days time) (div-and-mod (internal-time i) day-ns)])
      (values (add-date who relative (internal-years i) (internal-months i) (internal-weeks i) days) time)))

  (define span-round
    (case-lambda
      [(s r) (span-round s r #f)]
      [(s r relative)
       (define who 'span-round)
       (check-span who s)
       (check-rounding who r)
       (check-relative-to who relative)
       (let* ([smallest (or (%rounding-smallest r) 'nanosecond)]
              [largest (%rounding-largest r)]
              [mode (or (%rounding-mode r) 'half-expand)]
              [increment (or (%rounding-increment r) 1)]
              [existing (span-default-largest-unit s)]
              [largest (or largest (larger-unit existing smallest))])
         (unless (eq? (larger-unit largest smallest) largest)
           (assertion-violationf who "largest unit ~s is smaller than smallest unit ~s" largest smallest))
         (let ([maximum (unit-maximum smallest)])
           (when maximum (increment-dividing who increment maximum #f)))
         (when (and (> increment 1) (date-unit? smallest) (not (eq? largest smallest)))
           (assertion-violationf who "an increment above 1 for ~s needs the largest unit to be ~s too"
             smallest smallest))
         (cond
           [(zoned-date-time? relative)
            (let* ([zone (%zoned-date-time-time-zone relative)]
                   [origin (zoned-ns relative)]
                   [target (add-zoned who origin zone (span->internal s))])
              (internal->span who (difference-zoned-rounded who origin target zone largest increment smallest mode)
                (if (date-unit? largest) 'hour largest)))]
           [relative
            (let-values ([(target-date target-time) (plain-target who s relative)])
              (internal->span who
                (difference-date-time-rounded who relative 0 target-date target-time largest increment smallest mode)
                largest))]
           [else
            (when (or (calendar-unit? existing) (calendar-unit? largest))
              (assertion-violationf who
                "~s needs a plain date or a zoned date-time to round years, months or weeks" s))
            (let ([time (span-time-nanoseconds s)])
              (internal->span who
                (if (eq? smallest 'day)
                    (make-internal 0 0 0 (quotient (round-to-increment time (* increment day-ns) mode) day-ns) 0)
                    (make-internal 0 0 0 0 (round-to-increment time (* increment (unit-nanoseconds smallest)) mode)))
                largest))]))]))

  ;; Temporal's total is a double; this one is an exact rational, so no
  ;; rounding enters it.
  (define span-total
    (case-lambda
      [(s unit) (span-total s unit #f)]
      [(s unit relative)
       (define who 'span-total)
       (check-span who s)
       (check-unit who unit)
       (check-relative-to who relative)
       (cond
         [(zoned-date-time? relative)
          (let* ([zone (%zoned-date-time-time-zone relative)]
                 [origin (zoned-ns relative)]
                 [target (add-zoned who origin zone (span->internal s))])
            (if (clock-unit? unit)
                (/ (- target origin) (unit-nanoseconds unit))
                (let-values ([(d0 t0) (zone-date-time zone origin)])
                  (total-relative who (difference-zoned who origin target zone unit) origin target d0 t0 zone
                    unit))))]
         [relative
          (let-values ([(target-date target-time) (plain-target who s relative)])
            (if (and (plain-date=? relative target-date) (zero? target-time))
                0
                (let ([d (begin
                           (make-date-time who relative 0)
                           (make-date-time who target-date target-time)
                           (difference-date-time who relative 0 target-date target-time unit))])
                  (if (eq? unit 'nanosecond)
                      (internal-time d)
                      (total-relative who d (utc-ns relative 0) (utc-ns target-date target-time) relative 0 #f
                        unit)))))]
         [else
          (when (or (calendar-unit? (span-default-largest-unit s)) (calendar-unit? unit))
            (assertion-violationf who "~s needs a plain date or a zoned date-time to total in ~s" s unit))
          (/ (span-time-nanoseconds s) (unit-nanoseconds unit))])]))

  (define span-compare
    (case-lambda
      [(a b) (span-compare a b #f)]
      [(a b relative)
       (define who 'span-compare)
       (check-span who a)
       (check-span who b)
       (check-relative-to who relative)
       (if (equal? a b)
           0
           (let ([largest-a (span-default-largest-unit a)] [largest-b (span-default-largest-unit b)])
             (cond
               [(and (zoned-date-time? relative) (or (date-unit? largest-a) (date-unit? largest-b)))
                (let ([zone (%zoned-date-time-time-zone relative)] [origin (zoned-ns relative)])
                  (sign (- (add-zoned who origin zone (span->internal a))
                           (add-zoned who origin zone (span->internal b)))))]
               [(or (calendar-unit? largest-a) (calendar-unit? largest-b))
                (unless (plain-date? relative)
                  (assertion-violationf who "comparing ~s and ~s needs a plain date" a b))
                (sign (- (span-ns-from who a relative) (span-ns-from who b relative)))]
               [else (sign (- (span-time-nanoseconds a) (span-time-nanoseconds b)))])))]))

  (define (span-ns-from who s relative)
    (let* ([later (add-date who relative (%span-years s) (%span-months s) (%span-weeks s) 0)]
           [days (+ (%span-days s) (- (date-days later) (date-days relative)))]
           [ns (+ (- (span-time-nanoseconds s) (* (%span-days s) day-ns)) (* days day-ns))])
      (unless (span-valid? 0 0 0 0 0 0 0 0 0 ns) (raise-datetime-error who "span out of range"))
      ns))

  (define (span->duration s)
    (check-span 'span->duration s)
    (when (span-calendar? s)
      (assertion-violationf 'span->duration "~s has years, months or weeks, which have no fixed length" s))
    (nanoseconds->duration 'span->duration (span-time-nanoseconds s)))

  (define duration->span
    (case-lambda
      [(d) (duration->span d 'second)]
      [(d largest)
       (check-duration 'duration->span d)
       (unless (and (time-unit? largest) (not (calendar-unit? largest)))
         (assertion-violationf 'duration->span "~s is not a unit from day to nanosecond" largest))
       (internal->span 'duration->span (duration->internal d) largest)]))

  (define (duration+ a b)
    (check-duration 'duration+ a)
    (check-duration 'duration+ b)
    (nanoseconds->duration 'duration+ (+ (duration->nanoseconds a) (duration->nanoseconds b))))

  (define (duration- a b)
    (check-duration 'duration- a)
    (check-duration 'duration- b)
    (nanoseconds->duration 'duration- (- (duration->nanoseconds a) (duration->nanoseconds b))))

  (define (duration-negate d)
    (check-duration 'duration-negate d)
    (nanoseconds->duration 'duration-negate (- (duration->nanoseconds d))))

  (define (duration-abs d)
    (check-duration 'duration-abs d)
    (if (negative? (%duration-seconds d)) (duration-negate d) d))

  (define-syntax define-duration-comparison
    (syntax-rules ()
      [(_ name compare)
       (define (name a b)
         (check-duration 'name a)
         (check-duration 'name b)
         (compare (duration->nanoseconds a) (duration->nanoseconds b)))]))

  (define-duration-comparison duration=? =)
  (define-duration-comparison duration<? <)
  (define-duration-comparison duration<=? <=)
  (define-duration-comparison duration>? >)
  (define-duration-comparison duration>=? >=)

  (record-type-equal-procedure (record-type-descriptor rounding-settings)
    (lambda (a b equal?)
      (and (eq? (%rounding-largest a) (%rounding-largest b)) (eq? (%rounding-smallest a) (%rounding-smallest b))
           (eq? (%rounding-mode a) (%rounding-mode b)) (eqv? (%rounding-increment a) (%rounding-increment b)))))

  (record-type-hash-procedure (record-type-descriptor rounding-settings)
    (lambda (r hash)
      (fold-left (lambda (h v) (fxlogxor (fx* (fxlogand h #xFFFFFF) 31) (hash v))) 17
        (list (%rounding-largest r) (%rounding-smallest r) (%rounding-mode r) (%rounding-increment r)))))

  (record-writer (record-type-descriptor rounding-settings)
    (lambda (r port write)
      (put-string port "#<rounding")
      (for-each
        (lambda (name value) (when value (fprintf port " [~a ~a]" name value)))
        '(largest smallest mode increment)
        (list (%rounding-largest r) (%rounding-smallest r) (%rounding-mode r) (%rounding-increment r)))
      (put-string port ">"))))
