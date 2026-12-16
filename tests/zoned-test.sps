;;; Zones come from tests/tz/fat.zones (tz 2026f). Expected values were
;;; computed with Temporal's reference polyfill
;;; (proposal-temporal b038883fe9c6aa871ccab3238c90daf9eb5e9b17) on the same
;;; tz release.

(import (chezscheme) (test-scratch) (test) (datetime))

(define zone-data
  (let ([bv (call-with-port (open-file-input-port "tests/tz/fat.zones") get-bytevector-all)]
        [zones (make-hashtable string-hash string=?)])
    (define (name-at i)
      (let ([end (let find ([j i]) (if (fx= (bytevector-u8-ref bv j) 0) j (find (fx+ j 1))))])
        (values (utf8->string (let ([b (make-bytevector (fx- end i))]) (bytevector-copy! bv i b 0 (fx- end i)) b))
                (fx+ end 1))))
    (let loop ([i 0])
      (if (fx= i (bytevector-length bv))
          zones
          (let*-values ([(name i) (name-at i)] [(n) (bytevector-u32-ref bv i (endianness big))])
            (if (= n #xFFFFFFFF)
                (let-values ([(target j) (name-at (fx+ i 4))])
                  (hashtable-set! zones name target)
                  (loop j))
                (let ([data (make-bytevector n)])
                  (bytevector-copy! bv (fx+ i 4) data 0 n)
                  (hashtable-set! zones name data)
                  (loop (fx+ i 4 n)))))))))

(define (zone name)
  (let resolve ([v (hashtable-ref zone-data name #f)])
    (if (string? v) (resolve (hashtable-ref zone-data v #f)) (tzif->time-zone v name))))

(define new-york (zone "America/New_York"))

(define (in-new-york s) (plain-date-time->zoned-date-time (iso8601->plain-date-time s) new-york))

(define (text z) (zoned-date-time->rfc9557 z))

(define (resolve s choice) (plain-date-time->zoned-date-time (iso8601->plain-date-time s) new-york choice))

(define (resolved s choice) (text (resolve s choice)))

(test "each disambiguation against a gap and a fold"
  (check-equal? "2026-03-08T03:30:00-04:00[America/New_York]" (resolved "2026-03-08T02:30" (disambiguation compatible)))
  (check-equal? "2026-03-08T01:30:00-05:00[America/New_York]" (resolved "2026-03-08T02:30" (disambiguation earlier)))
  (check-equal? "2026-03-08T03:30:00-04:00[America/New_York]" (resolved "2026-03-08T02:30" (disambiguation later)))
  (check-raises datetime-error? (resolved "2026-03-08T02:30" (disambiguation reject)))
  (check-equal? "2026-11-01T01:30:00-04:00[America/New_York]" (resolved "2026-11-01T01:30" (disambiguation compatible)))
  (check-equal? "2026-11-01T01:30:00-04:00[America/New_York]" (resolved "2026-11-01T01:30" (disambiguation earlier)))
  (check-equal? "2026-11-01T01:30:00-05:00[America/New_York]" (resolved "2026-11-01T01:30" (disambiguation later)))
  (check-raises datetime-error? (resolved "2026-11-01T01:30" (disambiguation reject)))
  (check-equal? "2026-07-01T12:00:00-04:00[America/New_York]" (resolved "2026-07-01T12:00" (disambiguation reject)))
  (check-raises assertion-violation? (resolved "2026-07-01T12:00" 'nearest)))

(define (parsed s conflict)
  (let ([z (with-time-zones (lambda () (rfc9557->zoned-date-time s (disambiguation compatible) conflict)))])
    (and z (text z))))

(define zone-directory
  (let ([dir (fresh-directory "chez-datetime-zoned-test")])
    (mkdir (string-append dir "/America"))
    (mkdir (string-append dir "/Africa"))
    (for-each
      (lambda (name)
        (call-with-port (open-file-output-port (string-append dir "/" name) (file-options no-fail))
          (lambda (port)
            (put-bytevector port (let resolve ([v (hashtable-ref zone-data name #f)])
                                   (if (string? v) (resolve (hashtable-ref zone-data v #f)) v))))))
      '("America/New_York" "Africa/Monrovia"))
    dir))

(define (with-time-zones thunk)
  (let ([old (getenv "TZDIR")])
    (dynamic-wind
      (lambda () (putenv "TZDIR" zone-directory))
      thunk
      (lambda () (putenv "TZDIR" (or old ""))))))

(test "each offset choice against an offset the zone contradicts"
  (for-each
    (lambda (s expected)
      (for-each
        (lambda (conflict want)
          (if (eq? want 'raises)
              (check-raises datetime-error? (parsed s conflict))
              (check-equal? (list s conflict want) (list s conflict (parsed s conflict)))))
        '(use ignore prefer reject)
        expected))
    '("2026-11-01T01:30-05:00[America/New_York]" "2026-07-01T12:00+01:00[America/New_York]"
      "2026-03-08T02:30-05:00[America/New_York]" "2026-03-08T02:30-04:00[America/New_York]")
    '(("2026-11-01T01:30:00-05:00[America/New_York]" "2026-11-01T01:30:00-04:00[America/New_York]"
       "2026-11-01T01:30:00-05:00[America/New_York]" "2026-11-01T01:30:00-05:00[America/New_York]")
      ("2026-07-01T07:00:00-04:00[America/New_York]" "2026-07-01T12:00:00-04:00[America/New_York]"
       "2026-07-01T12:00:00-04:00[America/New_York]" raises)
      ("2026-03-08T03:30:00-04:00[America/New_York]" "2026-03-08T03:30:00-04:00[America/New_York]"
       "2026-03-08T03:30:00-04:00[America/New_York]" raises)
      ("2026-03-08T01:30:00-05:00[America/New_York]" "2026-03-08T03:30:00-04:00[America/New_York]"
       "2026-03-08T03:30:00-04:00[America/New_York]" raises)))
  (check-equal? "2026-03-08T03:30:00-04:00[America/New_York]" (parsed "2026-03-08T07:30Z[America/New_York]" (offset-conflict reject)))
  (check-equal? "2026-03-08T01:30:00-05:00[America/New_York]"
    (with-time-zones
      (lambda ()
        (text (rfc9557->zoned-date-time "2026-03-08T02:30-03:00[America/New_York]" (disambiguation earlier)
                (offset-conflict prefer)))))))

(test "an offset given to the minute matches a zone offset that rounds to it"
  (check-equal? "1970-01-01T00:00:00-00:45[Africa/Monrovia]" (parsed "1970-01-01T00:00-00:45[Africa/Monrovia]" (offset-conflict reject)))
  (check-equal? "1970-01-01T00:00:00-00:45[Africa/Monrovia]" (parsed "1970-01-01T00:00-00:44:30[Africa/Monrovia]" (offset-conflict reject)))
  (check-raises datetime-error? (parsed "1970-01-01T00:00-00:45:00[Africa/Monrovia]" (offset-conflict reject))))

(test "adding days keeps the wall clock and adding hours is exact, across a transition"
  (let ([midnight (in-new-york "2026-03-08T00:00")])
    (check-equal? "2026-03-09T01:00:00-04:00[America/New_York]" (text (zoned-date-time-add midnight (span [hours 24]))))
    (check-equal? "2026-03-09T00:00:00-04:00[America/New_York]" (text (zoned-date-time-add midnight (span [days 1]))))
    (check-equal? "2026-03-09T01:00:00-04:00[America/New_York]" (text (zoned-date-time-add midnight (span [days 1] [hours 1]))))
    (check-equal? "2026-03-09T01:00:00-04:00[America/New_York]" (text (zoned-date-time-add midnight (make-duration 86400 0)))))
  (check-equal? "2026-03-08T03:30:00-04:00[America/New_York]"
    (text (zoned-date-time-add (in-new-york "2026-03-07T02:30") (span [days 1]))))
  (let ([fold (resolve "2026-11-01T01:30" (disambiguation earlier))])
    (check-equal? "2026-11-01T01:30:00-05:00[America/New_York]" (text (zoned-date-time-add fold (span [hours 1])))))
  (check-equal? "2026-11-01T01:30:00-04:00[America/New_York]"
    (text (zoned-date-time-add (in-new-york "2026-10-31T01:30") (span [days 1])))))

(test "differences in days follow the zone's days, in hours its instants"
  (let ([start (in-new-york "2026-03-08T00:00")] [end (in-new-york "2026-03-09T00:00")])
    (check-equal? "P1D" (span->iso8601 (zoned-date-time-until start end (rounding [largest day]))))
    (check-equal? "PT23H" (span->iso8601 (zoned-date-time-until start end (rounding [largest hour]))))
    (check-equal? "PT23H" (span->iso8601 (zoned-date-time-until start end)))
    (check-equal? "P1DT1H" (span->iso8601 (zoned-date-time-until start (in-new-york "2026-03-09T01:00") (rounding [largest day])))))
  (check-equal? "P1DT1H"
    (span->iso8601 (zoned-date-time-until (in-new-york "2026-10-31T01:30") (resolve "2026-11-01T01:30" (disambiguation later))
                     (rounding [largest day]))))
  (check-raises assertion-violation?
    (zoned-date-time-until (in-new-york "2026-01-01T00:00")
      (instant->zoned-date-time (make-instant 1800000000 0) (time-zone "UTC")) (rounding [largest day])))
  (check-equal? "PT10H"
    (span->iso8601 (zoned-date-time-until (in-new-york "2026-01-01T00:00")
                     (zoned-date-time-with-time-zone (in-new-york "2026-01-01T10:00") (time-zone "UTC"))))))

(test "days of 23 and 25 hours"
  (check-equal? 23 (zoned-date-time-hours-in-day (in-new-york "2026-03-08T12:00")))
  (check-equal? 25 (zoned-date-time-hours-in-day (in-new-york "2026-11-01T12:00")))
  (check-equal? 24 (zoned-date-time-hours-in-day (in-new-york "2026-07-01T12:00")))
  (check-equal? "2026-03-08T00:00:00-05:00[America/New_York]" (text (zoned-date-time-start-of-day (in-new-york "2026-03-08T12:00")))))

(test "rounding a zoned date-time to the day uses that day's length"
  (check-equal? "2026-03-08T00:00:00-05:00[America/New_York]"
    (text (zoned-date-time-round (in-new-york "2026-03-08T12:00") (rounding [smallest day]))))
  (check-equal? "2026-03-09T00:00:00-04:00[America/New_York]"
    (text (zoned-date-time-round (in-new-york "2026-03-08T12:31") (rounding [smallest day]))))
  (check-equal? "2026-11-01T02:00:00-05:00[America/New_York]"
    (text (zoned-date-time-round (resolve "2026-11-01T01:40" (disambiguation earlier)) (rounding [smallest hour]))))
  (check-equal? "2026-11-01T02:00:00-05:00[America/New_York]"
    (text (zoned-date-time-round (resolve "2026-11-01T01:40" (disambiguation later)) (rounding [smallest hour])))))

(test "spans relative to a zoned date-time count its days"
  (let ([noon (in-new-york "2026-03-07T12:00")])
    (check-equal? "P2D" (span->iso8601 (span-round (span [hours 47]) (rounding [smallest day]) noon))))
  (check-equal? 25/24 (span-total (span [hours 24]) (time-unit day) (in-new-york "2026-03-08T00:00"))))

(test "a midnight in a gap starts the day at the transition"
  (let* ([santiago (posix-time-zone "<-04>4<-03>,M9.1.6/24,M4.1.6/24")]
         [z (plain-date->zoned-date-time (make-plain-date 2026 9 6) santiago)])
    (check-equal? "2026-09-06T01:00:00-03:00" (zoned-date-time->rfc3339 z))
    (check-equal? 23 (zoned-date-time-hours-in-day z))))

(for-each (lambda (name) (delete-file (string-append zone-directory "/" name))) '("America/New_York" "Africa/Monrovia"))
(delete-directory (string-append zone-directory "/America"))
(delete-directory (string-append zone-directory "/Africa"))
(delete-directory zone-directory)

(test "a day the zone skips leaves an empty window, refused as &datetime"
  (let ([apia (instant->zoned-date-time (rfc3339->instant "2011-12-31T22:00:00Z") (zone "Pacific/Apia"))])
    (check-equal? "2012-01-01T12:00:00+14:00[Pacific/Apia]" (text apia))
    (check-raises datetime-error? (span-total (span [hours -30]) (time-unit day) apia))
    (check-raises datetime-error? (span-round (span [hours -30]) (rounding [smallest day]) apia)))
  (let* ([kiritimati (zone "Pacific/Kiritimati")]
         [after (instant->zoned-date-time (rfc3339->instant "1994-12-31T22:00:00Z") kiritimati)]
         [before (instant->zoned-date-time (rfc3339->instant "1994-12-31T12:00:00Z") kiritimati)])
    (check-equal? "1995-01-01T12:00:00+14:00[Pacific/Kiritimati]" (text after))
    (check-raises datetime-error? (zoned-date-time-until after before (rounding [largest week] [smallest day])))
    (check-raises datetime-error? (zoned-date-time-until after before (rounding [largest year] [smallest day])))))
