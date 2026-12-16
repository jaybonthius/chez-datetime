;;; RFC 3339's and RFC 9557's examples, Temporal's ISO 8601 grammar, and
;;; cases from jiff 1.1.1's fmt::temporal parser tests and Go 1.26.1's
;;; time format tests.

(import (chezscheme) (test) (datetime))

(define (instant-text s) (let ([i (rfc3339->instant s)]) (and i (instant->rfc3339 i))))

(test "RFC 3339's examples"
  (check-equal? "1985-04-12T23:20:50.52Z" (instant-text "1985-04-12T23:20:50.52Z"))
  (check-equal? "1996-12-20T00:39:57Z" (instant-text "1996-12-19T16:39:57-08:00"))
  (check-equal? "1990-12-31T23:59:59Z" (instant-text "1990-12-31T23:59:60Z"))
  (check-equal? "1990-12-31T23:59:59Z" (instant-text "1990-12-31T15:59:60-08:00"))
  (check-equal? "1937-01-01T11:40:27.87Z" (instant-text "1937-01-01T12:00:27.87+00:20")))

(test "RFC 3339's grammar: four-digit years, T, t or a space, Z, z or an offset"
  (check-equal? "2026-12-12T09:53:50Z" (instant-text "2026-12-12t09:53:50z"))
  (check-equal? "2026-12-12T09:53:50Z" (instant-text "2026-12-12 09:53:50Z"))
  (check-equal? "0000-01-01T00:00:00Z" (instant-text "0000-01-01T00:00:00+00:00"))
  (check-equal? "2026-12-12T09:53:50.123456789Z" (instant-text "2026-12-12T09:53:50.1234567891234Z"))
  (for-each
    (lambda (s) (check-equal? (list s #f) (list s (rfc3339->instant s))))
    '("2026-12-12T09:53:50" "2026-12-12T09:53Z" "2026-12-12T09:53:50+0000" "2026-12-12T09:53:50+24:00"
      "2026-12-12T09:53:50+00:60" "2026-02-29T00:00:00Z" "2026-12-12T24:00:00Z" "2026-12-12T09:53:61Z"
      "2026-12-12T09:53:50.Z" "+02026-12-12T09:53:50Z" "2026-12-12_09:53:50Z" "2026-12-12T09:53:50Z "
      "2006-01-02T15:04:05Z07:00" "2006-01-02T15:04_abc" "2006-01-02T15:04:05_abc" "2006-01-02T15:04:05Z_abc"
      "2010-02-04T21:00:67.012345678-08:00" "0000-01-01T00:00:.0+00:00" "\"" "0000-01-01T00:00:00+00:+0"
      "0000-01-01T00:00:00+-0:00" "")))

(test "writing RFC 3339: as many fraction digits as needed, or as asked"
  (let ([i (rfc3339->instant "2026-12-12T09:53:50.123Z")])
    (check-equal? "2026-12-12T09:53:50.123Z" (instant->rfc3339 i))
    (check-equal? "2026-12-12T09:53:50Z" (instant->rfc3339 i 0))
    (check-equal? "2026-12-12T09:53:50.1Z" (instant->rfc3339 i 1))
    (check-equal? "2026-12-12T09:53:50.123000Z" (instant->rfc3339 i 6))
    (check-raises assertion-violation? (instant->rfc3339 i 10)))
  (check-equal? "2009-02-04T21:00:57.0123456-08:00"
    (zoned-date-time->rfc3339 (rfc9557->zoned-date-time "2009-02-04T21:00:57.0123456-08:00[-08:00]")))
  (check-equal? "1969-12-31T23:59:59.999999999Z" (instant->rfc3339 (make-instant -1 999999999)))
  (check-equal? "9999-12-31T23:59:59Z" (instant->rfc3339 (rfc3339->instant "9999-12-31T23:59:59Z")))
  (check-equal? "0000-01-01T00:00:00Z" (instant->rfc3339 (rfc3339->instant "0000-01-01T00:00:00Z"))))

(test "RFC 3339 has four-digit years; ISO 8601 writes the rest with a sign and six digits"
  (for-each
    (lambda (i) (check-raises assertion-violation? (instant->rfc3339 i)))
    (list (make-instant 8640000000000 0) (make-instant -8640000000000 0) (iso8601->instant "-000001-12-31T23:59:59Z")
          (iso8601->instant "+010000-01-01T00:00Z")))
  (check-raises assertion-violation?
    (zoned-date-time->rfc3339 (instant->zoned-date-time (iso8601->instant "+010000-01-01T00:00Z") (time-zone "+01:00"))))
  (check-raises assertion-violation?
    (zoned-date-time->rfc3339 (instant->zoned-date-time (make-instant -62167219200 0) (time-zone "-01:00"))))
  (check-equal? "+275760-09-13T00:00:00Z" (instant->iso8601 (make-instant 8640000000000 0)))
  (check-equal? "-271821-04-20T00:00:00Z" (instant->iso8601 (make-instant -8640000000000 0)))
  (check-equal? "-000001-01-01T00:00:00.5Z" (instant->iso8601 (iso8601->instant "-000001-01-01T00:00:00.5Z")))
  (check-equal? "-000001-01-01T00:00:00.500Z" (instant->iso8601 (iso8601->instant "-000001-01-01T00:00:00.5Z") 3))
  (for-each
    (lambda (i) (check-equal? i (iso8601->instant (instant->iso8601 i))))
    (list (make-instant 8640000000000 0) (make-instant -8640000000000 0) (make-instant 0 1))))

(define (zoned-text s) (let ([z (rfc9557->zoned-date-time s)]) (and z (zoned-date-time->rfc9557 z))))

(test "RFC 9557's examples"
  (check-raises datetime-error? (rfc9557->zoned-date-time "2022-07-08T00:14:07+01:00[Europe/Paris]"))
  (check-equal? "2022-07-08T01:14:07+02:00[Europe/Paris]"
    (zoned-date-time->rfc9557
      (rfc9557->zoned-date-time "2022-07-08T00:14:07+01:00[Europe/Paris]" (disambiguation compatible) (offset-conflict use))))
  (check-equal? "2022-07-08T02:14:07+02:00[Europe/Paris]" (zoned-text "2022-07-08T00:14:07Z[Europe/Paris]"))
  (check-equal? "2022-07-07T23:14:07Z" (instant->rfc3339 (iso8601->instant "2022-07-08T00:14:07+01:00[knort=blargel]")))
  (check-raises datetime-error? (rfc9557->zoned-date-time "2022-07-08T00:14:07+01:00[!Europe/Paris]"))
  (check-equal? #f (iso8601->instant "2022-07-08T00:14:07Z[!u-ca=chinese][u-ca=japanese]"))
  (check-equal? #f (iso8601->instant "2022-07-08T00:14:07Z[u-ca=chinese][!u-ca=japanese]"))
  (check-equal? #f (iso8601->instant "2022-07-08T00:14:07Z[!knort=blargel]"))
  (check-equal? (iso8601->instant "2022-07-08T00:14:07Z[u-ca=chinese]")
    (iso8601->instant "2022-07-08T00:14:07Z[u-ca=chinese][u-ca=japanese]"))
  (check-raises datetime-error? (rfc9557->zoned-date-time "2022-07-08T00:14:07+00:00[!Europe/London]"))
  (check-raises datetime-error? (rfc9557->zoned-date-time "2022-07-08T00:14:07+00:00[Europe/London]"))
  (check-equal? "2022-07-08T01:14:07+01:00[Europe/London]" (zoned-text "2022-07-08T00:14:07Z[!Europe/London]"))
  (check-equal? "2022-07-08T01:14:07+01:00[Europe/London]" (zoned-text "2022-07-08T00:14:07Z[Europe/London]"))
  (check-equal? "1996-12-19T16:39:57-08:00[America/Los_Angeles]" (zoned-text "1996-12-19T16:39:57-08:00[America/Los_Angeles]"))
  (check-equal? #f (rfc9557->zoned-date-time "1996-12-19T16:39:57-08:00[America/Los_Angeles][u-ca=hebrew]"))
  (check-equal? "1996-12-20T00:39:57Z" (instant->rfc3339 (iso8601->instant "1996-12-19T16:39:57-08:00[America/Los_Angeles][u-ca=hebrew]")))
  (check-equal? "1996-12-20T00:39:57Z" (instant->rfc3339 (iso8601->instant "1996-12-19T16:39:57-08:00[_foo=bar][_baz=bat]"))))

(test "RFC 9557 strings name a zone this system has, or raise"
  (check-raises time-zone-not-found-error? (rfc9557->zoned-date-time "2022-07-08T00:14:07Z[Mars/Olympus_Mons]"))
  (check-equal? #f (rfc9557->zoned-date-time "2022-07-08T00:14:07Z"))
  (check-equal? #f (rfc9557->zoned-date-time "2022-07-08T00:14:07Z[America/New_York][Europe/Paris]"))
  (check-equal? #f (rfc9557->zoned-date-time "2022-07-08T00:14:07Z[u-ca=iso8601][America/New_York]"))
  (check-equal? "2022-07-08T00:00:00-04:00[America/New_York]" (zoned-text "2022-07-08[America/New_York]"))
  (check-equal? "2022-07-08T05:14:07+05:00[+05:00]" (zoned-text "2022-07-08T00:14:07Z[+05:00]"))
  (check-equal? "2022-07-08T05:44:07+05:30[+05:30]" (zoned-text "2022-07-08T00:14:07Z[+0530]")))

(define (date-text s) (let ([d (iso8601->plain-date s)]) (and d (plain-date->iso8601 d))))

(test "ISO 8601 dates: extended and basic, signed six-digit years, week and ordinal dates"
  (for-each
    (lambda (s expected) (check-equal? (list s expected) (list s (date-text s))))
    '("2024-06-01" "20240601" "+002024-06-01" "-000001-12-31" "+275760-09-13" "-271821-04-19" "2024-W01-5"
      "2024W015" "2004-W53-6" "2009-W01-1" "2024-W52-7" "2024-153" "2024153" "2024-366" "2024-06-01T10:00"
      "2024-06-01T10:00+05:00" "2024-06-01[America/New_York]" "2024-06-01[u-ca=iso8601]" "2024-06-01 10:00")
    '("2024-06-01" "2024-06-01" "2024-06-01" "-000001-12-31" "+275760-09-13" "-271821-04-19" "2024-01-05"
      "2024-01-05" "2005-01-01" "2008-12-29" "2024-12-29" "2024-06-01" "2024-06-01" "2024-12-31" "2024-06-01"
      "2024-06-01" "2024-06-01" "2024-06-01" "2024-06-01"))
  (for-each
    (lambda (s) (check-equal? (list s #f) (list s (iso8601->plain-date s))))
    '("" "2024" "2024-06" "202406" "2024-6-1" "2024-06-1" "-000000-01-01" "+275760-09-14" "-271821-04-18"
      "2024-13-01" "2024-02-30" "2023-02-29" "2024-W53-1" "2024-W00-1" "2024-W01-8" "2024-W1-1" "2023-366" "2024-000"
      "2024-06-01Z" "2024-06-01T10:00Z" "2024-06-01T10:00[u-ca=gregory]" "2024-06-01T10:00[!foo=bar]"
      "2024-0601" "202406-01" "2024-06-01T")))

(define (time-text s) (let ([t (iso8601->plain-time s)]) (and t (plain-time->iso8601 t))))

(test "ISO 8601 times, with T where they would read as a date"
  (for-each
    (lambda (s expected) (check-equal? (list s expected) (list s (time-text s))))
    '("10:00" "T10:00" "t10:00:00" "100000" "T1000" "10" "T10" "10:00:00.123456789" "10:00:00,5" "23:59:60"
      "1232" "T0102" "2024-06-01T10:00:00" "10:00:00+05:00" "10:00[America/New_York]" "12:34:56[u-ca=hebrew]")
    '("10:00:00" "10:00:00" "10:00:00" "10:00:00" "10:00:00" "10:00:00" "10:00:00" "10:00:00.123456789"
      "10:00:00.5" "23:59:59" "12:32:00" "01:02:00" "10:00:00" "10:00:00" "10:00:00" "12:34:56"))
  (for-each
    (lambda (s) (check-equal? (list s #f) (list s (iso8601->plain-time s))))
    '("1214" "0102" "010203" "130112" "2021-12" "12-14" "--12-14" "24:00" "10:60" "10:00:00.1234567890"
      "10:00Z" "T00:00:00Z" "000000Z" "2099-12-01T00:00:00Z" "2024-06-01" "10:0" "10:00:" "01:0203" "0102:03")))

(test "a time beside a date beyond the range is read, as Temporal's PlainTime.from reads it"
  (check-equal? "23:24:29.684" (time-text "+340686-02-15T23:24:29.684"))
  (check-equal? "12:00:00" (time-text "-999999-12-31T12:00"))
  (check-equal? #f (time-text "+340686-02-30T23:24:29.684")))

(define (date-time-text s) (let ([d (iso8601->plain-date-time s)]) (and d (plain-date-time->iso8601 d))))

(test "ISO 8601 date-times"
  (check-equal? "2024-06-01T00:00:00" (date-time-text "2024-06-01"))
  (check-equal? "2024-06-01T10:20:30.5" (date-time-text "20240601T102030.5"))
  (check-equal? "-271821-04-19T00:00:00.000000001" (date-time-text "-271821-04-19T00:00:00.000000001"))
  (check-equal? #f (date-time-text "-271821-04-19T00:00:00"))
  (check-equal? "+275760-09-13T23:59:59.999999999" (date-time-text "+275760-09-13T23:59:59.999999999"))
  (check-equal? #f (date-time-text "2024-06-01T10:00Z"))
  (check-equal? "2024-06-01T10:00:00" (date-time-text "2024-06-01T10:00-04:00[America/New_York]")))

(test "ISO 8601 instants take any offset Temporal reads, to the nanosecond"
  (check-equal? "2024-06-01T05:00:00Z" (instant->rfc3339 (iso8601->instant "2024-06-01T10:00+05")))
  (check-equal? "2024-06-01T04:30:00Z" (instant->rfc3339 (iso8601->instant "2024-06-01T10:00+0530")))
  (check-equal? "2024-06-01T04:29:59.5Z" (instant->rfc3339 (iso8601->instant "2024-06-01T10:00:00+05:30:00.5")))
  (check-equal? #f (iso8601->instant "2024-06-01T10:00"))
  (check-equal? #f (iso8601->instant "2024-06-01"))
  (check-equal? #f (iso8601->instant "+275760-09-13T00:00:00.000000001Z"))
  (check-equal? "-271821-04-20T00:00:00Z" (instant->iso8601 (iso8601->instant "-271821-04-19T23:00-01:00"))))

(define (span-text s) (let ([d (iso8601->span s)]) (and d (span->iso8601 d))))

(test "ISO 8601 durations as Temporal reads and writes them"
  (for-each
    (lambda (s expected) (check-equal? (list s expected) (list s (span-text s))))
    '("P5d" "-P5d" "+P5d" "P5DT1s" "PT1S" "PT0S" "P0Y" "P1Y1M1W1DT1H1M1S" "P1y1m1w1dT1h1m1s" "PT0.5h"
      "PT0.123456789h" "PT1.123456789h" "PT0.5m" "PT0.123456789m" "PT0.5s" "-PT0.000000001s" "PT1.123456789s"
      "PT1,5S" "PT36H" "P1Y2M3W4DT5H6M7.008009010S")
    '("P5D" "-P5D" "P5D" "P5DT1S" "PT1S" "PT0S" "PT0S" "P1Y1M1W1DT1H1M1S" "P1Y1M1W1DT1H1M1S" "PT30M"
      "PT7M24.4444404S" "PT1H7M24.4444404S" "PT30S" "PT7.40740734S" "PT0.5S" "-PT0.000000001S" "PT1.123456789S"
      "PT1.5S" "PT36H" "P1Y2M3W4DT5H6M7.00800901S"))
  (check-equal? '(0 0 0 0 0 7 24 444 440 400)
    (let ([s (iso8601->span "PT0.123456789h")])
      (list (span-years s) (span-months s) (span-weeks s) (span-days s) (span-hours s) (span-minutes s)
            (span-seconds s) (span-milliseconds s) (span-microseconds s) (span-nanoseconds s))))
  (for-each
    (lambda (s) (check-equal? (list s #f) (list s (iso8601->span s))))
    '("" "P" "PT" "P1YT" "5D" "P1D2Y" "PT1.5H30M" "PT1H1.5M2S" "P1.5D" "PT0.1234567891S" "P1DT" "-P-1D"
      "P4294967296Y" "PT9007199254740992S" "P1Y1Y" "PT1S1M"))
  (check-equal? "PT9007199254740991.999999999S" (span-text "PT9007199254740991.999999999S"))
  (check-equal? #f (iso8601->span (make-string 100000 #\9))))
