;;; Cases from jiff 1.1.1's fmt::strtime printer and parser tests, with
;;; GNU date's answers where jiff and GNU differ.

(import (chezscheme) (test) (datetime))

(define (date y m d) (make-plain-date y m d))
(define (clock h m s ns) (make-plain-time h m s ns))
(define (at d h m s ns) (plain-date->plain-date-time d (clock h m s ns)))
(define (offset-zoned seconds) (instant->zoned-date-time (make-instant 0 0) (fixed-time-zone seconds)))
(define new-york-july (plain-date-time->zoned-date-time (at (date 2024 7 14) 22 24 0 0) (time-zone "America/New_York")))

(define-syntax formats
  (syntax-rules ()
    [(_ value (pattern expected) ...)
     (let ([v value])
       (check-equal? (list pattern expected) (list pattern (format-date-time pattern v))) ...)]))

(test "dates: padding, flags and widths"
  (formats (date 2024 7 9)
    ("%D" "07/09/24") ("%-D" "07/09/24") ("%3D" "07/09/24") ("%03D" "07/09/24")
    ("%d" "09") ("%0d" "09") ("%-d" "9") ("%_d" " 9") ("%e" " 9") ("%0e" "09") ("%-e" "9")
    ("%F" "2024-07-09") ("%-F" "2024-07-09") ("%3F" "2024-07-09")
    ("%m" "07") ("%-m" "7") ("%_m" " 7") ("%5d" "00009") ("%_5d" "    9") ("%30d" "00000000000000000009")))

(test "clock times, twelve-hour clocks and AM and PM"
  (for-each
    (lambda (h expected)
      (check-equal? expected
        (map (lambda (p) (format-date-time p (clock h 0 0 0))) '("%H" "%I" "%k" "%l" "%H%P" "%H%p" "%H%#p"))))
    '(9 11 23 0)
    '(("09" "09" " 9" " 9" "09am" "09AM" "09am") ("11" "11" "11" "11" "11am" "11AM" "11am")
      ("23" "11" "23" "11" "23pm" "23PM" "23pm") ("00" "12" " 0" "12" "00am" "00AM" "00am")))
  (formats (clock 23 59 8 0) ("%R" "23:59") ("%T" "23:59:08") ("%M" "59") ("%S" "08") ("%X" "23:59:08")
    ("%r" "11:59:08 PM")))

(test "names in English, in capitals with ^ and with # as GNU's strftime has it"
  (formats (date 2024 7 14)
    ("%B" "July") ("%b" "Jul") ("%h" "Jul") ("%^B" "JULY") ("%#B" "JULY") ("%A" "Sunday") ("%a" "Sun")
    ("%^A" "SUNDAY") ("%#a" "SUN") ("%u" "7") ("%w" "0") ("%q" "3") ("%2q" "03") ("%_2q" " 3"))
  (formats new-york-july ("%Z" "EDT") ("%^Z" "EDT") ("%#Z" "edt"))
  (formats (make-instant 1721010240 0) ("%Z" "UTC") ("%#Z" "utc") ("%F %T %Z %z" "2024-07-15 02:24:00 UTC +0000")))

(test "fractions of a second: %f, %N and the optional %.f"
  (let ([f (lambda (p ns) (format-date-time p (clock 0 0 0 ns)))])
    (for-each
      (lambda (p ns expected) (check-equal? (list p ns expected) (list p ns (f p ns))))
      '("%f" "%f" "%3f" "%3f" "%6f" "%9f" "%255f" "%.f" "%.f" "%3.f" "%.3f" "%.3f" "%.6f" "%.9f" "%.255f" "%3f"
        "%6f" "%.0f" "%.3f" "%N" "%N" "%N" "%3N" "%6N" "%255N")
      '(123000000 0 0 123000000 123000000 123000000 123000000 123000000 0 0 0 123000000 123000000 123000000
        123000000 123456789 123456789 123456789 123456789 123000000 0 123000 0 123000000 123000000)
      '("123" "0" "000" "123" "123000" "123000000" "123000000" ".123" "" "" ".000" ".123" ".123000" ".123000000"
        ".123000000" "123" "123456" "" ".123" "123000000" "000000000" "000123000" "000" "123000" "123000000"))))

(test "offsets: %z, %:z, %::z, %:::z and %Q"
  (for-each
    (lambda (seconds expected)
      (check-equal? (cons seconds expected)
        (cons seconds (map (lambda (p) (format-date-time p (offset-zoned seconds))) '("%z" "%:z" "%::z" "%:::z")))))
    '(0 -14400 19800 19815 18015)
    '(("+0000" "+00:00" "+00:00:00" "+00") ("-0400" "-04:00" "-04:00:00" "-04")
      ("+0530" "+05:30" "+05:30:00" "+05:30") ("+0530" "+05:30" "+05:30:15" "+05:30:15")
      ("+0500" "+05:00" "+05:00:15" "+05:00:15")))
  (formats new-york-july ("%z" "-0400") ("%:z" "-04:00") ("%Q" "America/New_York") ("%:Q" "America/New_York"))
  (formats (zoned-date-time-add new-york-july (span [months 5])) ("%z" "-0500") ("%Z" "EST"))
  (formats (offset-zoned -14400) ("%Q" "-04:00"))
  (formats (instant->zoned-date-time (make-instant 0 0) (time-zone "UTC")) ("%Q" "UTC")))

(test "years, centuries and week years"
  (formats (date 2024 7 14) ("%Y" "2024") ("%C" "20") ("%y" "24") ("%G" "2024"))
  (formats (date 24 7 14) ("%Y" "0024"))
  (formats (date -24 7 14) ("%Y" "-024"))
  (formats (date 1815 7 14) ("%C" "18"))
  (formats (date 915 7 14) ("%C" "09"))
  (formats (date -2024 7 14) ("%C" "-20"))
  (formats (date -915 7 14) ("%C" "-9"))
  (formats (date -2025 1 13)
    ("%06Y" "-02025") ("%08Y" "-0002025") ("%_6Y" " -2025") ("%_8Y" "   -2025") ("%Y" "-2025")
    ("%_Y" "-2025") ("%03Y" "-2025") ("%-6Y" "-2025"))
  (formats (date -25 1 13) ("%06Y" "-00025") ("%_6Y" "   -25") ("%Y" "-025") ("%_Y" " -25"))
  (formats (date 2025 1 13) ("%06Y" "002025") ("%_6Y" "  2025"))
  (formats (date 2001 7 14) ("%y" "01") ("%-y" "1") ("%5y" "00001") ("%-5y" "1") ("%_y" " 1") ("%_5y" "    1"))
  (formats (date 1824 7 14) ("%y" "24") ("%g" "24"))
  (formats (date 2019 12 30) ("%G" "2020") ("%V" "01") ("%g" "20"))
  (formats (date 2025 1 4) ("%U" "00") ("%W" "00") ("%j" "004"))
  (formats (date 2025 1 5) ("%U" "01") ("%W" "00"))
  (formats (date 2025 1 6) ("%W" "01")))

(test "%c, %x, %r and %s"
  (formats (at (date 2024 7 14) 0 0 0 0) ("%c" "Sun Jul 14 00:00:00 2024") ("%x" "07/14/24") ("%^c" "SUN JUL 14 00:00:00 2024"))
  (formats (at (date 2024 7 14) 17 31 59 123456789) ("%r" "05:31:59 PM") ("%X" "17:31:59"))
  (formats (make-instant 0 0) ("%s" "0") ("%3s" "000") ("%_3s" "  0"))
  (formats (rfc9557->zoned-date-time "2025-01-20T13:09-05[America/New_York]") ("%s" "1737396540"))
  (formats (date 2025 1 20) ("abc %F xyz" "abc 2025-01-20 xyz") ("%%" "%") ("%n%t" "\n\t")))

(test "a value without the fields a directive needs, or a bad pattern, raises"
  (for-each
    (lambda (p v) (check-raises assertion-violation? (format-date-time p v)))
    (list "%s" "%H" "%F" "%z" "%Z" "%Q" "%" "%_" "%:" "%5" "%.3d" "%K" "%256d" 42)
    (list (at (date 2025 1 20) 13 9 0 0) (date 2025 1 20) (clock 1 0 0 0) (at (date 2025 1 20) 0 0 0 0)
          (date 2025 1 20) (date 2025 1 20) (date 2025 1 20) (date 2025 1 20) (date 2025 1 20) (date 2025 1 20)
          (date 2025 1 20) (date 2025 1 20) (date 2025 1 20) (date 2025 1 20)))
  (check-raises assertion-violation? (format-date-time "%F" 'today)))

(define (parsed pattern text)
  (let ([v (parse-date-time pattern text)])
    (cond
      [(zoned-date-time? v)
       (string-append (zoned-date-time->rfc3339 v) "[" (time-zone-name (zoned-date-time-time-zone v)) "]")]
      [(instant? v) (instant->iso8601 v)]
      [(plain-date-time? v) (plain-date-time->iso8601 v)]
      [(plain-date? v) (plain-date->iso8601 v)]
      [(plain-time? v) (plain-time->iso8601 v)]
      [else v])))

(define-syntax parses
  (syntax-rules ()
    [(_ (pattern text expected) ...)
     (begin (check-equal? (list pattern text expected) (list pattern text (parsed pattern text))) ...)]))

(test "parsing to a zoned date-time, an instant or a plain value, by the fields given"
  (parses
    ("%h %d, %Y %H:%M:%S %z" "Apr 1, 2022 20:46:15 -0400" "2022-04-01T20:46:15-04:00[-04:00]")
    ("%h %d, %Y %H:%M:%S %Q" "Apr 1, 2022 20:46:15 -0400" "2022-04-01T20:46:15-04:00[-04:00]")
    ("%h %d, %Y %H:%M:%S [%Q]" "Apr 1, 2022 20:46:15 [America/New_York]" "2022-04-01T20:46:15-04:00[America/New_York]")
    ("%h %d, %Y %H:%M:%S %Q" "Apr 1, 2022 20:46:15 America/New_York" "2022-04-01T20:46:15-04:00[America/New_York]")
    ("%h %d, %Y %H:%M:%S %:z %:Q" "Apr 1, 2022 20:46:15 -08:00 -04:00" "2022-04-01T20:46:15-04:00[-04:00]")
    ("%h %d, %Y %H:%M:%S %z" "Apr 1, 2022 20:46:15 -040059" "2022-04-01T20:46:15-04:00:59[-04:00:59]")
    ("%h %d, %Y %H:%M:%S %:z" "Apr 1, 2022 20:46:15 +04:00" "2022-04-01T20:46:15+04:00[+04:00]")
    ("%h %d, %Y %H:%M:%S %:z" "Apr 1, 2022 20:46:15 -04:00:59" "2022-04-01T20:46:15-04:00:59[-04:00:59]")
    ("%s" "0" "1970-01-01T00:00:00Z") ("%s" "-0" "1970-01-01T00:00:00Z") ("%s" "-1" "1969-12-31T23:59:59Z")
    ("%s" "+1" "1970-01-01T00:00:01Z") ("%s" "1737396540" "2025-01-20T18:09:00Z")
    ("%s" "-377705023201" "-009999-01-02T01:59:59Z") ("%s" "253402207200" "9999-12-30T22:00:00Z")
    ("%h %d, %Y %H:%M:%S" "Apr 1, 2022 20:46:15" "2022-04-01T20:46:15")
    ("%h %05d, %Y %H:%M:%S" "Apr 1, 2022 20:46:15" "2022-04-01T20:46:15")))

(test "parsing dates"
  (parses
    ("%m/%d/%y" "1/1/99" "1999-01-01") ("%m/%d/%04y" "1/1/0099" "1999-01-01") ("%D" "1/1/99" "1999-01-01")
    ("%m/%d/%y" "1/1/68" "2068-01-01") ("%m/%d/%y" "1/1/69" "1969-01-01")
    ("%m/%d/%Y" "1/1/0099" "0099-01-01") ("%m/%d/%Y" "12/31/9999" "9999-12-31") ("%m/%d/%Y" "01/01/-9999" "-009999-01-01")
    ("%a %m/%d/%Y" "sun 7/14/2024" "2024-07-14") ("%A %m/%d/%Y" "sUnDaY 7/14/2024" "2024-07-14")
    ("%b %d %Y" "Jul 14 2024" "2024-07-14") ("%B %d, %Y" "July 14, 2024" "2024-07-14")
    ("%A, %B %d, %Y" "Wednesday, dEcEmBeR 25, 2024" "2024-12-25") ("%Y%m%d" "20240730" "2024-07-30")
    ("%Y%m%d" "09990730" "0999-07-30") ("%Y%m%d" "9990111" "9990-11-01") ("%3Y%m%d" "09990111" "0999-01-11")
    ("%5Y%m%d" "09990111" "9990-11-01") ("%5Y%m%d" "009990111" "0999-01-11") ("%6Y-%m-%d" "+275760-09-13" "+275760-09-13")
    ("%C-%m-%d" "20-07-01" "2000-07-01") ("%C-%m-%d" "-20-07-01" "-002000-07-01") ("%C-%m-%d" "9-07-01" "0900-07-01")
    ("%C-%m-%d" "-09-07-01" "-000900-07-01") ("%C-%m-%d" "0-07-01" "0000-07-01") ("%C%y-%m-%d" "1999-07-01" "1999-07-01")
    ("%u %m/%d/%Y" "7 7/14/2024" "2024-07-14") ("%w %m/%d/%Y" "0 7/14/2024" "2024-07-14")
    ("%Y-%U-%u" "2025-00-6" "2025-01-04") ("%Y-%U-%u" "2025-01-7" "2025-01-05") ("%Y-%U-%u" "2025-01-1" "2025-01-06")
    ("%Y-%W-%u" "2025-00-6" "2025-01-04") ("%Y-%W-%u" "2025-00-7" "2025-01-05") ("%Y-%W-%u" "2025-01-1" "2025-01-06")
    ("%Y-%W-%u" "2025-01-2" "2025-01-07") ("%G-W%V-%u" "2020-W01-1" "2019-12-30") ("%Y-%j" "2024-366" "2024-12-31")))

(test "parsing times"
  (parses
    ("%H:%M" "15:48" "15:48:00") ("%H:%M:%S" "15:48:59" "15:48:59") ("%H:%M:%S" "15:48:60" "15:48:59")
    ("%T" "15:48:59" "15:48:59") ("%R" "15:48" "15:48:00") ("%H %p" "5 am" "05:00:00") ("%H%p" "5am" "05:00:00")
    ("%H%p" "11pm" "23:00:00") ("%I%p" "11pm" "23:00:00") ("%I%p" "12am" "00:00:00") ("%H%p" "23pm" "23:00:00")
    ("%H%p" "23am" "11:00:00") ("%H:%M:%S%.f" "15:48:01.1" "15:48:01.1") ("%H:%M:%S%.255f" "15:48:01.1" "15:48:01.1")
    ("%H:%M:%S%255.255f" "15:48:01.1" "15:48:01.1") ("%H:%M:%S%.f" "15:48:01" "15:48:01")
    ("%H:%M:%S%.fa" "15:48:01a" "15:48:01") ("%H:%M:%S%.f" "15:48:01.123456789" "15:48:01.123456789")
    ("%H:%M:%S%.f" "15:48:01.000000001" "15:48:01.000000001") ("%H:%M:%S.%f" "15:48:01.1" "15:48:01.1")
    ("%H:%M:%S.%3f" "15:48:01.123456" "15:48:01.123456") ("%H:%M:%S.%N" "15:48:01.1" "15:48:01.1")
    ("%H" "09" "09:00:00") ("%H" " 9" "09:00:00") ("%k" " 9" "09:00:00") ("%I" " 9" "09:00:00") ("%l" "09" "09:00:00")
    ("%H%M" "1548" "15:48:00") ("%H%M" "15\n48" "15:48:00") ("%H%M" "15\t48" "15:48:00") ("%H%n%M" "1548" "15:48:00")
    ("%H%t%M" "15\n48" "15:48:00") ("%H %M" "15    48" "15:48:00") ("%H %M" "1548" "15:48:00")))

(test "parsing offsets as each %z form writes them"
  (let ([offset-of (lambda (p s) (let ([z (parse-date-time (string-append "%F %T " p) (string-append "2024-07-14 00:00:00 " s))])
                                   (and z (zoned-date-time-offset z))))])
    (for-each
      (lambda (p s expected) (check-equal? (list p s expected) (list p s (offset-of p s))))
      '("%z" "%z" "%z" "%z" "%:z" "%:z" "%::z" "%::z" "%:::z" "%:::z" "%:::z" "%:::z" "%:::z" "%z"
        "%z" "%:z" "%::z" "%:::z" "%z" "%:z" "%::z" "%::z" "%:::z" "%z" "%:z" "%::z" "%:::z")
      '("+0530" "-0530" "+053015" "+050015" "+05:30" "-05:00:15" "+05:30:15" "-05:00:00" "+05" "-00" "+05:30"
        "-05:30:15" "Z" "+2400"
        "+05:30" "+0530" "+0530" "+0530" "+05" "+05" "+05" "+05:30" "+5" "+0530:15" "+05:3015" "+05:3015" "+05:3015")
      '(19800 -19800 19815 18015 19800 -18015 19815 -18000 18000 0 19800 -19815 0 #f
        #f #f #f #f #f #f #f #f #f #f #f #f #f))))

(test "text the pattern does not describe fails"
  (parses
    ("%M" "" #f) ("%M" "a" #f) ("%M%S" "15" #f) ("%M%a" "Sun" #f) ("%y" "999" #f) ("%Y" "-10000" #f) ("%Y" "10000" #f)
    ("%A %m/%d/%y" "Mon 7/14/24" #f) ("%b" "Bad" #f) ("%h" "July" #f) ("%B" "Jul" #f) ("%H" "24" #f) ("%M" "60" #f)
    ("%S" "61" #f) ("%I" "0" #f) ("%I" "13" #f) ("%p" "aa" #f) ("%H:%M:%S%.f" "15:59:01." #f)
    ("%H:%M:%S%.f" "15:59:01.a" #f) ("%H:%M:%S%.f" "15:59:01.1234567891" #f) ("%H:%M:%S.%f" "15:59:01." #f)
    ("%H:%M:%S.%f" "15:59:01" #f) ("%H:%M:%S.%N" "15:59:01.a" #f) ("%Q" "+America/New_York" #f)
    ("%:Q" "+0400" #f) ("%Q" "America/" #f) ("%s" "-8640000000001" #f) ("%s" "9999999999999999999" #f)
    ("%u" "0" #f) ("%w" "7" #f) ("%u" "128" #f) ("%w" "128" #f)
    ("%Y" "2024" #f) ("%m" "7" #f) ("%d" "25" #f) ("%Y-%m" "2024-7" #f) ("%Y-%d" "2024-25" #f) ("%m-%d" "7-25" #f)
    ("%m/%d/%y" "6/31/24" #f) ("%m/%d/%y" "2/29/23" #f) ("%a %m/%d/%y" "Mon 7/14/24" #f)
    ("%A %m/%d/%y" "Monday 7/14/24" #f) ("%Y-%U-%u" "2025-00-2" #f) ("%Y-%W-%u" "2025-00-2" #f)
    ("%a %H:%M" "Mon 10:00" #f) ("%M" "59" #f) ("%S" "59" #f) ("%M:%S" "59:59" #f) ("%H:%S" "15:59" #f)
    ("%Y-%j" "2023-366" #f) ("%G-W%V-%u" "2021-W53-1" #f) ("%20Y-%m-%d" "99999999999999999999-01-01" #f)
    ("%^20C%" "2000000000000000000#0077)()" #f) ("%F %T %z" "2024-07-14 00:00:00 +2400" #f) ("" "" #f) ("x" "y" #f)))

(test "a pattern that cannot parse raises"
  (for-each
    (lambda (p) (check-raises assertion-violation? (parse-date-time p "x")))
    '("%_" "%-" "%0" "%^" "%#" "%_1" "%_23" "%:" "%::" "%:::" "%Z" "%q" "%K" "%.3d" "%256d"))
  (check-raises datetime-error? (parse-date-time "%F %T %z [%Q]" "2024-07-14 00:00:00 +0000 [America/New_York]"))
  (check-raises time-zone-not-found-error? (parse-date-time "%F %T %Q" "2024-07-14 00:00:00 Mars/Olympus_Mons")))

(test "formatting then parsing gives the value back"
  (for-each
    (lambda (p)
      (let ([z (rfc9557->zoned-date-time "2026-03-08T03:30:00.25-04:00[America/New_York]")])
        (check-equal? (list p z) (list p (parse-date-time p (format-date-time p z))))))
    '("%Y-%m-%dT%H:%M:%S%.f%:z[%Q]" "%A, %d %B %Y %I:%M:%S%.f %p %Q" "%G-W%V-%u %T%.f %Q" "%Y-%j %T%.f %z [%Q]"
      "%Y-%U-%u %T%.f %Q" "%C%y-%m-%d %H:%M:%S.%N %Q")))

(define kolkata-1900 (instant->zoned-date-time (make-instant -2208988800 0) (time-zone "Asia/Kolkata")))

(test "widths and flags as GNU date writes them"
  (formats (instant->zoned-date-time (make-instant 0 0) (time-zone "UTC"))
    ("%6b" "   Jan") ("%010a" "0000000Thu") ("%-10a" "Thu") ("%10A" "  Thursday") ("%3p" " AM") ("%^10P" "        am")
    ("%#10Z" "       utc") ("%3n" "  \n") ("%10D" "  01/01/70") ("%010T" "0000:00:00") ("%#c" "Thu Jan  1 00:00:00 1970")
    ("%#10r" "12:00:00 AM") ("%10z" "+000000000") ("%_10z" "        +0") ("%-z" "+0") ("%3z" "+00")
    ("%10:z" "+000000:00") ("%_N" "0        ") ("%-3N" "0") ("%_3N" "0  "))
  (formats kolkata-1900 ("%z" "+0521") ("%:z" "+05:21") ("%::z" "+05:21:10") ("%:::z" "+05:21:10") ("%_z" " +521"))
  (formats (instant->zoned-date-time (make-instant 253402300799 0) (time-zone "Asia/Kolkata"))
    ("%F" "+10000-01-01") ("%^F" "+10000-01-01") ("%#F" "+10000-01-01") ("%10F" "10000-01-01") ("%12F" "010000-01-01")
    ("%_12F" " 10000-01-01"))
  (formats (date 2023 11 14)
    ("%12F" "002023-11-14") ("%_12F" "  2023-11-14") ("%-12F" "2023-11-14") ("%012F" "002023-11-14")
    ("%^12F" "002023-11-14") ("%#12F" "002023-11-14") ("%11F" "02023-11-14") ("%3F" "2023-11-14")))

(test "years before 0 and after 9999 as GNU date writes them"
  (formats (date -2 1 1)
    ("%C" "-0") ("%4C" "-000") ("%_4C" "  -0") ("%-C" "-0") ("%y" "02") ("%g" "02") ("%G" "-002") ("%D" "01/01/02")
    ("%F" "-002-01-01") ("%-F" "-2-01-01") ("%_F" "-2-01-01") ("%0F" "-2-01-01") ("%12F" "-00002-01-01"))
  (formats (date -101 1 1) ("%C" "-1") ("%y" "01") ("%g" "02") ("%G" "-102") ("%-F" "-101-01-01"))
  (formats (date -100 1 1) ("%C" "-1") ("%y" "00") ("%g" "00"))
  (formats (date -10001 1 1) ("%C" "-100") ("%y" "01") ("%g" "02") ("%F" "-10001-01-01"))
  (formats (date 0 1 1) ("%C" "00") ("%y" "00") ("%g" "01") ("%G" "-001") ("%-F" "0-01-01"))
  (formats (date 99 1 1) ("%C" "00") ("%y" "99") ("%F" "0099-01-01") ("%-F" "99-01-01") ("%_F" "99-01-01") ("%0F" "99-01-01"))
  (formats (date 100 1 1) ("%C" "01") ("%g" "99") ("%G" "0099"))
  (formats (date 10001 1 1)
    ("%C" "100") ("%y" "01") ("%F" "+10001-01-01") ("%#F" "+10001-01-01") ("%-F" "10001-01-01") ("%_F" "10001-01-01"))
  (formats (date 101972 1 1) ("%C" "1019") ("%y" "72") ("%g" "71") ("%G" "101971") ("%F" "+101972-01-01"))
  (for-each
    (lambda (d) (check-equal? d (parse-date-time "%C/%y-%m-%d" (format-date-time "%C/%y-%m-%d" d))))
    (list (date -2 1 1) (date -99 12 31) (date -101 7 14) (date -9999 1 1) (date 0 1 1) (date 99 1 1))))
