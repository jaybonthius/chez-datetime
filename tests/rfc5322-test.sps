;;; RFC 5322's Appendix A dates, RFC 9110's three forms, and the cases of
;;; Go 1.26.1's net/mail TestDateParsing and TestDateParsingCFWS and of
;;; jiff 1.1.1's fmt::rfc2822 tests.

(import (chezscheme) (test) (datetime))

(define (read-date s)
  (let ([z (rfc5322->zoned-date-time s)]) (and z (zoned-date-time->rfc9557 z))))

(test "RFC 5322's examples"
  (check-equal? "1997-11-21T09:55:06-06:00[-06:00]" (read-date "Fri, 21 Nov 1997 09:55:06 -0600"))
  (check-equal? "2003-07-01T10:52:37+02:00[+02:00]" (read-date "Tue, 1 Jul 2003 10:52:37 +0200"))
  (check-equal? "1969-02-13T23:32:54-03:30[-03:30]" (read-date "Thu, 13 Feb 1969 23:32:54 -0330"))
  (check-equal? "1997-11-24T14:22:01-08:00[-08:00]" (read-date "Mon, 24 Nov 1997 14:22:01 -0800"))
  (check-equal? "1969-02-13T23:32:00-03:30[-03:30]"
    (read-date "Thu,\r\n      13\r\n        Feb\r\n          1969\r\n      23:32\r\n               -0330 (Newfoundland Time)"))
  (check-equal? "1997-11-21T09:55:06+00:00[UTC]" (read-date "21 Nov 97 09:55:06 GMT")))

(test "obsolete years, zones and folding"
  (check-equal? "2049-01-01T00:00:00+00:00[UTC]" (read-date "1 Jan 49 00:00 UT"))
  (check-equal? "1950-01-01T00:00:00+00:00[UTC]" (read-date "1 Jan 50 00:00 UT"))
  (check-equal? "2000-01-01T00:00:00+00:00[UTC]" (read-date "1 Jan 100 00:00 UT"))
  (for-each
    (lambda (zone offset)
      (check-equal? (list zone offset)
        (list zone (zoned-date-time-offset (rfc5322->zoned-date-time (string-append "Wed, 10 Jan 2024 05:34:45 " zone))))))
    '("EST" "EDT" "CST" "CDT" "mst" "mdt" "pst" "pdt" "UT" "Z" "gmt" "A" "z" "XXX" "ABCDE")
    '(-18000 -14400 -21600 -18000 -25200 -21600 -28800 -25200 0 0 0 0 0 0 0))
  (check-equal? #f (read-date "Wed, 10 Jan 2024 05:34:45 J"))
  (check-equal? #f (read-date "Wed, 10 Jan 2024 05:34:45 ABCDEF"))
  (check-equal? "2024-01-10T05:34:59-05:00[-05:00]" (read-date "10 Jan 2024 05:34:60 -0500"))
  (check-equal? "2024-01-10T05:34:00-05:00[-05:00]" (read-date "10 Jan 2024 05:34 -0500")))

(test "comments nest and quote, and white space folds, between every part"
  (for-each
    (lambda (s) (check-equal? (list s "2024-01-10T05:34:45-05:00[-05:00]") (list s (read-date s))))
    '("Wed, 10 Jan 2024 05:34:45 -0500 (wat)" "Wed, 10 Jan 2024 05:34:45 -0500 (w(a)t)"
      "Wed, 10 Jan 2024 05:34:45 -0500 (w\\(a\\)t)" "Wed, 10 \t   Jan \r\n \n\t 2024       05:34:45    -0500"
      "Wed, 10 Jan 2024 05:34:45 -0500 " "Wed,10 Jan 2024 05:34:45 -0500" "Wed    ,     10 Jan 2024 05:34:45 -0500"
      "Wed    ,10 Jan 2024 05:34:45 -0500" "Wed, 10 Jan 2024 05   :34:  45 -0500" "Wed, 10 Jan 2024 05 :  34 :   45 -0500"
      "(one)Wed(two),(three)10(four)Jan(five)2024(six)05:34:45(seven)-0500(eight)"
      "Wed, 10 jan 2024 05:34:45 -0500")))

(test "dates RFC 5322 refuses"
  (for-each
    (lambda (s) (check-equal? (list s #f) (list s (read-date s))))
    '("Thu, 10 Jan 2024 05:34:45 -0500" "Wed, 29 Feb 2023 05:34:45 -0500" "Mon, 31 Jun 2024 05:34:45 -0500"
      "Tue, 32 Jun 2024 05:34:45 -0500" "Sun, 30 Jun 2024 24:00:00 -0500" "Wed, 10 Jan 2024 05:34MST" "" " " "Wat"
      "Wed" "Wed " "Wed   ," "Wed, " "Wed, 1" "Wed, 10" "Fri 21 Nov 1997 09:55:06 -0600"
      "Fri, 21 Nov 1997 09:55:06 -060" "Fri, 21  1997 09:55:06 -0600"
      "Fri, 21 Nov 1997 09:55:06 -0600 (unclosed" "Fri, 21 Nov 1997 09:55:06 -0600 x"
      "Fri, 21 Nov 1899 09:55:06 -0600" "Fri, 21 Nov 1997 09:55:06 +2400" "Fri, 21 Nov 1997 09:55:06 -0660"
      "Fri, 21 Nov 1997 9:55:06 -0600" "Fri, 21 Nov 1997 09:55:6 -0600" "Fri, 21 Nov 1997 09:55:06"))
  ;; jiff takes any white space; a line break in RFC 5322 must fold, before
  ;; a space or tab.
  (for-each
    (lambda (s) (check-equal? (list s #f) (list s (read-date s))))
    '("Wed, 10 \t   Jan \n\r\n\n 2024       05:34:45    -0500" "Wed, 10 Jan\r 2024 05:34:45 -0500"
      "Wed, 10 Jan\r\n2024 05:34:45 -0500" "Wed, 10 Jan\n\n 2024 05:34:45 -0500")))

(test "Go's dates, where RFC 5322 agrees"
  (check-equal? "1997-11-21T09:55:06-06:00[-06:00]" (read-date "Fri, 21 Nov 1997 09:55:06 -0600 (MDT)"))
  (check-equal? "1997-11-20T09:55:06-06:00[-06:00]" (read-date "Thu, 20 Nov 1997 09:55:06 -0600 (MDT)"))
  (check-equal? "1997-11-20T09:55:06+00:00[UTC]" (read-date "Thu, 20 Nov 1997 09:55:06 GMT (GMT)"))
  (check-equal? "1997-11-21T09:55:06+13:00[+13:00]" (read-date "Fri, 21 Nov 1997 09:55:06 +1300 (TOT)"))
  (check-equal? "1997-11-21T09:55:06-06:00[-06:00]" (read-date "   Fri, 21 Nov 1997 09:55:06 -0600"))
  (check-equal? "1997-11-21T09:55:06-06:00[-06:00]" (read-date "Fri, 21 Nov       1997     09:55:06 -0600"))
  (check-equal? "1997-11-21T09:55:06-06:00[-06:00]" (read-date "Fri, 21 Nov 1997 09:55:06 -0600    \r\n (thisisa(valid)cfws)   \t "))
  (check-equal? "1997-11-21T09:55:06-06:00[-06:00]" (read-date "Fri, 21    Nov 1997    09:55:06 -0600 (MDT and non-US-ASCII signs \xe9;\xe8;\xe7; )"))
  (check-equal? "2020-05-26T14:04:40+00:00[UTC]" (read-date "Tue, 26 May 2020 14:04:40 UT"))
  ;; Go refuses a month in capitals and an empty comment, and reads a
  ;; year split by a line break; RFC 5234 makes names case-insensitive, a
  ;; comment may be empty, and a break is not allowed inside a number.
  (check-equal? "1997-10-21T09:55:06-06:00[-06:00]" (read-date "Tue, 21 OCT 1997 09:55:06 CST"))
  (check-equal? "1997-11-21T09:55:06-06:00[-06:00]" (read-date "Fri, 21 Nov () 1997 09:55:06 -0600"))
  (check-equal? #f (read-date "Fri, 21 Nov 199\r\n7  09:55:06 -0600")))

(test "writing RFC 5322 dates"
  (check-equal? "Fri, 21 Nov 1997 09:55:06 -0600"
    (zoned-date-time->rfc5322 (rfc5322->zoned-date-time "Fri, 21 Nov 1997 09:55:06 -0600")))
  (check-equal? "Tue, 01 Jul 2003 10:52:37 +0200"
    (zoned-date-time->rfc5322 (rfc5322->zoned-date-time "Tue, 1 Jul 2003 10:52:37 +0200")))
  (check-equal? "Thu, 01 Jan 1970 00:00:00 +0000"
    (zoned-date-time->rfc5322 (instant->zoned-date-time (make-instant 0 0) (time-zone "UTC"))))
  (check-equal? "Mon, 31 Dec 275759 23:59:59 +0000"
    (zoned-date-time->rfc5322 (instant->zoned-date-time (iso8601->instant "+275759-12-31T23:59:59Z") (time-zone "UTC"))))
  (check-raises assertion-violation?
    (zoned-date-time->rfc5322 (instant->zoned-date-time (rfc3339->instant "1899-12-31T23:59:59Z") (time-zone "UTC"))))
  (check-raises assertion-violation?
    (zoned-date-time->rfc5322 (instant->zoned-date-time (make-instant 0 0) (fixed-time-zone 30)))))

(test "HTTP dates: RFC 9110's three forms, case-sensitive"
  (check-equal? "1994-11-06T08:49:37Z" (instant->rfc3339 (http-date->instant "Sun, 06 Nov 1994 08:49:37 GMT")))
  (check-equal? "1994-11-06T08:49:37Z" (instant->rfc3339 (http-date->instant "Sunday, 06-Nov-94 08:49:37 GMT")))
  (check-equal? "1994-11-06T08:49:37Z" (instant->rfc3339 (http-date->instant "Sun Nov  6 08:49:37 1994")))
  (check-equal? "1994-11-06T08:49:37Z" (instant->rfc3339 (http-date->instant "Sun Nov 06 08:49:37 1994")))
  (check-equal? "Sun, 06 Nov 1994 08:49:37 GMT" (instant->http-date (http-date->instant "Sun Nov  6 08:49:37 1994")))
  (for-each
    (lambda (s) (check-equal? (list s #f) (list s (http-date->instant s))))
    '("sun, 06 Nov 1994 08:49:37 GMT" "Sun, 06 nov 1994 08:49:37 GMT" "Sun, 06 Nov 1994 08:49:37 gmt"
      "Sun, 6 Nov 1994 08:49:37 GMT" "Sun, 06 Nov 1994 08:49:37 +0000" "Sun, 31 Nov 1994 08:49:37 GMT"
      "Sun, 06 Nov 1994 24:00:00 GMT" "Sun Nov 6 08:49:37 1994" "Sunday, 06-Nov-1994 08:49:37 GMT"
      "Sun, 06 Nov 1994 08:49:37 GMT " "" "Sun, 06 Nov 1994"))
  (check-raises assertion-violation? (instant->http-date (iso8601->instant "+010000-01-01T00:00:00Z"))))
