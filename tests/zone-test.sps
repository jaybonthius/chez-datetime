;;; tests/tz/go: time/testdata of Go 1.26.1 (BSD-3-Clause, tests/tz/go/LICENSE).
;;; tests/tz/jiff: crates/jiff/src/tz/testdata of jiff 1.1.1 at
;;; 3ddb4ce8d5e4d0c7b59a91697b8ef5830dfa9516 (MIT, tests/tz/jiff/LICENSE-MIT).
;;; The two tables are jiff's time_zone_tzif_to_ambiguous_timestamp and
;;; time_zone_tzif_to_datetime tests; the POSIX cases are jiff-core's
;;; tz/posix.rs tests and Go's TestTzset.

(import (chezscheme) (test-scratch) (test) (datetime) (only (datetime values) zone-possible-offsets local-time-zone-from))

(define (read-file path) (call-with-port (open-file-input-port path) get-bytevector-all))

(define jiff-files
  '(("America/New_York" . "america-new-york.tzif") ("Europe/Dublin" . "europe-dublin.tzif")
    ("Australia/Tasmania" . "australia-tasmania.tzif") ("Antarctica/Troll" . "antarctica-troll.tzif")
    ("America/St_Johns" . "america-st-johns.tzif") ("America/Sitka" . "america-sitka.tzif")
    ("Pacific/Honolulu" . "pacific-honolulu.tzif") ("America/Sao_Paulo" . "america-sao-paulo.tzif")
    ("America/Boa_Vista" . "america-boa-vista.tzif") ("Asia/Tokyo" . "asia-tokyo.tzif") ("UTC" . "utc.tzif")))

(define (jiff-zone name)
  (tzif->time-zone (read-file (string-append "tests/tz/jiff/" (cdr (assoc name jiff-files)))) name))

(define utc (time-zone "UTC"))

(define (utc-instant year month day hour minute second)
  (zoned-date-time-instant (plain-date-time->zoned-date-time (make-plain-date-time year month day hour minute second) utc)))

(define (wall-seconds dt) (instant-seconds (zoned-date-time-instant (plain-date-time->zoned-date-time dt utc))))

(define (possible-offsets zone dt)
  (call-with-values (lambda () (zone-possible-offsets zone (wall-seconds dt))) list))

(define jiff-ambiguous-wall-times
  '(("America/New_York"
      (1969 12 31 19 0 0 0 unique -18000 -18000)
      (2024 3 10 1 59 59 999999999 unique -18000 -18000)
      (2024 3 10 2 0 0 0 gap -18000 -14400)
      (2024 3 10 2 59 59 999999999 gap -18000 -14400)
      (2024 3 10 3 0 0 0 unique -14400 -14400)
      (2024 11 3 0 59 59 999999999 unique -14400 -14400)
      (2024 11 3 1 0 0 0 fold -14400 -18000)
      (2024 11 3 1 59 59 999999999 fold -14400 -18000)
      (2024 11 3 2 0 0 0 unique -18000 -18000))
    ("Europe/Dublin"
      (1970 1 1 0 0 0 0 unique 3600 3600)
      (2024 3 31 0 59 59 999999999 unique 0 0)
      (2024 3 31 1 0 0 0 gap 0 3600)
      (2024 3 31 1 59 59 999999999 gap 0 3600)
      (2024 3 31 2 0 0 0 unique 3600 3600)
      (2024 10 27 0 59 59 999999999 unique 3600 3600)
      (2024 10 27 1 0 0 0 fold 3600 0)
      (2024 10 27 1 59 59 999999999 fold 3600 0)
      (2024 10 27 2 0 0 0 unique 0 0))
    ("Australia/Tasmania"
      (1970 1 1 11 0 0 0 unique 39600 39600)
      (2024 4 7 1 59 59 999999999 unique 39600 39600)
      (2024 4 7 2 0 0 0 fold 39600 36000)
      (2024 4 7 2 59 59 999999999 fold 39600 36000)
      (2024 4 7 3 0 0 0 unique 36000 36000)
      (2024 10 6 1 59 59 999999999 unique 36000 36000)
      (2024 10 6 2 0 0 0 gap 36000 39600)
      (2024 10 6 2 59 59 999999999 gap 36000 39600)
      (2024 10 6 3 0 0 0 unique 39600 39600))
    ("Antarctica/Troll"
      (1970 1 1 0 0 0 0 unique 0 0)
      (2024 3 31 0 59 59 999999999 unique 0 0)
      (2024 3 31 1 0 0 0 gap 0 7200)
      (2024 3 31 1 59 59 999999999 gap 0 7200)
      (2024 3 31 2 0 0 0 gap 0 7200)
      (2024 3 31 2 59 59 999999999 gap 0 7200)
      (2024 3 31 3 0 0 0 unique 7200 7200)
      (2024 10 27 0 59 59 999999999 unique 7200 7200)
      (2024 10 27 1 0 0 0 fold 7200 0)
      (2024 10 27 1 59 59 999999999 fold 7200 0)
      (2024 10 27 2 0 0 0 fold 7200 0)
      (2024 10 27 2 59 59 999999999 fold 7200 0)
      (2024 10 27 3 0 0 0 unique 0 0))
    ("America/St_Johns"
      (1969 12 31 20 30 0 0 unique -12600 -12600)
      (2024 3 10 1 59 59 999999999 unique -12600 -12600)
      (2024 3 10 2 0 0 0 gap -12600 -9000)
      (2024 3 10 2 59 59 999999999 gap -12600 -9000)
      (2024 3 10 3 0 0 0 unique -9000 -9000)
      (2024 11 3 0 59 59 999999999 unique -9000 -9000)
      (2024 11 3 1 0 0 0 fold -9000 -12600)
      (2024 11 3 1 59 59 999999999 fold -9000 -12600)
      (2024 11 3 2 0 0 0 unique -12600 -12600))
    ("America/Sitka"
      (1969 12 31 16 0 0 0 unique -28800 -28800)
      (-9999 1 2 16 58 46 0 unique 53927 53927)
      (1867 10 18 15 29 59 0 unique 53927 53927)
      (1867 10 18 15 30 0 0 fold 53927 -32473)
      (1867 10 19 15 29 59 999999999 fold 53927 -32473)
      (1867 10 19 15 30 0 0 unique -32473 -32473))
    ("Pacific/Honolulu"
      (1896 1 13 11 59 59 0 unique -37886 -37886)
      (1896 1 13 12 0 0 0 gap -37886 -37800)
      (1896 1 13 12 1 25 0 gap -37886 -37800)
      (1896 1 13 12 1 26 0 unique -37800 -37800)
      (1933 4 30 1 59 59 0 unique -37800 -37800)
      (1933 4 30 2 0 0 0 gap -37800 -34200)
      (1933 4 30 2 59 59 0 gap -37800 -34200)
      (1933 4 30 3 0 0 0 unique -34200 -34200)
      (1933 5 21 10 59 59 0 unique -34200 -34200)
      (1933 5 21 11 0 0 0 fold -34200 -37800)
      (1933 5 21 11 59 59 0 fold -34200 -37800)
      (1933 5 21 12 0 0 0 unique -37800 -37800)
      (1942 2 9 1 59 59 0 unique -37800 -37800)
      (1942 2 9 2 0 0 0 gap -37800 -34200)
      (1942 2 9 2 59 59 0 gap -37800 -34200)
      (1942 2 9 3 0 0 0 unique -34200 -34200)
      (1945 8 14 13 29 59 0 unique -34200 -34200)
      (1945 8 14 13 30 0 0 unique -34200 -34200)
      (1945 8 14 13 30 1 0 unique -34200 -34200)
      (1945 9 30 0 59 59 0 unique -34200 -34200)
      (1945 9 30 1 0 0 0 fold -34200 -37800)
      (1945 9 30 1 59 59 0 fold -34200 -37800)
      (1945 9 30 2 0 0 0 unique -37800 -37800)
      (1947 6 8 1 59 59 0 unique -37800 -37800)
      (1947 6 8 2 0 0 0 gap -37800 -36000)
      (1947 6 8 2 29 59 0 gap -37800 -36000)
      (1947 6 8 2 30 0 0 unique -36000 -36000))))

(define jiff-instants
  '(("America/New_York"
      (0 0 -18000 "EST" 1969 12 31 19 0 0 0)
      (1710052200 0 -18000 "EST" 2024 3 10 1 30 0 0)
      (1710053999 999999999 -18000 "EST" 2024 3 10 1 59 59 999999999)
      (1710054000 0 -14400 "EDT" 2024 3 10 3 0 0 0)
      (1710055800 0 -14400 "EDT" 2024 3 10 3 30 0 0)
      (1730610000 0 -14400 "EDT" 2024 11 3 1 0 0 0)
      (1730611800 0 -14400 "EDT" 2024 11 3 1 30 0 0)
      (1730613599 999999999 -14400 "EDT" 2024 11 3 1 59 59 999999999)
      (1730613600 0 -18000 "EST" 2024 11 3 1 0 0 0)
      (1730615400 0 -18000 "EST" 2024 11 3 1 30 0 0))
    ("Australia/Tasmania"
      (0 0 39600 "AEDT" 1970 1 1 11 0 0 0)
      (1728142200 0 36000 "AEST" 2024 10 6 1 30 0 0)
      (1728143999 999999999 36000 "AEST" 2024 10 6 1 59 59 999999999)
      (1728144000 0 39600 "AEDT" 2024 10 6 3 0 0 0)
      (1728145800 0 39600 "AEDT" 2024 10 6 3 30 0 0)
      (1712415600 0 39600 "AEDT" 2024 4 7 2 0 0 0)
      (1712417400 0 39600 "AEDT" 2024 4 7 2 30 0 0)
      (1712419199 999999999 39600 "AEDT" 2024 4 7 2 59 59 999999999)
      (1712419200 0 36000 "AEST" 2024 4 7 2 0 0 0)
      (1712421000 0 36000 "AEST" 2024 4 7 2 30 0 0))
    ("Pacific/Honolulu"
      (-2334101315 0 -37886 "LMT" 1896 1 13 11 59 59 0)
      (-2334101314 0 -37800 "HST" 1896 1 13 12 1 26 0)
      (-2334101313 0 -37800 "HST" 1896 1 13 12 1 27 0)
      (-1157283001 0 -37800 "HST" 1933 4 30 1 59 59 0)
      (-1157283000 0 -34200 "HDT" 1933 4 30 3 0 0 0)
      (-1157282999 0 -34200 "HDT" 1933 4 30 3 0 1 0)
      (-1155436201 0 -34200 "HDT" 1933 5 21 11 59 59 0)
      (-1155436200 0 -37800 "HST" 1933 5 21 11 0 0 0)
      (-1155436199 0 -37800 "HST" 1933 5 21 11 0 1 0)
      (-880198201 0 -37800 "HST" 1942 2 9 1 59 59 0)
      (-880198200 0 -34200 "HWT" 1942 2 9 3 0 0 0)
      (-880198199 0 -34200 "HWT" 1942 2 9 3 0 1 0)
      (-769395601 0 -34200 "HWT" 1945 8 14 13 29 59 0)
      (-769395600 0 -34200 "HPT" 1945 8 14 13 30 0 0)
      (-769395599 0 -34200 "HPT" 1945 8 14 13 30 1 0)
      (-765376201 0 -34200 "HPT" 1945 9 30 1 59 59 0)
      (-765376200 0 -37800 "HST" 1945 9 30 1 0 0 0)
      (-765376199 0 -37800 "HST" 1945 9 30 1 0 1 0)
      (-712150201 0 -37800 "HST" 1947 6 8 1 59 59 0)
      (-712150200 0 -36000 "HST" 1947 6 8 2 30 0 0)
      (-712150199 0 -36000 "HST" 1947 6 8 2 30 1 0))
    ("America/Sitka"
      (0 0 -28800 "PST" 1969 12 31 16 0 0 0)
      (-377705023201 0 53927 "LMT" -9999 1 2 16 58 46 0)
      (-3225223728 0 53927 "LMT" 1867 10 19 15 29 59 0)
      (-3225223727 0 -32473 "LMT" 1867 10 18 15 30 0 0)
      (-3225223726 0 -32473 "LMT" 1867 10 18 15 30 1 0))))

(test "wall-clock times resolve to one offset, a gap or a fold, as jiff's table says"
  (for-each
    (lambda (zone-table)
      (let ([zone (jiff-zone (car zone-table))])
        (for-each
          (lambda (row)
            (check-equal? (cons (car zone-table) (list-tail row 7))
              (cons (car zone-table)
                (possible-offsets zone (apply make-plain-date-time (list-head row 7))))))
          (cdr zone-table))))
    jiff-ambiguous-wall-times))

(test "instants take the offset and abbreviation in force, as jiff's table says"
  (for-each
    (lambda (zone-table)
      (let ([zone (jiff-zone (car zone-table))])
        (for-each
          (lambda (row)
            (let ([i (make-instant (car row) (cadr row))])
              (check-equal? (list (car zone-table) (caddr row) (cadddr row) (apply make-plain-date-time (list-tail row 4)))
                (list (car zone-table) (time-zone-offset zone i) (time-zone-abbreviation zone i)
                      (zoned-date-time->plain-date-time (instant->zoned-date-time i zone))))))
          (cdr zone-table))))
    jiff-instants))

(test "slim files take every instant after their last transition from the footer, as Go's tests say"
  (for-each
    (lambda (file name dt abbreviation offset)
      (let* ([zone (tzif->time-zone (read-file (string-append "tests/tz/go/" file)) name)]
             [i (zoned-date-time-instant (plain-date-time->zoned-date-time dt zone))])
        (check-equal? (list name abbreviation offset)
          (list name (time-zone-abbreviation zone i) (time-zone-offset zone i)))))
    '("2020b_Europe_Berlin" "2021a_America_Nuuk" "2021a_Asia_Gaza" "2021a_Europe_Dublin")
    '("Europe/Berlin" "America/Nuuk" "Asia/Gaza" "Europe/Dublin")
    (list (make-plain-date-time 2020 10 29 15 30) (make-plain-date-time 2020 10 29 15 30)
          (make-plain-date-time 2020 10 29 15 30) (make-plain-date-time 2021 4 2 11 12 13))
    '("CET" "-03" "EET" "IST")
    '(3600 -10800 7200 3600)))

;; Go's TestTzset: the abbreviation, offset and the transitions either
;; side of each second. Go ends a period at the end of a year where no
;; transition does; the transitions stand in for those ends.
(test "POSIX rules give Go's periods"
  (for-each
    (lambda (spec second abbreviation offset start end)
      (let ([zone (posix-time-zone spec)] [i (make-instant second 0)])
        (check-equal? abbreviation (time-zone-abbreviation zone i))
        (check-equal? offset (time-zone-offset zone i))
        (check-equal? start (instant-seconds (time-zone-previous-transition zone (make-instant second 1))))
        (check-equal? end (instant-seconds (time-zone-next-transition zone i)))))
    '("PST8PDT,M3.2.0,M11.1.0" "PST8PDT,M3.2.0,M11.1.0" "PST8PDT,M3.2.0,M11.1.0" "PST8PDT,M3.2.0,M11.1.0"
      "PST8PDT,M3.2.0,M11.1.0" "PST8PDT,M3.2.0,M11.1.0" "PST8PDT,M3.2.0,M11.1.0")
    '(2159200800 2152173599 2152173600 2152173601 2172733199 2172733200 2172733201)
    '("PDT" "PST" "PDT" "PDT" "PDT" "PST" "PST")
    '(-25200 -28800 -25200 -25200 -25200 -28800 -28800)
    '(2152173600 2140678800 2152173600 2152173600 2152173600 2172733200 2172733200)
    '(2172733200 2152173600 2172733200 2172733200 2172733200 2183623200 2183623200))
  (let ([kst (posix-time-zone "KST-9")])
    (check-equal? 32400 (time-zone-offset kst (make-instant 1677246697 0)))
    (check-equal? #f (time-zone-next-transition kst (make-instant 1677246697 0)))
    (check-equal? #f (time-zone-previous-transition kst (make-instant 1677246697 0)))))

(test "POSIX TZ strings as RFC 9636 extends them parse, and others do not"
  (for-each
    (lambda (spec) (check (time-zone? (posix-time-zone spec))))
    '("EST5" "EST5EDT,M3.2.0,M11.1.0" "<+0330>-3:30" "<-03>3<-02>,M3.5.0/-2,M10.5.0/-1"
      "IST-1GMT0,M10.5.0,M3.5.0/1" "EST5EDT,0/0,J365/25" "XXX3EDT4,J1/-167:59:59,J365/167:59:59"
      "WART4WARST,J1/-3,J365/20" "STD-15DST-17,J61/0,60/21" "PST8PDT,M3.2.0/2:00:00,M11.1.0/2:00:00"))
  (for-each
    (lambda (spec) (check-raises assertion-violation? (posix-time-zone spec)))
    '("" "X" "EST" "EST5EDT" "EST5EDT," "EST5EDT,M3.2.0" "ES5" "<AB>5" "EST25" "EST5EDT,M13.1.0,M11.1.0"
      "EST5EDT,M3.6.0,M11.1.0" "EST5EDT,M3.2.7,M11.1.0" "EST5EDT,J0,J365" "EST5EDT,366,J365"
      "EST5EDT,M3.2.0/168,M11.1.0" "EST5EDT,M3.2.0,M11.1.0x" "EST5:60" "<EST5" "EST\x3bb;5")))

(define (offset-at zone year month day hour minute second)
  (time-zone-offset zone (utc-instant year month day hour minute second)))

(test "a rule whose transitions cross a year boundary"
  (for-each
    (lambda (spec before after)
      (let* ([zone (posix-time-zone spec)]
             [kind (if (< before after) 'gap 'fold)])
        (for-each
          (lambda (dt expected)
            (check-equal? (cons spec expected) (cons spec (possible-offsets zone dt))))
          (list (make-plain-date-time 2025 12 31 23 29 59 999999999) (make-plain-date-time 2025 12 31 23 30)
                (make-plain-date-time 2025 12 31 23 59 59 999999999) (make-plain-date-time 2026 1 1 0 0)
                (make-plain-date-time 2026 1 1 0 29 59 999999999) (make-plain-date-time 2026 1 1 0 30))
          (list (list 'unique before before) (list kind before after) (list kind before after)
                (list kind before after) (list kind before after) (list 'unique after after)))))
    '("STD0DST,J365/23:30,J60/0" "STD-1DST0,J1/0:30,J60/0" "STD0DST,J60/0,J1/0:30" "STD-1DST0,J60/0,J365/23:30"
      "STD0DST,M3.1.0/0,M1.1.4/0:30" "STD0DST,J1/-0:30,J60/0" "STD0DST,J60/0,J365/24:30")
    '(0 3600 3600 0 3600 0 3600)
    '(3600 0 0 3600 0 3600 0)))

(test "a leap year that reverses a rule's transitions"
  (let ([zone (posix-time-zone "STD-15DST-17,J61/0,60/21")])
    (check-equal? 54000 (offset-at zone 1999 12 31 23 59 59))
    (check-equal? 54000 (offset-at zone 2000 1 1 0 0 0))
    (check-equal? 54000 (offset-at zone 2000 3 1 4 0 0))
    (check-equal? 61200 (offset-at zone 2000 3 1 9 0 0))
    (check-equal? 61200 (offset-at zone 2000 12 31 23 59 59))
    (check-equal? 61200 (offset-at zone 2001 1 1 0 0 0))
    (check-equal? 54000 (offset-at zone 2001 3 2 4 0 0))
    (check-equal? 61200 (offset-at zone -9999 1 3 0 0 0))))

(test "rules near a year boundary that move a transition by days"
  (for-each
    (lambda (spec dt offset)
      (check-equal? (list spec 'unique offset offset) (cons spec (possible-offsets (posix-time-zone spec) dt))))
    '("STD9DST8,0/-2,1/1" "STD19DST17,363/21,1/-48" "STD-2DST-1,M1.1.4/-48,J363/24")
    (list (make-plain-date-time 1994 12 31 23 0) (make-plain-date-time 1999 12 30 22 0) (make-plain-date-time 2025 12 29 23 0))
    '(-28800 -68400 3600)))

(test "rules with daylight saving all year have no transitions"
  (for-each
    (lambda (spec offset abbreviation)
      (let ([zone (posix-time-zone spec)])
        (for-each
          (lambda (year)
            (for-each
              (lambda (dt)
                (let ([i (zoned-date-time-instant (plain-date-time->zoned-date-time dt utc))])
                  (check-equal? (list spec offset abbreviation #f #f)
                    (list spec (time-zone-offset zone i) (time-zone-abbreviation zone i)
                          (time-zone-previous-transition zone i) (time-zone-next-transition zone i)))
                  (check-equal? (list spec 'unique offset offset) (cons spec (possible-offsets zone dt)))))
              (list (make-plain-date-time year 1 1) (make-plain-date-time year 1 1 2 0)
                    (make-plain-date-time year 7 1) (make-plain-date-time year 12 31 23 59 59 999999999))))
          '(-9998 -1 0 1 2024 2030 2087 2088 9998))))
    '("XXX3EDT4,0/0,J365/23" "XXX-2<+01>-1,0/0,J365/23" "WART4WARST,J1/-4,J365/21" "EST5EDT,0/0,J365/25"
      "XXX3EDT4,J1/0,365/23" "XXX3EDT4,J2/-24,J365/23" "XXX3EDT4,J1/-167:59:59,J365/167:59:59")
    '(-14400 3600 -10800 -14400 -14400 -14400 -14400)
    '("EDT" "+01" "WARST" "EDT" "EDT" "EDT" "EDT"))
  (for-each
    (lambda (spec)
      (let ([zone (posix-time-zone spec)] [i (utc-instant 2024 7 1 0 0 0)])
        (check (time-zone-previous-transition zone i))
        (check (time-zone-next-transition zone i))))
    '("XXX3EDT4,0/0,J365/22:59:59" "XXX3EDT4,0/0:00:01,J365/23" "XXX3EDT4,0/0,364/23")))

(test "transitions count only changes of offset"
  (let ([honolulu (jiff-zone "Pacific/Honolulu")])
    (check-equal? (make-instant -765376200 0)
      (time-zone-next-transition honolulu (make-instant -769395601 0)))
    (check-equal? (make-instant -880198200 0)
      (time-zone-previous-transition honolulu (make-instant -765376200 0)))
    (check-equal? #f (time-zone-previous-transition honolulu (make-instant -2334101314 0)))
    (check-equal? (make-instant -2334101314 0)
      (time-zone-previous-transition honolulu (make-instant -2334101314 1))))
  (let ([new-york (jiff-zone "America/New_York")])
    (check-equal? (utc-instant 2087 3 9 7 0 0) (time-zone-next-transition new-york (utc-instant 2087 1 1 0 0 0)))
    (check-equal? (utc-instant 2086 11 3 6 0 0) (time-zone-previous-transition new-york (utc-instant 2087 1 1 0 0 0)))
    (check-equal? (utc-instant 2037 11 1 6 0 0) (time-zone-previous-transition new-york (utc-instant 2038 1 1 0 0 0)))
    (check-equal? (utc-instant 2038 3 14 7 0 0) (time-zone-next-transition new-york (utc-instant 2037 11 1 6 0 0))))
  (check-equal? #f (time-zone-next-transition (time-zone "UTC") (make-instant 0 0)))
  (check-equal? #f (time-zone-next-transition (fixed-time-zone 3600) (make-instant 0 0))))

(test "time zone names: UTC, offsets and the zone directory"
  (check-equal? "UTC" (time-zone-name (time-zone "UTC")))
  (check-equal? "UTC" (time-zone-name (time-zone "utc")))
  (check-equal? "+05:30" (time-zone-name (time-zone "+0530")))
  (check-equal? "-08:00" (time-zone-name (time-zone "-08")))
  (check-equal? 19800 (time-zone-offset (time-zone "+05:30") (make-instant 0 0)))
  (check-equal? "+05:30:15" (time-zone-name (fixed-time-zone 19815)))
  (check-equal? (fixed-time-zone 19800) (time-zone "+05:30"))
  (check-raises time-zone-not-found-error? (time-zone "+24:00"))
  (check-raises time-zone-not-found-error? (time-zone "../etc/passwd"))
  (check-raises time-zone-not-found-error? (time-zone "/etc/localtime"))
  (check-raises time-zone-not-found-error? (time-zone "America/../Europe/Paris"))
  (check-raises time-zone-not-found-error? (time-zone ""))
  (check-raises assertion-violation? (fixed-time-zone 86400))
  (check-raises assertion-violation? (time-zone 'utc)))

(define (with-environment name value thunk)
  (let ([old (getenv name)])
    (dynamic-wind
      (lambda () (if value (putenv name value) (unsetenv name)))
      thunk
      (lambda () (if old (putenv name old) (unsetenv name))))))

(define unsetenv
  (begin
    (load-shared-object #f)
    (let ([c-unsetenv (foreign-procedure "unsetenv" (string) int)])
      (lambda (name) (c-unsetenv name)))))

(define (copy-file from to)
  (call-with-port (open-file-output-port to (file-options no-fail))
    (lambda (port) (put-bytevector port (read-file from)))))

(define scratch
  (let ([dir (fresh-directory "chez-datetime-zone-test")])
    (mkdir (string-append dir "/America"))
    (copy-file "tests/tz/jiff/america-new-york.tzif" (string-append dir "/America/New_York"))
    (copy-file "tests/tz/jiff/asia-tokyo.tzif" (string-append dir "/Tokyo"))
    dir))

(test "TZDIR names the zone directory, and names match it in any case"
  (with-environment "TZDIR" scratch
    (lambda ()
      (let ([zone (time-zone "America/New_York")])
        (check-equal? "America/New_York" (time-zone-name zone))
        (check-equal? -18000 (time-zone-offset zone (make-instant 0 0))))
      (check-equal? "America/New_York" (time-zone-name (time-zone "america/new_york")))
      (check-equal? (time-zone "America/New_York") (time-zone "AMERICA/NEW_YORK"))
      (check-raises time-zone-not-found-error? (time-zone "Europe/Paris"))
      (check-equal? (list scratch "Europe/Paris")
        (guard (c [(time-zone-not-found-error? c)
                   (list (and (string? (condition-message c))
                              (let ([m (condition-message c)])
                                (and (fx>= (string-length m) (string-length scratch))
                                     (let search ([i 0])
                                       (cond
                                         [(> (+ i (string-length scratch)) (string-length m)) #f]
                                         [(string=? (substring m i (+ i (string-length scratch))) scratch) scratch]
                                         [else (search (+ i 1))])))))
                         (time-zone-not-found-name c))])
          (time-zone "Europe/Paris"))))))

(test "a zone file replaced on disk is read again"
  (with-environment "TZDIR" scratch
    (lambda ()
      (check-equal? 32400 (time-zone-offset (time-zone "Tokyo") (make-instant 0 0)))
      (sleep (make-time 'time-duration 100000000 1))
      (copy-file "tests/tz/jiff/america-new-york.tzif" (string-append scratch "/Tokyo.new"))
      (rename-file (string-append scratch "/Tokyo.new") (string-append scratch "/Tokyo"))
      (check-equal? -18000 (time-zone-offset (time-zone "Tokyo") (make-instant 0 0))))))

(test "the local zone follows TZ, then /etc/localtime"
  (with-environment "TZDIR" scratch
    (lambda ()
      (with-environment "TZ" "America/New_York"
        (lambda () (check-equal? "America/New_York" (time-zone-name (local-time-zone)))))
      (with-environment "TZ" ":America/New_York"
        (lambda () (check-equal? "America/New_York" (time-zone-name (local-time-zone)))))
      (with-environment "TZ" (string-append ":" scratch "/America/New_York")
        (lambda () (check-equal? -18000 (time-zone-offset (local-time-zone) (make-instant 0 0)))))
      (with-environment "TZ" (string-append scratch "/America/New_York")
        (lambda () (check-equal? -18000 (time-zone-offset (local-time-zone) (make-instant 0 0)))))
      (with-environment "TZ" ""
        (lambda () (check-equal? (time-zone "UTC") (local-time-zone))))
      (with-environment "TZ" "EST5EDT,M3.2.0,M11.1.0"
        (lambda ()
          (check-equal? "EST5EDT,M3.2.0,M11.1.0" (time-zone-name (local-time-zone)))
          (check-equal? -14400 (time-zone-offset (local-time-zone) (utc-instant 2026 7 1 0 0 0)))))
      (with-environment "TZ" "<+05>-5"
        (lambda () (check-equal? 18000 (time-zone-offset (local-time-zone) (make-instant 0 0)))))
      (with-environment "TZ" "Nowhere/Nothing"
        (lambda () (check-equal? (time-zone "UTC") (local-time-zone))))))
  (with-environment "TZ" #f
    (lambda ()
      (check (time-zone? (local-time-zone)))
      (when (and (file-symbolic-link? "/etc/localtime") (file-exists? "/etc/localtime"))
        (check (string? (time-zone-name (local-time-zone))))))))

(define symlink
  (begin
    (load-shared-object #f)
    (let ([c-symlink (foreign-procedure "symlink" (string string) int)])
      (lambda (target path)
        (unless (zero? (c-symlink target path)) (error 'symlink "failed" target path))))))

;; File times are coarse: a link made in the clock tick of the one it
;; replaces would have the same change time.
(define (next-tick) (sleep (make-time 'time-duration 50000000 0)))

(test "the local zone is kept while TZ keeps its value, and found again when TZ changes"
  (with-environment "TZDIR" scratch
    (lambda ()
      (with-environment "TZ" "America/New_York"
        (lambda ()
          (let ([zone (local-time-zone)])
            (check-equal? "America/New_York" (time-zone-name zone))
            (check (eq? zone (local-time-zone)))
            (putenv "TZ" "Tokyo")
            (check-equal? "Tokyo" (time-zone-name (local-time-zone)))
            (putenv "TZ" "EST5EDT,M3.2.0,M11.1.0")
            (check-equal? "EST5EDT,M3.2.0,M11.1.0" (time-zone-name (local-time-zone)))
            (putenv "TZ" "Europe/Nowhere")
            (check-equal? (time-zone "UTC") (local-time-zone))
            (putenv "TZ" "America/New_York")
            (check-equal? zone (local-time-zone))))))))

(test "with TZ unset, the local time file is checked on every call: a repointed link or a replaced file is read at once"
  (let ([link (string-append scratch "/localtime")]
        [tokyo (string-append scratch "/local-tokyo")]
        [new-york (string-append scratch "/local-new-york")])
    (define (offset) (time-zone-offset (local-time-zone-from link) (make-instant 0 0)))
    (copy-file "tests/tz/jiff/asia-tokyo.tzif" tokyo)
    (copy-file "tests/tz/jiff/america-new-york.tzif" new-york)
    (with-environment "TZ" #f
      (lambda ()
        (check-equal? 0 (offset))
        (symlink tokyo link)
        (check-equal? 32400 (offset))
        (check (eq? (local-time-zone-from link) (local-time-zone-from link)))
        (next-tick)
        (delete-file link)
        (symlink new-york link)
        (check-equal? -18000 (offset))
        (next-tick)
        (copy-file "tests/tz/jiff/asia-tokyo.tzif" (string-append new-york ".new"))
        (rename-file (string-append new-york ".new") new-york)
        (check-equal? 32400 (offset))
        (delete-file link)
        (check-equal? 0 (offset))))
    (delete-file tokyo)
    (delete-file new-york)))

(test "with TZ unset, a local time link into a zone directory gives the zone of that name, and a repointed one the new zone"
  (let* ([dir (string-append scratch "/linked/zoneinfo")] [link (string-append scratch "/linked/localtime")])
    (mkdir (string-append scratch "/linked"))
    (mkdir dir)
    (mkdir (string-append dir "/Asia"))
    (mkdir (string-append dir "/America"))
    (copy-file "tests/tz/jiff/asia-tokyo.tzif" (string-append dir "/Asia/Tokyo"))
    (copy-file "tests/tz/jiff/america-new-york.tzif" (string-append dir "/America/New_York"))
    (with-environment "TZDIR" dir
      (lambda ()
        (with-environment "TZ" #f
          (lambda ()
            (symlink (string-append dir "/Asia/Tokyo") link)
            (check-equal? "Asia/Tokyo" (time-zone-name (local-time-zone-from link)))
            (next-tick)
            (delete-file link)
            (symlink (string-append dir "/America/New_York") link)
            (check-equal? "America/New_York" (time-zone-name (local-time-zone-from link)))))))
    (delete-file link)
    (delete-file (string-append dir "/Asia/Tokyo"))
    (delete-file (string-append dir "/America/New_York"))
    (for-each delete-directory
      (list (string-append dir "/Asia") (string-append dir "/America") dir (string-append scratch "/linked")))))

(test "threads asking for the local zone at once all get it"
  (with-environment "TZDIR" scratch
    (lambda ()
      (with-environment "TZ" "America/New_York"
        (lambda ()
          (let* ([results (make-vector 8 #f)]
                 [threads (map (lambda (i)
                                 (fork-thread
                                   (lambda ()
                                     (vector-set! results i
                                       (let loop ([n 0] [names '()])
                                         (if (fx= n 2000)
                                             names
                                             (loop (fx+ n 1)
                                                   (let ([name (time-zone-name (local-time-zone))])
                                                     (if (member name names) names (cons name names))))))))))
                               (iota 8))])
            (for-each thread-join threads)
            (check-equal? (make-list 8 '("America/New_York")) (vector->list results))))))))

(test "a TZ that names no zone, or a zone file that cannot be read, gives UTC, as glibc and Go do"
  (let ([not-a-zone (string-append scratch "/not-a-zone")])
    (call-with-output-file not-a-zone (lambda (p) (put-string p "not a zone file\n")))
    (for-each
      (lambda (tz)
        (with-environment "TZ" tz
          (lambda () (check-equal? (list tz (time-zone "UTC")) (list tz (local-time-zone))))))
      (list "" ":" "Europe/Nowhere" "Asia/Kolkata " "garbage" (string-append scratch "/no-such-file")
            (string-append ":" scratch "/no-such-file") not-a-zone scratch))
    (delete-file not-a-zone)))

(test "a zone read from data without a name equals only itself"
  (let ([a (tzif->time-zone (read-file "tests/tz/jiff/asia-tokyo.tzif"))]
        [b (tzif->time-zone (read-file "tests/tz/jiff/asia-tokyo.tzif"))])
    (check (equal? a a))
    (check (not (equal? a b)))
    (check-equal? #f (time-zone-name a))
    (check-equal? 32400 (time-zone-offset a (make-instant 0 0)))))

(test "zones with equal names are equal and hash alike"
  (let ([a (jiff-zone "America/New_York")] [b (jiff-zone "America/New_York")])
    (check (equal? a b))
    (check-equal? (equal-hash a) (equal-hash b))
    (check (not (equal? a (jiff-zone "Asia/Tokyo"))))))

(define (spellings name count)
  (let loop ([k 0] [acc '()])
    (if (= k count)
        acc
        (loop (+ k 1)
          (cons (list->string
                  (let bits ([chars (string->list name)] [b k])
                    (if (null? chars)
                        '()
                        (cons (if (odd? b) (char-upcase (car chars)) (char-downcase (car chars)))
                              (bits (cdr chars) (quotient b 2))))))
                acc)))))

(test "every spelling of a name gives the one cached zone, named as the directory spells it"
  (with-environment "TZDIR" scratch
    (lambda ()
      (let ([zone (time-zone "America/New_York")])
        (for-each
          (lambda (name)
            (let ([other (time-zone name)])
              (check-equal? (list name #t) (list name (eq? zone other)))))
          (spellings "America/New_York" 2000))))))

(test "zone names and abbreviations are immutable and not the strings callers gave"
  (with-environment "TZDIR" scratch
    (lambda ()
      (let ([given (string-copy "America/New_York")])
        (let ([zone (time-zone given)])
          (string-set! given 0 #\X)
          (check-equal? "America/New_York" (time-zone-name zone))
          (check-equal? "America/New_York" (time-zone-name (time-zone "America/New_York"))))
        (check (immutable-string? (time-zone-name (time-zone "America/New_York"))))
        (check (immutable-string? (time-zone-abbreviation (time-zone "America/New_York") (make-instant 0 0))))
        (check-equal? "EST" (time-zone-abbreviation (time-zone "America/New_York") (make-instant 0 0))))))
  (check (immutable-string? (time-zone-name (time-zone "UTC"))))
  (check (immutable-string? (time-zone-name (fixed-time-zone 3600))))
  (let* ([given (string-copy "EST5EDT,M3.2.0,M11.1.0")] [zone (posix-time-zone given)])
    (string-set! given 0 #\X)
    (check-equal? "EST5EDT,M3.2.0,M11.1.0" (time-zone-name zone))
    (check (immutable-string? (time-zone-abbreviation zone (make-instant 0 0)))))
  (let* ([given (string-copy "Asia/Tokyo")] [zone (tzif->time-zone (read-file "tests/tz/jiff/asia-tokyo.tzif") given)])
    (string-set! given 0 #\X)
    (check-equal? "Asia/Tokyo" (time-zone-name zone))))

(test "a TZ path into a zoneinfo directory names the zone"
  (let ([dir (string-append scratch "/zoneinfo")])
    (mkdir dir)
    (mkdir (string-append dir "/Asia"))
    (copy-file "tests/tz/jiff/asia-tokyo.tzif" (string-append dir "/Asia/Tokyo"))
    (with-environment "TZ" (string-append dir "/Asia/Tokyo")
      (lambda () (check-equal? "Asia/Tokyo" (time-zone-name (local-time-zone)))))
    (with-environment "TZ" (string-append ":" dir "/Asia/Tokyo")
      (lambda ()
        (check-equal? "Asia/Tokyo" (time-zone-name (local-time-zone)))
        (check-equal? 32400 (time-zone-offset (local-time-zone) (make-instant 0 0)))))
    (with-environment "TZ" (string-append scratch "/Tokyo")
      (lambda () (check-equal? #f (time-zone-name (local-time-zone)))))
    (delete-file (string-append dir "/Asia/Tokyo"))
    (delete-directory (string-append dir "/Asia"))
    (delete-directory dir)))

(test "test scratch folders are fresh even when one of the same name exists"
  (let* ([stamp (time-nanosecond (current-time))]
         [taken (format "/tmp/chez-datetime-zone-test-~a-0" stamp)])
    (mkdir taken)
    (let ([dir (fresh-directory "chez-datetime-zone-test" stamp)])
      (check-equal? (format "/tmp/chez-datetime-zone-test-~a-1" stamp) dir)
      (check (file-directory? dir))
      (delete-directory dir))
    (delete-directory taken)))

(for-each delete-file (list (string-append scratch "/America/New_York") (string-append scratch "/Tokyo")))
(delete-directory (string-append scratch "/America"))
(delete-directory scratch)
