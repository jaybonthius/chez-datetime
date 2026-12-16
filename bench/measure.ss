(define arguments (command-line-arguments))
(define level (string->number (car arguments)))
(define inputs (cadr arguments))
(define object-root (format "build/bench/o~a" level))

(define (ensure-directory d)
  (unless (or (string=? d "") (file-directory? d))
    (ensure-directory (path-parent d))
    (mkdir d)))

(ensure-directory (string-append object-root "/src"))
(ensure-directory inputs)
(optimize-level level)
(library-directories (list (cons "src" (string-append object-root "/src"))))
(compile-imported-libraries #t)
(compile-file-message #f)

(import (datetime) (datetime civil))

;; A fixed sequence, so each run and each language measures the same
;; inputs.
(define seed 7)
(define (next-random n)
  (set! seed (mod (+ (* seed 6364136223846793005) 1442695040888963407) (expt 2 64)))
  (mod (div seed 65536) n))

(define (utc-seconds year month day)
  (* 86400 (days-from-civil year month day)))

(define input-count 100000)

(define days
  (let ([low (days-from-civil 1 1 1)] [high (days-from-civil 9999 12 31)] [v (make-fxvector input-count)])
    (do ([i 0 (fx+ i 1)]) ((fx= i input-count) v)
      (fxvector-set! v i (+ low (next-random (+ 1 (- high low))))))))

(define-values (years months month-days)
  (let ([y (make-fxvector input-count)] [m (make-fxvector input-count)] [d (make-fxvector input-count)])
    (do ([i 0 (fx+ i 1)]) ((fx= i input-count) (values y m d))
      (let-values ([(year month day) (civil-from-days (fxvector-ref days i))])
        (fxvector-set! y i year)
        (fxvector-set! m i month)
        (fxvector-set! d i day)))))

(define (instant-range first-year last-year)
  (let ([low (utc-seconds first-year 1 1)] [high (utc-seconds last-year 1 1)] [v (make-fxvector input-count)])
    (do ([i 0 (fx+ i 1)]) ((fx= i input-count) v)
      (fxvector-set! v i (+ low (next-random (+ 1 (- high low))))))))

(define past (instant-range 1900 2037))
(define recent (instant-range 2020 2030))
(define future (instant-range 2040 2100))

(define (pad n width) (let ([s (number->string n)]) (string-append (make-string (max 0 (- width (string-length s))) #\0) s)))

(define rfc3339-texts
  (let ([low (utc-seconds 1970 1 1)] [high (utc-seconds 2100 1 1)] [v (make-vector 10000)])
    (do ([i 0 (fx+ i 1)]) ((fx= i 10000) v)
      (let* ([t (+ low (next-random (- high low)))]
             [offset (if (fx= (fxmod i 4) 0) 0 (* 900 (- (next-random 105) 48)))]
             [digits (vector-ref '#(0 3 6 9) (if (fx= (fxmod i 4) 0) (next-random 4) (fxmod i 4)))]
             [ns (if (fx= digits 0) 0 (* (+ (* 10 (next-random (expt 10 (- digits 1)))) 1 (next-random 9)) (expt 10 (- 9 digits))))]
             [instant (make-instant t ns)])
        (vector-set! v i
          (if (fx= offset 0)
              (instant->rfc3339 instant)
              (zoned-date-time->rfc3339 (instant->zoned-date-time instant (fixed-time-zone offset)))))))))

(define (write-lines path write-line count)
  (call-with-output-file path
    (lambda (port) (do ([i 0 (fx+ i 1)]) ((fx= i count)) (write-line port i)))
    'replace))

(define zone-files
  (let ([read-zones
         (lambda (path)
           (let ([bv (call-with-port (open-file-input-port path) get-bytevector-all)])
             (let loop ([i 0])
               (let* ([end (let find ([j i]) (if (fx= (bytevector-u8-ref bv j) 0) j (find (fx+ j 1))))]
                      [name (utf8->string (let ([b (make-bytevector (fx- end i))]) (bytevector-copy! bv i b 0 (fx- end i)) b))]
                      [n (bytevector-u32-ref bv (fx+ end 1) (endianness big))])
                 (cond
                   [(string=? name "America/New_York")
                    (let ([data (make-bytevector n)]) (bytevector-copy! bv (fx+ end 5) data 0 n) data)]
                   [(= n #xFFFFFFFF)
                    (loop (fx+ 1 (let find ([j (fx+ end 5)]) (if (fx= (bytevector-u8-ref bv j) 0) j (find (fx+ j 1))))))]
                   [else (loop (fx+ end (fx+ 5 n)))])))))])
    (list (cons "fat" (read-zones "tests/tz/fat.zones")) (cons "slim" (read-zones "tests/tz/slim.zones")))))

(define (zone-path kind) (string-append inputs "/" kind "-America-New_York"))

(when (= level 2)
  (write-lines (string-append inputs "/days.txt")
    (lambda (port i) (fprintf port "~a ~a ~a ~a\n" (fxvector-ref days i) (fxvector-ref years i) (fxvector-ref months i) (fxvector-ref month-days i)))
    input-count)
  (for-each
    (lambda (name v) (write-lines (string-append inputs "/instants-" name ".txt") (lambda (port i) (fprintf port "~a\n" (fxvector-ref v i))) input-count))
    '("past" "recent" "future") (list past recent future))
  (write-lines (string-append inputs "/rfc3339.txt") (lambda (port i) (fprintf port "~a\n" (vector-ref rfc3339-texts i))) 10000)
  (for-each
    (lambda (kind)
      (call-with-port (open-file-output-port (zone-path kind) (file-options no-fail))
        (lambda (port) (put-bytevector port (cdr (assoc kind zone-files))))))
    '("fat" "slim")))

(define trials 11)

(define (measure name calls-per-round rounds thunk)
  (thunk)
  (let loop ([k 0] [results '()])
    (if (= k trials)
        (let ([sorted (sort < results)])
          (printf "~a\t~,1f\t~,1f\t~,1f\n" name (list-ref sorted (quotient trials 2)) (car sorted) (car (last-pair sorted))))
        (begin
          (collect (collect-maximum-generation))
          (let ([start (current-time 'time-monotonic)])
            (do ([r 0 (+ r 1)]) ((= r rounds)) (thunk))
            (let* ([d (time-difference (current-time 'time-monotonic) start)]
                   [ns (+ (* (time-second d) 1000000000) (time-nanosecond d))])
              (loop (+ k 1) (cons (/ (inexact ns) (* calls-per-round rounds)) results))))))))

(define sink 0)

(define (over-inputs n f)
  (lambda ()
    (let loop ([i 0] [acc 0])
      (if (fx= i n) (set! sink acc) (loop (fx+ i 1) (fxlogxor acc (f i)))))))

(measure "Day count to date" input-count 20
  (over-inputs input-count
    (lambda (i) (let-values ([(y m d) (civil-from-days (fxvector-ref days i))]) (fx+ y (fx+ m d))))))
(measure "Date to day count" input-count 20
  (over-inputs input-count
    (lambda (i) (days-from-civil (fxvector-ref years i) (fxvector-ref months i) (fxvector-ref month-days i)))))

(define day-instants (vector-map (lambda (d) (make-instant (* 86400 d) 0)) (list->vector (fxvector->list days))))
(define utc (time-zone "UTC"))
(measure "Instant to zoned date-time in UTC, year read" input-count 20
  (over-inputs input-count (lambda (i) (zoned-date-time-year (instant->zoned-date-time (vector-ref day-instants i) utc)))))

(define (read-file path) (call-with-port (open-file-input-port path) get-bytevector-all))
(define fat (cdr (assoc "fat" zone-files)))
(measure "TZif read and parse, fat New York" 1 2000 (lambda () (set! sink (tzif->time-zone (read-file (zone-path "fat"))))))
(measure "TZif parse from memory, fat" 1 2000 (lambda () (set! sink (tzif->time-zone fat))))
(measure "TZif read and parse, slim" 1 2000 (lambda () (set! sink (tzif->time-zone (read-file (zone-path "slim"))))))
(measure "Zone by name, cached" 1 200000 (lambda () (set! sink (time-zone "America/New_York"))))

(define new-york (tzif->time-zone fat "America/New_York"))
(define new-york-slim (tzif->time-zone (cdr (assoc "slim" zone-files)) "America/New_York"))

(define (lookup name zone seconds)
  (let ([instants (vector-map (lambda (s) (make-instant s 0)) (list->vector (fxvector->list seconds)))])
    (measure name input-count 20 (over-inputs input-count (lambda (i) (time-zone-offset zone (vector-ref instants i)))))))
(lookup "Offset lookup, fat, 1900-2037" new-york past)
(lookup "Offset lookup, fat, 2020-2030" new-york recent)
(lookup "Offset lookup, fat, 2040-2100 (footer)" new-york future)
(lookup "Offset lookup, slim, 2020-2030 (footer)" new-york-slim recent)

(let ([walls (vector-map (lambda (s) (zoned-date-time->plain-date-time (instant->zoned-date-time (make-instant s 0) new-york)))
               (list->vector (fxvector->list recent)))])
  (measure "Plain date-time to zoned, New York, 2020-2030" input-count 5
    (over-inputs input-count (lambda (i) (zoned-date-time-offset (plain-date-time->zoned-date-time (vector-ref walls i) new-york))))))

(define rfc3339-count (vector-length rfc3339-texts))
(measure "RFC 3339 parse" rfc3339-count 50
  (over-inputs rfc3339-count (lambda (i) (instant-seconds (rfc3339->instant (vector-ref rfc3339-texts i))))))
(define parsed
  (vector-map (lambda (s) (rfc9557->zoned-date-time (string-append s "[" (if (char=? (string-ref s (- (string-length s) 1)) #\Z) "UTC" (substring s (- (string-length s) 6) (string-length s))) "]")
                            'compatible 'use))
    rfc3339-texts))
(printf "round trips that differ\t~a\n"
  (let loop ([i 0] [differ 0])
    (if (= i rfc3339-count)
        differ
        (loop (+ i 1)
          (let ([z (vector-ref parsed i)] [s (vector-ref rfc3339-texts i)])
            (if (string=? s (if (char=? (string-ref s (- (string-length s) 1)) #\Z)
                                (instant->rfc3339 (zoned-date-time-instant z))
                                (zoned-date-time->rfc3339 z)))
                differ
                (+ differ 1)))))))
(measure "RFC 3339 format" rfc3339-count 50
  (over-inputs rfc3339-count
    (lambda (i)
      (let ([z (vector-ref parsed i)])
        (string-length (if (fx= (zoned-date-time-offset z) 0)
                           (instant->rfc3339 (zoned-date-time-instant z))
                           (zoned-date-time->rfc3339 z)))))))

(define rfc5322-texts (vector-map zoned-date-time->rfc5322 parsed))
(measure "RFC 5322 parse" rfc3339-count 20
  (over-inputs rfc3339-count (lambda (i) (zoned-date-time-offset (rfc5322->zoned-date-time (vector-ref rfc5322-texts i))))))
(measure "RFC 5322 format" rfc3339-count 20
  (over-inputs rfc3339-count (lambda (i) (string-length (zoned-date-time->rfc5322 (vector-ref parsed i))))))
(measure "Pattern format, %Y-%m-%d %H:%M:%S %z" rfc3339-count 20
  (over-inputs rfc3339-count (lambda (i) (string-length (format-date-time "%Y-%m-%d %H:%M:%S %z" (vector-ref parsed i))))))

(define zoned-pairs
  (let ([v (make-vector 10000)])
    (do ([i 0 (fx+ i 1)]) ((fx= i 10000) v)
      (vector-set! v i
        (cons (instant->zoned-date-time (make-instant (fxvector-ref recent i) 0) new-york)
              (instant->zoned-date-time (make-instant (fxvector-ref recent (fx+ i 10000)) 0) new-york))))))
(define day-rounding (rounding [largest day] [smallest minute]))
(measure "Zoned until, New York, largest day, settings made once" 10000 5
  (over-inputs 10000
    (lambda (i) (span-days (zoned-date-time-until (car (vector-ref zoned-pairs i)) (cdr (vector-ref zoned-pairs i)) day-rounding)))))
(measure "Zoned until, New York, largest day, settings made each call" 10000 5
  (over-inputs 10000
    (lambda (i)
      (span-days (zoned-date-time-until (car (vector-ref zoned-pairs i)) (cdr (vector-ref zoned-pairs i))
                   (rounding [largest day] [smallest minute]))))))
(let ([times (vector-map (lambda (p) (zoned-date-time->plain-date-time (car p))) zoned-pairs)]
      [quarter-hour (rounding [smallest minute] [increment 15])])
  (measure "Plain date-time round to 15 minutes" 10000 20
    (over-inputs 10000 (lambda (i) (plain-date-time-minute (plain-date-time-round (vector-ref times i) quarter-hour))))))
