(import (chezscheme) (datetime) (datetime tzif))

(define arguments (command-line-arguments))
(define zoneinfo (list-ref arguments 0))
(define zdump (list-ref arguments 1))
(define python (list-ref arguments 2))
(define scratch (list-ref arguments 3))

(define (read-bytes path) (call-with-port (open-file-input-port path) get-bytevector-all))

(define (tzif-file? path)
  (and (file-regular? path)
       (let ([head (call-with-port (open-file-input-port path) (lambda (p) (get-bytevector-n p 4)))])
         (equal? head (string->utf8 "TZif")))))

;; right/ counts leap seconds, which this library does not; posix/ repeats
;; the top level.
(define skipped-folders '("right" "posix"))

(define (zone-names)
  (let walk ([prefix ""])
    (apply append
      (map (lambda (entry)
             (let* ([name (if (string=? prefix "") entry (string-append prefix "/" entry))]
                    [path (string-append zoneinfo "/" name)])
               (cond
                 [(and (string=? prefix "") (member entry skipped-folders)) '()]
                 [(file-directory? path) (walk name)]
                 [(tzif-file? path) (list name)]
                 [else '()])))
           (sort string<? (directory-list (if (string=? prefix "") zoneinfo (string-append zoneinfo "/" prefix))))))))

(define (split s c)
  (let loop ([i 0] [start 0] [parts '()])
    (cond
      [(= i (string-length s)) (reverse (if (= start i) parts (cons (substring s start i) parts)))]
      [(char=? (string-ref s i) c) (loop (+ i 1) (+ i 1) (if (= start i) parts (cons (substring s start i) parts)))]
      [else (loop (+ i 1) start parts)])))

(define (string-index s text)
  (let ([n (string-length text)])
    (let loop ([i 0])
      (cond
        [(> (+ i n) (string-length s)) #f]
        [(string=? (substring s i (+ i n)) text) i]
        [else (loop (+ i 1))]))))

(define month-names '("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

(define utc (time-zone "UTC"))

(define (ut-seconds words)
  (let ([month (let loop ([names month-names] [k 1])
                 (if (string=? (car names) (list-ref words 1)) k (loop (cdr names) (+ k 1))))]
        [clock (map string->number (split (list-ref words 3) #\:))])
    (instant-seconds
      (zoned-date-time-instant
        (plain-date-time->zoned-date-time
          (make-plain-date-time (string->number (list-ref words 4)) month (string->number (list-ref words 2))
            (car clock) (cadr clock) (caddr clock))
          utc)))))

(define range-start (ut-seconds '("Wed" "Jan" "1" "00:00:00" "1800")))
(define range-end (ut-seconds '("Thu" "Jan" "1" "00:00:00" "2150")))

;; zdump scans each zone's 350 years, a third of a second on a slow
;; machine, so several run at once, each into a file. The echo holds the
;; shell's output open until zdump has written its file, so the end of that
;; output means the file is complete.
(define zdump-jobs 8)

(define (zdump-file name)
  (string-append scratch "/zdump-" (list->string (map (lambda (c) (if (char=? c #\/) #\_ c)) (string->list name)))))

(define (start-zdump name)
  (let-values ([(to-stdin from-stdout from-stderr pid)
                (open-process-ports
                  (format "'~a' -v -c 1800,2150 '~a/~a' > '~a'; echo" zdump zoneinfo name (zdump-file name))
                  (buffer-mode block) (native-transcoder))])
    (close-port to-stdin)
    (lambda () (get-string-all from-stdout) (close-port from-stdout) (close-port from-stderr))))

(define (run-zdumps names)
  (let loop ([waiting names] [running '()])
    (cond
      [(and (pair? waiting) (< (length running) zdump-jobs))
       (loop (cdr waiting) (append running (list (start-zdump (car waiting)))))]
      [(pair? running) ((car running)) (loop waiting (cdr running))])))

;; Each line of zdump -v that names an offset from 1800 to 2150: (seconds
;; offset abbreviation dst?), in order. Older zdump writes UTC where newer
;; writes UT, and newer adds lines at the ends of its time range.
(define (zdump-lines name)
  (call-with-input-file (zdump-file name)
    (lambda (from-zdump)
      (let loop ([lines '()])
        (let ([line (get-line from-zdump)])
          (if (eof-object? line)
              (reverse lines)
              (let ([at (or (string-index line " UT = ") (string-index line " UTC = "))]
                    [right (split line #\space)])
                (if (not (and at (> (length right) 3) (string-index (list-ref right (- (length right) 1)) "gmtoff=")))
                    (loop lines)
                    (let* ([left (split (substring line 0 at) #\space)]
                           [words (list-tail left (- (length left) 5))]
                           [year (string->number (list-ref words 4))]
                           [t (if (and year (<= 1799 year 2150)) (ut-seconds words) range-end)]
                           [n (length right)]
                           [field (lambda (k skip) (let ([w (list-ref right (- n k))]) (substring w skip (string-length w))))])
                      (if (and (>= t range-start) (< t range-end))
                          (loop (cons (list t (string->number (field 1 7)) (list-ref right (- n 3))
                                            (string=? (field 2 6) "1"))
                                      lines))
                          (loop lines)))))))))))

;; A fixed sequence, so each run checks the same instants.
(define seed 1)
(define (random-instant)
  (set! seed (mod (+ (* seed 6364136223846793005) 1442695040888963407) (expt 2 64)))
  (+ range-start (mod (div seed 65536) (- range-end range-start))))

(define random-per-zone 200)

(define failures 0)
(define (fail! . description)
  (set! failures (+ failures 1))
  (when (<= failures 20) (printf "  FAIL~{ ~s~}\n" description)))

(define (state-at zone t)
  (let ([i (make-instant t 0)])
    (list (time-zone-offset zone i) (time-zone-abbreviation zone i))))

(define (file-facts bv)
  (let* ([u32 (lambda (i) (bytevector-u32-ref bv i (endianness big)))]
         [v1 (+ 44 (* 5 (u32 32)) (* 6 (u32 36)) (u32 40) (* 8 (u32 28)) (u32 24) (u32 20))]
         [count (lambda (k) (u32 (+ v1 20 (* 4 k))))]
         [times (+ v1 44)]
         [n (count 3)]
         [types (+ times (* 9 n))])
    (list (and (> n 0) (bytevector-s64-ref bv times (endianness big)))
          (and (> n 0) (bytevector-s64-ref bv (+ times (* 8 (- n 1))) (endianness big)))
          (let loop ([k 0])
            (cond
              [(= k (count 4)) #f]
              [(= (bytevector-u8-ref bv (+ types (* 6 k) 4)) 0) (bytevector-s32-ref bv (+ types (* 6 k)) (endianness big))]
              [else (loop (+ k 1))])))))

(define names (zone-names))
(define checked-transitions 0)
(define checked-random 0)
(define without-transitions '())
(define python-queries (string-append scratch "/python-queries.txt"))

(run-zdumps names)

(call-with-output-file python-queries
  (lambda (queries)
    (for-each
      (lambda (name)
        (let* ([path (string-append zoneinfo "/" name)]
               [zone (tzif->time-zone (read-bytes path) name)]
               [rules (bytevector->zone-rules (read-bytes path))]
               [lines (zdump-lines name)])
          (for-each
            (lambda (line)
              (let ([t (car line)])
                (set! checked-transitions (+ checked-transitions 1))
                (let ([got (append (state-at zone t) (list (zone-rules-type-dst? rules (zone-rules-type-at rules t))))])
                  (unless (equal? got (cdr line)) (fail! name t 'zdump (cdr line) 'got got)))))
            lines)
          (when (null? lines)
            (set! without-transitions (cons name without-transitions))
            (let ([next (time-zone-next-transition zone (make-instant range-start 0))])
              (when (and next (< (instant-seconds next) range-end))
                (fail! name 'zdump "no transition" 'got (instant-seconds next)))))
          (do ([k 0 (+ k 1)]) ((= k random-per-zone))
            (let ([t (random-instant)])
              (fprintf queries "~a ~a ~a\n" path t (time-zone-offset zone (make-instant t 0)))
              (unless (null? lines)
                (let ([expected (let loop ([lines lines] [state (cdar lines)])
                                  (cond
                                    [(or (null? lines) (> (caar lines) t)) state]
                                    [else (loop (cdr lines) (cdar lines))]))])
                  (set! checked-random (+ checked-random 1))
                  (unless (equal? (state-at zone t) (list (car expected) (cadr expected)))
                    (fail! name t 'zdump expected 'got (state-at zone t)))))))
          (for-each
            (lambda (line) (fprintf queries "~a ~a ~a\n" path (car line) (cadr line)))
            lines)))
      names))
  'replace)

(printf "~a zones in ~a (~a and ~a skipped); ~a without transitions from 1800 to 2150: ~{~a~^, ~}\n"
  (length names) zoneinfo (car skipped-folders) (cadr skipped-folders) (length without-transitions)
  (reverse without-transitions))
(printf "against ~a: ~a instants at transitions, ~a random instants; ~a differ\n"
  zdump checked-transitions checked-random failures)

;; Python's zoneinfo differs from RFC 9636 in two places: before a zone's
;; first transition it uses the first type that is not daylight saving
;; time, where the RFC says type 0; and at the last transition it uses the
;; transition's type, where the RFC says the footer.
(define python-script "
import sys
from datetime import datetime
from zoneinfo import ZoneInfo
zones = {}
for line in sys.stdin:
    path, t, ours = line.split()
    if path not in zones:
        with open(path, 'rb') as f:
            zones[path] = ZoneInfo.from_file(f)
    print(path, t, ours, int(datetime.fromtimestamp(int(t), zones[path]).utcoffset().total_seconds()))
")

(unless (string=? python "")
  (let-values ([(to-stdin from-stdout from-stderr pid)
                (open-process-ports
                  (let ([script (string-append scratch "/compare-offsets.py")])
                    (call-with-output-file script (lambda (port) (put-string port python-script)) 'replace)
                    (format "'~a' -I '~a' < '~a'" python script python-queries))
                  (buffer-mode block) (native-transcoder))])
    (close-port to-stdin)
    (let ([facts (make-hashtable string-hash string=?)] [compared 0] [known '()] [python-failures 0])
      (let loop ()
        (let ([line (get-line from-stdout)])
          (unless (eof-object? line)
            (let* ([words (split line #\space)]
                   [path (car words)]
                   [t (string->number (cadr words))]
                   [ours (string->number (caddr words))]
                   [theirs (string->number (cadddr words))])
              (set! compared (+ compared 1))
              (unless (= ours theirs)
                (let ([f (or (hashtable-ref facts path #f)
                             (let ([f (file-facts (read-bytes path))]) (hashtable-set! facts path f) f))])
                  (cond
                    [(and (car f) (< t (car f)) (eqv? theirs (caddr f)))
                     (set! known (cons (list 'before-first-transition path t ours theirs) known))]
                    [(and (cadr f) (= t (cadr f)))
                     (set! known (cons (list 'at-last-transition path t ours theirs) known))]
                    [else
                     (set! python-failures (+ python-failures 1))
                     (fail! path t 'python theirs 'ours ours)])))
              (loop)))))
      (let ([errors (get-string-all from-stderr)])
        (unless (eof-object? errors) (display errors)))
      (when (= compared 0) (fail! "Python gave no answers"))
      (printf "against ~a's zoneinfo: ~a instants; ~a differ as Python's two known differences, ~a otherwise\n"
        python compared (length known) python-failures)
      (for-each (lambda (k) (printf "  known~{ ~s~}\n" k)) (reverse known)))))

(exit (if (= failures 0) 0 1))
