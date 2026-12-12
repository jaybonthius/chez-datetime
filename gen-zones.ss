;;; Writes tests/tz from a tz release: fat.zones and slim.zones hold every
;;; zone zic built, and zdump.txt what that release's zdump -v reports for
;;; each, from 1800 to 2150.
;;;
;;; A .zones file is a sequence of entries: a zone name, a 0 byte, a 4-byte
;;; big-endian length, then that many bytes of TZif data; a length of
;;; #xFFFFFFFF instead marks a link, followed by the target's name and a 0
;;; byte. zdump.txt has, for each zone, a line "Z name" or "L name target",
;;; then for a zone a line of its local time types, each "offset abbreviation
;;; dst" separated by " | ", then a line of transitions, each
;;; "seconds-since-previous:type", the first counted from 1800-01-01 and
;;; naming the type in force there.

(define arguments (command-line-arguments))
(define tree (car arguments))
(define zdump (cadr arguments))
(define out (caddr arguments))

(define (zone-names dir)
  (let walk ([prefix ""])
    (apply append
      (map (lambda (entry)
             (let ([name (if (string=? prefix "") entry (string-append prefix "/" entry))])
               (if (file-directory? (string-append dir "/" name)) (walk name) (list name))))
           (sort string<? (directory-list (if (string=? prefix "") dir (string-append dir "/" prefix))))))))

(define (read-bytes path) (call-with-port (open-file-input-port path) get-bytevector-all))

(define (put-u32 port n)
  (let ([bv (make-bytevector 4)])
    (bytevector-u32-set! bv 0 n (endianness big))
    (put-bytevector port bv)))

;; zic hard-links a zone's other names to one file; the first name with
;; given contents is the zone, and later names are links to it.
(define (pack dir path)
  (let ([seen (make-hashtable equal-hash equal?)] [names (zone-names dir)])
    (call-with-port (open-file-output-port path (file-options no-fail))
      (lambda (port)
        (for-each
          (lambda (name)
            (let ([data (read-bytes (string-append dir "/" name))])
              (put-bytevector port (string->utf8 name))
              (put-u8 port 0)
              (let ([target (hashtable-ref seen data #f)])
                (if target
                    (begin (put-u32 port #xFFFFFFFF) (put-bytevector port (string->utf8 target)) (put-u8 port 0))
                    (begin (hashtable-set! seen data name) (put-u32 port (bytevector-length data)) (put-bytevector port data))))))
          names)))
    (map (lambda (name)
           (let ([target (hashtable-ref seen (read-bytes (string-append dir "/" name)) #f)])
             (cons name (if (string=? target name) #f target))))
         names)))

(define month-names '("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

(define (split s c)
  (let loop ([i 0] [start 0] [parts '()])
    (cond
      [(= i (string-length s)) (reverse (if (= start i) parts (cons (substring s start i) parts)))]
      [(char=? (string-ref s i) c) (loop (+ i 1) (+ i 1) (if (= start i) parts (cons (substring s start i) parts)))]
      [else (loop (+ i 1) start parts)])))

(define (days-from-civil y m d)
  (let* ([y (if (<= m 2) (- y 1) y)]
         [era (div y 400)]
         [yoe (- y (* era 400))]
         [doy (+ (quotient (+ (* 153 (+ m (if (> m 2) -3 9))) 2) 5) (- d 1))]
         [doe (+ (* yoe 365) (quotient yoe 4) (- (quotient yoe 100)) doy)])
    (+ (* era 146097) doe -719468)))

;; "Sun Mar 10 07:00:00 2024 UT" to seconds since 1970.
(define (ut-seconds words)
  (let ([month (let loop ([names month-names] [k 1])
                 (if (string=? (car names) (list-ref words 1)) k (loop (cdr names) (+ k 1))))]
        [clock (map string->number (split (list-ref words 3) #\:))])
    (+ (* 86400 (days-from-civil (string->number (list-ref words 4)) month (string->number (list-ref words 2))))
       (* 3600 (car clock)) (* 60 (cadr clock)) (caddr clock))))

(define range-start (* 86400 (days-from-civil 1800 1 1)))
(define range-end (* 86400 (days-from-civil 2150 1 1)))

;; zdump -v prints each transition as the second before it and the second
;; at it, and lines far outside the range; the type in force at 1800 is the
;; last one before it, and each later change of type is a transition.
(define (zdump-states path)
  (let-values ([(to-stdin from-stdout from-stderr pid)
                (open-process-ports (format "'~a' -v -c 1800,2150 '~a'" zdump path)
                  (buffer-mode block) (native-transcoder))])
    (close-port to-stdin)
    (let loop ([states '()])
      (let ([line (get-line from-stdout)])
        (if (eof-object? line)
            (reverse states)
            (let ([at (let find ([i 0])
                        (cond
                          [(> (+ i 5) (string-length line)) #f]
                          [(string=? (substring line i (+ i 5)) " UT =") i]
                          [else (find (+ i 1))]))]
                  [right (split line #\space)])
              (if (not (and at (> (length right) 3) (string-prefix? "gmtoff=" (list-ref right (- (length right) 1)))))
                  (loop states)
                  (let* ([left (split (substring line 0 at) #\space)]
                         [t (ut-seconds (list-tail left (- (length left) 5)))]
                         [n (length right)]
                         [type (list (substring (list-ref right (- n 1)) 7 (string-length (list-ref right (- n 1))))
                                     (list-ref right (- n 3))
                                     (substring (list-ref right (- n 2)) 6 (string-length (list-ref right (- n 2)))))])
                    (if (>= t range-end) (loop states) (loop (cons (cons t type) states)))))))))))

(define (string-prefix? prefix s)
  (and (>= (string-length s) (string-length prefix)) (string=? prefix (substring s 0 (string-length prefix)))))

(define (zdump-line path)
  (let* ([states (zdump-states path)]
         [initial (let loop ([states states] [last #f])
                    (if (or (null? states) (>= (caar states) range-start)) (cdr last) (loop (cdr states) (car states))))]
         [later (filter (lambda (s) (>= (car s) range-start)) states)]
         [types (list initial)])
    (define (index type)
      (let loop ([ts types] [k 0])
        (cond
          [(null? ts) (set! types (append types (list type))) k]
          [(equal? (car ts) type) k]
          [else (loop (cdr ts) (+ k 1))])))
    (let loop ([states later] [previous-time range-start] [previous-type 0] [entries (list "0:0")])
      (if (null? states)
          (values types (reverse entries))
          (let ([type (index (cdar states))])
            (if (= type previous-type)
                (loop (cdr states) previous-time previous-type entries)
                (loop (cdr states) (caar states) type
                  (cons (format "~a:~a" (- (caar states) previous-time) type) entries))))))))

(define (write-zdump zones dir path)
  (call-with-output-file path
    (lambda (port)
      (for-each
        (lambda (zone)
          (if (cdr zone)
              (fprintf port "L ~a ~a\n" (car zone) (cdr zone))
              (let-values ([(types entries) (zdump-line (string-append dir "/" (car zone)))])
                (fprintf port "Z ~a\n" (car zone))
                (fprintf port "~{~a~^ | ~}\n" (map (lambda (t) (format "~{~a~^ ~}" t)) types))
                (fprintf port "~{~a~^ ~}\n" entries))))
        zones))
    'replace))

(define fat-zones (pack (string-append tree "/fat") (string-append out "/fat.zones")))
(pack (string-append tree "/slim") (string-append out "/slim.zones"))
(write-zdump fat-zones (string-append tree "/fat") (string-append out "/zdump.txt"))
