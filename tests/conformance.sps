;;; tests/tz: tz release 2026f (https://github.com/eggert/tz, a6cb1a1cebcc96269a02b25323c1a9424e3349a8),
;;; built by its own zic and zdump; make tz-data rebuilds them.

(import (chezscheme) (datetime) (only (datetime civil) civil-from-days days-from-civil) (datetime tzif)
        (only (datetime values) zone-possible-offsets))

(define-record-type results
  (fields name (mutable passed) (mutable failures) (mutable skipped)))

(define (new-results name) (make-results name 0 '() '()))

(define (pass! r) (results-passed-set! r (+ (results-passed r) 1)))

(define (fail! r . description)
  (when (< (length (results-failures r)) 50)
    (results-failures-set! r (cons description (results-failures r))))
  (results-passed-set! r (results-passed r))
  (set! failure-count (+ failure-count 1)))

(define failure-count 0)

(define (skip! r reason id)
  (results-skipped-set! r (cons (cons reason id) (results-skipped r))))

(define (check! r ok? . description)
  (if ok? (pass! r) (apply fail! r description)))

;; Every day in range, against a count that steps one day at a time.
(define (run-days)
  (let ([r (new-results "day conversions, every day from -271821-04-19 to +275760-09-13")])
    (let loop ([days -100000001] [y -271821] [m 4] [d 19])
      (when (<= days 100000000)
        (let-values ([(cy cm cd) (civil-from-days days)])
          (if (and (fx= cy y) (fx= cm m) (fx= cd d) (fx= (days-from-civil y m d) days))
              (pass! r)
              (fail! r days (list y m d) (list cy cm cd) (days-from-civil y m d))))
        (if (fx< d (days-in-month y m))
            (loop (fx+ days 1) y m (fx+ d 1))
            (if (fx= m 12)
                (loop (fx+ days 1) (fx+ y 1) 1 1)
                (loop (fx+ days 1) y (fx+ m 1) 1)))))
    r))

(define (read-zones path)
  (let ([bv (call-with-port (open-file-input-port path) get-bytevector-all)]
        [zones (make-hashtable string-hash string=?)])
    (let loop ([i 0])
      (if (= i (bytevector-length bv))
          zones
          (let* ([end (let find ([j i]) (if (= (bytevector-u8-ref bv j) 0) j (find (+ j 1))))]
                 [name (utf8->string (let ([b (make-bytevector (- end i))]) (bytevector-copy! bv i b 0 (- end i)) b))]
                 [n (bytevector-u32-ref bv (+ end 1) (endianness big))])
            (if (= n #xFFFFFFFF)
                (let ([tend (let find ([j (+ end 5)]) (if (= (bytevector-u8-ref bv j) 0) j (find (+ j 1))))])
                  (hashtable-set! zones name
                    (utf8->string (let ([b (make-bytevector (- tend end 5))]) (bytevector-copy! bv (+ end 5) b 0 (- tend end 5)) b)))
                  (loop (+ tend 1)))
                (let ([data (make-bytevector n)])
                  (bytevector-copy! bv (+ end 5) data 0 n)
                  (hashtable-set! zones name data)
                  (loop (+ end 5 n)))))))))

(define (split s c)
  (let loop ([i 0] [start 0] [parts '()])
    (cond
      [(= i (string-length s)) (reverse (cons (substring s start i) parts))]
      [(char=? (string-ref s i) c) (loop (+ i 1) (+ i 1) (cons (substring s start i) parts))]
      [else (loop (+ i 1) start parts)])))

(define (read-zdump path)
  (call-with-input-file path
    (lambda (port)
      (let loop ([zones '()])
        (let ([line (get-line port)])
          (cond
            [(eof-object? line) (reverse zones)]
            [(char=? (string-ref line 0) #\L)
             (let ([parts (split line #\space)]) (loop (cons (list 'link (cadr parts) (caddr parts)) zones)))]
            [else
             (let* ([name (substring line 2 (string-length line))]
                    [types (map (lambda (t) (let ([p (split t #\space)])
                                              (list (string->number (car p)) (cadr p) (string=? (caddr p) "1"))))
                                (let ([parts (split (get-line port) #\|)])
                                  (map (lambda (p) (string-trim p)) parts)))]
                    [transitions (map (lambda (e) (let ([p (split e #\:)]) (cons (string->number (car p)) (string->number (cadr p)))))
                                      (split (get-line port) #\space))])
               (loop (cons (list 'zone name types transitions) zones)))]))))))

(define (string-trim s)
  (let* ([n (string-length s)]
         [start (let loop ([i 0]) (if (and (< i n) (char=? (string-ref s i) #\space)) (loop (+ i 1)) i))]
         [end (let loop ([i n]) (if (and (> i start) (char=? (string-ref s (- i 1)) #\space)) (loop (- i 1)) i))])
    (substring s start end)))

(define range-start (* 86400 (days-from-civil 1800 1 1)))

;; Each side of every transition zdump reports: offset, abbreviation and
;; DST flag, through the public procedures where they exist; and the
;; wall-clock times either side of each transition's gap or fold, against
;; every offset of the zone tried in turn.
(define (run-zdump label zones-path)
  (let ([r (new-results (string-append "zones against zdump, " label))]
        [zones (read-zones zones-path)])
    (for-each
      (lambda (entry)
        (case (car entry)
          [(link)
           (check! r (equal? (hashtable-ref zones (cadr entry) #f) (caddr entry)) (cadr entry) "not a link to" (caddr entry))]
          [else
           (let* ([name (cadr entry)]
                  [types (list->vector (caddr entry))]
                  [zone (tzif->time-zone (hashtable-ref zones name #f) name)]
                  [rules (bytevector->zone-rules (hashtable-ref zones name #f))])
             (define (check-at t type)
               (let* ([i (make-instant t 0)] [expected (vector-ref types type)]
                      [offset (time-zone-offset zone i)] [abbreviation (time-zone-abbreviation zone i)]
                      [dst? (zone-rules-type-dst? rules (zone-rules-type-at rules t))])
                 (check! r (and (= offset (car expected)) (string=? abbreviation (cadr expected)) (eq? dst? (caddr expected)))
                   name (instant->rfc3339 i) (list offset abbreviation dst?) 'expected expected)))
             (define (check-wall wall)
               (let ([offsets (vector->list (vector-map car types))])
                 (let-values ([(kind a b) (zone-possible-offsets zone wall)])
                   (let ([valid (sort > (filter (lambda (o) (= (time-zone-offset zone (make-instant (- wall o) 0)) o))
                                          (fold-left (lambda (acc o) (if (memv o acc) acc (cons o acc))) '() offsets)))])
                     (check! r (case kind
                                 [(unique) (equal? valid (list a))]
                                 [(fold) (and (= (length valid) 2) (equal? valid (list a b)))]
                                 [else (and (null? valid)
                                            (= a (time-zone-offset zone (make-instant (- wall 86400) 0)))
                                            (= b (time-zone-offset zone (make-instant (+ wall 86400) 0))))])
                       name 'wall wall (list kind a b) 'valid valid)))))
             (let loop ([transitions (cadddr entry)] [t range-start] [previous #f])
               (unless (null? transitions)
                 (let ([t (+ t (caar transitions))] [type (cdar transitions)])
                   (when previous
                     (check-at (- t 1) previous)
                     (let ([before (car (vector-ref types previous))] [after (car (vector-ref types type))])
                       (for-each check-wall
                         (list (+ t (min before after) -1) (+ t (min before after))
                               (+ t (max before after) -1) (+ t (max before after))))))
                   (check-at t type)
                   (loop (cdr transitions) t type)))))]))
      (read-zdump "tests/tz/zdump.txt"))
    r))

(define (report r)
  (printf "~a: ~a passed, ~a failed, ~a skipped\n" (results-name r) (results-passed r)
    (if (null? (results-failures r)) 0 (length (results-failures r))) (length (results-skipped r)))
  (let ([reasons (fold-left (lambda (acc skip) (if (member (car skip) acc) acc (cons (car skip) acc)))
                   '() (results-skipped r))])
    (for-each
      (lambda (reason)
        (printf "  skipped, ~a: ~a\n" reason
          (length (filter (lambda (skip) (equal? (car skip) reason)) (results-skipped r)))))
      (reverse reasons)))
  (for-each (lambda (failure) (printf "  FAIL~{ ~s~}\n" failure)) (reverse (results-failures r))))

(define all
  (list
    (run-days)
    (run-zdump "fat files" "tests/tz/fat.zones")
    (run-zdump "slim files" "tests/tz/slim.zones")))

(for-each report all)
(printf "~a failures\n" failure-count)
(exit (if (= failure-count 0) 0 1))
