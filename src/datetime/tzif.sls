(library (datetime tzif)
  (export bytevector->zone-rules posix-string->zone-rules
          zone-rules-type-at zone-rules-local
          zone-rules-next-transition zone-rules-previous-transition
          zone-rules-type-offset zone-rules-type-abbreviation zone-rules-type-dst?)
  (import (chezscheme) (datetime civil) (datetime conditions))

  (define-record-type rule-day
    (sealed #t)
    (fields kind month week weekday number))

  ;; Offsets and transition times are in seconds; a transition time is wall
  ;; clock time in the offset in force before it. Interior is whether every
  ;; year's transitions fall more than a week inside that year, in the same
  ;; order.
  (define-record-type posix-rule
    (sealed #t)
    (fields std-type std-offset dst-type dst-offset
            start-day start-time end-day end-time all-year? interior?))

  ;; Entry 0 of times is the least fixnum, so every instant has an entry at
  ;; or before it; its type is time type 0, which RFC 9636 gives to instants
  ;; before the first transition. Walls hold, for each entry, the earliest
  ;; wall-clock time of the gap or fold its transition makes.
  (define-record-type zone-rules
    (sealed #t)
    (fields times walls types type-offsets type-dst type-abbreviations
            rule rule-only? posix-string separate?))

  (define (zone-rules-type-offset z type) (fxvector-ref (zone-rules-type-offsets z) type))
  (define (zone-rules-type-abbreviation z type) (vector-ref (zone-rules-type-abbreviations z) type))
  (define (zone-rules-type-dst? z type) (vector-ref (zone-rules-type-dst z) type))

  (define (entry-offset z i)
    (fxvector-ref (zone-rules-type-offsets z) (fxvector-ref (zone-rules-types z) i)))

  ;; Entry 0 is at or before every t, so the search needs no bounds check.
  (define (last-at-or-before v t)
    (let loop ([lo 0] [hi (fxvector-length v)])
      (if (fx= (fx- hi lo) 1)
          lo
          (let ([mid (fxsrl (fx+ lo hi) 1)])
            (if (fx<= (fxvector-ref v mid) t) (loop mid hi) (loop lo mid))))))

  ;; Transitions in a file reach -2^59, below the years civil-from-days
  ;; handles; no year outside the instants' range matters to a lookup.
  (define earliest-day -100000002)
  (define latest-day 100000001)

  (define (year-of-seconds t)
    (let-values ([(year month day) (civil-from-days (fxmax earliest-day (fxmin latest-day (fxdiv t 86400))))])
      year))

  (define (zone-rules-type-at z t)
    (if (zone-rules-rule-only? z)
        (rule-type-at (zone-rules-rule z) t)
        (let* ([times (zone-rules-times z)]
               [i (last-at-or-before times t)])
          (if (and (zone-rules-rule z) (fx= i (fx- (fxvector-length times) 1)) (fx> i 0))
              (rule-type-at (zone-rules-rule z) t)
              (fxvector-ref (zone-rules-types z) i)))))

  (define (offset-at z t) (zone-rules-type-offset z (zone-rules-type-at z t)))

  ;; Wall-clock seconds to the offsets that give it: (values 'unique offset
  ;; offset), (values 'fold earlier later) with the two offsets that give
  ;; it, or (values 'gap before after) with Temporal's offsets a day before
  ;; and a day after. Where no transition's gap or fold overlaps the next,
  ;; the transition found by wall-clock time decides; otherwise each
  ;; nearby offset is tried.
  (define (zone-rules-local z wall)
    (let* ([times (zone-rules-times z)]
           [n (fxvector-length times)]
           [i (last-at-or-before (zone-rules-walls z) wall)])
      (if (and (zone-rules-separate? z)
               (not (zone-rules-rule-only? z))
               (not (and (zone-rules-rule z) (fx= i (fx- n 1)) (fx> i 0))))
          (let* ([after (entry-offset z i)]
                 [before (if (fx= i 0) after (entry-offset z (fx- i 1)))])
            (cond
              [(fx= before after) (values 'unique after after)]
              [(fx>= wall (fx+ (fxvector-ref times i) (fxmax before after))) (values 'unique after after)]
              [(fx< before after) (values 'gap before after)]
              [else (values 'fold before after)]))
          (let ([valid (list-sort fx>?
                         (filter (lambda (o) (fx= (offset-at z (fx- wall o)) o))
                           (candidate-offsets z i)))])
            (cond
              [(null? valid) (values 'gap (offset-at z (fx- wall 86400)) (offset-at z (fx+ wall 86400)))]
              [(null? (cdr valid)) (values 'unique (car valid) (car valid))]
              [else (values 'fold (car valid) (car (last-pair valid)))])))))

  (define (candidate-offsets z i)
    (let* ([n (fxvector-length (zone-rules-times z))]
           [table (let loop ([j (fxmax 0 (fx- i 2))] [acc '()])
                    (if (or (fx= j n) (fx> j (fx+ i 1))) acc (loop (fx+ j 1) (cons (entry-offset z j) acc))))]
           [rule (zone-rules-rule z)]
           [all (if rule
                    (cons* (posix-rule-std-offset rule)
                           (if (posix-rule-dst-type rule) (posix-rule-dst-offset rule) (posix-rule-std-offset rule))
                           (zone-rules-type-offset z (posix-rule-std-type rule))
                           table)
                    table)])
      (fold-left (lambda (acc o) (if (memv o acc) acc (cons o acc))) '() all)))

  ;; Transitions that keep the offset, as a change of abbreviation alone
  ;; does, are not transitions to a caller.
  (define (zone-rules-next-transition z t)
    (let ([rule (zone-rules-rule z)])
      (if (zone-rules-rule-only? z)
          (rule-next z rule t)
          (let* ([times (zone-rules-times z)] [n (fxvector-length times)])
            (let loop ([j (fx+ (last-at-or-before times t) 1)])
              (cond
                [(fx= j n) (and rule (fx> n 1) (rule-next z rule (fxmax t (fxvector-ref times (fx- n 1)))))]
                [(fx= (entry-offset z j) (entry-offset z (fx- j 1))) (loop (fx+ j 1))]
                [else (fxvector-ref times j)]))))))

  (define (zone-rules-previous-transition z t)
    (let ([rule (zone-rules-rule z)])
      (if (zone-rules-rule-only? z)
          (rule-previous z rule t)
          (let* ([times (zone-rules-times z)]
                 [n (fxvector-length times)]
                 [last (fxvector-ref times (fx- n 1))]
                 [from-rule (and rule (fx> n 1) (fx> t last) (rule-previous z rule t))])
            (if (and from-rule (fx> from-rule last))
                from-rule
                (let loop ([j (last-at-or-before times t)])
                  (cond
                    [(fx= j 0) #f]
                    [(fx= (entry-offset z j) (entry-offset z (fx- j 1))) (loop (fx- j 1))]
                    [else (fxvector-ref times j)])))))))

  (define (rule-day-days day year)
    (case (rule-day-kind day)
      [(month)
       (let* ([month (rule-day-month day)]
              [first (days-from-civil year month 1)]
              [first-weekday (fxmodulo (fx+ first 4) 7)]
              [d (fx+ (fx+ 1 (fxmodulo (fx- (rule-day-weekday day) first-weekday) 7))
                      (fx* 7 (fx- (rule-day-week day) 1)))])
         (fx+ first (fx- (if (fx> d (days-in-month year month)) (fx- d 7) d) 1)))]
      [(julian)
       (let ([n (rule-day-number day)])
         (fx+ (days-from-civil year 1 1)
              (fx- n (if (and (leap-year? year) (fx>= n 60)) 0 1))))]
      [else (fx+ (days-from-civil year 1 1) (rule-day-number day))]))

  (define (rule-start rule year)
    (fx- (fx+ (fx* 86400 (rule-day-days (posix-rule-start-day rule) year)) (posix-rule-start-time rule))
         (posix-rule-std-offset rule)))

  (define (rule-end rule year)
    (fx- (fx+ (fx* 86400 (rule-day-days (posix-rule-end-day rule) year)) (posix-rule-end-time rule))
         (posix-rule-dst-offset rule)))

  (define (rule-year rule year)
    (list (cons (rule-start rule year) (posix-rule-dst-type rule))
          (cons (rule-end rule year) (posix-rule-std-type rule))))

  ;; The transitions of years first to last, sorted; of two at the same
  ;; instant only the later year's counts, as POSIX evaluates a rule within
  ;; its own year.
  (define (rule-window rule first last)
    (if (or (not (posix-rule-dst-type rule)) (posix-rule-all-year? rule))
        '()
        (let ([sorted (list-sort (lambda (a b) (fx< (car a) (car b)))
                        (let loop ([year last] [acc '()])
                          (if (fx< year first) acc (loop (fx- year 1) (append (rule-year rule year) acc)))))])
          (let loop ([ts sorted])
            (cond
              [(null? ts) '()]
              [(and (pair? (cdr ts)) (fx= (caar ts) (caadr ts))) (loop (cdr ts))]
              [else (cons (car ts) (loop (cdr ts)))])))))

  (define (rule-constant-type rule)
    (if (posix-rule-all-year? rule) (posix-rule-dst-type rule) (posix-rule-std-type rule)))

  ;; Rule times reach 167 hours either side of a day, so only near its end
  ;; can a year see the next year's transitions.
  (define year-overlap (fx* 8 86400))

  ;; The type of the latest transition at or before t, the later of two at
  ;; one instant winning, as in rule-window. When a rule's transitions stay
  ;; inside their year, t's year alone decides.
  (define (rule-type-at rule t)
    (cond
      [(or (not (posix-rule-dst-type rule)) (posix-rule-all-year? rule)) (rule-constant-type rule)]
      [(posix-rule-interior? rule)
       (let* ([year (year-of-seconds t)] [start (rule-start rule year)] [end (rule-end rule year)])
         (cond
           [(fx< start end)
            (if (and (fx<= start t) (fx< t end)) (posix-rule-dst-type rule) (posix-rule-std-type rule))]
           [(fx> start end)
            (if (and (fx<= end t) (fx< t start)) (posix-rule-std-type rule) (posix-rule-dst-type rule))]
           [else (rule-type-around rule t)]))]
      [else (rule-type-around rule t)]))

  (define (rule-type-around rule t)
    (let* ([year (year-of-seconds t)]
           [last (if (fx>= t (fx- (fx* 86400 (days-from-civil (fx+ year 1) 1 1)) year-overlap)) (fx+ year 1) year)])
      (let loop ([y (fx- year 1)] [best-time (least-fixnum)] [best-type (posix-rule-std-type rule)])
        (if (fx> y last)
            best-type
            (let* ([start (rule-start rule y)]
                   [end (rule-end rule y)]
                   [start-counts? (and (fx<= start t) (fx>= start best-time))]
                   [best-time (if start-counts? start best-time)]
                   [best-type (if start-counts? (posix-rule-dst-type rule) best-type)])
              (if (and (fx<= end t) (fx>= end best-time))
                  (loop (fx+ y 1) end (posix-rule-std-type rule))
                  (loop (fx+ y 1) best-time best-type)))))))

  ;; Rules repeat each year, so three windows of three years either show an
  ;; offset change or show that none comes.
  (define (rule-next z rule t)
    (let ([year (year-of-seconds t)])
      (let try ([first year] [tries 0])
        (and (fx< tries 3)
             (let ([window (rule-window rule (fx- first 1) (fx+ first 1))])
               (and (pair? window)
                    (let loop ([ts window] [before (zone-rules-type-offset z (cdar (last-pair window)))])
                      (cond
                        [(null? ts) (try (fx+ first 3) (fx+ tries 1))]
                        [(and (fx> (caar ts) t)
                              (not (fx= before (zone-rules-type-offset z (cdar ts)))))
                         (caar ts)]
                        [else (loop (cdr ts) (zone-rules-type-offset z (cdar ts)))]))))))))

  (define (rule-previous z rule t)
    (let ([year (year-of-seconds t)])
      (let try ([last year] [tries 0])
        (and (fx< tries 3)
             (let ([window (rule-window rule (fx- last 1) (fx+ last 1))])
               (and (pair? window)
                    (let loop ([ts window]
                               [before (zone-rules-type-offset z (cdar (last-pair window)))]
                               [found #f])
                      (cond
                        [(or (null? ts) (fx> (caar ts) t))
                         (or found (try (fx- last 3) (fx+ tries 1)))]
                        [else
                         (let ([after (zone-rules-type-offset z (cdar ts))])
                           (loop (cdr ts) after (if (fx= before after) found (caar ts))))]))))))))

  (define-record-type local-type
    (sealed #t)
    (fields offset dst? abbreviation))

  (define-record-type posix-zone
    (sealed #t)
    (fields types rule))

  (define (posix-string->zone-rules s)
    (let ([parsed (parse-posix s 0)])
      (and parsed
           (let ([types (posix-zone-types parsed)])
             (make-zone-rules (fxvector (least-fixnum)) (fxvector (least-fixnum)) (fxvector 0)
               (apply fxvector (map local-type-offset types))
               (list->vector (map local-type-dst? types))
               (list->vector (map local-type-abbreviation types))
               (or (posix-zone-rule parsed) (posix-only-rule 0)) #t s #f)))))

  ;; POSIX TZ strings with RFC 9636's extensions: rule times from -167 to 167
  ;; hours.
  (define (parse-posix s first-type)
    (define n (string-length s))
    (define (char-at i) (and (fx< i n) (string-ref s i)))
    (define (abbreviation i k)
      (if (eqv? (char-at i) #\<)
          (let loop ([j (fx+ i 1)])
            (let ([c (char-at j)])
              (cond
                [(not c) #f]
                [(char=? c #\>)
                 (and (fx>= (fx- j i) 4) (k (string->immutable-string (substring s (fx+ i 1) j)) (fx+ j 1)))]
                [(or (char-alphabetic? c) (char-numeric? c) (char=? c #\+) (char=? c #\-))
                 (and (char<? c #\x80) (loop (fx+ j 1)))]
                [else #f])))
          (let loop ([j i])
            (let ([c (char-at j)])
              (if (and c (char<? c #\x80) (char-alphabetic? c))
                  (loop (fx+ j 1))
                  (and (fx>= (fx- j i) 3) (k (string->immutable-string (substring s i j)) j)))))))
    (define (digits i most k)
      (let loop ([j i] [v 0])
        (let ([c (char-at j)])
          (if (and c (char<=? #\0 c #\9) (fx< (fx- j i) most))
              (loop (fx+ j 1) (fx+ (fx* v 10) (fx- (char->integer c) 48)))
              (and (fx> j i) (k v j))))))
    (define (two-digits i k)
      (and (char-at i) (char-at (fx+ i 1))
           (char<=? #\0 (char-at i) #\9) (char<=? #\0 (char-at (fx+ i 1)) #\9)
           (k (fx+ (fx* 10 (fx- (char->integer (char-at i)) 48)) (fx- (char->integer (char-at (fx+ i 1))) 48))
              (fx+ i 2))))
    (define (clock i hour-digits hour-limit k)
      (let-values ([(sign i) (case (char-at i)
                               [(#\-) (values -1 (fx+ i 1))]
                               [(#\+) (values 1 (fx+ i 1))]
                               [else (values 1 i)])])
        (digits i hour-digits
          (lambda (h i)
            (and (fx<= h hour-limit)
                 (if (eqv? (char-at i) #\:)
                     (two-digits (fx+ i 1)
                       (lambda (m i)
                         (and (fx<= m 59)
                              (if (eqv? (char-at i) #\:)
                                  (two-digits (fx+ i 1)
                                    (lambda (sec i)
                                      (and (fx<= sec 59)
                                           (k (fx* sign (fx+ (fx* h 3600) (fx+ (fx* m 60) sec))) i))))
                                  (k (fx* sign (fx+ (fx* h 3600) (fx* m 60))) i)))))
                     (k (fx* sign (fx* h 3600)) i)))))))
    (define (day i k)
      (case (char-at i)
        [(#\M)
         (digits (fx+ i 1) 2
           (lambda (month i)
             (and (fx<= 1 month 12) (eqv? (char-at i) #\.)
                  (digits (fx+ i 1) 1
                    (lambda (week i)
                      (and (fx<= 1 week 5) (eqv? (char-at i) #\.)
                           (digits (fx+ i 1) 1
                             (lambda (weekday i)
                               (and (fx<= weekday 6)
                                    (k (make-rule-day 'month month week weekday 0) i))))))))))]
        [(#\J)
         (digits (fx+ i 1) 3
           (lambda (number i) (and (fx<= 1 number 365) (k (make-rule-day 'julian 0 0 0 number) i))))]
        [else
         (digits i 3
           (lambda (number i) (and (fx<= number 365) (k (make-rule-day 'zero-based 0 0 0 number) i))))]))
    (define (day-time i k)
      (day i
        (lambda (d i)
          (if (eqv? (char-at i) #\/)
              (clock (fx+ i 1) 3 167 (lambda (time i) (k d time i)))
              (k d 7200 i)))))
    (define (julian-seconds d leap?)
      (case (rule-day-kind d)
        [(julian)
         (let ([n (fx- (rule-day-number d) 1)])
           (fx* 86400 (if (and leap? (fx>= n 59)) (fx+ n 1) n)))]
        [(zero-based) (fx* 86400 (rule-day-number d))]
        [else #f]))
    ;; Julian days swap order across leap years, and the weeks of one month
    ;; can, so only months two apart keep their order every year.
    (define (interior? start end)
      (and (eq? (rule-day-kind start) 'month) (eq? (rule-day-kind end) 'month)
           (fx<= 2 (rule-day-month start) 11) (fx<= 2 (rule-day-month end) 11)
           (fx>= (fxabs (fx- (rule-day-month start) (rule-day-month end))) 2)))
    (define (all-year? start start-time end end-time std dst)
      (for-all
        (lambda (leap?)
          (let ([a (julian-seconds start leap?)] [b (julian-seconds end leap?)])
            (and a b
                 (fx>= (fx- (fx- (fx+ b end-time) dst) (fx- (fx+ a start-time) std))
                       (fx* 86400 (if leap? 366 365))))))
        '(#f #t)))
    (abbreviation 0
      (lambda (std i)
        (clock i 2 24
          (lambda (std-west i)
            (let ([std-offset (fx- 0 std-west)])
              (if (fx= i n)
                  (make-posix-zone (list (make-local-type std-offset #f std)) #f)
                  (abbreviation i
                    (lambda (dst i)
                      (let ([rules
                             (lambda (dst-offset i)
                               (and (eqv? (char-at i) #\,)
                                    (day-time (fx+ i 1)
                                      (lambda (start start-time i)
                                        (and (eqv? (char-at i) #\,)
                                             (day-time (fx+ i 1)
                                               (lambda (end end-time i)
                                                 (and (fx= i n)
                                                      (make-posix-zone
                                                        (list (make-local-type std-offset #f std)
                                                              (make-local-type dst-offset #t dst))
                                                        (make-posix-rule first-type std-offset
                                                          (fx+ first-type 1) dst-offset
                                                          start start-time end end-time
                                                          (all-year? start start-time end end-time
                                                            std-offset dst-offset)
                                                          (interior? start end)))))))))))])
                        (if (memv (char-at i) '(#\, #f))
                            (rules (fx+ std-offset 3600) i)
                            (clock i 2 24 (lambda (dst-west i) (rules (fx- 0 dst-west) i))))))))))))))

  (define (u32 bv i) (bytevector-u32-ref bv i (endianness big)))

  ;; RFC 9636. Every count is checked against the file's size before any is
  ;; used.
  (define (bytevector->zone-rules bv)
    (define who 'bytevector->zone-rules)
    (define size (bytevector-length bv))
    (define (bad message . irritants) (apply raise-datetime-error who message irritants))
    (define (header at)
      (unless (fx<= (fx+ at 44) size) (bad "TZif data ends inside a header"))
      (unless (and (fx= (bytevector-u8-ref bv at) 84) (fx= (bytevector-u8-ref bv (fx+ at 1)) 90)
                   (fx= (bytevector-u8-ref bv (fx+ at 2)) 105) (fx= (bytevector-u8-ref bv (fx+ at 3)) 102))
        (bad "not TZif data"))
      (let ([version (bytevector-u8-ref bv (fx+ at 4))])
        (unless (memv version '(0 50 51 52)) (bad "unknown TZif version" version))
        (values version
          (u32 bv (fx+ at 20)) (u32 bv (fx+ at 24)) (u32 bv (fx+ at 28))
          (u32 bv (fx+ at 32)) (u32 bv (fx+ at 36)) (u32 bv (fx+ at 40)))))
    (define (block-length time-size isut isstd leap time type char)
      (fx+ (fx* time (fx+ time-size 1))
           (fx+ (fx* type 6) (fx+ char (fx+ (fx* leap (fx+ time-size 4)) (fx+ isstd isut))))))
    (let-values ([(version isut isstd leap time type char) (header 0)])
      (let ([v1-end (fx+ 44 (block-length 4 isut isstd leap time type char))])
        (unless (fx<= v1-end size) (bad "TZif counts exceed the data"))
        (if (fx= version 0)
            (read-block bv 44 4 isut isstd leap time type char size bad #f)
            (let-values ([(version isut isstd leap time type char) (header v1-end)])
              (let* ([at (fx+ v1-end 44)]
                     [end (fx+ at (block-length 8 isut isstd leap time type char))])
                (unless (fx<= end size) (bad "TZif counts exceed the data"))
                (read-block bv at 8 isut isstd leap time type char size bad
                  (read-footer bv end size bad))))))))

  (define (read-footer bv at size bad)
    (unless (and (fx< at size) (fx= (bytevector-u8-ref bv at) 10)) (bad "TZif footer missing"))
    (let loop ([j (fx+ at 1)])
      (cond
        [(fx= j size) (bad "TZif footer unterminated")]
        [(fx= (bytevector-u8-ref bv j) 10)
         (let ([s (make-string (fx- j (fx+ at 1)))])
           (do ([k (fx+ at 1) (fx+ k 1)]) ((fx= k j) s)
             (let ([b (bytevector-u8-ref bv k)])
               (unless (fx< 31 b 127) (bad "TZif footer is not printable ASCII"))
               (string-set! s (fx- k (fx+ at 1)) (integer->char b)))))]
        [else (loop (fx+ j 1))])))

  ;; Far outside every instant this library represents, and a fixnum on
  ;; 64-bit Chez.
  (define earliest-time (- (expt 2 59)))
  (define latest-time (expt 2 59))

  ;; Footer transitions are added up to this year, as zic adds them to fat
  ;; files, so that fat and slim files give the same table.
  (define fatten-through-year 2037)

  (define (read-block bv at time-size isut isstd leap time type char size bad footer)
    (unless (fx> type 0) (bad "TZif data has no local time types"))
    (unless (fx> char 0) (bad "TZif data has no abbreviation characters"))
    (unless (and (memv isut (list 0 type)) (memv isstd (list 0 type)))
      (bad "TZif indicator counts do not match the type count"))
    (let* ([indexes-at (fx+ at (fx* time time-size))]
           [types-at (fx+ indexes-at time)]
           [chars-at (fx+ types-at (fx* type 6))]
           [type-offsets (make-fxvector type)]
           [type-dst (make-vector type)]
           [type-abbreviations (make-vector type)])
      (do ([i 0 (fx+ i 1)]) ((fx= i type))
        (let* ([p (fx+ types-at (fx* i 6))]
               [offset (bytevector-s32-ref bv p (endianness big))]
               [dst (bytevector-u8-ref bv (fx+ p 4))]
               [index (bytevector-u8-ref bv (fx+ p 5))])
          (unless (fx<= -93599 offset 93599) (bad "TZif offset out of range" offset))
          (unless (fx<= dst 1) (bad "TZif DST indicator is not 0 or 1"))
          (unless (fx< index char) (bad "TZif abbreviation index out of range"))
          (fxvector-set! type-offsets i offset)
          (vector-set! type-dst i (fx= dst 1))
          (vector-set! type-abbreviations i
            (let loop ([j index])
              (cond
                [(fx= j char) (bad "TZif abbreviation unterminated")]
                [(fx= (bytevector-u8-ref bv (fx+ chars-at j)) 0)
                 (let ([s (make-string (fx- j index))])
                   (do ([k index (fx+ k 1)]) ((fx= k j) (string->immutable-string s))
                     (let ([b (bytevector-u8-ref bv (fx+ chars-at k))])
                       (unless (fx< 31 b 127) (bad "TZif abbreviation is not printable ASCII"))
                       (string-set! s (fx- k index) (integer->char b)))))]
                [else (loop (fx+ j 1))])))))
      (let ([times (make-fxvector (fx+ time 1))]
            [types (make-fxvector (fx+ time 1))])
        (fxvector-set! times 0 (least-fixnum))
        (fxvector-set! types 0 0)
        (do ([i 0 (fx+ i 1)]) ((fx= i time))
          (let ([t (if (fx= time-size 8)
                       (bytevector-s64-ref bv (fx+ at (fx* i 8)) (endianness big))
                       (bytevector-s32-ref bv (fx+ at (fx* i 4)) (endianness big)))]
                [k (bytevector-u8-ref bv (fx+ indexes-at i))])
            (unless (and (fixnum? t) (fx<= earliest-time t latest-time)) (bad "TZif transition time out of range" t))
            (unless (or (fx= i 0) (fx> t (fxvector-ref times i)))
              (bad "TZif transition times are not ascending"))
            (unless (fx< k type) (bad "TZif type index out of range"))
            (fxvector-set! times (fx+ i 1) t)
            (fxvector-set! types (fx+ i 1) k)))
        (if (and footer (not (string=? footer "")))
            (let ([parsed (parse-posix footer type)])
              (unless parsed (bad "invalid TZ string in TZif footer" footer))
              (let* ([footer-types (posix-zone-types parsed)]
                     [offsets (fxvector-append type-offsets (apply fxvector (map local-type-offset footer-types)))]
                     [dst (vector-append type-dst (list->vector (map local-type-dst? footer-types)))]
                     [abbreviations (vector-append type-abbreviations
                                      (list->vector (map local-type-abbreviation footer-types)))]
                     [rule (or (posix-zone-rule parsed) (posix-only-rule (fx- (fxvector-length offsets) 1)))])
                (cond
                  [(fx= time 0) (make-zone-rules times times types offsets dst abbreviations rule #t footer #f)]
                  [(fx< (fxvector-ref times time) earliest-fattened)
                   (finish times types offsets dst abbreviations rule #f footer)]
                  [else (fatten times types offsets dst abbreviations rule footer)])))
            (finish times types type-offsets type-dst type-abbreviations #f #f #f)))))

  (define (posix-only-rule type)
    (make-posix-rule type 0 #f 0 #f 0 #f 0 #f #f))

  ;; A file whose transitions end before 1800 would add one or two for
  ;; every year since, as many as 547,000; its footer answers those
  ;; instants by its rule instead.
  (define earliest-fattened -5364662400)

  (define (fatten times types offsets dst abbreviations rule footer)
    (let* ([n (fxvector-length times)]
           [last (fxvector-ref times (fx- n 1))]
           [added (filter (lambda (t) (fx> (car t) last))
                    (rule-window rule (year-of-seconds last)
                      (fxmax fatten-through-year (fx+ (year-of-seconds last) 1))))]
           [m (fx+ n (length added))]
           [all-times (if (null? added) times (make-fxvector m))]
           [all-types (if (null? added) types (make-fxvector m))])
      (unless (null? added)
        (do ([i 0 (fx+ i 1)]) ((fx= i n))
          (fxvector-set! all-times i (fxvector-ref times i))
          (fxvector-set! all-types i (fxvector-ref types i))))
      (fxvector-set! all-types (fx- n 1) (rule-type-at rule last))
      (let loop ([i n] [added added])
        (unless (null? added)
          (fxvector-set! all-times i (caar added))
          (fxvector-set! all-types i (cdar added))
          (loop (fx+ i 1) (cdr added))))
      (finish all-times all-types offsets dst abbreviations rule #f footer)))

  (define (fxvector-append a b)
    (let* ([na (fxvector-length a)] [v (make-fxvector (fx+ na (fxvector-length b)))])
      (do ([i 0 (fx+ i 1)]) ((fx= i na)) (fxvector-set! v i (fxvector-ref a i)))
      (do ([i 0 (fx+ i 1)]) ((fx= i (fxvector-length b)) v) (fxvector-set! v (fx+ na i) (fxvector-ref b i)))))

  ;; Separate is whether each transition's gap or fold ends before the
  ;; next begins.
  (define (finish times types offsets dst abbreviations rule rule-only? footer)
    (let* ([n (fxvector-length times)] [walls (make-fxvector n)])
      (fxvector-set! walls 0 (least-fixnum))
      (let loop ([i 1]
                 [previous-offset (fxvector-ref offsets (fxvector-ref types 0))]
                 [previous-end #f]
                 [separate? #t])
        (if (fx= i n)
            (make-zone-rules times walls types offsets dst abbreviations rule rule-only? footer separate?)
            (let* ([t (fxvector-ref times i)]
                   [offset (fxvector-ref offsets (fxvector-ref types i))]
                   [wall (fx+ t (fxmin previous-offset offset))])
              (fxvector-set! walls i wall)
              (loop (fx+ i 1) offset (fx+ t (fxmax previous-offset offset))
                (and separate? (or (not previous-end) (fx>= wall previous-end))))))))))
