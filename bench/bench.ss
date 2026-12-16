(define arguments (command-line-arguments))
(define scheme (car arguments))
(define inputs "build/bench/inputs")

;; Each level runs in a process of its own, as optimize-level applies to the
;; libraries a process compiles.
(define (measure level)
  (let-values ([(to-stdin from-stdout from-stderr pid)
                (open-process-ports (format "~a -q --script bench/measure.ss ~a ~a" scheme level inputs)
                  (buffer-mode block) (native-transcoder))])
    (close-port to-stdin)
    (let loop ([rows '()])
      (let ([line (get-line from-stdout)])
        (if (eof-object? line)
            (let ([errors (get-string-all from-stderr)])
              (unless (eof-object? errors) (display errors (current-error-port)))
              (reverse rows))
            (loop (cons (split-tabs line) rows)))))))

(define (split-tabs line)
  (let loop ([chars (string->list line)] [field '()] [out '()])
    (cond
      [(null? chars) (reverse (cons (list->string (reverse field)) out))]
      [(char=? (car chars) #\tab) (loop (cdr chars) '() (cons (list->string (reverse field)) out))]
      [else (loop (cdr chars) (cons (car chars) field) out)])))

(define o2 (measure 2))
(define o3 (measure 3))

(printf "inputs in ~a\n" inputs)
(for-each (lambda (row) (when (= (length row) 2) (printf "~a: ~a\n" (car row) (cadr row)))) o2)
(printf "\n| work | o2 median ns [fastest–slowest] | o3 median ns [fastest–slowest] |\n|---|--:|--:|\n")
(for-each
  (lambda (a)
    (let ([b (assoc (car a) o3)])
      (when (and b (= (length a) 4))
        (printf "| ~a | ~a [~a–~a] | ~a [~a–~a] |\n" (car a) (list-ref a 1) (list-ref a 2) (list-ref a 3)
          (list-ref b 1) (list-ref b 2) (list-ref b 3)))))
  o2)
