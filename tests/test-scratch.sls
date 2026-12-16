(library (test-scratch)
  (export fresh-directory)
  (import (chezscheme))

  ;; random's seed is the same in every process, so a name from it collides
  ;; with a folder a killed or concurrent run left; the clock and a retry do
  ;; not.
  (define fresh-directory
    (case-lambda
      [(prefix) (fresh-directory prefix (time-nanosecond (current-time)))]
      [(prefix stamp)
       (let try ([k 0])
         (let ([dir (format "/tmp/~a-~a-~a" prefix stamp k)])
           (if (or (= k 100) (guard (c [(i/o-error? c) #f]) (mkdir dir) #t))
               dir
               (try (+ k 1)))))])))
