(library (datetime conditions)
  (export &datetime datetime-error? raise-datetime-error
          &time-zone-not-found time-zone-not-found-error? time-zone-not-found-name
          raise-time-zone-not-found)
  (import (chezscheme))

  (define-condition-type &datetime &error make-datetime-error datetime-error?)

  (define-condition-type &time-zone-not-found &datetime
    make-time-zone-not-found-error time-zone-not-found-error?
    (name time-zone-not-found-name))

  (define (raise-datetime-error who message . irritants)
    (raise (condition (make-datetime-error) (make-who-condition who)
             (make-message-condition message) (make-irritants-condition irritants))))

  (define (raise-time-zone-not-found who name message . irritants)
    (raise (condition (make-time-zone-not-found-error name) (make-who-condition who)
             (make-message-condition message) (make-irritants-condition (cons name irritants))))))
