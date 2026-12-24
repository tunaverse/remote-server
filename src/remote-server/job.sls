;; What the body of a job may ask of the computer it runs on. Tuna loads it
;; too, for a body that runs here, where nothing is late.
(library (remote-server job)
  (export clock-with-sleep start-by not-done? check-in-time! user-environment set-user-environment!)
  (import (chezscheme))

  (define-condition-type &not-done &error make-not-done not-done?)

  ;; Goes on while the computer sleeps, unlike Chez's time-monotonic on
  ;; Linux, where that clock is CLOCK_BOOTTIME; on macOS CLOCK_MONOTONIC
  ;; does.
  (define clock-with-sleep
    (let ([clock-gettime (begin (load-shared-object #f) (foreign-procedure "clock_gettime" (int u8*) int))]
          [clock (if (memq (machine-type) '(ta6osx tarm64osx)) 6 7)])
      (lambda ()
        (let ([t (make-bytevector 16)])
          (unless (fx= 0 (clock-gettime clock t)) (error 'clock-with-sleep "no clock that goes on in sleep"))
          (+ (bytevector-s64-native-ref t 0) (/ (bytevector-s64-native-ref t 8) 1e9))))))

  ;; The latest the job of this thread may do what must not come late, on
  ;; clock-with-sleep, or #f.
  (define start-by (make-thread-parameter #f))

  (define (check-in-time! by)
    (when (and by (> (clock-with-sleep) by))
      (raise (condition (make-not-done) (make-message-condition "not done: it could not start within 10 seconds")))))

  (define asked-environment (lambda () #f))

  (define (set-user-environment! ask) (set! asked-environment ask))

  ;; The variables that the user's shell gives a login there, an
  ;; association list, once they are known, or #f for this process's own.
  (define (user-environment) (asked-environment)))
