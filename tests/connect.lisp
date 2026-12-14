;;;; Fork-only Rove tests: refused connects (usocket#148).
;;;; See LICENSE for licensing information.

(defpackage :usocket-test/connect
  (:use :common-lisp :rove))

(in-package :usocket-test/connect)

(defun closed-port ()
  "A loopback port that was just listening and is now closed."
  (let ((socket (usocket:socket-listen "127.0.0.1" 0)))
    (prog1 (usocket:get-local-port socket)
      (usocket:socket-close socket))))

(defun connect-error (port timeout)
  "The condition type SOCKET-CONNECT signals for PORT and the seconds it took."
  (let ((start (get-internal-real-time)))
    (values (handler-case
                (let ((socket (usocket:socket-connect "127.0.0.1" port
                                                      :timeout timeout)))
                  (usocket:socket-close socket)
                  :connected)
              (usocket:socket-error (e) (type-of e)))
            (/ (- (get-internal-real-time) start)
               internal-time-units-per-second))))

(deftest refused-without-timeout
  (multiple-value-bind (type seconds) (connect-error (closed-port) nil)
    (ok (eq type 'usocket:connection-refused-error))
    (ok (< seconds 1))))

(deftest refused-with-timeout
  (multiple-value-bind (type seconds) (connect-error (closed-port) 5)
    (ok (eq type 'usocket:connection-refused-error))
    (ok (< seconds 1) "well under the 5 s timeout")))

(deftest connect-with-timeout-still-works
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0))
         (port (usocket:get-local-port listener)))
    (unwind-protect
         (let ((socket (usocket:socket-connect "127.0.0.1" port :timeout 5)))
           (unwind-protect
                (ok (= port (usocket:get-peer-port socket)))
             (usocket:socket-close socket)))
      (usocket:socket-close listener))))
