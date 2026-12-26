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

(defun connect-error (port timeout &optional (host "127.0.0.1"))
  "The condition type SOCKET-CONNECT signals for HOST:PORT and the seconds it took."
  (let ((start (get-internal-real-time)))
    (multiple-value-bind (type seconds)
        (values (handler-case
                    (let ((socket (usocket:socket-connect host port
                                                          :timeout timeout)))
                      (usocket:socket-close socket)
                      :connected)
                  (usocket:socket-error (e) (type-of e)))
                (float (/ (- (get-internal-real-time) start)
                          internal-time-units-per-second)))
      (format t "~&;; connect ~A:~A :timeout ~A -> ~S in ~,3F s~%"
              host port timeout type seconds)
      (values type seconds))))

(defparameter *refused-seconds*
  #+(or windows win32) 3
  #-(or windows win32) 1
  "Upper bound for a refused loopback connect. Windows retries the SYN
after a RST, so a refusal takes about 2 s there.")

(deftest refused-without-timeout
  (multiple-value-bind (type seconds) (connect-error (closed-port) nil)
    (ok (eq type 'usocket:connection-refused-error))
    (ok (< seconds *refused-seconds*))))

(deftest refused-with-timeout
  (multiple-value-bind (type seconds) (connect-error (closed-port) 5)
    (ok (eq type 'usocket:connection-refused-error))
    (ok (< seconds *refused-seconds*) "well under the 5 s timeout")))

(deftest refused-short-timeout
  ;; Windows: the 1 s timeout ends the connect before the ~2 s refusal.
  (multiple-value-bind (type seconds) (connect-error (closed-port) 1)
    (ok (member type '(usocket:connection-refused-error usocket:timeout-error)))
    (ok (< seconds 1.5) ":timeout 1 holds")))

(deftest unreachable-host-honours-timeout
  ;; 10.255.255.1 drops the SYN on most networks (timeout-error); an
  ;; offline machine fails at once. Either way :timeout bounds the wait.
  (multiple-value-bind (type seconds) (connect-error 80 1 "10.255.255.1")
    (ok (not (eq type :connected)))
    (ok (< seconds 2) ":timeout 1 holds")))

(deftest connect-with-timeout-still-works
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0))
         (port (usocket:get-local-port listener)))
    (unwind-protect
         (let ((socket (usocket:socket-connect "127.0.0.1" port :timeout 5)))
           (unwind-protect
                (ok (= port (usocket:get-peer-port socket)))
             (usocket:socket-close socket)))
      (usocket:socket-close listener))))

(defun listen-refused-p (host port)
  "True when a second listener on HOST:PORT is refused."
  (handler-case
      (progn (usocket:socket-close (usocket:socket-listen host port :reuse-address nil))
        nil)
    (error () t)))

(deftest listener-owns-its-port
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address nil))
         (port (usocket:get-local-port listener)))
    (unwind-protect
         (progn
           (ok (listen-refused-p "127.0.0.1" port) "same address")
           (ok (listen-refused-p "0.0.0.0" port) "wildcard over a specific address"))
      (usocket:socket-close listener))
    (ok (not (listen-refused-p "127.0.0.1" port)) "free after the close")))

(deftest child-does-not-keep-the-port
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address nil))
         (port (usocket:get-local-port listener))
         (child (uiop:launch-program (if (uiop:os-windows-p)
                                         '("ping" "-n" "15" "127.0.0.1")
                                         '("sleep" "15"))
                                     :output nil)))
    (usocket:socket-close listener)
    (unwind-protect
         (progn
           (ok (uiop:process-alive-p child) "the child runs")
           (ok (not (listen-refused-p "127.0.0.1" port)) "the port is free"))
      (uiop:terminate-process child :urgent t)
      (uiop:wait-process child))))

#+sbcl
(deftest shutdown-ends-a-blocked-read
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address nil
                                                        :element-type '(unsigned-byte 8)))
         (client (usocket:socket-connect "127.0.0.1" (usocket:get-local-port listener)
                                         :element-type '(unsigned-byte 8)))
         (server (usocket:socket-accept listener))
         (reader (sb-thread:make-thread
                  (lambda ()
                    (handler-case (read-byte (usocket:socket-stream server) nil :eof)
                      (error () :error)))))
         (result nil))
    (unwind-protect
         (progn
           (sleep 0.3)
           (ok (sb-thread:thread-alive-p reader) "the reader waits")
           (usocket:socket-shutdown server :io)
           (setf result (sb-thread:join-thread reader :default :blocked :timeout 5))
           (ok (member result '(:eof :error))
               (format nil "the read ends ~S" result)))
      (usocket:socket-close client)
      (ignore-errors (sb-thread:join-thread reader :default nil :timeout 5))
      (usocket:socket-close server)
      (usocket:socket-close listener))))
