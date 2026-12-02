;;; client-host-header.lisp -- do-http-request sends exactly one Host
;;; header field (RFC 9112 section 3.2).
;;;
;;; A portable check for the zacl hosts (Clozure CL, SBCL, ...): a
;;; one-shot server on a loopback socket records the header lines of the
;;; request it receives, and do-http-request is pointed at it with and
;;; without a caller-supplied Host header.
;;;
;;; Run from a Lisp with Quicklisp, this checkout registered:
;;;
;;;   (ql:quickload '(:zaserve :usocket :bordeaux-threads))
;;;   (load "test/client-host-header.lisp")
;;;   (zaserve-test-host:run)   ; => T when every check passes

(defpackage #:zaserve-test-host
  (:use #:common-lisp)
  (:export #:run))

(in-package #:zaserve-test-host)

(defun strip-cr (line)
  (string-right-trim '(#\Return) line))

(defun serve-once (listener)
  "Accept one connection on LISTENER, read the request head and answer
200.  Returns the header lines, the request line excluded."
  (let ((socket (usocket:socket-accept listener :element-type 'character)))
    (unwind-protect
         (let* ((stream (usocket:socket-stream socket))
                (request-line (strip-cr (read-line stream)))
                (headers (loop for line = (strip-cr (read-line stream nil ""))
                               until (string= line "")
                               collect line)))
           (declare (ignore request-line))
           (format stream "HTTP/1.1 200 OK~c~cContent-Length: 2~c~cConnection: close~c~c~c~cok"
                   #\Return #\Linefeed #\Return #\Linefeed #\Return #\Linefeed
                   #\Return #\Linefeed)
           (finish-output stream)
           headers)
      (usocket:socket-close socket))))

(defun request-headers (&rest do-http-request-args)
  "Make one request to a fresh one-shot server and return the header
lines it received."
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t))
         (port (usocket:get-local-port listener))
         (received nil)
         (thread (bt:make-thread
                  (lambda () (setq received (serve-once listener)))
                  :name "client-host-header server")))
    (unwind-protect
         (progn
           (apply #'net.aserve.client:do-http-request
                  (format nil "http://127.0.0.1:~a/" port)
                  do-http-request-args)
           (bt:join-thread thread)
           received)
      (usocket:socket-close listener))))

(defun host-lines (headers)
  (remove-if-not (lambda (line)
                   (let ((colon (position #\: line)))
                     (and colon (string-equal "host" (subseq line 0 colon)))))
                 headers))

(defun check (name expected actual)
  (let ((ok (equal expected actual)))
    (format t "~&~:[FAIL~;ok  ~] ~a~@[~%     expected ~s~%     received ~s~]~%"
            ok name (and (not ok) expected) (and (not ok) actual))
    ok))

(defun run ()
  "Run every check; true when all pass."
  (let ((results
          (list
           (check "no Host from the caller: one Host line, the request's own"
                  1 (length (host-lines (request-headers))))
           (check "the caller's Host header (string name) is the only Host line"
                  '("Host: example.test")
                  (host-lines (request-headers :headers '(("Host" . "example.test")))))
           (check "the caller's Host header (keyword name) is the only Host line"
                  1 (length (host-lines (request-headers :headers '((:host . "example.test"))))))
           (check "the keyword Host header carries the caller's value"
                  t (let ((line (first (host-lines
                                        (request-headers :headers '((:host . "example.test")))))))
                      (and line (search "example.test" line) t))))))
    (let ((passed (count t results)))
      (format t "~&~d of ~d checks passed~%" passed (length results))
      (= passed (length results)))))
