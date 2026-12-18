;;;; MAKE-AG-UI-APP behind a real server on loopback (#25): Hunchentoot through
;;;; http-server-protocol, the way ag-ui-backend-sse SERVE-AG-UI runs it, and
;;;; http-backend-async on libuv as the client. INVOKE-AG-UI-APP drains any
;;;; body in process, so only these tests see what a server does with it.

(in-package #:ag-ui-protocol/tests)

(defun %http-setup ()
  (unless http-server-protocol:*http-server-backend*
    (http-server-backend-hunchentoot:use-hunchentoot-backend))
  (unless http-backend-async:*event-backend-maker*
    (setf http-backend-async:*event-backend-maker*
          #'event-backend-libuv:make-libuv-backend))
  (or http-protocol:*http-backend*
      (http-backend-async:make-async-backend)))

(defun call-with-ag-ui-server (agent fn)
  "Serve MAKE-AG-UI-APP of AGENT on 127.0.0.1 and call FN with its URL."
  (let ((http-protocol:*http-backend* (%http-setup))
        (app (ag-ui-protocol:make-ag-ui-app agent :path "/")))
    (loop repeat 20
          for port = (+ 20000 (random 20000))
          for server = (handler-case
                           (http-server-protocol:serve app :host "127.0.0.1" :port port)
                         (http-server-protocol:http-server-error () nil))
          when server
            do (return
                 (unwind-protect
                      (progn (sleep 0.1)
                             (funcall fn (format nil "http://127.0.0.1:~d/" port)))
                   (http-server-protocol:stop server)))
          finally (error "no free loopback port"))))

(defmacro with-ag-ui-server ((url agent) &body body)
  `(call-with-ag-ui-server ,agent (lambda (,url) ,@body)))

(defun %post-run (url &key want-stream (text "yo"))
  (http:post url :content (%run-input-json text)
                 :want-stream want-stream
                 :timeout 10
                 :headers '(("content-type" . "application/json")
                            ("accept" . "text/event-stream"))))

(defun %body-text (body)
  (if (stringp body) body (encoding-protocol:decode body)))

(defun %read-sse-frame (stream)
  "Octets up to and including the first blank line, as a string; NIL at EOF."
  (let ((octets (make-array 0 :element-type '(unsigned-byte 8)
                              :adjustable t :fill-pointer 0)))
    (loop for byte = (read-byte stream nil nil)
          do (unless byte
               (return (and (plusp (length octets))
                            (encoding-protocol:decode (coerce octets '(vector (unsigned-byte 8)))))))
             (vector-push-extend byte octets)
             (let ((n (length octets)))
               (when (and (>= n 2)
                          (= 10 (aref octets (- n 1)))
                          (= 10 (aref octets (- n 2))))
                 (return (encoding-protocol:decode
                          (coerce octets '(vector (unsigned-byte 8))))))))))

(defun %wait-for (predicate seconds)
  (loop repeat (ceiling seconds 0.02)
        when (funcall predicate) do (return t)
        do (sleep 0.02)
        finally (return (funcall predicate))))

(deftest http-json-run-over-loopback
  (with-ag-ui-server (url (ag-ui-protocol:make-ag-ui-agent))
    (let* ((res (%post-run url))
           (events (ag-ui-protocol:decode-ag-ui-sse-stream
                    (%body-text (http-protocol:response-body res)))))
      (ok (= 200 (http-protocol:response-status res)))
      (ok (search "text/event-stream"
                  (http-protocol:response-header res "content-type")))
      (ok (equal '("RUN_STARTED" "TEXT_MESSAGE_START" "TEXT_MESSAGE_CONTENT"
                   "TEXT_MESSAGE_END" "RUN_FINISHED")
                 (mapcar #'ag-ui-protocol:ag-ui-event-type events)))
      (ok (equal "yo" (ag-ui-protocol:text-message-delta (third events)))))))

(deftest http-json-run-streams-events-live
  ;; The agent emits RUN_STARTED, then waits until the client has read it.
  ;; A buffered body would hold that event until the run ends.
  (let* ((client-saw-first nil)
         (released nil)
         (agent (ag-ui-protocol:make-ag-ui-agent
                 :handler (lambda (input)
                            (ag-ui-protocol:ag-ui-emit
                             (ag-ui-protocol:make-run-started-event
                              :thread-id "t" :run-id "r"))
                            (setf released (%wait-for (lambda () client-saw-first) 5))
                            (mapc #'ag-ui-protocol:ag-ui-emit
                                  (rest (ag-ui-protocol:echo-handler input)))))))
    (with-ag-ui-server (url agent)
      (let* ((res (%post-run url :want-stream t))
             (stream (http-protocol:response-body res)))
        (unwind-protect
             (let ((first-frame (%read-sse-frame stream)))
               (setf client-saw-first t)
               (ok (= 200 (http-protocol:response-status res)))
               (ok (search "RUN_STARTED" (or first-frame "")) "first event read")
               (let ((rest (loop for frame = (%read-sse-frame stream)
                                 while frame collect frame)))
                 (ok (= 4 (length rest)) "the other four events follow")
                 (ok released "the client read RUN_STARTED while the run was going")))
          (close stream))))))

(deftest http-json-run-client-disconnect-ends-run
  ;; The client reads one event and hangs up. The next writes fail and the run
  ;; unwinds; it does not go on writing to nobody or hang.
  (let* ((emitted 0)
         (finished nil)
         (agent (ag-ui-protocol:make-ag-ui-agent
                 :handler (lambda (input)
                            (declare (ignore input))
                            (unwind-protect
                                 (loop repeat 500
                                       do (ag-ui-protocol:ag-ui-emit
                                           (ag-ui-protocol:make-custom-event
                                            :name "tick" :value emitted))
                                          (incf emitted)
                                          (sleep 0.02))
                              (setf finished t))
                            '()))))
    (with-ag-ui-server (url agent)
      (let* ((res (%post-run url :want-stream t))
             (stream (http-protocol:response-body res)))
        (ok (search "tick" (or (%read-sse-frame stream) "")))
        (close stream)
        (ok (%wait-for (lambda () finished) 5) "the run ended after the hang-up")
        (ok (< emitted 500) (format nil "stopped early: ~d of 500 events" emitted))))))
