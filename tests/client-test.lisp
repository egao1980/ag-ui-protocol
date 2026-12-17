(in-package #:ag-ui-protocol/tests)

(defun %run (&rest events)
  (append (list (ag-ui-protocol:make-run-started-event :thread-id "t" :run-id "r"))
          events
          (list (ag-ui-protocol:make-run-finished-event :thread-id "t" :run-id "r"))))

(defun %text-message (id text)
  (list (ag-ui-protocol:make-text-message-start-event :message-id id)
        (ag-ui-protocol:make-text-message-content-event :message-id id :delta text)
        (ag-ui-protocol:make-text-message-end-event :message-id id)))

;;; Verification

(deftest verify-accepts-a-well-formed-run
  (ok (ag-ui-client:verify-events (apply #'%run (%text-message "m1" "hi")))))

(deftest verify-requires-run-started-first
  (ok (signals (ag-ui-client:verify-events
                (list (ag-ui-protocol:make-text-message-start-event :message-id "m")))
               'ag-ui-client:ag-ui-verify-error)))

(deftest verify-rejects-events-after-termination
  (ok (signals (ag-ui-client:verify-events
                (append (%run)
                        (list (ag-ui-protocol:make-text-message-start-event
                               :message-id "m"))))
               'ag-ui-client:ag-ui-verify-error))
  ;; RUN_ERROR is terminal too.
  (ok (signals (ag-ui-client:verify-events
                (list (ag-ui-protocol:make-run-started-event :thread-id "t" :run-id "r")
                      (ag-ui-protocol:make-run-error-event :message "boom")
                      (ag-ui-protocol:make-run-finished-event :thread-id "t" :run-id "r")))
               'ag-ui-client:ag-ui-verify-error)))

(deftest verify-rejects-unmatched-and-interleaved-messages
  ;; Content with no open message.
  (ok (signals (ag-ui-client:verify-events
                (%run (ag-ui-protocol:make-text-message-content-event
                       :message-id "m" :delta "x")))
               'ag-ui-client:ag-ui-verify-error))
  ;; Two messages open at once.
  (ok (signals (ag-ui-client:verify-events
                (%run (ag-ui-protocol:make-text-message-start-event :message-id "a")
                      (ag-ui-protocol:make-text-message-start-event :message-id "b")))
               'ag-ui-client:ag-ui-verify-error))
  ;; END for a different id than the one open.
  (ok (signals (ag-ui-client:verify-events
                (%run (ag-ui-protocol:make-text-message-start-event :message-id "a")
                      (ag-ui-protocol:make-text-message-end-event :message-id "b")))
               'ag-ui-client:ag-ui-verify-error)))

(deftest verify-rejects-finishing-with-work-open
  (ok (signals (ag-ui-client:verify-events
                (list (ag-ui-protocol:make-run-started-event :thread-id "t" :run-id "r")
                      (ag-ui-protocol:make-text-message-start-event :message-id "m")
                      (ag-ui-protocol:make-run-finished-event :thread-id "t" :run-id "r")))
               'ag-ui-client:ag-ui-verify-error))
  (ok (signals (ag-ui-client:verify-events
                (list (ag-ui-protocol:make-run-started-event :thread-id "t" :run-id "r")
                      (ag-ui-protocol:make-step-started-event :step-name "s")
                      (ag-ui-protocol:make-run-finished-event :thread-id "t" :run-id "r")))
               'ag-ui-client:ag-ui-verify-error)))

(deftest verify-tracks-steps-and-subagents
  (ok (ag-ui-client:verify-events
       (%run (ag-ui-protocol:make-step-started-event :step-name "plan")
             (ag-ui-protocol:make-step-finished-event :step-name "plan"))))
  (ok (signals (ag-ui-client:verify-events
                (%run (ag-ui-protocol:make-step-finished-event :step-name "never")))
               'ag-ui-client:ag-ui-verify-error))
  (ok (ag-ui-client:verify-events
       (%run (ag-ui-protocol:make-subagent-started-event
              :subagent-run-id "s1" :name "researcher")
             (ag-ui-protocol:make-subagent-finished-event :subagent-run-id "s1"))))
  (ok (signals (ag-ui-client:verify-events
                (%run (ag-ui-protocol:make-subagent-finished-event
                       :subagent-run-id "ghost")))
               'ag-ui-client:ag-ui-verify-error)))

(deftest verify-requires-a-terminal-event
  (ok (signals (ag-ui-client:verify-events
                (list (ag-ui-protocol:make-run-started-event
                       :thread-id "t" :run-id "r")))
               'ag-ui-client:ag-ui-verify-error))
  ;; ...unless the caller is verifying a partial stream.
  (ok (ag-ui-client:verify-events
       (list (ag-ui-protocol:make-run-started-event :thread-id "t" :run-id "r"))
       :complete nil)))

(deftest verify-tolerates-unknown-events
  ;; Forward compatibility has to survive the verifier too, or wave 1 is undone.
  (ok (ag-ui-client:verify-events
       (%run (ag-ui-protocol:decode-ag-ui-event "{\"type\":\"NOT_A_REAL_EVENT\"}")))))

;;; Reduction

(deftest reduce-builds-messages
  (let* ((state (ag-ui-client:reduce-events
                 (apply #'%run (%text-message "m1" "hello"))))
         (messages (ag-ui-client:agent-state-messages state)))
    (ok (eq :finished (ag-ui-client:agent-state-status state)))
    (ok (= 1 (length messages)))
    (ok (equal "assistant" (ag-ui-protocol:ag-ui-message-role (first messages))))
    (ok (equal "hello" (ag-ui-client:message-text (first messages))))))

(deftest reduce-concatenates-deltas
  (let ((state (ag-ui-client:reduce-events
                (%run (ag-ui-protocol:make-text-message-start-event :message-id "m")
                      (ag-ui-protocol:make-text-message-content-event
                       :message-id "m" :delta "he")
                      (ag-ui-protocol:make-text-message-content-event
                       :message-id "m" :delta "llo")
                      (ag-ui-protocol:make-text-message-end-event :message-id "m")))))
    (ok (equal "hello" (ag-ui-client:message-text
                        (first (ag-ui-client:agent-state-messages state)))))))

(deftest reduce-expands-chunks
  ;; The reducer should not care which spelling the producer used.
  (let ((state (ag-ui-client:reduce-events
                (%run (ag-ui-protocol:make-text-message-chunk-event
                       :message-id "m" :delta "hi")))))
    (ok (equal "hi" (ag-ui-client:message-text
                     (first (ag-ui-client:agent-state-messages state)))))))

(deftest reduce-builds-tool-calls-and-results
  (let* ((state (ag-ui-client:reduce-events
                 (%run (ag-ui-protocol:make-tool-call-start-event
                        :tool-call-id "c1" :tool-call-name "search")
                       (ag-ui-protocol:make-tool-call-args-event
                        :tool-call-id "c1" :delta "{\"q\"")
                       (ag-ui-protocol:make-tool-call-args-event
                        :tool-call-id "c1" :delta ":1}")
                       (ag-ui-protocol:make-tool-call-end-event :tool-call-id "c1")
                       (ag-ui-protocol:make-tool-call-result-event
                        :message-id "res-1" :tool-call-id "c1" :content "42"))))
         (messages (ag-ui-client:agent-state-messages state))
         (assistant (find "assistant" messages
                          :key #'ag-ui-protocol:ag-ui-message-role :test #'equal))
         (tool (find "tool" messages
                     :key #'ag-ui-protocol:ag-ui-message-role :test #'equal))
         (call (aref (ag-ui-protocol:ag-ui-message-tool-calls assistant) 0)))
    (ok (equal "c1" (gethash "id" call)))
    (ok (equal "search" (gethash "name" (gethash "function" call))))
    (ok (equal "{\"q\":1}" (gethash "arguments" (gethash "function" call))))
    (ok (equal "42" (ag-ui-client:message-text tool)))
    (ok (equal "c1" (ag-ui-protocol:ag-ui-message-tool-call-id tool)))))

(deftest reduce-collects-reasoning-as-its-own-role
  (let* ((state (ag-ui-client:reduce-events
                 (%run (ag-ui-protocol:make-reasoning-start-event :message-id "r1")
                       (ag-ui-protocol:make-reasoning-message-start-event
                        :message-id "r1")
                       (ag-ui-protocol:make-reasoning-message-content-event
                        :message-id "r1" :delta "thinking")
                       (ag-ui-protocol:make-reasoning-message-end-event
                        :message-id "r1")
                       (ag-ui-protocol:make-reasoning-encrypted-value-event
                        :subtype "message" :entity-id "r1" :encrypted-value "blob")
                       (ag-ui-protocol:make-reasoning-end-event :message-id "r1"))))
         (reasoning (find "reasoning" (ag-ui-client:agent-state-messages state)
                          :key #'ag-ui-protocol:ag-ui-message-role :test #'equal)))
    (ok reasoning)
    (ok (equal "thinking" (ag-ui-client:message-text reasoning)))
    (ok (equal "blob" (ag-ui-protocol:ag-ui-message-encrypted-value reasoning)))))

;;; State — the reason wave 4 needed JSON Patch at all

(deftest reduce-applies-state-snapshot-and-delta
  (let ((state (ag-ui-client:reduce-events
                (%run (ag-ui-protocol:make-state-snapshot-event
                       :snapshot (ag-ui-protocol:json-object
                                  "count" 1
                                  "nested" (ag-ui-protocol:json-object "a" "x")))
                      (ag-ui-protocol:make-state-delta-event
                       :delta (list (ag-ui-protocol:json-object
                                     "op" "replace" "path" "/count" "value" 2)
                                    (ag-ui-protocol:json-object
                                     "op" "add" "path" "/nested/b" "value" "y")))))))
    (ok (eql 2 (gethash "count" (ag-ui-client:agent-state-value state))))
    (ok (equal "y" (gethash "b" (gethash "nested"
                                         (ag-ui-client:agent-state-value state)))))
    (ok (equal "x" (gethash "a" (gethash "nested"
                                         (ag-ui-client:agent-state-value state)))))))

(defun %self-copies (n)
  (loop repeat n
        collect (ag-ui-protocol:json-object "op" "copy" "from" "/a" "path" "/a/-")))

(deftest state-delta-growth-is-bounded
  (let* ((start (ag-ui-protocol:json-object "a" (vector 1)))
         (state (ag-ui-client:make-agent-state :value start)))
    (ok (signals (ag-ui-client:apply-event
                  state (ag-ui-protocol:make-state-delta-event
                         :delta (%self-copies 30)))
                 'ag-ui-client:state-patch-error))
    (ok (eq start (ag-ui-client:agent-state-value state)) "state unchanged")
    (ok (typep (make-condition 'ag-ui-client:state-patch-error)
               'ag-ui-protocol:ag-ui-error))
    (let ((ag-ui-client:*max-patch-operations* 5))
      (ok (signals (ag-ui-client:apply-event
                    state (ag-ui-protocol:make-state-delta-event
                           :delta (loop repeat 6
                                        collect (ag-ui-protocol:json-object
                                                 "op" "test" "path" "/a/0" "value" 1))))
                   'ag-ui-client:state-patch-error)))
    (ag-ui-client:apply-event
     state (ag-ui-protocol:make-state-delta-event :delta (%self-copies 3)))
    (ok (= 4 (length (gethash "a" (ag-ui-client:agent-state-value state))))
        "small copies still apply")))

(deftest patch-errors-are-ag-ui-errors
  (let* ((start (ag-ui-protocol:json-object "a" 1))
         (state (ag-ui-client:make-agent-state :value start)))
    (ok (signals (ag-ui-client:apply-event
                  state (ag-ui-protocol:make-state-delta-event
                         :delta (list (ag-ui-protocol:json-object
                                       "op" "remove" "path" "/missing"))))
                 'ag-ui-client:state-patch-error))
    (ok (eq start (ag-ui-client:agent-state-value state))))
  (let ((state (ag-ui-client:reduce-events
                (%run (ag-ui-protocol:make-activity-snapshot-event
                       :message-id "a1" :activity-type "PLAN"
                       :content (ag-ui-protocol:json-object "a" (vector 1)))))))
    (ok (signals (ag-ui-client:apply-event
                  state (ag-ui-protocol:make-activity-delta-event
                         :message-id "a1" :activity-type "PLAN"
                         :patch (%self-copies 30)))
                 'ag-ui-client:state-patch-error))))

(deftest state-snapshot-replaces-rather-than-merges
  (let ((state (ag-ui-client:reduce-events
                (%run (ag-ui-protocol:make-state-snapshot-event
                       :snapshot (ag-ui-protocol:json-object "a" 1 "b" 2))
                      (ag-ui-protocol:make-state-snapshot-event
                       :snapshot (ag-ui-protocol:json-object "a" 9))))))
    (ok (eql 9 (gethash "a" (ag-ui-client:agent-state-value state))))
    (ng (nth-value 1 (gethash "b" (ag-ui-client:agent-state-value state))))))

(deftest messages-snapshot-keeps-untouched-client-side-roles
  ;; A backend that tracks no reasoning omits it, and the client must not lose
  ;; the reasoning it already has.
  (let* ((state (ag-ui-client:reduce-events
                 (%run (ag-ui-protocol:make-reasoning-message-start-event
                        :message-id "r1")
                       (ag-ui-protocol:make-reasoning-message-content-event
                        :message-id "r1" :delta "why")
                       (ag-ui-protocol:make-reasoning-message-end-event
                        :message-id "r1")
                       (ag-ui-protocol:make-messages-snapshot-event
                        :messages (list (ag-ui-protocol:make-ag-ui-message
                                         :id "u1" :role "user" :content "hi"))))))
         (roles (mapcar #'ag-ui-protocol:ag-ui-message-role
                        (ag-ui-client:agent-state-messages state))))
    (ok (member "user" roles :test #'equal))
    (ok (member "reasoning" roles :test #'equal)))
  ;; But a snapshot that does carry reasoning is authoritative for that role.
  (let* ((state (ag-ui-client:reduce-events
                 (%run (ag-ui-protocol:make-reasoning-message-start-event
                        :message-id "r1")
                       (ag-ui-protocol:make-reasoning-message-content-event
                        :message-id "r1" :delta "old")
                       (ag-ui-protocol:make-reasoning-message-end-event
                        :message-id "r1")
                       (ag-ui-protocol:make-messages-snapshot-event
                        :messages (list (ag-ui-protocol:make-ag-ui-message
                                         :id "r2" :role "reasoning"
                                         :content "new"))))))
         (messages (ag-ui-client:agent-state-messages state)))
    (ok (= 1 (length messages)))
    (ok (equal "new" (ag-ui-client:message-text (first messages))))))

(deftest reduce-tracks-activity
  (let* ((state (ag-ui-client:reduce-events
                 (%run (ag-ui-protocol:make-activity-snapshot-event
                        :message-id "a1" :activity-type "PLAN"
                        :content (ag-ui-protocol:json-object "step" 1))
                       (ag-ui-protocol:make-activity-delta-event
                        :message-id "a1" :activity-type "PLAN"
                        :patch (list (ag-ui-protocol:json-object
                                      "op" "replace" "path" "/step" "value" 2))))))
         (activity (find "activity" (ag-ui-client:agent-state-messages state)
                         :key #'ag-ui-protocol:ag-ui-message-role :test #'equal)))
    (ok activity)
    (ok (equal "PLAN" (ag-ui-protocol:ag-ui-message-activity-type activity)))
    (ok (eql 2 (gethash "step" (ag-ui-protocol:ag-ui-message-content activity))))))

(deftest reduce-surfaces-run-error-and-interrupts
  (let ((errored (ag-ui-client:reduce-events
                  (list (ag-ui-protocol:make-run-started-event
                         :thread-id "t" :run-id "r")
                        (ag-ui-protocol:make-run-error-event :message "boom")))))
    (ok (eq :error (ag-ui-client:agent-state-status errored)))
    (ok (equal "boom" (ag-ui-client:agent-state-error-message errored))))
  (let ((paused (ag-ui-client:reduce-events
                 (list (ag-ui-protocol:make-run-started-event
                        :thread-id "t" :run-id "r")
                       (ag-ui-protocol:make-run-interrupted-event
                        :thread-id "t" :run-id "r"
                        :interrupts (list (ag-ui-protocol:make-interrupt
                                           :id "int-1" :reason "tool_call"
                                           :tool-call-id "c1")))))))
    (ok (eq :interrupted (ag-ui-client:agent-state-status paused)))
    (ok (= 1 (length (ag-ui-client:agent-state-interrupts paused))))
    (ok (equal "int-1" (ag-ui-protocol:interrupt-id
                        (first (ag-ui-client:agent-state-interrupts paused)))))))

;;; Capabilities

(deftest capabilities-omit-what-is-not-declared
  ;; Tri-state is the whole point: absent must not become false on the wire.
  (let* ((caps (ag-ui-protocol:make-agent-capabilities
                :transport (make-instance 'ag-ui-protocol:transport-capabilities
                                          :streaming t)))
         (json (ag-ui-protocol:decode-json
                (ag-ui-protocol:encode-json
                 (ag-ui-protocol:encode-agent-capabilities caps)))))
    (ok (gethash "streaming" (gethash "transport" json)))
    (ng (nth-value 1 (gethash "tools" json)))
    (ng (nth-value 1 (gethash "websocket" (gethash "transport" json))))))

(deftest capabilities-roundtrip
  (let* ((caps (ag-ui-protocol:make-agent-capabilities
                :identity (make-instance 'ag-ui-protocol:identity-capabilities
                                         :name "desk" :version "1.2.0")
                :human-in-the-loop (make-instance
                                    'ag-ui-protocol:human-in-the-loop-capabilities
                                    :interrupts t :approve-with-edits t)
                :execution (make-instance 'ag-ui-protocol:execution-capabilities
                                          :max-iterations 12)))
         (back (ag-ui-protocol:decode-agent-capabilities
                (ag-ui-protocol:encode-json
                 (ag-ui-protocol:encode-agent-capabilities caps)))))
    (ok (equal "desk" (ag-ui-protocol:identity-name
                       (ag-ui-protocol:capabilities-identity back))))
    (ok (equal "1.2.0" (ag-ui-protocol:identity-version
                        (ag-ui-protocol:capabilities-identity back))))
    (ok (ag-ui-protocol:hitl-interrupts-p
         (ag-ui-protocol:capabilities-human-in-the-loop back)))
    (ok (eql 12 (ag-ui-protocol:execution-max-iterations
                 (ag-ui-protocol:capabilities-execution back))))))

(deftest bare-agent-declares-only-what-it-knows
  (let ((caps (ag-ui-protocol:get-capabilities
               (ag-ui-protocol:make-ag-ui-agent :name "demo"))))
    (ok (equal "demo" (ag-ui-protocol:identity-name
                       (ag-ui-protocol:capabilities-identity caps))))
    (ok (ag-ui-protocol:transport-streaming-p
         (ag-ui-protocol:capabilities-transport caps)))
    ;; It has no tools and no opinion about them, so it claims neither.
    (ng (ag-ui-protocol:capabilities-tools caps))))

(deftest capability-catalogue-bridge-round-trips
  ;; A catalogue of markers derives a document; the document registers markers.
  (let ((catalogue (capability-protocol:make-catalogue :llm)))
    (capability-protocol:register-capability
     catalogue (make-instance 'capability-protocol:llm-tools-capability))
    (capability-protocol:register-capability
     catalogue (make-instance 'capability-protocol:llm-thinking-capability))
    (capability-protocol:register-capability
     catalogue (make-instance 'capability-protocol:llm-vision-capability))
    (let ((caps (ag-ui-protocol/capability:capabilities-from-catalogue catalogue)))
      (ok (ag-ui-protocol:tools-supported-p (ag-ui-protocol:capabilities-tools caps)))
      (ok (ag-ui-protocol:reasoning-supported-p
           (ag-ui-protocol:capabilities-reasoning caps)))
      (ok (ag-ui-protocol:multimodal-image-p
           (ag-ui-protocol:multimodal-input
            (ag-ui-protocol:capabilities-multimodal caps))))
      ;; Nothing said about audio, so the field stays absent rather than false.
      (ng (ag-ui-protocol:multimodal-audio-p
           (ag-ui-protocol:multimodal-input
            (ag-ui-protocol:capabilities-multimodal caps))))
      ;; ...and back in: a remote agent becomes queryable like a local backend.
      (let* ((remote (capability-protocol:make-catalogue :llm))
             (names (ag-ui-protocol/capability:register-agent-capabilities
                     remote caps)))
        (ok (member :llm-tools names))
        (ok (member :llm-vision names))
        (ok (capability-protocol:capability-supported-p remote :llm-tools))
        (ok (capability-protocol:capability-supported-p remote :llm-thinking))
        (ng (capability-protocol:capability-supported-p remote :llm-audio))))))

(deftest reduced-messages-feed-back-as-input
  ;; The round trip that makes the reducer worth having: fold a run, hand the
  ;; messages straight back as the next turn's input.
  (let* ((state (ag-ui-client:reduce-events
                 (apply #'%run (%text-message "m1" "hello"))))
         (input (ag-ui-protocol:make-run-agent-input
                 :thread-id "t" :run-id "r2"
                 :messages (append (ag-ui-client:agent-state-messages state)
                                   (list (ag-ui-protocol:make-ag-ui-message
                                          :id "u2" :role "user" :content "more")))))
         (back (ag-ui-protocol:decode-run-agent-input
                (ag-ui-protocol:encode-json
                 (ag-ui-protocol:encode-run-agent-input input)))))
    (ok (= 2 (length (ag-ui-protocol:run-agent-input-messages back))))
    (ok (equal "hello" (ag-ui-protocol:ag-ui-message-content
                        (aref (ag-ui-protocol:run-agent-input-messages back) 0))))
    (ok (equal "more" (ag-ui-protocol:ag-ui-message-content
                       (aref (ag-ui-protocol:run-agent-input-messages back) 1))))))
