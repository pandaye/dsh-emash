;;; dsh-emash-test.el --- Offline ERT unit tests for dsh-emash -*- lexical-binding: t; -*-

;;; Commentary:
;; 100% offline unit tests using mocked dsh RPC / WebSocket mux frames
;; against `emash-core'.  Never spawns `dsh' or performs network requests.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)

(let ((root (file-name-directory
             (directory-file-name
              (file-name-directory (or load-file-name buffer-file-name))))))
  (add-to-list 'load-path root))

(require 'dsh-emash)

(defun dsh-emash-test--json (str)
  "Parse JSON STR into a hash-table."
  (json-parse-string str :object-type 'hash-table))

(ert-deftest dsh-emash-test-ws-frame-roundtrip ()
  "Verify RFC 6455 client frame masking and decoding roundtrip."
  (let* ((msg "{\"type\":\"open\",\"streamId\":\"s1\",\"endpoint\":\"session/follow\"}")
         (encoded (dsh-emash-dsh--ws-encode-frame 1 msg))
         (decoded (dsh-emash-dsh--ws-read-frame encoded 0)))
    (should decoded)
    (should (= (nth 0 decoded) 1))
    (should (eq (nth 1 decoded) t))
    (should (equal (decode-coding-string (nth 2 decoded) 'utf-8) msg))
    (should (= (nth 3 decoded) (length encoded)))))

(ert-deftest dsh-emash-test-control-projections-and-modeline ()
  "Verify dsh batched projections drive `emash-core' mode-line and buffer title."
  (with-temp-buffer
    (dsh-emash-mode)
    (should (derived-mode-p 'emash-mode))
    (let ((dsh-emash--chat-buffers (make-hash-table :test 'equal)))
      (puthash "s1" (current-buffer) dsh-emash--chat-buffers)
      (setq dsh-emash--session-id "s1")
      (dsh-emash-dsh--handle-control-frame
       (dsh-emash-test--json
        "{\"type\":\"projection\",\"sessionId\":\"s1\",\"seq\":10,\"changes\":[{\"key\":\"modelSelection\",\"val\":{\"lastUsed\":{\"provider\":\"deepseek\",\"model\":\"deepseek-reasoner\",\"reasoningEffort\":\"high\"}}},{\"key\":\"permissions\",\"val\":{\"currentValue\":\"workspace-write\"}},{\"key\":\"plan\",\"val\":{\"active\":true,\"pending\":false}},{\"key\":\"contextPressure\",\"val\":{\"pressureTokens\":25000,\"projectedTokens\":26000,\"contextWindow\":131072}},{\"key\":\"title\",\"val\":\"Demo Session\"}]}"))
      (let ((ml (emash-transcript-mode-line)))
        (should (string-prefix-p "<" ml))
        (should (string-suffix-p ">" ml))
        (should (string-match-p "deepseek-reasoner" ml))
        (should (string-match-p "high" ml))
        (should (string-match-p "plan" ml))
        (should (string-match-p "workspace-write" ml))
        (should (string-match-p "20%%" ml)))
      (should (equal (buffer-name) "dsh: Demo Session")))))

(ert-deftest dsh-emash-test-live-turn-tools-diffs-and-footer ()
  "Verify dsh streaming chunks, bash/edit tool cards, and reply footer."
  (with-temp-buffer
    (dsh-emash-mode)
    (dsh-emash-render-handle-event
     (dsh-emash-test--json "{\"type\":\"turn/start\",\"seq\":1,\"time\":1000,\"data\":{\"turn\":1}}"))
    (should emash-transcript--busy)

    (dsh-emash-render-handle-assistant-stream
     (dsh-emash-test--json "{\"type\":\"start\",\"attemptId\":\"s1:1\",\"revision\":1,\"turn\":1,\"step\":1}"))
    (dsh-emash-render-handle-assistant-stream
     (dsh-emash-test--json "{\"type\":\"chunk\",\"attemptId\":\"s1:1\",\"revision\":2,\"index\":0,\"chunk\":{\"type\":\"reasoning-delta\",\"index\":0,\"text\":\"Inspecting files\"}}"))
    (should (string-match-p "✶ Think" (buffer-string)))

    ;; Bash tool call -> result with exit code
    (dsh-emash-render-handle-event
     (dsh-emash-test--json
      "{\"type\":\"tool/call\",\"seq\":2,\"time\":1001,\"data\":{\"turn\":1,\"step\":1,\"callId\":\"c1\",\"name\":\"bash\",\"arguments\":\"{\\\"command\\\":\\\"echo dsh-ok\\\",\\\"description\\\":\\\"Run echo\\\"}\"}}"))
    ;; The newest card is auto-expanded, no manual toggle needed.
    (should (emash-ui-find-fragment "tool-c1"))
    (dsh-emash-render-handle-event
     (dsh-emash-test--json
      "{\"type\":\"tool/result\",\"seq\":3,\"time\":1002,\"data\":{\"turn\":1,\"step\":1,\"message\":{\"role\":\"tool\",\"toolCallId\":\"c1\",\"isError\":false,\"content\":[{\"type\":\"text\",\"text\":\"dsh-ok\\n[exit code: 0]\"}]}}}"))
    (should (string-match-p "\\$ echo dsh-ok" (buffer-string)))
    (should (string-match-p "dsh-ok" (buffer-string)))

    ;; Edit tool call -> result with meta.diffs
    (dsh-emash-render-handle-event
     (dsh-emash-test--json
      "{\"type\":\"tool/call\",\"seq\":4,\"time\":1003,\"data\":{\"turn\":1,\"step\":1,\"callId\":\"ed1\",\"name\":\"edit\",\"arguments\":\"{\\\"file_path\\\":\\\"/tmp/demo.txt\\\",\\\"old_string\\\":\\\"hello\\\",\\\"new_string\\\":\\\"world\\\"}\"}}"))
    (should (emash-ui-find-fragment "tool-ed1"))
    (dsh-emash-render-handle-event
     (dsh-emash-test--json
      "{\"type\":\"tool/result\",\"seq\":5,\"time\":1004,\"data\":{\"turn\":1,\"step\":1,\"message\":{\"role\":\"tool\",\"toolCallId\":\"ed1\",\"isError\":false,\"content\":[{\"type\":\"text\",\"text\":\"Updated\"}]},\"meta\":{\"diffs\":[{\"path\":\"/tmp/demo.txt\",\"oldText\":\"line 1\\nhello\\nline 3\\n\",\"newText\":\"line 1\\nworld\\nline 3\\n\"}]}}}"))
    (let ((txt (buffer-string)))
      (should (string-match-p "- hello" txt))
      (should (string-match-p "\\+ world" txt))
      (should (string-match-p "└ \\+1 -1" txt)))

    ;; Replacement tool/result (pruning) must be ignored
    (dsh-emash-render-handle-event
     (dsh-emash-test--json
      "{\"type\":\"tool/result\",\"seq\":6,\"time\":1005,\"surfaceOp\":{\"op\":\"replace\",\"startSeq\":3,\"endSeq\":3},\"data\":{\"turn\":1,\"step\":1,\"message\":{\"role\":\"tool\",\"toolCallId\":\"c1\",\"isError\":false,\"content\":[{\"type\":\"text\",\"text\":\"PRUNED\"}]}}}"))
    (should-not (string-match-p "PRUNED" (buffer-string)))

    ;; Assistant text delta + settled assistant/message + turn/end
    (dsh-emash-render-handle-assistant-stream
     (dsh-emash-test--json "{\"type\":\"chunk\",\"attemptId\":\"s1:1\",\"revision\":3,\"index\":1,\"chunk\":{\"type\":\"text-delta\",\"index\":1,\"text\":\"Done with **bold**\"}}"))
    (dsh-emash-render-handle-assistant-stream
     (dsh-emash-test--json "{\"type\":\"chunk\",\"attemptId\":\"s1:1\",\"revision\":4,\"index\":2,\"chunk\":{\"type\":\"text-delta\",\"index\":1,\"text\":\" and `code`.\"}}"))
    (dsh-emash-render-handle-event
     (dsh-emash-test--json
      "{\"type\":\"assistant/message\",\"seq\":7,\"time\":1006,\"data\":{\"turn\":1,\"step\":1,\"usage\":{\"inputTokens\":800,\"outputTokens\":42},\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"Done with **bold** and `code`.\"}]}}}"))
    (should (equal emash-transcript--stream-raw "Done with **bold** and `code`."))
    (dsh-emash-render-handle-event
     (dsh-emash-test--json
      "{\"type\":\"turn/end\",\"seq\":8,\"time\":1007,\"data\":{\"turn\":1,\"reason\":{\"kind\":\"completed\"}}}"))
    (should-not emash-transcript--busy)
    (should (string-match-p "Done with bold and code\\." (buffer-string)))
    (should (string-match-p "842 tok (42 out)" (buffer-string)))
    (should (string-match-p "Copy" (buffer-string)))))

(ert-deftest dsh-emash-test-snapshot-replay-and-trimming ()
  "Verify `session/follow' snapshot replay, user source filtering, and turn trimming."
  (let ((emash-max-replay-turns 2))
    (with-temp-buffer
      (dsh-emash-mode)
      (dsh-emash-render-apply-snapshot
       (dsh-emash-test--json
        "{\"cursor\":12,\"hasMore\":false,\"records\":[
          {\"type\":\"event\",\"event\":{\"type\":\"user/message\",\"seq\":1,\"data\":{\"content\":[{\"type\":\"text\",\"text\":\"Turn 1\"}]}}},
          {\"type\":\"event\",\"event\":{\"type\":\"assistant/message\",\"seq\":2,\"data\":{\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"Reply 1\"}]}}}},
          {\"type\":\"event\",\"event\":{\"type\":\"user/message\",\"seq\":3,\"data\":{\"source\":{\"kind\":\"compact-checkpoint\"},\"content\":[{\"type\":\"text\",\"text\":\"HIDDEN CHECKPOINT\"}]}}},
          {\"type\":\"event\",\"event\":{\"type\":\"user/message\",\"seq\":4,\"data\":{\"content\":[{\"type\":\"text\",\"text\":\"Turn 2\"}]}}},
          {\"type\":\"event\",\"event\":{\"type\":\"assistant/message\",\"seq\":5,\"data\":{\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"Reply 2\"}]}}}},
          {\"type\":\"event\",\"event\":{\"type\":\"user/message\",\"seq\":6,\"data\":{\"content\":[{\"type\":\"text\",\"text\":\"Turn 3\"}]}}},
          {\"type\":\"event\",\"event\":{\"type\":\"assistant/message\",\"seq\":7,\"data\":{\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"Reply 3\"}]}}}}
        ],\"projections\":{\"asOfSeq\":12,\"values\":{\"title\":\"Trimmed Chat\"}}}"))
      (let ((txt (buffer-string)))
        (should (string-match-p "1 earlier turn hidden" txt))
        (should-not (string-match-p "Turn 1" txt))
        (should-not (string-match-p "HIDDEN CHECKPOINT" txt))
        (should (string-match-p "Turn 2" txt))
        (should (string-match-p "Reply 3" txt)))
      (should (= dsh-emash--anchor-seq 12)))))

(ert-deftest dsh-emash-test-waterfall-approval-and-question-roundtrip ()
  "Verify `$events' approval/question queuing, auto-approve, and `$events/result'."
  (let ((emash-composer--pending-interactions nil)
        (emash-permission-prompt-policy 'active-chat-only)
        (emash-auto-approve-policy nil)
        (dsh-emash-dsh--client-id "client-42")
        (sent-rpcs nil))
    (let ((dsh-emash-dsh--rpc-fn
           (lambda (method args cb)
             (push (list method args) sent-rpcs)
             (when (functionp cb) (funcall cb t t))))
          (chat-buf (generate-new-buffer " *test-dsh-chat*"))
          (other-buf (generate-new-buffer " *test-dsh-other*")))
      (unwind-protect
          (let ((dsh-emash--chat-buffers (make-hash-table :test 'equal)))
            (puthash "s-bg" chat-buf dsh-emash--chat-buffers)
            (with-current-buffer chat-buf
              (dsh-emash-mode)
              (setq dsh-emash--session-id "s-bg")
              (dsh-emash-render-handle-event
               (dsh-emash-test--json
                "{\"type\":\"tool/call\",\"seq\":1,\"data\":{\"callId\":\"c9\",\"name\":\"bash\",\"arguments\":\"{\\\"command\\\":\\\"git status\\\"}\"}}")))
            ;; User is in another buffer -> approval queues without stealing focus
            (with-current-buffer other-buf
              (dsh-emash-dsh--handle-events-frame
               (dsh-emash-test--json
                "{\"type\":\"waterfall\",\"event\":\"approval/request\",\"eventId\":\"ev-1\",\"agentId\":\"s-bg\",\"request\":{\"toolName\":\"bash\",\"callId\":\"c9\",\"reason\":\"Run git status\",\"displayReason\":{\"en\":\"Run git status\"}}}")))
            (should (= (emash-composer-pending-count chat-buf) 1))
            (should (= (length sent-rpcs) 0))

            ;; Answer manually with mock reader
            (let ((emash-composer-permission-reader
                   (lambda (_p choices)
                     (should (equal choices '("Allow once" "Reject")))
                     "Allow once")))
              (with-current-buffer chat-buf
                (dsh-emash-answer-permission)))
            (should (= (emash-composer-pending-count chat-buf) 0))
            (should (= (length sent-rpcs) 1))
            (let* ((rpc (car sent-rpcs))
                   (args (nth 1 rpc))
                   (outcome (emash-hash-get args "outcome")))
              (should (equal (nth 0 rpc) "$events/result"))
              (should (equal (emash-hash-get args "clientId") "client-42"))
              (should (equal (emash-hash-get args "eventId") "ev-1"))
              (should (equal (emash-hash-get outcome "value") "allowed-once")))

            ;; Auto-approve `rules' approves safe `git status', blocks `rm -rf'
            (should (emash-composer-should-auto-approve-p "bash" "git status" 'rules))
            (should-not (emash-composer-should-auto-approve-p "bash" "git status && rm -rf /tmp/x" 'rules))
            (should-not (emash-composer-should-auto-approve-p "edit" nil 'rules))

            ;; Question waterfall roundtrip
            (let ((emash-composer-question-reader
                   (lambda (_p opts _multi)
                     (should (equal opts '("Yes" "No")))
                     "Yes")))
              (with-current-buffer chat-buf
                (dsh-emash-dsh--handle-events-frame
                 (dsh-emash-test--json
                  "{\"type\":\"waterfall\",\"event\":\"user-questions/request\",\"eventId\":\"ev-q1\",\"agentId\":\"s-bg\",\"request\":{\"questions\":[{\"id\":\"q1\",\"question\":\"Proceed?\",\"options\":[{\"label\":\"Yes\"},{\"label\":\"No\"}]}]}}"))))
            (should (= (length sent-rpcs) 2))
            (let* ((rpc (car sent-rpcs))
                   (args (nth 1 rpc))
                   (outcome (emash-hash-get args "outcome"))
                   (ans (aref (emash-hash-get
                               (emash-hash-get outcome "value") "answers")
                              0)))
              (should (equal (nth 0 rpc) "$events/result"))
              (should (equal (emash-hash-get outcome "kind") "result"))
              (should (equal (emash-hash-get ans "id") "q1"))
              (should (equal (aref (emash-hash-get ans "selected") 0) "Yes"))))
        (kill-buffer chat-buf)
        (kill-buffer other-buf)))))

(ert-deftest dsh-emash-test-input-commands-skills-and-files-capf ()
  "Verify `/` commands+skills CAPF, `@` file CAPF, and prompt history."
  (let* ((tmp-dir (file-name-as-directory (make-temp-file "dsh-capf-" t)))
         (f1 (expand-file-name "alpha.el" tmp-dir)))
    (unwind-protect
        (progn
          (with-temp-file f1 (insert ";; test\n"))
          (with-temp-buffer
            (setq default-directory tmp-dir)
            (dsh-emash-mode)
            (setq dsh-emash--available-commands
                  (vector (dsh-emash-test--json "{\"name\":\"compact\",\"description\":\"Compact context\"}")))
            (setq dsh-emash--available-skills
                  (vector (dsh-emash-test--json "{\"name\":\"review\",\"description\":\"Review code\"}")))
            (emash-composer-record-history "first")
            (emash-composer-replace "draft")
            (emash-composer-history-prev)
            (should (equal (emash-composer-text) "first"))
            (emash-composer-history-next)
            (should (equal (emash-composer-text) "draft"))
            (emash-composer-replace "/")
            (goto-char (point-max))
            (let ((capf (emash-composer-command-capf)))
              (should capf)
              (should (member "/compact" (nth 2 capf)))
              (should (member "/review" (nth 2 capf))))
            (emash-composer-replace "@")
            (goto-char (point-max))
            (let ((fcapf (emash-composer-file-capf)))
              (should fcapf)
              (should (member "alpha.el" (nth 2 fcapf))))))
      (delete-directory tmp-dir t))))

(ert-deftest dsh-emash-test-session-list-render ()
  "Verify dsh session list hides subagents, shows Recents, and groups by cwd."
  (with-temp-buffer
    (emash-session-list-mode)
    (dsh-emash-session-render
     (vector
      (dsh-emash-test--json
       "{\"sessionId\":\"s1\",\"cwd\":\"/tmp/proj-a\",\"running\":true,\"updatedAt\":1764732741000,\"projections\":{\"values\":{\"title\":\"Alpha\"}}}")
      (dsh-emash-test--json
       "{\"sessionId\":\"sub1\",\"cwd\":\"/tmp/proj-a\",\"origin\":\"subagent\",\"updatedAt\":1764732742000}")
      (dsh-emash-test--json
       "{\"sessionId\":\"s2\",\"cwd\":\"/tmp/proj-b\",\"running\":false,\"updatedAt\":\"2026-12-02T01:10:00Z\",\"title\":\"Beta\",\"projections\":{\"values\":{\"title\":null}}}")
      (dsh-emash-test--json
       "{\"sessionId\":\"s3\",\"cwd\":null,\"title\":null}")))
    (let ((txt (buffer-string)))
      (should (string-match-p "Recents" txt))
      (should (string-match-p "Alpha" txt))
      (should (string-match-p "Beta" txt))
      (should (string-match-p "Untitled" txt))
      (should (string-match-p "/tmp/proj-a" txt))
      (should-not (string-match-p "sub1" txt)))))

(defun dsh-emash-test--unfold-all ()
  "Expand every collapsible fragment so folded bodies become visible again.
`emash-core' keeps only the newest process block expanded and folds it once the
reply or the next block starts, so assertions about body text unfold first."
  (let ((ids nil)
        (pos (point-min)))
    (while (< pos (point-max))
      (let* ((state (get-text-property pos 'emash-fragment-state))
             (id (and state (plist-get state :id)))
             (next (or (next-single-property-change pos 'emash-block-id)
                       (point-max))))
        (when (and id (not (member id ids)))
          (push id ids))
        (setq pos next)))
    (dolist (id (nreverse ids))
      (emash-ui-set-fold id nil))))

(defun dsh-emash-test--count-occurrences (needle haystack)
  "Return number of non-overlapping occurrences of NEEDLE in HAYSTACK."
  (let ((count 0)
        (start 0))
    (while (setq start (string-search needle haystack start))
      (setq count (1+ count)
            start (+ start (length needle))))
    count))

(ert-deftest dsh-emash-test-no-duplicate-on-block-end-and-settlement ()
  "Verify `block-end', early flush, `assistant/attempt', and reconnect do not duplicate."
  (with-temp-buffer
    (dsh-emash-mode)
    ;; Turn 1: block-start -> deltas -> block-end(full text)
    (dsh-emash-render-handle-event
     (dsh-emash-test--json "{\"type\":\"turn/start\",\"seq\":1,\"time\":1000,\"data\":{\"turn\":1}}"))
    (dsh-emash-render-handle-assistant-stream
     (dsh-emash-test--json "{\"type\":\"start\",\"attemptId\":\"a1\",\"revision\":1,\"turn\":1,\"step\":1}"))
    (dsh-emash-render-handle-assistant-stream
     (dsh-emash-test--json "{\"type\":\"chunk\",\"attemptId\":\"a1\",\"revision\":2,\"index\":0,\"chunk\":{\"type\":\"block-start\",\"index\":0,\"blockType\":\"reasoning\"}}"))
    (dsh-emash-render-handle-assistant-stream
     (dsh-emash-test--json "{\"type\":\"chunk\",\"attemptId\":\"a1\",\"revision\":3,\"index\":1,\"chunk\":{\"type\":\"reasoning-delta\",\"index\":0,\"text\":\"UNIQUE_THINK\"}}"))
    (dsh-emash-render-handle-assistant-stream
     (dsh-emash-test--json "{\"type\":\"chunk\",\"attemptId\":\"a1\",\"revision\":4,\"index\":2,\"chunk\":{\"type\":\"block-end\",\"index\":0,\"block\":{\"type\":\"reasoning\",\"text\":\"UNIQUE_THINK\"}}}"))
    (dsh-emash-render-handle-assistant-stream
     (dsh-emash-test--json "{\"type\":\"chunk\",\"attemptId\":\"a1\",\"revision\":5,\"index\":3,\"chunk\":{\"type\":\"block-start\",\"index\":1,\"blockType\":\"text\"}}"))
    (dsh-emash-render-handle-assistant-stream
     (dsh-emash-test--json "{\"type\":\"chunk\",\"attemptId\":\"a1\",\"revision\":6,\"index\":4,\"chunk\":{\"type\":\"text-delta\",\"index\":1,\"text\":\"Hello, \"}}"))
    (dsh-emash-render-handle-assistant-stream
     (dsh-emash-test--json "{\"type\":\"chunk\",\"attemptId\":\"a1\",\"revision\":7,\"index\":5,\"chunk\":{\"type\":\"text-delta\",\"index\":1,\"text\":\"UNIQUE_REPLY!\"}}"))
    (dsh-emash-render-handle-assistant-stream
     (dsh-emash-test--json "{\"type\":\"chunk\",\"attemptId\":\"a1\",\"revision\":8,\"index\":6,\"chunk\":{\"type\":\"block-end\",\"index\":1,\"block\":{\"type\":\"text\",\"text\":\"Hello, UNIQUE_REPLY!\"}}}"))
    (emash-transcript-flush-stream t)
    (dsh-emash-render-handle-event
     (dsh-emash-test--json
      "{\"type\":\"assistant/message\",\"seq\":2,\"time\":1005,\"data\":{\"turn\":1,\"step\":1,\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"reasoning\",\"text\":\"UNIQUE_THINK\"},{\"type\":\"text\",\"text\":\"Hello, UNIQUE_REPLY!\"}]}}}"))
    (dsh-emash-render-handle-assistant-stream
     (dsh-emash-test--json "{\"type\":\"end\",\"attemptId\":\"a1\",\"revision\":9,\"index\":7,\"outcome\":{\"kind\":\"committed\",\"eventType\":\"assistant/message\",\"seq\":2}}"))
    (dsh-emash-render-handle-event
     (dsh-emash-test--json "{\"type\":\"turn/end\",\"seq\":3,\"time\":1006,\"data\":{\"turn\":1,\"reason\":{\"kind\":\"completed\"}}}"))

    (dsh-emash-test--unfold-all)
    (let ((txt (buffer-string)))
      (should (= (dsh-emash-test--count-occurrences "Hello, UNIQUE_REPLY!" txt) 1))
      (should (= (dsh-emash-test--count-occurrences "UNIQUE_THINK" txt) 1)))

    ;; Turn 2: abandoned stream + assistant/attempt must not duplicate, and delta-less block-end works
    (dsh-emash-render-handle-event
     (dsh-emash-test--json "{\"type\":\"turn/start\",\"seq\":4,\"time\":2000,\"data\":{\"turn\":2}}"))
    (dsh-emash-render-handle-assistant-stream
     (dsh-emash-test--json "{\"type\":\"start\",\"attemptId\":\"a2\",\"revision\":10,\"turn\":2,\"step\":1}"))
    (dsh-emash-render-handle-assistant-stream
     (dsh-emash-test--json "{\"type\":\"chunk\",\"attemptId\":\"a2\",\"revision\":11,\"index\":0,\"chunk\":{\"type\":\"text-delta\",\"index\":0,\"text\":\"ABORTED_ONCE\"}}"))
    (dsh-emash-render-handle-assistant-stream
     (dsh-emash-test--json "{\"type\":\"end\",\"attemptId\":\"a2\",\"revision\":12,\"index\":1,\"outcome\":{\"kind\":\"abandoned\"}}"))
    (dsh-emash-render-handle-event
     (dsh-emash-test--json
      "{\"type\":\"assistant/attempt\",\"seq\":5,\"time\":2001,\"data\":{\"turn\":2,\"step\":1,\"stream\":[{\"type\":\"text-chunks\",\"index\":0,\"texts\":[\"ABORTED_ONCE\"]}]}}"))
    (dsh-emash-render-handle-assistant-stream
     (dsh-emash-test--json "{\"type\":\"start\",\"attemptId\":\"a3\",\"revision\":13,\"turn\":2,\"step\":1}"))
    (dsh-emash-render-handle-assistant-stream
     (dsh-emash-test--json "{\"type\":\"chunk\",\"attemptId\":\"a3\",\"revision\":14,\"index\":0,\"chunk\":{\"type\":\"block-end\",\"index\":0,\"block\":{\"type\":\"text\",\"text\":\"BLOCK_END_ONLY\"}}}"))
    (dsh-emash-render-handle-event
     (dsh-emash-test--json
      "{\"type\":\"assistant/message\",\"seq\":6,\"time\":2002,\"data\":{\"turn\":2,\"step\":1,\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"BLOCK_END_ONLY\"}]}}}"))
    (dsh-emash-render-handle-event
     (dsh-emash-test--json "{\"type\":\"turn/end\",\"seq\":7,\"time\":2003,\"data\":{\"turn\":2,\"reason\":{\"kind\":\"completed\"}}}"))

    (let ((txt (buffer-string)))
      (should (= (dsh-emash-test--count-occurrences "ABORTED_ONCE" txt) 1))
      (should (= (dsh-emash-test--count-occurrences "BLOCK_END_ONLY" txt) 1)))))


(ert-deftest dsh-emash-agent-start-order ()
  (let* ((emash-agent-allowed-roots (list default-directory))
         (emash-agent-confirm nil)
         (dsh-emash-server-auto-start nil)
         (emash-agent-profiles '(("worker" :backend dsh :model "m" :provider "p"
                                   :effort "high" :access workspace-write)))
         (emash-permission-prompt-policy 'always-queue)
         (emash-composer--pending-interactions nil)
         (dsh-emash--chat-buffers (make-hash-table :test 'equal))
         (cat (dsh-emash-test--json
               "{\"groups\":[{\"id\":\"p\",\"models\":[{\"id\":\"m\",\"reasoning\":{\"efforts\":[{\"id\":\"high\"}]}}]}]}"))
         (snap (dsh-emash-test--json
                "{\"cursor\":1,\"projections\":{\"values\":{\"permissions\":{\"currentValue\":\"workspace-write\"}}}}"))
         selected buf prompts)
    (cl-letf (((symbol-function 'dsh-emash-dsh-ensure) (lambda (cb) (funcall cb t nil)))
              ((symbol-function 'dsh-emash-dsh-session-create)
               (lambda (_ cb &rest _) (funcall cb t (emash-ht "sessionId" "sid"))))
              ((symbol-function 'dsh-emash-dsh-follow-connect) (lambda (b _) (setq buf b)))
              ((symbol-function 'dsh-emash-dsh-model-catalog) (lambda (cb) (funcall cb t cat)))
              ((symbol-function 'dsh-emash-dsh-permission-catalog)
               (lambda (cb) (funcall cb t (emash-ht "options" (vector (emash-ht "value" "workspace-write"))))))
              ((symbol-function 'dsh-emash-dsh-select-model)
               (lambda (_ p m e cb)
                 (setq selected (lambda ()
                                  (funcall cb t (emash-ht "selected" (emash-ht "provider" p "model" m
                                                                               "reasoningEffort" e)))))))
              ((symbol-function 'dsh-emash-dsh-events-result) (lambda (&rest _) nil))
              ((symbol-function 'dsh-emash-dsh-session-prompt)
               (lambda (sid _ text mode cb)
                 (push (list sid text mode) prompts) (funcall cb t nil))))
      (unwind-protect
          (let* ((id (plist-get (emash-agent-delegate "worker" (expand-file-name default-directory) "one") :task_id))
                 (job (emash-agent--get id)))
            (sleep-for .03)
            (funcall dsh-emash-dsh-follow-snapshot-fn buf snap)
            (should-not prompts)
            (funcall selected)
            (funcall dsh-emash-dsh-follow-snapshot-fn buf snap)
            (should (equal prompts '(("sid" "one" "queue"))))
            (emash-agent-send id "two")
            (cl-flet ((event (n type data)
                        (puthash "turn" 1 data)
                        (funcall dsh-emash-dsh-follow-event-fn buf
                                 (emash-ht "seq" n "type" type "data" data))))
              (event 2 "turn/start" (emash-ht))
              (event 3 "assistant/message"
                     (emash-ht "message" (emash-ht "content" (vector (emash-ht "type" "text" "text" "done")))))
              (event 4 "turn/end" (emash-ht "reason" (emash-ht "kind" "completed")))
              (sleep-for .02)
              (when selected (funcall selected))
              (should (equal (plist-get (emash-agent--snapshot job 1) :result) "done"))
              (should (equal (car prompts) '("sid" "two" "queue")))
              (should (= 2 (length prompts)))
              (dsh-emash-input-handle-waterfall "approval/request" "a" "sid" (emash-ht))
              (should (eq (emash-agent-task-status job) 'waiting-user))
              (should (string-search (emash-agent-task-cwd job)
                                     (plist-get (car emash-composer--pending-interactions) :title)))
              (with-current-buffer buf (emash-agent-close))
              (dsh-emash-input-handle-waterfall "approval/request" "late" "sid" (emash-ht))
              (should-not emash-composer--pending-interactions)
              (should (eq (emash-agent-task-status job) 'failed))))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest dsh-emash-agent-reconnect ()
  (let* ((proc (make-pipe-process :name "dsh-test-pipe" :noquery t))
         (dsh-emash-dsh--host-process proc)
         (dsh-emash-dsh--client-id "old")
         retired
         (dsh-emash-dsh-generation-retired-fn (lambda () (setq retired t))))
    (unwind-protect
        (progn
          (dsh-emash-dsh--host-on-close proc)
          (should retired))
      (delete-process proc))))

(ert-deftest dsh-emash-agent-late-approval ()
  (with-temp-buffer
    (let* ((job (make-emash-agent-task :round 1 :status 'waiting-user))
           (emash-agent-current job)
           (dsh-emash-dsh--client-id "client")
           callback)
      (cl-letf (((symbol-function 'dsh-emash-dsh-events-result)
                 (lambda (_cid _id _out cb) (setq callback cb))))
        (dsh-emash--reply-interaction
         (list :buffer (current-buffer) :round 1 :client-id "client") (emash-ht))
        (setf (emash-agent-task-round job) 2 (emash-agent-task-status job) 'running)
        (funcall callback nil nil)
        (should (eq 'running (emash-agent-task-status job)))))))

(ert-deftest dsh-emash-agent-permission-projection ()
  (with-temp-buffer
    (let* ((job (make-emash-agent-task :round 1 :buffer (current-buffer) :status 'starting))
           (dsh-emash--permission-preset "read-only")
           calls)
      (cl-letf (((symbol-function 'dsh-emash-dsh-permission-catalog)
                 (lambda (cb)
                   (funcall cb t (emash-ht "options" (vector (emash-ht "value" "workspace-write"))))))
                ((symbol-function 'dsh-emash-dsh-commands-execute)
                 (lambda (_ cmd cb)
                   (should (equal cmd "/permission workspace-write"))
                   (funcall cb t nil)))
                ((symbol-function 'dsh-emash--worker-prompt)
                 (lambda (_job _n text) (push text calls))))
        (dsh-emash--worker-permission job 1 "hello")
        (should-not calls)
        (dotimes (_ 2)
          (dsh-emash-render-apply-projection "permissions" (emash-ht "currentValue" "workspace-write")))
        (should (equal calls '("hello")))))))

(ert-deftest dsh-emash-agent-pending-replies ()
  (with-temp-buffer
    (let* ((job (make-emash-agent-task :round 1 :status 'waiting-user))
           (emash-agent-current job) (dsh-emash--worker-round 1)
           (dsh-emash-dsh--client-id "client")
           (emash-composer--pending-interactions nil)
           callbacks)
      (cl-letf (((symbol-function 'dsh-emash-dsh-events-result)
                 (lambda (_cid _id _out cb) (push cb callbacks))))
        (dotimes (i 2)
          (dsh-emash--reply-interaction
           (list :buffer (current-buffer) :round 1 :id i :client-id "client") (emash-ht)))
        (funcall (pop callbacks) t nil)
        (should (eq 'waiting-user (emash-agent-task-status job)))
        (funcall (pop callbacks) t nil)
        (should (eq 'running (emash-agent-task-status job)))))))

(ert-deftest dsh-emash-agent-default-effort ()
  "A model with no reasoning options must receive no effort override."
  (with-temp-buffer
    (let* ((profile '(:provider "p" :model "m" :effort "default"))
           (job (make-emash-agent-task :round 1 :status 'starting :profile profile
                                       :buffer (current-buffer)))
           (cat (dsh-emash-test--json
                 "{\"groups\":[{\"id\":\"p\",\"models\":[{\"id\":\"m\"}]}]}"))
           sent)
      (should-error (dsh-emash--worker-model (plist-put (copy-sequence profile) :effort "high") cat))
      (cl-letf (((symbol-function 'dsh-emash-dsh-model-catalog)
                 (lambda (cb) (funcall cb t cat)))
                ((symbol-function 'dsh-emash-dsh-select-model)
                 (lambda (_ p m effort cb)
                   (should-not effort)
                   (funcall cb t (emash-ht "selected" (emash-ht "provider" p "model" m)))))
                ((symbol-function 'dsh-emash--worker-permission)
                 (lambda (_ _n text) (setq sent text))))
        (dsh-emash-agent-send job 1 "hello")
        (should (equal sent "hello"))))))

(provide 'dsh-emash-test)
;;; dsh-emash-test.el ends here
