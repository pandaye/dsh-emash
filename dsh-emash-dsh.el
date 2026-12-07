;;; dsh-emash-dsh.el --- HTTP RPC, auth, and WebSocket mux client for dsh -*- lexical-binding: t; -*-

;; Author: dsh-emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, ai, dsh

;;; Commentary:
;; Thin transport client for DeepSeek Harness (`dsh web`):
;; - Server lifecycle: probe, auto-start `dsh web --no-open', launch-token
;;   exchange (`/?token=...' -> `dsh-auth-*' cookie), and optional install
;; - Unary Remote RPC (`POST /api/<namespace>/<method>`) with client-request /
;;   server-response envelopes
;; - Minimal RFC 6455 WebSocket client over `/api/remote.mux' multiplexing:
;;   - Host core streams: `session/control', `workspace/follow', `$events'
;;   - Per-chat streams: `session/follow' (snapshot, event, assistant-stream)

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url)
(require 'url-parse)

(defgroup dsh-emash nil
  "TUI-friendly Emacs client for DeepSeek Harness (dsh)."
  :group 'tools
  :prefix "dsh-emash-")

(defcustom dsh-emash-base-url "http://127.0.0.1:3080"
  "Base URL of the dsh web server (optionally including `?token=...')."
  :type 'string
  :group 'dsh-emash)

(defcustom dsh-emash-executable "dsh"
  "Path or command name of the DeepSeek Harness (`dsh') CLI binary."
  :type 'string
  :group 'dsh-emash)

(defcustom dsh-emash-server-auto-start t
  "When non-nil, auto-start a local `dsh web --no-open' server when needed."
  :type 'boolean
  :group 'dsh-emash)

(defcustom dsh-emash-server-wait-seconds 30
  "Maximum seconds to wait for a managed `dsh web' server to become ready."
  :type 'integer
  :group 'dsh-emash)

(defcustom dsh-emash-server-auth-token nil
  "Launch token for an external `dsh web' server (`token=' query value).
Leave nil for a managed server (captured from `*dsh-emash-server*')."
  :type '(choice (const :tag "Auto-capture / prompt as needed" nil)
                 (string :tag "Launch token"))
  :group 'dsh-emash)

(defcustom dsh-emash-server-install-command
  '("npm" "install" "-g" "@deepseek-ai/dsh")
  "Command used to install `dsh' on demand when missing from `exec-path'."
  :type '(repeat string)
  :group 'dsh-emash)

(defvar url-http-response-status)

;;; Internal state

(defvar dsh-emash-dsh--server-process nil
  "Managed `dsh web' server process, if started by `dsh-emash'.")

(defvar dsh-emash-dsh--auth-cookie nil
  "Minted `dsh-auth-*=...' cookie string (unibyte), or nil.")

(defvar dsh-emash-dsh--captured-token nil
  "Launch token captured from `*dsh-emash-server*' output.")

(defvar dsh-emash-dsh--rpc-counter 0
  "Monotonic RPC / stream request counter.")

(defvar dsh-emash-dsh--host-process nil
  "Client-wide WS process for `session/control', `workspace/follow', `$events'.")

(defvar dsh-emash-dsh--host-ready nil
  "Non-nil once the host WebSocket upgrade completed.")

(defvar dsh-emash-dsh--host-reconnect-timer nil
  "Reconnect timer for the host WebSocket.")

(defvar-local dsh-emash--follow-process nil
  "Buffer-local `session/follow' WebSocket process.")

(defvar-local dsh-emash--follow-reconnect-timer nil
  "Buffer-local reconnect timer for `session/follow'.")

(defvar dsh-emash-dsh--client-id nil
  "Current `$events' generation `clientId' from the `ready' frame.")

(defvar dsh-emash-dsh--rpc-fn nil
  "Optional test override (METHOD ARGS CALLBACK) bypassing HTTP transport.")

(defvar dsh-emash-dsh--ensure-fn nil
  "Optional test override (CALLBACK) bypassing server probe/start.")

(defvar dsh-emash-dsh--connect-follow-fn nil
  "Optional test override (CHAT-BUF SESSION-ID &optional LOAD-ALL) for follow.")

(defvar dsh-emash-dsh-session-buffer-fn nil
  "Function (SESSION-ID) returning the live chat buffer for SESSION-ID.")

(defvar dsh-emash-dsh-host-needed-fn nil
  "Function () returning non-nil when the host WebSocket should stay connected.")

(defvar dsh-emash-dsh-interaction-handler nil
  "Function (EVENT-NAME EVENT-ID AGENT-ID REQUEST) for `$events' waterfalls.")

(defvar dsh-emash-dsh-interaction-cancel-fn nil
  "Function (EVENT-ID) called when `$events' cancels a pending waterfall.")

(defvar dsh-emash-dsh-generation-retired-fn nil
  "Function () called when `$events' rotates to a new `clientId'.")

(defvar dsh-emash-dsh-commands-changed-fn nil
  "Function () called when `$events' emits `commands/change'.")

(defvar dsh-emash-dsh-session-event-fn nil
  "Function (EVENT-NAME ARGS) called for `api-session/*' host emits.")

(defvar dsh-emash-dsh-projection-fn nil
  "Function (SESSION-ID KEY VAL) called for `session/control' projection updates.")

(defvar dsh-emash-dsh-follow-snapshot-fn nil
  "Function (CHAT-BUF SNAPSHOT) called when `session/follow' delivers `snapshot'.")

(defvar dsh-emash-dsh-follow-event-fn nil
  "Function (CHAT-BUF EVENT) called when `session/follow' delivers `event'.")

(defvar dsh-emash-dsh-follow-stream-fn nil
  "Function (CHAT-BUF FRAME) called on `session/follow' `assistant-stream'.")

(defvar dsh-emash-dsh--ws-filter-fn
  (lambda (proc chunk)
    (dsh-emash-dsh--ws-filter proc chunk))
  "Bytecode closure for `set-process-filter'.")

(defvar dsh-emash-dsh--ws-sentinel-fn
  (lambda (proc ev)
    (dsh-emash-dsh--ws-sentinel proc ev))
  "Bytecode closure for `set-process-sentinel'.")

;;; JSON & URL helpers

(defun dsh-emash-dsh--hash-get (obj key &optional default)
  "Fetch string/symbol KEY from hash-table or alist OBJ, or return DEFAULT."
  (cond
   ((hash-table-p obj)
    (gethash key obj default))
   ((consp obj)
    (let* ((sym (if (symbolp key) key (intern key)))
           (str (if (stringp key) key (symbol-name key)))
           (cell (or (assq sym obj) (assoc str obj))))
      (if cell (cdr cell) default)))
   (t default)))

(defun dsh-emash-dsh--ht (&rest kvs)
  "Build a string-keyed hash-table from alternating KEY VAL pairs in KVS."
  (let ((ht (make-hash-table :test 'equal)))
    (while kvs
      (puthash (pop kvs) (pop kvs) ht))
    ht))

(defun dsh-emash-dsh--next-id (prefix)
  "Return a unique ID string prefixed with PREFIX."
  (setq dsh-emash-dsh--rpc-counter (1+ dsh-emash-dsh--rpc-counter))
  (format "%s-%d-%d" prefix dsh-emash-dsh--rpc-counter (truncate (float-time))))

(defun dsh-emash-dsh--base-url ()
  "Return normalized `dsh-emash-base-url' without `?token=' or trailing slash."
  (let* ((raw (or dsh-emash-base-url "http://127.0.0.1:3080"))
         (q (string-match-p "\\?" raw))
         (base (if q (substring raw 0 q) raw)))
    (if (and (> (length base) 0) (string-suffix-p "/" base))
        (substring base 0 -1)
      base)))

(defun dsh-emash-dsh--token-from-url (url)
  "Extract `token=' query parameter from URL, or nil."
  (ignore-errors
    (let* ((parsed (url-generic-parse-url url))
           (query (cdr (url-path-and-query parsed)))
           (val (and query (cdr (assoc "token" (url-parse-query-string query))))))
      (cond
       ((stringp val) val)
       ((and (consp val) (stringp (car val))) (car val))
       (t nil)))))

(defun dsh-emash-dsh--host-port ()
  "Return (HOST . PORT) parsed from `dsh-emash-base-url'."
  (let* ((parsed (url-generic-parse-url (dsh-emash-dsh--base-url)))
         (default-port (if (equal (url-type parsed) "https") 443 80)))
    (cons (or (url-host parsed) "127.0.0.1")
          (or (url-port parsed) default-port))))

(defun dsh-emash-dsh--host-name ()
  "Return host without IPv6 brackets for socket connections."
  (let ((host (car (dsh-emash-dsh--host-port))))
    (if (and (> (length host) 2)
             (eq (aref host 0) ?\[)
             (eq (aref host (1- (length host))) ?\]))
        (substring host 1 -1)
      host)))

(defun dsh-emash-dsh--local-host-p ()
  "Return non-nil when `dsh-emash-base-url' targets loopback."
  (member (downcase (dsh-emash-dsh--host-name))
          '("127.0.0.1" "localhost" "::1" "0.0.0.0")))

(defun dsh-emash-dsh--basic-auth-header ()
  "Return (\"Authorization\" . \"Basic ...\") if base URL has userinfo, else nil."
  (let* ((parsed (url-generic-parse-url (dsh-emash-dsh--base-url)))
         (user (url-user parsed))
         (pass (url-password parsed)))
    (when (and user (not (string-empty-p user)))
      (cons "Authorization"
            (concat "Basic "
                    (base64-encode-string
                     (encode-coding-string (concat user ":" (or pass "")) 'utf-8)
                     t))))))

(defun dsh-emash-dsh-error-message (err)
  "Format a dsh RPC / transport error ERR as a human-readable string."
  (cond
   ((hash-table-p err)
    (let ((msg (gethash "message" err))
          (code (gethash "code" err)))
      (cond
       ((and msg code) (format "%s (%s)" msg code))
       (msg msg)
       (code (format "%s" code))
       (t (json-serialize err)))))
   ((consp err)
    (or (alist-get 'message err) (format "%S" err)))
   ((stringp err) err)
   ((null err) "no response")
   (t (format "%S" err))))

;;; Authentication & server probing

(defun dsh-emash-dsh--managed-p ()
  "Return non-nil when our managed `dsh web' process is alive for base URL."
  (and (processp dsh-emash-dsh--server-process)
       (process-live-p dsh-emash-dsh--server-process)
       (equal (process-get dsh-emash-dsh--server-process 'dsh-server-base)
              (dsh-emash-dsh--base-url))))

(defun dsh-emash-dsh--capture-token ()
  "Scan `*dsh-emash-server*' for a `token=' URL printed by `dsh web'."
  (let ((buf (and (dsh-emash-dsh--managed-p)
                  (process-buffer dsh-emash-dsh--server-process))))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (save-excursion
          (goto-char (point-min))
          (when (re-search-forward "\\(?:\\?\\|&\\)token=\\([A-Za-z0-9_-]+\\)" nil t)
            (let ((tok (match-string 1)))
              (unless (equal tok dsh-emash-dsh--captured-token)
                (setq dsh-emash-dsh--captured-token tok
                      dsh-emash-dsh--auth-cookie nil))
              tok)))))))

(defun dsh-emash-dsh--resolve-token ()
  "Return the best known launch token, or nil."
  (or (and (dsh-emash-dsh--managed-p)
           (or (dsh-emash-dsh--capture-token)
               dsh-emash-dsh--captured-token))
      (when (and (stringp dsh-emash-server-auth-token)
                 (not (string-empty-p dsh-emash-server-auth-token)))
        dsh-emash-server-auth-token)
      (dsh-emash-dsh--token-from-url dsh-emash-base-url)))

(defun dsh-emash-dsh--cookie-unibyte (cookie)
  "Normalize COOKIE to a unibyte string for `url' and raw sockets."
  (when cookie
    (if (multibyte-string-p cookie)
        (encode-coding-string cookie 'utf-8)
      cookie)))

(defun dsh-emash-dsh--raw-http-get (req-path timeout-secs)
  "Send raw HTTP/1.0 GET REQ-PATH to plain host/port; return response or nil."
  (let* ((hp (dsh-emash-dsh--host-port))
         (host (dsh-emash-dsh--host-name))
         (host-header (car hp))
         (port (cdr hp))
         (auth (dsh-emash-dsh--basic-auth-header))
         (buf (generate-new-buffer " *dsh-emash-raw-http*")))
    (unwind-protect
        (ignore-errors
          (let ((proc (open-network-stream "dsh-emash-http" buf host port
                                           :type 'plain :coding 'binary)))
            (set-process-query-on-exit-flag proc nil)
            (set-process-sentinel proc #'ignore)
            (set-process-filter
             proc (lambda (_p chunk)
                    (when (buffer-live-p buf)
                      (with-current-buffer buf
                        (goto-char (point-max))
                        (insert chunk)))))
            (process-send-string
             proc (concat (format "GET %s HTTP/1.0\r\nHost: %s:%d\r\n"
                                  req-path host-header port)
                          (if auth (format "%s: %s\r\n" (car auth) (cdr auth)) "")
                          "\r\n"))
            (let ((deadline (+ (float-time) timeout-secs)))
              (while (and (process-live-p proc)
                          (with-current-buffer buf
                            (not (string-match-p "\r?\n\r?\n" (buffer-string))))
                          (< (float-time) deadline))
                (accept-process-output proc 0.1)))
            (when (process-live-p proc)
              (delete-process proc))
            (with-current-buffer buf (buffer-string))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(defun dsh-emash-dsh--probe ()
  "Return `200', `401', or nil by probing `GET /' on `dsh-emash-base-url'."
  (let* ((base (dsh-emash-dsh--base-url))
         (https-p (equal (url-type (url-generic-parse-url base)) "https")))
    (if https-p
        (ignore-errors
          (let* ((url-request-noninteractive t)
                 (buf (url-retrieve-synchronously (concat base "/") t nil 5)))
            (when (buffer-live-p buf)
              (unwind-protect
                  (with-current-buffer buf
                    (goto-char (point-min))
                    (when (re-search-forward "^HTTP/[0-9.]+ \\([0-9]+\\)" nil t)
                      (let ((code (match-string 1)))
                        (and (member code '("200" "401")) code))))
                (kill-buffer buf)))))
      (when-let* ((raw (dsh-emash-dsh--raw-http-get "/" 2.0)))
        (when (string-match "^HTTP/1\\.[01] \\([0-9]+\\)" raw)
          (let ((code (match-string 1 raw)))
            (and (member code '("200" "401")) code)))))))

(defun dsh-emash-dsh--exchange-token (token)
  "Exchange launch TOKEN at `/?token=TOKEN' for a `dsh-auth-*' cookie."
  (let* ((base (dsh-emash-dsh--base-url))
         (https-p (equal (url-type (url-generic-parse-url base)) "https"))
         (cookie nil))
    (if https-p
        (ignore-errors
          (let ((url-request-method "GET")
                (url-request-data nil)
                (url-request-extra-headers nil)
                (url-request-noninteractive t)
                (url-max-redirections 0))
            (when-let* ((buf (url-retrieve-synchronously
                              (concat base "/?token=" (url-hexify-string token))
                              t t 5)))
              (unwind-protect
                  (with-current-buffer buf
                    (goto-char (point-min))
                    (when (re-search-forward
                           "^Set-Cookie:[ \t]*\\(dsh-auth-[_A-Za-z0-9-]+=[^;\r\n]+\\)"
                           nil t)
                      (setq cookie (match-string-no-properties 1))))
                (kill-buffer buf)))))
      (when-let* ((raw (dsh-emash-dsh--raw-http-get
                        (concat "/?token=" (url-hexify-string token)) 3.0)))
        (when (string-match "\r?\n\r?\n" raw)
          (let ((headers (substring raw 0 (match-beginning 0))))
            (when (string-match
                   "^Set-Cookie:[ \t]*\\(dsh-auth-[_A-Za-z0-9-]+=[^;\r\n]+\\)"
                   headers)
              (setq cookie (match-string 1 headers)))))))
    (when cookie
      (setq dsh-emash-dsh--auth-cookie (dsh-emash-dsh--cookie-unibyte cookie)))
    dsh-emash-dsh--auth-cookie))

(defun dsh-emash-dsh--auth-headers (&optional include-basic)
  "Return list of HTTP headers for authenticated requests to `dsh web'."
  (unless dsh-emash-dsh--auth-cookie
    (when-let* ((tok (dsh-emash-dsh--resolve-token)))
      (dsh-emash-dsh--exchange-token tok)))
  (let ((basic (and include-basic (dsh-emash-dsh--basic-auth-header)))
        (cookie (dsh-emash-dsh--cookie-unibyte dsh-emash-dsh--auth-cookie)))
    (delq nil (list basic (and cookie (cons "Cookie" cookie))))))

(defun dsh-emash-dsh--launch-server ()
  "Spawn a managed `dsh web --host H --port P --no-open' process."
  (when (process-live-p dsh-emash-dsh--server-process)
    (user-error "A managed dsh server is already running"))
  (let* ((bin (or (executable-find dsh-emash-executable)
                  (if (and (not noninteractive)
                           (y-or-n-p
                            (format "Cannot find `%s'.  Install via `%s'? "
                                    dsh-emash-executable
                                    (string-join dsh-emash-server-install-command " "))))
                      (let* ((buf (get-buffer-create "*dsh-emash-install*"))
                             (proc (make-process
                                    :name "dsh-emash-install"
                                    :buffer buf
                                    :noquery t
                                    :command dsh-emash-server-install-command)))
                        (while (process-live-p proc)
                          (accept-process-output proc 0.1))
                        (or (executable-find dsh-emash-executable)
                            (user-error "Install finished but `%s' not found; see `*dsh-emash-install*'"
                                        dsh-emash-executable)))
                    (user-error "Cannot find `%s' in PATH" dsh-emash-executable))))
         (hp (dsh-emash-dsh--host-port))
         (buf (get-buffer-create "*dsh-emash-server*")))
    (with-current-buffer buf (erase-buffer))
    (setq dsh-emash-dsh--captured-token nil
          dsh-emash-dsh--auth-cookie nil
          dsh-emash-dsh--server-process
          (make-process
           :name "dsh-emash-server"
           :buffer buf
           :noquery t
           :command (list bin "web"
                          "--host" (dsh-emash-dsh--host-name)
                          "--port" (number-to-string (cdr hp))
                          "--no-open")
           :sentinel (lambda (p _ev)
                       (when (memq (process-status p) '(exit signal))
                         (when (eq p dsh-emash-dsh--server-process)
                           (setq dsh-emash-dsh--server-process nil))))))
    (process-put dsh-emash-dsh--server-process 'dsh-server-base
                 (dsh-emash-dsh--base-url))
    (set-process-query-on-exit-flag dsh-emash-dsh--server-process nil)
    dsh-emash-dsh--server-process))

(defun dsh-emash-dsh-stop-server ()
  "Stop the managed `dsh web' process started by `dsh-emash', if any."
  (interactive)
  (when (process-live-p dsh-emash-dsh--server-process)
    (delete-process dsh-emash-dsh--server-process)
    (setq dsh-emash-dsh--server-process nil
          dsh-emash-dsh--captured-token nil
          dsh-emash-dsh--auth-cookie nil)
    t))

(defun dsh-emash-dsh--teardown ()
  "Clean up managed server and host socket on Emacs exit."
  (dsh-emash-dsh-host-disconnect)
  (dsh-emash-dsh-stop-server))

(add-hook 'kill-emacs-hook #'dsh-emash-dsh--teardown)

(defun dsh-emash-dsh-ensure (callback)
  "Ensure the `dsh web' server is alive and authenticated, then call CALLBACK.
CALLBACK receives (OK ERR-OR-NIL)."
  (cond
   ((functionp dsh-emash-dsh--ensure-fn)
    (funcall dsh-emash-dsh--ensure-fn callback))
   ((or noninteractive (functionp dsh-emash-dsh--rpc-fn))
    (funcall callback t nil))
   (t
    (condition-case err
        (let ((status (dsh-emash-dsh--probe)))
          (cond
           (status
            (when (equal status "401")
              (unless (dsh-emash-dsh--auth-headers)
                (let ((tok (read-string
                            (format "dsh launch token for %s (from `dsh web:' URL): "
                                    (dsh-emash-dsh--base-url))
                            dsh-emash-server-auth-token)))
                  (when (string-empty-p tok)
                    (user-error "No launch token provided"))
                  (unless (dsh-emash-dsh--exchange-token tok)
                    (user-error "dsh token exchange failed"))
                  (setq dsh-emash-server-auth-token tok))))
            (dsh-emash-dsh-host-ensure)
            (funcall callback t nil))
           ((and (dsh-emash-dsh--local-host-p) dsh-emash-server-auto-start)
            (unless (dsh-emash-dsh--managed-p)
              (dsh-emash-dsh--launch-server))
            (let ((deadline (+ (float-time) dsh-emash-server-wait-seconds))
                  (timer nil))
              (setq timer
                    (run-at-time
                     0.2 0.2
                     (lambda ()
                       (let ((st (dsh-emash-dsh--probe)))
                         (cond
                          ((and st (or (equal st "200")
                                       (dsh-emash-dsh--capture-token)))
                           (cancel-timer timer)
                           (dsh-emash-dsh--auth-headers)
                           (dsh-emash-dsh-host-ensure)
                           (funcall callback t nil))
                          ((not (dsh-emash-dsh--managed-p))
                           (cancel-timer timer)
                           (funcall callback nil
                                    "dsh server exited during startup; see `*dsh-emash-server*'"))
                          ((>= (float-time) deadline)
                           (cancel-timer timer)
                           (funcall callback nil
                                    (format "dsh server did not become ready within %ds; see `*dsh-emash-server*'"
                                            dsh-emash-server-wait-seconds))))))))))
           (t
            (funcall callback nil
                     (format "dsh server not reachable at %s"
                             (dsh-emash-dsh--base-url))))))
      (error (funcall callback nil (error-message-string err)))))))

;;; Unary HTTP RPC (`POST /api/<namespace>/<method>')

(defun dsh-emash-dsh-rpc-async (method args callback)
  "Call dsh unary RPC METHOD with ARGS (hash-table/alist or nil) asynchronously.
CALLBACK receives (OK VALUE-OR-ERROR)."
  (if (functionp dsh-emash-dsh--rpc-fn)
      (funcall dsh-emash-dsh--rpc-fn method args callback)
    (let* ((base (dsh-emash-dsh--base-url))
           (url (format "%s/api/%s" base method))
           (rpc-id (dsh-emash-dsh--next-id "rpc"))
           (payload (dsh-emash-dsh--ht
                     "type" "client-request"
                     "rpcId" rpc-id
                     "method" method
                     "payload" (dsh-emash-dsh--ht
                                "args" (or args (make-hash-table :test 'equal)))))
           (body (encode-coding-string (json-serialize payload) 'utf-8))
           (url-request-noninteractive t)
           (url-request-method "POST")
           (url-proxy-services (if (dsh-emash-dsh--local-host-p)
                                   nil
                                 url-proxy-services))
           (url-request-extra-headers
            (append '(("Content-Type" . "application/json"))
                    (dsh-emash-dsh--auth-headers)))
           (url-request-data body)
           (origin (current-buffer)))
      (condition-case err
          (url-retrieve
           url
           (lambda (status)
             (let ((http-err (plist-get status :error))
                   (http-code (bound-and-true-p url-http-response-status))
                   (resp-buf (current-buffer))
                   (ok nil)
                   (val nil))
               (unwind-protect
                   (cond
                    (http-err
                     (when (or (eql http-code 401)
                               (and (listp http-err) (eql (nth 2 http-err) 401)))
                       (setq dsh-emash-dsh--auth-cookie nil))
                     (setq val (format "HTTP error calling %s: %S" method http-err)))
                    (t
                     (condition-case parse-err
                         (progn
                           (goto-char (point-min))
                           (re-search-forward "\r?\n\r?\n")
                           (delete-region (point-min) (point))
                           (unless enable-multibyte-characters
                             (let ((txt (decode-coding-string
                                         (buffer-substring (point-min) (point-max))
                                         'utf-8)))
                               (erase-buffer)
                               (set-buffer-multibyte t)
                               (insert txt)))
                           (let* ((env (json-parse-string (buffer-string)
                                                          :object-type 'hash-table))
                                  (res (dsh-emash-dsh--hash-get env "result")))
                             (if (eq (dsh-emash-dsh--hash-get res "ok") t)
                                 (setq ok t
                                       val (dsh-emash-dsh--hash-get res "value"))
                               (setq ok nil
                                     val (or (dsh-emash-dsh--hash-get res "error")
                                             (dsh-emash-dsh--hash-get env "error")
                                             env)))))
                       (error
                        (setq ok nil
                              val (format "Failed to decode %s response: %s"
                                          method (error-message-string parse-err)))))))
                 (when (buffer-live-p resp-buf)
                   (kill-buffer resp-buf)))
               (when (functionp callback)
                 (if (buffer-live-p origin)
                     (with-current-buffer origin
                       (funcall callback ok val))
                   (funcall callback ok val)))))
           nil t t)
        (error
         (when (functionp callback)
           (funcall callback nil (error-message-string err))))))))

;;; RFC 6455 WebSocket + `/api/remote.mux' transport

(defun dsh-emash-dsh--ws-encode-frame (opcode payload)
  "Encode PAYLOAD into a masked RFC 6455 client frame with OPCODE."
  (let* ((raw (or payload ""))
         (bytes (if (multibyte-string-p raw)
                    (string-to-unibyte (encode-coding-string raw 'utf-8))
                  raw))
         (len (length bytes))
         (mask (apply #'unibyte-string (cl-loop repeat 4 collect (random 256))))
         (b0 (logior 128 opcode))
         (hdr (cond
               ((< len 126)
                (unibyte-string b0 (logior 128 len)))
               ((< len 65536)
                (unibyte-string b0 254 (logand (ash len -8) 255) (logand len 255)))
               (t
                (concat (unibyte-string b0 255)
                        (apply #'unibyte-string
                               (cl-loop for shift from 56 downto 0 by 8
                                        collect (logand (ash len (- shift)) 255)))))))
         (masked (copy-sequence bytes)))
    (dotimes (i len)
      (aset masked i (logxor (aref masked i) (aref mask (mod i 4)))))
    (concat hdr mask masked)))

(cl-defun dsh-emash-dsh--ws-read-frame (input &optional start)
  "Decode one RFC 6455 frame from unibyte INPUT at START.
Returns (OPCODE FIN PAYLOAD NEXT-OFFSET), or nil if incomplete."
  (let* ((pos (or start 0))
         (total (length input)))
    (when (>= (- total pos) 2)
      (let* ((b0 (aref input pos))
             (b1 (aref input (1+ pos)))
             (fin (/= 0 (logand b0 128)))
             (opcode (logand b0 15))
             (masked (/= 0 (logand b1 128)))
             (size (logand b1 127))
             (offset (+ pos 2)))
        (cond
         ((= size 126)
          (when (< total (+ offset 2)) (cl-return-from dsh-emash-dsh--ws-read-frame nil))
          (setq size (+ (ash (aref input offset) 8) (aref input (1+ offset)))
                offset (+ offset 2)))
         ((= size 127)
          (when (< total (+ offset 8)) (cl-return-from dsh-emash-dsh--ws-read-frame nil))
          (setq size 0)
          (dotimes (i 8)
            (setq size (+ (ash size 8) (aref input (+ offset i)))))
          (setq offset (+ offset 8))))
        (let ((mask (when masked
                      (when (< total (+ offset 4))
                        (cl-return-from dsh-emash-dsh--ws-read-frame nil))
                      (prog1 (substring input offset (+ offset 4))
                        (setq offset (+ offset 4))))))
          (when (< total (+ offset size))
            (cl-return-from dsh-emash-dsh--ws-read-frame nil))
          (let ((payload (substring input offset (+ offset size))))
            (when mask
              (dotimes (i size)
                (aset payload i (logxor (aref payload i) (aref mask (mod i 4))))))
            (list opcode fin payload (+ offset size))))))))

(defun dsh-emash-dsh--ws-send-text (proc text)
  "Send UTF-8 text frame TEXT over live WebSocket PROC."
  (when (and (processp proc) (process-live-p proc))
    (process-send-string proc (dsh-emash-dsh--ws-encode-frame 1 text))))

(defun dsh-emash-dsh-mux-open (proc endpoint args handler)
  "Open logical `/api/remote.mux' stream ENDPOINT with ARGS on PROC.
HANDLER receives (KIND PAYLOAD-OR-ERROR): `item', `error', or `end'."
  (when (and (processp proc) (process-live-p proc))
    (let* ((sid (dsh-emash-dsh--next-id "s"))
           (streams (or (process-get proc 'dsh-mux-streams)
                        (let ((ht (make-hash-table :test 'equal)))
                          (process-put proc 'dsh-mux-streams ht)
                          ht)))
           (msg (dsh-emash-dsh--ht
                 "type" "open"
                 "streamId" sid
                 "endpoint" endpoint
                 "payload" (dsh-emash-dsh--ht
                            "args" (or args (make-hash-table :test 'equal))))))
      (puthash sid handler streams)
      (dsh-emash-dsh--ws-send-text proc (json-serialize msg))
      sid)))

(defun dsh-emash-dsh-mux-cancel (proc stream-id)
  "Cancel logical stream STREAM-ID on PROC."
  (when-let* ((streams (and (processp proc) (process-get proc 'dsh-mux-streams))))
    (remhash stream-id streams))
  (when (and (processp proc) (process-live-p proc) stream-id)
    (dsh-emash-dsh--ws-send-text
     proc (json-serialize (dsh-emash-dsh--ht "type" "cancel" "streamId" stream-id)))))

(defun dsh-emash-dsh--ws-send-handshake (proc)
  "Send HTTP/1.1 WebSocket upgrade to `/api/remote.mux' on PROC."
  (let* ((base (dsh-emash-dsh--base-url))
         (parsed (url-generic-parse-url base))
         (default-port (if (equal (url-type parsed) "https") 443 80))
         (hp (dsh-emash-dsh--host-port))
         (host-header (if (= (cdr hp) default-port)
                          (car hp)
                        (format "%s:%d" (car hp) (cdr hp))))
         (origin (format "%s://%s" (url-type parsed) host-header))
         (seed (format "%s-%s-%s" (float-time) (random) (emacs-pid)))
         (ws-key (base64-encode-string
                  (substring (secure-hash 'sha1 seed nil nil t) 0 16) t))
         (headers (dsh-emash-dsh--auth-headers t))
         (req (concat
               (format "GET /api/remote.mux HTTP/1.1\r\nHost: %s\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: %s\r\nSec-WebSocket-Version: 13\r\nOrigin: %s\r\n"
                       host-header ws-key origin)
               (mapconcat (lambda (h) (format "%s: %s\r\n" (car h) (cdr h)))
                          headers "")
               "\r\n")))
    (process-send-string proc req)))

(defun dsh-emash-dsh--ws-dispatch-json (proc json-str)
  "Parse mux JSON-STR from PROC and invoke the matching stream handler."
  (condition-case err
      (let* ((msg (json-parse-string json-str :object-type 'hash-table))
             (sid (dsh-emash-dsh--hash-get msg "streamId"))
             (type (dsh-emash-dsh--hash-get msg "type"))
             (streams (process-get proc 'dsh-mux-streams))
             (handler (and sid (hash-table-p streams) (gethash sid streams))))
        (when (functionp handler)
          (pcase type
            ("item"
             (funcall handler 'item (dsh-emash-dsh--hash-get msg "value")))
            ("error"
             (remhash sid streams)
             (funcall handler 'error (dsh-emash-dsh--hash-get msg "error")))
            ("end"
             (remhash sid streams)
             (funcall handler 'end nil)))))
    (error
     (message "dsh-emash: WebSocket decode error: %s" (error-message-string err)))))

(defun dsh-emash-dsh--ws-consume (proc)
  "Decode and dispatch all complete RFC 6455 frames buffered on PROC."
  (let ((input (or (process-get proc 'dsh-ws-input) ""))
        (offset 0)
        (frame nil))
    (while (and (not (process-get proc 'dsh-ws-retired))
                (setq frame (dsh-emash-dsh--ws-read-frame input offset)))
      (setq offset (nth 3 frame))
      (let ((opcode (nth 0 frame))
            (fin (nth 1 frame))
            (payload (nth 2 frame)))
        (cond
         ((= opcode 9)
          (when (process-live-p proc)
            (process-send-string proc (dsh-emash-dsh--ws-encode-frame 10 payload))))
         ((= opcode 10) nil)
         ((= opcode 8)
          (process-put proc 'dsh-ws-retired t)
          (when (process-live-p proc)
            (delete-process proc)))
         ((or (= opcode 1) (= opcode 0))
          (let ((frags (cons payload (unless (= opcode 1)
                                       (process-get proc 'dsh-ws-frags)))))
            (if fin
                (progn
                  (process-put proc 'dsh-ws-frags nil)
                  (dsh-emash-dsh--ws-dispatch-json
                   proc (decode-coding-string (apply #'concat (nreverse frags)) 'utf-8)))
              (process-put proc 'dsh-ws-frags frags)))))))
    (process-put proc 'dsh-ws-input (substring input offset))))

(defun dsh-emash-dsh--ws-filter (proc chunk)
  "Accumulate incoming bytes CHUNK on WebSocket PROC."
  (unless (process-get proc 'dsh-ws-retired)
    (let ((input (concat (or (process-get proc 'dsh-ws-input) "")
                         (string-to-unibyte chunk))))
      (if (process-get proc 'dsh-ws-ready)
          (progn
            (process-put proc 'dsh-ws-input input)
            (dsh-emash-dsh--ws-consume proc))
        (when-let* ((hdr-end (string-match "\r\n\r\n" input)))
          (if (string-match-p "\\`HTTP/[0-9.]+ 101" input)
              (progn
                (process-put proc 'dsh-ws-ready t)
                (process-put proc 'dsh-ws-input (substring input (+ hdr-end 4)))
                (when-let* ((on-open (process-get proc 'dsh-ws-on-open)))
                  (funcall on-open proc))
                (dsh-emash-dsh--ws-consume proc))
            (when (string-match-p "\\`HTTP/[0-9.]+ 401" input)
              (setq dsh-emash-dsh--auth-cookie nil))
            (process-put proc 'dsh-ws-retired t)
            (when (process-live-p proc)
              (delete-process proc))))))))

(defun dsh-emash-dsh--ws-sentinel (proc event)
  "Handle WebSocket PROC connection/close EVENT."
  (cond
   ((string-match-p "open" event)
    (unless (process-get proc 'dsh-ws-handshake-sent)
      (process-put proc 'dsh-ws-handshake-sent t)
      (dsh-emash-dsh--ws-send-handshake proc)))
   ((memq (process-status proc) '(closed exit signal failed))
    (unless (process-get proc 'dsh-ws-notified-close)
      (process-put proc 'dsh-ws-notified-close t)
      (when-let* ((on-close (process-get proc 'dsh-ws-on-close)))
        (funcall on-close proc))))))

(defun dsh-emash-dsh--ws-connect (name on-open on-close)
  "Open an async WebSocket to `/api/remote.mux' with NAME, ON-OPEN, ON-CLOSE."
  (let* ((base (dsh-emash-dsh--base-url))
         (parsed (url-generic-parse-url base))
         (https-p (equal (url-type parsed) "https"))
         (hp (dsh-emash-dsh--host-port))
         (host (dsh-emash-dsh--host-name))
         (port (cdr hp))
         (buf (generate-new-buffer (format " *%s*" name)))
         (url-proxy-services nil)
         (proc nil))
    (with-current-buffer buf (set-buffer-multibyte nil))
    (setq proc (open-network-stream
                name buf host port
                :type (if https-p 'tls 'plain)
                :nowait t))
    (set-process-query-on-exit-flag proc nil)
    (set-process-coding-system proc 'no-conversion 'no-conversion)
    (process-put proc 'dsh-ws-input "")
    (process-put proc 'dsh-ws-ready nil)
    (process-put proc 'dsh-ws-on-open on-open)
    (process-put proc 'dsh-ws-on-close on-close)
    (process-put proc 'dsh-mux-streams (make-hash-table :test 'equal))
    (set-process-filter proc dsh-emash-dsh--ws-filter-fn)
    (set-process-sentinel proc dsh-emash-dsh--ws-sentinel-fn)
    (when (eq (process-status proc) 'open)
      (process-put proc 'dsh-ws-handshake-sent t)
      (dsh-emash-dsh--ws-send-handshake proc))
    proc))

;;; Host core mux (`session/control', `workspace/follow', `$events')

(defun dsh-emash-dsh--handle-events-frame (frame)
  "Handle one `$events' logical FRAME hash-table."
  (let ((type (dsh-emash-dsh--hash-get frame "type")))
    (pcase type
      ("ready"
       (let ((cid (dsh-emash-dsh--hash-get frame "clientId")))
         (when (and dsh-emash-dsh--client-id
                    (not (equal cid dsh-emash-dsh--client-id))
                    (functionp dsh-emash-dsh-generation-retired-fn))
           (funcall dsh-emash-dsh-generation-retired-fn))
         (setq dsh-emash-dsh--client-id cid)))
      ("emit"
       (let ((ev (dsh-emash-dsh--hash-get frame "event"))
             (args (dsh-emash-dsh--hash-get frame "args")))
         (cond
          ((equal ev "commands/change")
           (when (functionp dsh-emash-dsh-commands-changed-fn)
             (funcall dsh-emash-dsh-commands-changed-fn)))
          ((and (stringp ev) (string-prefix-p "api-session/" ev)
                (functionp dsh-emash-dsh-session-event-fn))
           (funcall dsh-emash-dsh-session-event-fn ev args)))))
      ("waterfall"
       (let* ((ev (dsh-emash-dsh--hash-get frame "event"))
              (eid (dsh-emash-dsh--hash-get frame "eventId"))
              (aid (dsh-emash-dsh--hash-get frame "agentId"))
              (req (dsh-emash-dsh--hash-get frame "request"))
              (chat (and aid (functionp dsh-emash-dsh-session-buffer-fn)
                         (funcall dsh-emash-dsh-session-buffer-fn aid))))
         (if (and eid (buffer-live-p chat)
                  (functionp dsh-emash-dsh-interaction-handler))
             (funcall dsh-emash-dsh-interaction-handler ev eid aid req)
           ;; Not owned by an open chat buffer: pass to next taker immediately.
           (when (and eid dsh-emash-dsh--client-id)
             (dsh-emash-dsh-events-result
              dsh-emash-dsh--client-id eid (dsh-emash-dsh--ht "kind" "next")
              (lambda (_ok _v) nil))))))
      ("cancel"
       (when-let* ((eid (dsh-emash-dsh--hash-get frame "eventId")))
         (when (functionp dsh-emash-dsh-interaction-cancel-fn)
           (funcall dsh-emash-dsh-interaction-cancel-fn eid)))))))

(defun dsh-emash-dsh--handle-control-frame (frame)
  "Handle one `session/control' logical FRAME hash-table."
  (let ((type (dsh-emash-dsh--hash-get frame "type")))
    (pcase type
      ("baseline"
       (let ((projs (dsh-emash-dsh--hash-get
                     (dsh-emash-dsh--hash-get frame "value")
                     "projections")))
         (when (and (hash-table-p projs)
                    (functionp dsh-emash-dsh-projection-fn))
           (maphash
            (lambda (sid entry)
              (let ((vals (dsh-emash-dsh--hash-get entry "values")))
                (when (hash-table-p vals)
                  (maphash
                   (lambda (k v)
                     (funcall dsh-emash-dsh-projection-fn sid k v))
                   vals))))
            projs))))
      ("projection"
       (let ((sid (dsh-emash-dsh--hash-get frame "sessionId"))
             (changes (dsh-emash-dsh--hash-get frame "changes")))
         (when (and sid (functionp dsh-emash-dsh-projection-fn))
           (if (sequencep changes)
               ;; dsh 0.2.2 batched projection changes
               (seq-doseq (ch changes)
                 (funcall dsh-emash-dsh-projection-fn
                          sid
                          (dsh-emash-dsh--hash-get ch "key")
                          (dsh-emash-dsh--hash-get ch "val")))
             ;; dsh 0.1.7–0.2.1 single-key projection frame
             (when-let* ((k (dsh-emash-dsh--hash-get frame "key")))
               (funcall dsh-emash-dsh-projection-fn
                        sid k (dsh-emash-dsh--hash-get frame "value"))))))))))

(defun dsh-emash-dsh--host-open-streams (proc)
  "Open core logical streams on connected host WebSocket PROC."
  (setq dsh-emash-dsh--host-ready t)
  (dsh-emash-dsh-mux-open
   proc "$events" nil
   (lambda (kind val)
     (when (eq kind 'item)
       (dsh-emash-dsh--handle-events-frame val))))
  (dsh-emash-dsh-mux-open
   proc "session/control" nil
   (lambda (kind val)
     (when (eq kind 'item)
       (dsh-emash-dsh--handle-control-frame val))))
  (dsh-emash-dsh-mux-open
   proc "workspace/follow" nil
   (lambda (_kind _val) nil)))

(defun dsh-emash-dsh--host-on-close (proc)
  "Handle host WebSocket PROC closure and schedule reconnect if needed."
  (when (eq proc dsh-emash-dsh--host-process)
    (setq dsh-emash-dsh--host-process nil
          dsh-emash-dsh--host-ready nil
          dsh-emash-dsh--client-id nil)
    (when (buffer-live-p (process-buffer proc))
      (kill-buffer (process-buffer proc)))
    (when (and (not noninteractive)
               (functionp dsh-emash-dsh-host-needed-fn)
               (funcall dsh-emash-dsh-host-needed-fn)
               (not (timerp dsh-emash-dsh--host-reconnect-timer)))
      (setq dsh-emash-dsh--host-reconnect-timer
            (run-at-time 1.0 nil
                         (lambda ()
                           (setq dsh-emash-dsh--host-reconnect-timer nil)
                           (when (and (functionp dsh-emash-dsh-host-needed-fn)
                                      (funcall dsh-emash-dsh-host-needed-fn))
                             (dsh-emash-dsh-host-ensure))))))))

(defun dsh-emash-dsh-host-ensure ()
  "Ensure the client-wide host WebSocket is connected."
  (unless (or noninteractive
              (functionp dsh-emash-dsh--rpc-fn)
              (and (processp dsh-emash-dsh--host-process)
                   (process-live-p dsh-emash-dsh--host-process)))
    (condition-case err
        (setq dsh-emash-dsh--host-ready nil
              dsh-emash-dsh--host-process
              (dsh-emash-dsh--ws-connect
               "dsh-emash-host"
               #'dsh-emash-dsh--handle-host-open
               #'dsh-emash-dsh--host-on-close))
      (error
       (message "dsh-emash: host stream connect failed: %s"
                (error-message-string err))))))

(defun dsh-emash-dsh--handle-host-open (proc)
  "Confirm PROC is still the active host socket and open core streams."
  (when (eq proc dsh-emash-dsh--host-process)
    (dsh-emash-dsh--host-open-streams proc)))

(defun dsh-emash-dsh-host-disconnect ()
  "Close the client-wide host WebSocket and cancel any reconnect timer."
  (when (timerp dsh-emash-dsh--host-reconnect-timer)
    (cancel-timer dsh-emash-dsh--host-reconnect-timer)
    (setq dsh-emash-dsh--host-reconnect-timer nil))
  (when-let* ((proc dsh-emash-dsh--host-process))
    (setq dsh-emash-dsh--host-process nil
          dsh-emash-dsh--host-ready nil
          dsh-emash-dsh--client-id nil)
    (process-put proc 'dsh-ws-retired t)
    (when (process-live-p proc) (delete-process proc))
    (when (buffer-live-p (process-buffer proc))
      (kill-buffer (process-buffer proc)))))

;;; Per-chat `session/follow' WebSocket

(defun dsh-emash-dsh-follow-disconnect (chat-buf)
  "Disconnect any `session/follow' WebSocket owned by CHAT-BUF."
  (when (buffer-live-p chat-buf)
    (with-current-buffer chat-buf
      (when-let* ((timer (bound-and-true-p dsh-emash--follow-reconnect-timer)))
        (when (timerp timer) (cancel-timer timer))
        (setq-local dsh-emash--follow-reconnect-timer nil))
      (when-let* ((proc (bound-and-true-p dsh-emash--follow-process)))
        (setq-local dsh-emash--follow-process nil)
        (process-put proc 'dsh-ws-retired t)
        (when (process-live-p proc) (delete-process proc))
        (when (buffer-live-p (process-buffer proc))
          (kill-buffer (process-buffer proc)))))))

(defun dsh-emash-dsh-follow-connect (chat-buf session-id &optional load-all)
  "Connect CHAT-BUF to `session/follow' for SESSION-ID.
When LOAD-ALL is non-nil, requests a larger history window."
  (if (functionp dsh-emash-dsh--connect-follow-fn)
      (funcall dsh-emash-dsh--connect-follow-fn chat-buf session-id load-all)
    (when (buffer-live-p chat-buf)
      (dsh-emash-dsh-follow-disconnect chat-buf)
      (dsh-emash-dsh-host-ensure)
      (unless noninteractive
        (let* ((max-msgs (if load-all 1000 150))
               (min-turns (if load-all 200 25))
               (args (dsh-emash-dsh--ht
                      "request"
                      (dsh-emash-dsh--ht
                       "address" (dsh-emash-dsh--ht
                                  "kind" "session"
                                  "sessionId" session-id)
                       "activate" t
                       "assistantStream" t
                       "maxMessages" max-msgs
                       "turnWindow" (dsh-emash-dsh--ht
                                     "minMessages" 1
                                     "minTurns" min-turns))))
               (proc nil))
          (setq proc
                (dsh-emash-dsh--ws-connect
                 (format "dsh-follow-%s" session-id)
                 (lambda (p)
                   (dsh-emash-dsh-mux-open
                    p "session/follow" args
                    (lambda (kind val)
                      (when (buffer-live-p chat-buf)
                        (pcase kind
                          ('item
                           (pcase (dsh-emash-dsh--hash-get val "type")
                             ("snapshot"
                              (when (functionp dsh-emash-dsh-follow-snapshot-fn)
                                (funcall dsh-emash-dsh-follow-snapshot-fn chat-buf val)))
                             ("event"
                              (when (functionp dsh-emash-dsh-follow-event-fn)
                                (funcall dsh-emash-dsh-follow-event-fn
                                         chat-buf (dsh-emash-dsh--hash-get val "event"))))
                             ("assistant-stream"
                              (when (functionp dsh-emash-dsh-follow-stream-fn)
                                (funcall dsh-emash-dsh-follow-stream-fn
                                         chat-buf (dsh-emash-dsh--hash-get val "frame"))))))
                          ('error
                           (message "dsh follow error: %s"
                                    (dsh-emash-dsh-error-message val)))
                          ('end
                           (when (process-live-p p) (delete-process p))))))))
                 (lambda (p)
                   (when (buffer-live-p (process-buffer p))
                     (kill-buffer (process-buffer p)))
                   (when (buffer-live-p chat-buf)
                     (with-current-buffer chat-buf
                       (when (eq p (bound-and-true-p dsh-emash--follow-process))
                         (setq-local dsh-emash--follow-process nil)
                         (unless (timerp (bound-and-true-p
                                          dsh-emash--follow-reconnect-timer))
                           (setq-local dsh-emash--follow-reconnect-timer
                                       (run-at-time
                                        1.0 nil
                                        (lambda (buf sid)
                                          (when (buffer-live-p buf)
                                            (with-current-buffer buf
                                              (setq-local dsh-emash--follow-reconnect-timer nil)
                                              (dsh-emash-dsh-follow-connect buf sid))))
                                        chat-buf session-id)))))))))
          (with-current-buffer chat-buf
            (setq-local dsh-emash--follow-process proc)))))))

;;; High-level dsh Remote methods

(defun dsh-emash-dsh-session-list (callback)
  "Fetch visible sessions via `session/list'; CALLBACK gets (OK VAL)."
  (dsh-emash-dsh-rpc-async
   "session/list"
   (dsh-emash-dsh--ht "_request" (make-hash-table :test 'equal))
   callback))

(defun dsh-emash-dsh-session-create (cwd callback &optional agent-preset)
  "Create a new session in CWD via `session/create'; CALLBACK gets (OK VAL)."
  (let ((req (dsh-emash-dsh--ht "cwd" (expand-file-name cwd))))
    (when (and (stringp agent-preset) (not (string-empty-p agent-preset)))
      (puthash "agentPreset" agent-preset req))
    (dsh-emash-dsh-rpc-async
     "session/create"
     (dsh-emash-dsh--ht "request" req)
     callback)))

(defun dsh-emash-dsh-session-prompt (session-id request-id text mode callback)
  "Send prompt TEXT with REQUEST-ID and MODE (`queue'/`steer') to SESSION-ID."
  (let* ((tz (or (car (current-time-zone)) 0))
         (zone (if (zerop tz) "UTC"
                 (or (ignore-errors
                       (when (fboundp 'format-time-string) "UTC"))
                     "UTC")))
         (part (dsh-emash-dsh--ht "type" "text" "text" text))
         (req (dsh-emash-dsh--ht
               "requestId" request-id
               "sessionId" session-id
               "mode" (or mode "queue")
               "content" (vector part)
               "clientTimeZone" zone)))
    (dsh-emash-dsh-rpc-async
     "session/prompt"
     (dsh-emash-dsh--ht "request" req)
     callback)))

(defun dsh-emash-dsh-session-cancel (session-id &optional callback)
  "Cancel the running turn in SESSION-ID via `session/cancel'."
  (dsh-emash-dsh-rpc-async
   "session/cancel"
   (dsh-emash-dsh--ht "request" (dsh-emash-dsh--ht "sessionId" session-id))
   (or callback (lambda (_ok _val) nil))))

(defun dsh-emash-dsh-model-catalog (callback)
  "Fetch live model catalog via `session/modelCatalog'."
  (dsh-emash-dsh-rpc-async "session/modelCatalog" nil callback))

(defun dsh-emash-dsh-select-model (session-id provider model effort callback)
  "Set PROVIDER, MODEL, and optional EFFORT for SESSION-ID."
  (let ((req (dsh-emash-dsh--ht
              "sessionId" session-id
              "provider" provider
              "model" model)))
    (when (and (stringp effort) (not (string-empty-p effort)))
      (puthash "reasoningEffort" effort req))
    (dsh-emash-dsh-rpc-async
     "session/selectModel"
     (dsh-emash-dsh--ht "request" req)
     callback)))

(defun dsh-emash-dsh-permission-catalog (callback)
  "Fetch process-level permission preset catalog via `permissionPresets/catalog'."
  (dsh-emash-dsh-rpc-async "permissionPresets/catalog" nil callback))

(defun dsh-emash-dsh-commands-list (session-id callback)
  "Fetch slash command catalog for SESSION-ID via `commands/list'."
  (dsh-emash-dsh-rpc-async
   "commands/list"
   (dsh-emash-dsh--ht "agentId" session-id)
   callback))

(defun dsh-emash-dsh-commands-execute (session-id line callback)
  "Execute slash command LINE on SESSION-ID via `commands/execute'."
  (dsh-emash-dsh-rpc-async
   "commands/execute"
   (dsh-emash-dsh--ht
    "agentId" session-id
    "line" line
    "submittedAttachments" [])
   callback))

(defun dsh-emash-dsh-skills-list (session-id callback)
  "Fetch skill catalog for SESSION-ID via `skills/list'."
  (dsh-emash-dsh-rpc-async
   "skills/list"
   (dsh-emash-dsh--ht "request" (dsh-emash-dsh--ht "sessionId" session-id))
   callback))

(defun dsh-emash-dsh-events-result (client-id event-id outcome callback)
  "Send OUTCOME for waterfall EVENT-ID on CLIENT-ID via `$events/result'."
  (dsh-emash-dsh-rpc-async
   "$events/result"
   (dsh-emash-dsh--ht
    "clientId" client-id
    "eventId" event-id
    "outcome" outcome)
   (or callback (lambda (_ok _v) nil))))

(defun dsh-emash-dsh-question-answer (session-id call-id answers callback)
  "Submit late ANSWERS for continued timed question CALL-ID of SESSION-ID."
  (dsh-emash-dsh-rpc-async
   "userQuestions/answer"
   (dsh-emash-dsh--ht
    "agentId" session-id
    "callId" call-id
    "answer" (dsh-emash-dsh--ht "answers" answers))
   callback))

(defun dsh-emash-dsh-session-rename (session-id title callback)
  "Rename SESSION-ID to TITLE via `session/rename'."
  (dsh-emash-dsh-rpc-async
   "session/rename"
   (dsh-emash-dsh--ht
    "request" (dsh-emash-dsh--ht "sessionId" session-id "title" title))
   callback))

(defun dsh-emash-dsh-archive-session (session-id callback)
  "Archive SESSION-ID via `workspace/archiveSession'."
  (dsh-emash-dsh-rpc-async
   "workspace/archiveSession"
   (dsh-emash-dsh--ht
    "request" (dsh-emash-dsh--ht "sessionId" session-id "stopActivity" t))
   callback))

(provide 'dsh-emash-dsh)
;;; dsh-emash-dsh.el ends here
