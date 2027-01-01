;;; aibo-ui-messages.el --- Message, Markdown and file rendering -*- lexical-binding: t -*-

(require 'aibo-ui-base)
(require 'json)
(defvar aibo:history-loaded-p)
(declare-function aibo:resend-message "aibo-ui-input")
(declare-function aibo:render-chat "aibo-ui-chat")
(declare-function aibo:open-chat-link "aibo-ui-chat")
(declare-function aibo:activate "aibo-ui-chat")
(declare-function aibo:render-sidebar "aibo-ui-sidebar")
(declare-function aibo:--echo "aibo-ui-input")
(declare-function aibo:--show-file-beside "aibo-ui-layout")

(defun aibo:--external-file-p (path)
  (or (member (downcase (or (file-name-extension path) ""))
              '("gif" "heic" "html" "htm" "jpeg" "jpg" "mov" "mp3" "mp4"
                "pdf" "png" "svg" "webm" "webp" "zip" "gz" "dmg" "exe"))
      (and (file-readable-p path) (not (file-directory-p path))
           (with-temp-buffer
             (insert-file-contents-literally path nil 0 4096)
             (goto-char (point-min))
             (search-forward "\0" nil t)))))

(defun aibo:--link-target (button)
  "Return BUTTON's resolved (PATH . LINE), without opening or reading files."
  (save-match-data
    (let* ((case-fold-search t)
           (raw (button-get button 'aibo-path))
           (url (string-match-p "\\`\\(?:https?://\\|aibo:\\)" raw))
           (label (button-label button))
           (line (unless url
                   (cond ((string-match "\\`\\(.+\\):\\([1-9][0-9]*\\)\\'" raw)
                          (prog1 (string-to-number (match-string 2 raw))
                            (setq raw (match-string 1 raw))))
                         ((string-match "\\`\\[[^]\n]+:\\([1-9][0-9]*\\)\\](" label)
                          (string-to-number (match-string 1 label))))))
           (cwd (aibo:--get (aibo:--get aibo:buffer-chat "location") "path"))
           (path (if url raw
                   (expand-file-name raw (or cwd default-directory)))))
      (cons path line))))

(defun aibo:--link-at-point ()
  "Return the resolved path or URL of the link under point."
  (when-let* ((button (button-at (point)))
              (path (button-get button 'aibo-path)))
    (car (aibo:--link-target button))))

(defun aibo:copy-link-or-region ()
  "Copy the selected region, or the link target under point."
  (interactive)
  (if (use-region-p)
      (call-interactively #'kill-ring-save)
    (if-let ((path (aibo:--link-at-point)))
        (progn (kill-new path) (aibo:--echo (concat "Copied " path)))
      (call-interactively #'kill-ring-save))))

(defvar-local aibo:link-echo nil)

(defun aibo:--echo-link-at-point ()
  "Show link destinations in the echo area without replacing command feedback."
  (unless (active-minibuffer-window)
    (let ((path (aibo:--link-at-point))
          (message-log-max nil))
      (when (or (not (current-message)) (equal (current-message) aibo:link-echo))
        (cond (path (message "%s" path))
              (aibo:link-echo (message nil))))
      (setq aibo:link-echo path))))

(defun aibo:open-link (button)
  "Open BUTTON's target in cowork mode, honoring :LINE in its path or label.
A line in the target takes precedence over one in the Markdown label."
  (let* ((case-fold-search t)
         (target (aibo:--link-target button))
         (path (car target))
         (line (cdr target)))
    (cond ((string-match-p "\\`aibo:" path) (aibo:open-chat-link path))
          ((string-match-p "\\`https?://" path) (browse-url path))
          ((aibo:--external-file-p path)
           (start-process "aibo-open" nil "open" (expand-file-name path))
           (aibo:--echo (concat "Opened " path)))
          (t (let ((buffer (find-file-noselect path)))
               (setq aibo:page 'file aibo:current-chat nil aibo:opening-chat-id nil)
               (aibo:--show-file-beside (current-buffer) buffer)
               (when line
                 (widen)
                 (goto-char (point-min))
                 (forward-line (1- line)))
               (aibo:--echo (abbreviate-file-name path)))))))

(defun aibo:--buttonize-links (start end)
  (save-excursion
    (goto-char start)
    (while (re-search-forward "\\[\\([^]\n]+\\)\\](\\([^)\n]+\\))" end t)
      (let ((beginning (match-beginning 0))
            (finish (match-end 0))
            (label-start (match-beginning 1))
            (label-end (match-end 1)))
        (unless (get-text-property beginning 'aibo-code)
          (make-text-button beginning finish
                            'follow-link t
                            'face (cons 'aibo:link-face (ensure-list (get-text-property beginning 'face)))
                            'help-echo (match-string-no-properties 2)
                            'aibo-path (match-string-no-properties 2)
                            'action #'aibo:open-link)
          ;; Keep the label as real characters so point can move within it.
          ;; Only the Markdown delimiters and destination are hidden.
          (put-text-property beginning label-start 'display "")
          (put-text-property label-end finish 'display ""))))))

(defun aibo:--fontify-markdown (start end)
  (save-excursion
    (goto-char start)
    (let (fence)
      (while (< (point) end)
        (let* ((beginning (point)) (finish (min end (1+ (line-end-position))))
               (marker (when (looking-at "[ \t]*\\(`\\{3,\\}\\|~\\{3,\\}\\)\\(.*\\)$")
                         (match-string-no-properties 1)))
               (closing (and marker fence (= (aref marker 0) (aref fence 0))
                             (>= (length marker) (length fence))
                             (string-empty-p (string-trim (match-string-no-properties 2))))))
          (cond ((and marker (or (not fence) closing))
                 (setq fence (unless closing marker))
                 (add-text-properties beginning finish '(display "" aibo-code t)))
                (fence
                 (add-face-text-property beginning finish 'aibo:code-face)
                 (put-text-property beginning finish 'aibo-code t)))
          (goto-char finish))))
    (goto-char start)
    (while (re-search-forward "^\\(#\\{1,6\\}\\) +\\(.+\\)$" end t)
      (unless (get-text-property (match-beginning 0) 'aibo-code)
        (put-text-property (match-beginning 1) (match-beginning 2) 'display "")
        (add-face-text-property (match-beginning 2) (match-end 2)
                                '(:inherit aibo:orange-face :weight bold))))
    (goto-char start)
    (while (re-search-forward "`\\([^`\n]+\\)`" end t)
      (unless (get-text-property (match-beginning 0) 'aibo-code)
        (put-text-property (match-beginning 0) (1+ (match-beginning 0)) 'display "")
        (put-text-property (1- (match-end 0)) (match-end 0) 'display "")
        (add-face-text-property (match-beginning 1) (match-end 1) 'aibo:key-face)
        (put-text-property (match-beginning 0) (match-end 0) 'aibo-code t)))
    (goto-char start)
    (while (re-search-forward "\\*\\*\\([^*\n]+\\)\\*\\*" end t)
      (unless (get-text-property (match-beginning 0) 'aibo-code)
        (put-text-property (match-beginning 0) (+ 2 (match-beginning 0)) 'display "")
        (put-text-property (- (match-end 0) 2) (match-end 0) 'display "")
        (add-face-text-property (match-beginning 1) (match-end 1) 'bold)))))

(defun aibo:--fontify-shell (start end)
  "Apply zsh font lock without executing commands or altering literal text."
  (unless aibo:shell-cache (setq aibo:shell-cache (make-hash-table :test #'equal)))
  (let* ((text (buffer-substring-no-properties start end))
         (colored (or (gethash text aibo:shell-cache)
                      (puthash text
                               (with-temp-buffer
                                 (insert text)
                                 (let ((inhibit-message t) (sh-set-shell-hook nil))
                                   (delay-mode-hooks (sh-mode))
                                   (sh-set-shell "zsh" nil nil)
                                   (font-lock-ensure))
                                 (buffer-string))
                               aibo:shell-cache))))
    (aibo:--copy-font-lock start colored)))

(defun aibo:--copy-font-lock (start colored)
  "Copy syntax faces from COLORED while retaining the event background."
  (let ((pos 0))
    (while (< pos (length colored))
      (let ((next (next-single-property-change pos 'face colored (length colored)))
            (face (get-text-property pos 'face colored)))
        (when face
          (add-face-text-property (+ start pos) (+ start next)
                                  `(:inherit ,face :background ,(face-background 'aibo:internal-message-face nil t))))
        (setq pos next)))))

(defun aibo:--insert-diff (diff kind)
  "Render a unified patch; add/delete payloads contain raw whole-file text."
  (let ((start (point)))
    (if (member kind '("add" "delete"))
        (let* ((lines (split-string (string-remove-suffix "\n" diff) "\n"))
               (count (if (string-empty-p diff) 0 (length lines)))
               (adding (equal kind "add")))
          (insert (if adding (format "@@ -0,0 +1,%d @@\n" count)
                    (format "@@ -1,%d +0,0 @@\n" count)))
          (when (> count 0)
            (dolist (line lines) (insert (if adding "+" "-") line "\n"))
            (unless (string-suffix-p "\n" diff) (insert "\\ No newline at end of file\n"))))
      (insert diff)
      (unless (string-suffix-p "\n" diff) (insert "\n")))
    (save-excursion
      (let ((end (point)))
        (goto-char start)
        (while (< (point) end)
          (let ((face (cond ((looking-at "@@") 'aibo:diff-hunk-face)
                            ((looking-at "\\(?:---\\|\\+\\+\\+\\) ") 'aibo:internal-message-face)
                            ((looking-at "+") 'aibo:diff-added-face)
                            ((looking-at "-") 'aibo:diff-removed-face))))
            (when face (add-face-text-property (point) (min end (1+ (line-end-position))) face)))
          (forward-line 1))))))

(defun aibo:--insert-file-changes (item)
  "Insert literal patch details with ordinary file-opening buttons."
  (let ((changes (aibo:--get item "changes")))
    (when-let ((status (aibo:--get item "status")))
      (unless (equal status "completed") (insert status "\n")))
    (if (not changes) (insert "No file details available\n")
      (dolist (change changes)
        (let* ((kind (aibo:--get change "kind"))
               (path (aibo:--get change "path"))
               (moved (and (hash-table-p kind) (aibo:--get kind "move_path"))))
          (insert (or (if (hash-table-p kind) (aibo:--get kind "type") kind) "update") " ")
          (insert-text-button (or path "Unknown file")
                              'face '(aibo:link-face aibo:internal-message-face)
                              'follow-link t 'aibo-path path 'action #'aibo:open-link)
          (when moved
            (insert " → ")
            (insert-text-button moved 'face '(aibo:link-face aibo:internal-message-face)
                                'follow-link t 'aibo-path moved 'action #'aibo:open-link))
          (insert "\n")
          (when-let ((diff (aibo:--get change "diff")))
            (aibo:--insert-diff
             (if moved (string-remove-suffix (concat "\n\nMoved to: " moved) diff) diff)
             (if (hash-table-p kind) (aibo:--get kind "type") kind))))))))

(defun aibo:--message-id (message)
  "Use the protocol identity when a sampled item becomes a stored message."
  (or (aibo:--get (aibo:--get (aibo:--get message "data") "item") "id")
      (aibo:--get message "id")
      (aibo:--get message "content")))

(defun aibo:--insert-json (value)
  (let ((start (point)))
    (insert (json-encode value))
    (json-pretty-print start (point))
    (let ((text (buffer-substring-no-properties start (point))))
      (aibo:--copy-font-lock
       start (with-temp-buffer
               (insert text)
               (delay-mode-hooks (js-json-mode))
               (font-lock-ensure)
               (buffer-string))))
    (insert "\n")))

(defun aibo:--mcp-payload (value)
  "Pretty-print structured payloads, keeping ordinary output literal."
  (when (and (stringp value) (string-match-p "\\`[ \t\n]*[[{]" value))
    (setq value (condition-case nil
                    (json-parse-string value :object-type 'hash-table :array-type 'array
                                       :null-object :null :false-object :false)
                  (error value))))
  (if (stringp value) value
    (with-temp-buffer
      (let ((json-null :null) (json-false :false)) (aibo:--insert-json value))
      (string-remove-suffix "\n" (buffer-string)))))

(defun aibo:--mcp-heading (label)
  (insert "\n" (propertize label 'face '(aibo:muted-face bold)) "\n"))

(defun aibo:--insert-mcp (item)
  "Show the call and its payload, not the protocol envelope or binary data."
  (insert (propertize (string-join (delq nil (list (aibo:--get item "server")
                                                   (aibo:--get item "tool"))) "/")
                      'face 'aibo:blue-face))
  (when-let ((status (aibo:--get item "status"))) (insert " · " status))
  (insert "\n")
  (when-let ((arguments (aibo:--get item "arguments")))
    (aibo:--mcp-heading "arguments")
    (insert (aibo:--mcp-payload arguments) "\n"))
  (when-let ((result (aibo:--get item "result")))
    (let ((parts (mapcar
                  (lambda (part)
                    (let ((resource (aibo:--get part "resource")))
                      (aibo:--mcp-payload
                       (or (aibo:--get part "text") (aibo:--get resource "text")
                           (aibo:--get part "uri") (aibo:--get resource "uri")
                           (format "[%s]" (or (aibo:--get part "type") "content"))))))
                  (aibo:--get result "content"))))
      (when-let ((structured (aibo:--get result "structuredContent")))
        (let ((formatted (aibo:--mcp-payload structured)))
          (unless (member formatted parts) (setq parts (append parts (list formatted))))))
      (when parts
        (aibo:--mcp-heading "result")
        (insert (string-join parts "\n\n") "\n"))
      (when (and (aibo:--get result "isError") (not (aibo:--get item "error")))
        (insert (propertize "error: tool returned an error\n" 'face 'aibo:error-face)))))
  (when-let ((error (aibo:--get item "error")))
    (insert "\n" (propertize (concat "error: " (if (stringp error) error
                                                 (or (aibo:--get error "message") "Tool call failed")))
                             'face 'aibo:error-face) "\n")))

(defun aibo:--approval-p (message)
  (and (equal (aibo:--get message "kind") "event")
       (equal (aibo:--get (aibo:--get message "data") "event") "approval")))

(defun aibo:--decide-approval (button)
  (let* ((id (button-get button 'approval-id))
         (decision (button-get button 'decision))
         (chat-id (button-get button 'chat-id))
         (request (seq-find (lambda (item)
                              (and (equal id (aibo:--get item "id"))
                                   (equal chat-id (aibo:--get item "chat_id"))))
                            aibo:approvals)))
    (unless request (user-error "Approval is no longer available"))
    (when (and (yes-or-no-p (format "%s for %s? " (button-label button)
                                    (aibo:--get request "label")))
               (memq request aibo:approvals))
      (aibo:api--request "POST" (concat "/api/approvals/" id) (list :decision decision)
                         (lambda (_result) (aibo:--echo "Decision sent"))))))

(defun aibo:--insert-approval (chat message)
  (let* ((data (aibo:--get message "data"))
         (id (aibo:--get data "approval_id"))
         (decision (aibo:--get data "decision"))
         (choices (aibo:--get data "choices")))
    ;; Show commands and diffs literally, including any Markdown delimiters.
    (insert (aibo:--get message "content") "\n")
    (cond (decision
           (insert "Decision: " (or (aibo:--get choices decision) decision)))
          ((member id (aibo:--get chat "pending_approval_ids"))
           (maphash (lambda (key label)
                      (insert-text-button (concat "[" label "]")
                                          'face 'aibo:approval-face 'follow-link t
                                          'action #'aibo:--decide-approval
                                          'chat-id (aibo:--get chat "id")
                                          'approval-id id 'decision key)
                      (insert "  "))
                    choices))
          (t (insert "No longer pending")))
    (insert "\n")))

(defun aibo:--human-bytes (bytes)
  (cond ((< bytes 1024) (format "%d B" bytes))
        ((< bytes (* 1024 1024)) (format "%.1f KB" (/ bytes 1024.0)))
        (t (format "%.1f MB" (/ bytes 1048576.0)))))

(defun aibo:--insert-attachment (index path size)
  (insert (format "img%d: " index))
  (insert-text-button (file-name-nondirectory path)
                      'face 'aibo:link-face 'follow-link t
                      'help-echo path 'aibo-path path 'action #'aibo:open-link)
  (when size
    (insert "  " (propertize (aibo:--human-bytes size) 'face 'aibo:muted-face)))
  (insert "\n"))

(defun aibo:--insert-message (chat message)
  (let* ((kind (aibo:--get message "kind"))
         (message-start (point))
         (item (aibo:--get (aibo:--get message "data") "item"))
         (raw-p (member (aibo:--message-id message) aibo:raw-messages))
         (exec-p (and (equal kind "event")
                      (equal (aibo:--get item "type") "commandExecution")))
         (reasoning-p (and (equal kind "event")
                           (equal (or (aibo:--get item "type") (aibo:--get message "content")) "reasoning")))
         (file-p (and (equal kind "event") (equal (aibo:--get item "type") "fileChange")))
         (image-key (pcase (aibo:--get item "type")
                      ("imageView" "path")
                      ("imageGeneration" "savedPath")))
         (mcp-p (equal (aibo:--get item "type") "mcpToolCall"))
         (user-p (string= kind "user"))
         (approval-p (aibo:--approval-p message))
         (delivery (and user-p (aibo:--get (aibo:--get message "data") "submission_state")))
         (sending-p (equal delivery "sending"))
         (error-p (string= kind "error"))
         (internal-p (not (member kind '("user" "assistant" "error"))))
         (header (cond (sending-p (propertize " user " 'face 'aibo:sending-badge-face))
                       (user-p (propertize " user " 'face 'aibo:user-badge-face))
                       (approval-p (propertize " approval " 'face 'aibo:approval-badge-face))
                       (error-p (propertize " error " 'face 'aibo:error-badge-face))
                       (exec-p (propertize " exec " 'face 'aibo:internal-badge-face))
                       (reasoning-p (propertize " reasoning " 'face 'aibo:internal-badge-face))
                       (file-p (propertize " file change " 'face 'aibo:internal-badge-face))
                       (image-key (propertize " image " 'face 'aibo:internal-badge-face))
                       (mcp-p (propertize " mcp " 'face 'aibo:internal-badge-face))
                       (internal-p (propertize (format " %s " (downcase (or kind "message")))
                                               'face 'aibo:internal-badge-face))
                       (t (aibo:--badge chat nil t))))
         (face (cond (sending-p 'aibo:sending-message-face)
                     ((equal delivery "failed") 'aibo:error-message-face)
                     (user-p 'aibo:user-message-face)
                     (approval-p 'aibo:orange-bg-face)
                     (error-p 'aibo:error-message-face)
                     (internal-p 'aibo:internal-message-face)
                     (t (aibo:--message-face chat))))
         (border-face (cond (sending-p 'aibo:muted-face)
                            ((equal delivery "failed") 'aibo:error-face)
                            (user-p 'aibo:blue-face)
                            (approval-p 'aibo:approval-face)
                            (error-p 'aibo:error-face)
                            (internal-p 'aibo:muted-face)
                            ((string= (aibo:--get chat "kind") "bot") 'aibo:purple-face)
                            (t 'aibo:orange-face))))
    (insert header)
    (let ((age (aibo:--relative-time (aibo:--get message "created_at"))))
      (unless (string-empty-p age)
        (insert (propertize (concat " " age) 'face 'aibo:muted-face))))
    (insert "\n")
    (unless (and reasoning-p (not raw-p))
      (let ((start (point))
            (paths (aibo:--get (aibo:--get message "data") "attachments"))
            (metadata (aibo:--get message "attachments"))
            content-start)
        (cl-loop for path in paths for index from 1 do
                 (when (stringp path)
                   (aibo:--insert-attachment
                    index path (or (aibo:--get (pop metadata) "size")
                                   (and delivery (file-attribute-size (file-attributes path)))))))
        (setq content-start (point))
	(cond (approval-p (aibo:--insert-approval chat message))
              ((and paths (string-empty-p (aibo:--get message "content"))))
              (raw-p (if item (aibo:--insert-json item)
                       (insert (or (aibo:--get message "content") "") "\n")))
              (file-p (aibo:--insert-file-changes item))
              (mcp-p (aibo:--insert-mcp item))
              (image-key
               (let ((path (aibo:--get item image-key)))
                 (if (and (stringp path) (file-name-absolute-p path))
                     (insert-text-button (concat "[" (file-name-nondirectory path) "]")
                                         'face 'aibo:link-face 'follow-link t
                                         'help-echo path 'aibo-path path 'aibo-image-preview t
                                         'action #'aibo:open-link)
                   (insert "Image path unavailable"))
                 (insert "\n")))
              (t
               (insert (if exec-p (or (aibo:--get item "command") "Command unavailable")
                         (aibo:--get message "content")) "\n")))
	(add-face-text-property start (point) face t)
	(when (and exec-p (not raw-p)) (aibo:--fontify-shell content-start (point)))
	;; Shell syntax is literal, not Markdown (backticks, #, links, etc.).
	(unless (or raw-p exec-p file-p mcp-p image-key approval-p)
          (aibo:--fontify-markdown content-start (point))
          (aibo:--buttonize-links content-start (point)))
	(let ((end (point)))
          (save-excursion
            (goto-char start)
            (while (< (point) end)
              (let* ((finish (min end (1+ (line-end-position))))
                     (padding-face (or (get-text-property
					(if (and (get-text-property (point) 'aibo-code)
						 (equal (get-text-property (point) 'display) ""))
					    finish (point)) 'face) face))
                     (prefix (concat (propertize "▏" 'face (cons border-face (ensure-list padding-face)))
                                     (propertize " " 'face padding-face))))
		(add-text-properties (point) finish `(line-prefix ,prefix wrap-prefix ,prefix))
		(goto-char finish)))))))
    (when user-p
      (when (equal delivery "failed")
        (insert (or (aibo:--get (aibo:--get message "data") "submission_error")
                    "Could not send message") "\n")
        (add-face-text-property message-start (point) 'aibo:error-face)
        (insert-text-button "[resend message]" 'face 'aibo:error-face
                            'action (lambda (_button) (aibo:resend-message chat message)))
        (insert "\n"))
      (put-text-property message-start (point) 'aibo-goal-message-id (aibo:--get message "id")))
    (insert "\n")
    (put-text-property message-start (point) 'aibo-message-id (aibo:--message-id message))))

(aibo:--define-keymap aibo:hidden-body-map
                      (let ((map (make-sparse-keymap)))
                        (set-keymap-parent map button-map)
                        (define-key map (kbd "RET") #'aibo:activate)
                        (define-key map [return] #'aibo:activate)
                        map))

(defun aibo:--expand-hidden (button)
  "Toggle a group, retaining its identity across chat refreshes."
  (let* ((inhibit-read-only t)
         (expanded (button-get button 'aibo-expanded))
         (ids (mapcar #'aibo:--message-id (button-get button 'aibo-messages)))
         (end (button-get button 'aibo-group-end)))
    (save-excursion
      (put-text-property (1- (button-end button)) (button-end button)
                         'display (if expanded "▸" "▾"))
      (goto-char (+ (button-end button) 2))
      (if expanded
          (progn
            (delete-region (point) end)
            (setq aibo:expanded-groups (seq-difference aibo:expanded-groups ids #'equal)))
        (dolist (message (button-get button 'aibo-messages))
          (aibo:--insert-message aibo:buffer-chat message))
        (add-text-properties (+ (button-end button) 2) (point)
                             `(aibo-hidden-group ,button keymap ,aibo:hidden-body-map))
        (setq aibo:expanded-groups (seq-union ids aibo:expanded-groups #'equal)))
      (set-marker end (point)))
    (button-put button 'aibo-expanded (not expanded))))

(defun aibo:--routine-turn-p (message)
  "Identify bookkeeping, without hiding failures or literal user/assistant text."
  (let* ((data (aibo:--get message "data"))
         (event (aibo:--get data "event")))
    (and (equal (aibo:--get message "kind") "event")
         (or (member (aibo:--get message "content")
                     '("Codex turn started" "Codex turn completed"))
             (member event '("turn_started" "turn/started"))
             (and (equal event "turn/completed")
                  (equal (aibo:--get (aibo:--get data "turn") "status") "completed"))))))

(defun aibo:--insert-messages (chat)
  (when-let ((before (aibo:--get chat "older_before")))
    (insert-text-button "[Load older messages]" 'face 'aibo:hidden-message-face
                        'action (lambda (_button) (aibo:--load-older before)))
    (insert "\n\n"))
  (let ((messages (seq-remove
                   (lambda (message)
                     (or (aibo:--routine-turn-p message)
                         (and (not (equal (aibo:--get message "kind") "error"))
                              (not (aibo:--get (aibo:--get message "data") "hidden_count"))
                              (aibo:--get chat "notice_message_id")
                              (equal (aibo:--get message "id") (aibo:--get chat "notice_message_id")))))
                   (aibo:--get chat "messages")))
        hidden)
    (dolist (message messages)
      (if (or (aibo:--get (aibo:--get message "data") "hidden_count")
              (aibo:--approval-p message)
              (member (aibo:--get message "kind") '("user" "assistant" "error")))
          (progn
            (when hidden
              (aibo:--insert-hidden (nreverse hidden))
              (setq hidden nil))
            (if (aibo:--get (aibo:--get message "data") "hidden_count")
                (aibo:--insert-details message)
              (aibo:--insert-message chat message)))
        (push message hidden)))
    (when hidden (aibo:--insert-hidden (nreverse hidden)))))

(defun aibo:--insert-hidden (messages)
  (let* ((ids (mapcar #'aibo:--message-id messages))
         (group-id (car ids))
         (button (insert-text-button
                  (format "[%d hidden message%s] ▸" (length messages)
                          (if (= (length messages) 1) "" "s"))
                  'face 'aibo:hidden-message-face 'follow-link t
                  'aibo-group-id group-id 'aibo-messages messages
                  'action #'aibo:--expand-hidden)))
    (insert "\n\n")
    (button-put button 'aibo-group-end (copy-marker (point)))
    (when (seq-intersection ids aibo:expanded-groups #'equal)
      (aibo:--expand-hidden button)
      (goto-char (marker-position (button-get button 'aibo-group-end))))))

(defvar-local aibo:detail-cache nil)
(defvar-local aibo:older-loading nil)

(defun aibo:--load-older (before)
  (unless aibo:older-loading
    (setq aibo:older-loading t)
    (let ((buffer (current-buffer)) (id (aibo:--get aibo:buffer-chat "id")))
      (aibo:api--request
       "GET" (format "/api/chats/%s/history?before=%s" id before) nil
       (lambda (page)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (setq aibo:older-loading nil)
             (when (equal before (aibo:--get aibo:buffer-chat "older_before"))
               (let ((chat (copy-hash-table aibo:buffer-chat)))
                 (setq aibo:history-loaded-p t)
                 (puthash "messages" (append (aibo:--get page "messages")
                                             (aibo:--get chat "messages")) chat)
                 (puthash "older_before" (aibo:--get page "older_before") chat)
                 (aibo:render-chat chat t t))))))
       (lambda (_error)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer (setq aibo:older-loading nil)))
         (message "Could not load older messages · press RET to retry"))))))

(defun aibo:--fetch-details (data &optional before)
  (let* ((buffer (current-buffer))
         (first (aibo:--get data "first_id"))
         (last (aibo:--get data "last_id"))
         (count (aibo:--get data "hidden_count"))
         (entry (gethash first aibo:detail-cache))
         (previous (plist-get entry :last))
         (old-count (plist-get entry :count))
         (growth (and count old-count (> count old-count)
                      (not (equal last previous)) (- count old-count)))
         ;; Both endpoints are inclusive. Avoid fetching the previous tool
         ;; output again in the common case of one new message.
         (start (cond ((equal growth 1) last) (growth previous) (t first))))
    ;; A growing range must refresh its newest page before paging backward.
    (unless (equal last previous) (setq before nil))
    (unless (eq (plist-get entry :state) 'loading)
      (puthash first (plist-put (copy-sequence entry) :state 'loading) aibo:detail-cache)
      (aibo:api--request
       "GET" (format "/api/chats/%s/details?first=%s&last=%s%s"
                     (aibo:--get aibo:buffer-chat "id") start last
                     (if before (concat "&before=" before) "")) nil
       (lambda (page)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (let ((messages (aibo:--get page "messages"))
                   (next (aibo:--get page "next_before"))
                   (cached (plist-get entry :messages)))
               ;; Keep older pages unless a burst exceeded the page size.
               (cond (before (setq messages (append cached messages)))
                     ((and growth (<= growth (length messages)))
                      (setq messages (append (seq-take messages growth) cached)
                            next (plist-get entry :next))))
               (puthash first (list :last last :count count :messages messages :next next)
                        aibo:detail-cache))
             ;; The compact body hasn't changed since the request. Repaint
             ;; new arrivals with the same bottom-following rules as chat.
             (when (member first aibo:expanded-groups)
               (setq-local aibo:rendered-body nil)
               (aibo:render-chat aibo:buffer-chat t (not growth))))))
       (lambda (_error)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (puthash first (plist-put entry :state 'error) aibo:detail-cache)
             (aibo:render-chat aibo:buffer-chat t t)))
         (message "Could not load details · press RET to retry"))))))

(defun aibo:--insert-details (message)
  "Keep expanded groups current and leave collapsed groups unloaded."
  (unless aibo:detail-cache (setq aibo:detail-cache (make-hash-table :test #'equal)))
  (let* ((data (aibo:--get message "data"))
         (first (aibo:--get data "first_id"))
         (entry (gethash first aibo:detail-cache))
         (expanded (member first aibo:expanded-groups)))
    ;; A request's callback renders the latest snapshot, catching any growth
    ;; during the request without issuing concurrent fetches or retrying errors.
    (when (and expanded (not (plist-get entry :state))
               (not (equal (plist-get entry :last) (aibo:--get data "last_id"))))
      (aibo:--fetch-details data)
      (setq entry (gethash first aibo:detail-cache)))
    (insert-text-button
     (format "[%s hidden messages] %s" (aibo:--get data "hidden_count") (if expanded "▾" "▸"))
     'face 'aibo:hidden-message-face 'aibo-group-id first
     'action (lambda (_button)
               (if (and expanded (not (eq (plist-get entry :state) 'error)))
                   (setq aibo:expanded-groups (delete first aibo:expanded-groups))
                 (cl-pushnew first aibo:expanded-groups :test #'equal)
                 (when (eq (plist-get entry :state) 'error)
                   (aibo:--fetch-details data (plist-get entry :next))))
               (aibo:render-chat aibo:buffer-chat t t)))
    (insert "\n\n")
    (when expanded
      (cond ((and (eq (plist-get entry :state) 'loading) (not (plist-get entry :messages)))
             (insert "Loading details…\n\n"))
            ((eq (plist-get entry :state) 'error) (insert "Could not load details · RET above to retry\n\n"))
            ((plist-get entry :next)
             (insert-text-button "[Load older details]"
                                 'face 'aibo:hidden-message-face
                                 'action (lambda (_button)
                                           (aibo:--fetch-details data (plist-get entry :next))
                                           (aibo:render-chat aibo:buffer-chat t t)))
             (insert "\n\n")))
      ;; The API pages newest first. Display those pages in transcript order.
      (dolist (detail (reverse (plist-get entry :messages)))
        (unless (aibo:--routine-turn-p detail)
          (aibo:--insert-message aibo:buffer-chat detail))))))

(provide 'aibo-ui-messages)
;;; aibo-ui-messages.el ends here
