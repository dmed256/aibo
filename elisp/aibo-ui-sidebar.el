;;; aibo-ui-sidebar.el --- Notifications and read tracking -*- lexical-binding: t -*-

(require 'aibo-ui-base)
(defvar aibo:chat-row-map)
(declare-function aibo:sidebar-mode "aibo-ui-chat")
(declare-function aibo:render-input "aibo-ui-input")
(declare-function aibo:open-chat-id "aibo-ui-chat")
(declare-function aibo:input-mode "aibo-ui-input")
(declare-function aibo:--sidebar-redisplay "aibo-ui-layout")
(declare-function aibo:--command-chat "aibo-ui-input")

(defvar aibo:pinned-items nil)
(defconst aibo:pin-keys "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ")
(defconst aibo:notification-keys "0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ")

(defun aibo:--bind-sidebar-keys (map prefix keys command)
  (dotimes (index (length keys))
    (let ((item-index index))
      (define-key map (vconcat prefix (list (aref keys index)))
                  (lambda () (interactive) (funcall command item-index))))))

(aibo:--define-keymap aibo:notification-map (make-sparse-keymap))
(aibo:--bind-sidebar-keys aibo:notification-map nil aibo:notification-keys
                          #'aibo:open-notification-index)

(defun aibo:pin-chat ()
  "Pin the current chat or the chat at point above active chats."
  (interactive)
  (aibo:--set-pinned t))

(defun aibo:unpin-chat ()
  "Remove the current chat or the chat at point from pinned chats."
  (interactive)
  (aibo:--set-pinned :false))

(defun aibo:--set-pinned (pinned)
  (let ((id (if (or (derived-mode-p 'aibo:sidebar-mode) (equal (buffer-name) aibo:home-buffer))
                (or (get-text-property (point) 'aibo-chat-id) (user-error "No chat at point"))
              (aibo:--get (aibo:--command-chat) "id"))))
    (aibo:api-update-chat
     id `((pinned . ,pinned))
     (lambda (chat)
       (aibo:refresh-sidebar)
       (message "%s %s" (if (eq pinned t) "Pinned" "Unpinned") (aibo:--chat-label chat))))))

(defun aibo:open-pinned-index (index)
  (interactive "nPinned chat index: ")
  (if-let ((chat (nth index aibo:pinned-items)))
      (aibo:open-chat-id (aibo:--get chat "id"))
    (user-error "No pinned chat at that index")))

(defun aibo:--sidebar-key (keys index)
  (if (< index (length keys)) (char-to-string (aref keys index)) " "))

(defun aibo:--wrap-text (text width)
  "Wrap plain TEXT to WIDTH cells, preferring word boundaries."
  (mapcan
   (lambda (line)
     (let (lines)
       (while (> (string-width line) width)
         (let* ((part (truncate-string-to-width line width))
                (space (string-match " +[^ ]*$" part)))
           (when (and space (> space (/ width 2))) (setq part (substring part 0 space)))
           (push part lines)
           (setq line (string-remove-prefix " " (substring line (length part))))))
       (nreverse (cons line lines))))
   (split-string (replace-regexp-in-string "\t" "        " (or text "")) "\n")))

(defun aibo:--insert-sidebar-chat (index chat body timestamp)
  (let* ((selected (and aibo:current-chat
                        (equal (aibo:--get chat "id") (aibo:--get aibo:current-chat "id"))))
         (start (point))
         (width aibo:sidebar-width)
         (key (aibo:--sidebar-key aibo:notification-keys index))
         (badge (aibo:--badge chat t))
         (time (aibo:--relative-time timestamp)))
    (insert (propertize key 'face 'aibo:muted-face) "  " badge
            (make-string (max 1 (- width 5 (string-width badge) (string-width time))) ?\s)
            (propertize time 'face (if selected 'aibo:selected-muted-face 'aibo:muted-face)) "\n")
    (insert "   " (propertize (aibo:--title-text chat (- width 5))
                              'face 'aibo:orange-face) "\n")
    (dolist (line (aibo:--wrap-text body (- width 5)))
      (insert "   " (propertize line 'face (if selected 'aibo:selected-muted-face 'aibo:muted-face)) "\n"))
    (add-text-properties start (point)
                         `(aibo-chat-id ,(aibo:--get chat "id")
                                        keymap ,aibo:chat-row-map mouse-face highlight))
    (when selected
      (save-excursion
        (goto-char start)
        (while (< (point) (point-max))
          (let ((begin (+ 2 (point))) (end (1+ (line-end-position))))
            (add-face-text-property begin end 'aibo:selected-face t)
            (put-text-property begin (1+ begin) 'display
                               (propertize "▏" 'face '(:inherit aibo:orange-face :background "#24262d"))))
          (forward-line 1))))
    (insert "\n")))

(defun aibo:--insert-compact-chat (index chat pinned)
  (let* ((start (point))
         (selected (equal (aibo:--get chat "id") (aibo:--get aibo:current-chat "id")))
         (prefix (concat (aibo:--sidebar-key (if pinned aibo:pin-keys aibo:notification-keys) index)
                         " " (if selected (propertize "▏" 'face 'aibo:orange-face) " ")
                         (aibo:--badge chat nil t) " "))
         (project (aibo:--get (aibo:--get chat "project") "name"))
         (title (concat (if project (concat project " · ") "") (aibo:--chat-title chat))))
    (insert prefix (propertize (truncate-string-to-width title
                                                         (max 1 (- aibo:sidebar-width 2 (string-width prefix))) nil nil "…")
                               'face 'aibo:muted-face) "\n")
    (add-text-properties start (point)
                         `(aibo-chat-id ,(aibo:--get chat "id")
                                        keymap ,aibo:chat-row-map mouse-face highlight
                                        aibo-pinned ,pinned help-echo ,title))
    (when selected
      (add-face-text-property (+ start 2) (point) 'aibo:selected-face t))))

(defun aibo:--sidebar-section (title items index)
  (setq items (seq-filter (lambda (item) (aibo:--public-chat-p (or (aibo:--get item "chat") item))) items))
  (insert (propertize (concat "# " title "\n") 'face 'aibo:orange-face) "\n")
  (let ((pinned (equal title "PINNED")))
    (if pinned
        (setq aibo:pinned-items items)
      (setq aibo:notification-items (append aibo:notification-items items)))
    (dolist (item items)
      (if-let ((chat (aibo:--get item "chat")))
          (let ((start (point)))
            (aibo:--insert-sidebar-chat index chat (aibo:--get item "body")
                                        (aibo:--get item "created_at"))
            (put-text-property start (point) 'aibo-notification-id (aibo:--get item "id")))
        (aibo:--insert-compact-chat index item pinned))
      (setq index (1+ index))))
  (when (and items (member title '("PINNED" "ACTIVE")))
    (insert "\n"))
  index)

(defun aibo:render-sidebar (sidebar)
  (setq aibo:sidebar sidebar)
  (setq aibo:notification-items nil)
  (with-current-buffer (get-buffer-create aibo:sidebar-buffer)
    (unless (derived-mode-p 'aibo:sidebar-mode) (aibo:sidebar-mode))
    (setq-local header-line-format nil)
    (let* ((inhibit-read-only t)
           (pins (aibo:--get sidebar "pinned"))
           (pin-ids (mapcar (lambda (chat) (aibo:--get chat "id")) pins))
           (active (seq-remove (lambda (chat) (member (aibo:--get chat "id") pin-ids))
                               (aibo:--get sidebar "active")))
           (index 0))
      (aibo:--preserve-view
       (erase-buffer)
       (aibo:--sidebar-section "PINNED" pins 0)
       (setq index (aibo:--sidebar-section "ACTIVE" active 0))
       (setq index (aibo:--sidebar-section
                    "UNREAD" (aibo:--get sidebar "unread") index))
       (aibo:--sidebar-section "READ" (seq-take (aibo:--get sidebar "read")
                                                (max 0 (- 50 index))) index)))
    (dolist (window (get-buffer-window-list (current-buffer) nil t))
      (aibo:--sidebar-redisplay window)))
  (when (get-buffer aibo:input-buffer) (aibo:render-input)))

(defun aibo:refresh-sidebar ()
  (aibo:api-get-sidebar #'aibo:render-sidebar))

(defvar aibo:read-timer nil)
(defvar aibo:viewed-chat-id nil)
(defvar aibo:viewed-since nil)

(defun aibo:--viewed-chat-id ()
  (when (frame-focus-state)
    (with-current-buffer (window-buffer (selected-window))
      (cond (aibo:buffer-chat (aibo:--get aibo:buffer-chat "id"))
            ((and (derived-mode-p 'aibo:input-mode) (eq aibo:page 'chat)
                  aibo:current-chat
                  (get-buffer-window (aibo:--chat-buffer-name aibo:current-chat)))
             (aibo:--get aibo:current-chat "id"))))))

(defun aibo:--read-viewed-chat ()
  (let ((id (aibo:--viewed-chat-id)) (now (float-time)))
    (unless (equal id aibo:viewed-chat-id)
      (setq aibo:viewed-chat-id id aibo:viewed-since now))
    (when (and id aibo:viewed-since (>= (- now aibo:viewed-since) 15))
      (setq aibo:viewed-since now)
      (aibo:api-read-chat-notifications id (lambda (_response) (aibo:refresh-sidebar))))))

(unless (timerp aibo:read-timer)
  (setq aibo:read-timer (run-with-timer 1 1 #'aibo:--read-viewed-chat)))

(defun aibo:open-notification-index (index)
  (interactive "nNotification index: ")
  (let* ((item (nth index aibo:notification-items))
         (chat (or (aibo:--get item "chat") item))
         (chat-id (aibo:--get chat "id")))
    (unless chat (user-error "No notification at that index"))
    (aibo:api-read-chat-notifications chat-id (lambda (_response) (aibo:refresh-sidebar)))
    (aibo:open-chat-id chat-id)))

(provide 'aibo-ui-sidebar)
;;; aibo-ui-sidebar.el ends here
