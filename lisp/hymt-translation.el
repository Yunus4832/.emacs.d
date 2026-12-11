;;; hymt-translation.el --- Translate editor text -*- lexical-binding: t; -*-

(when (executable-find "hymt")
  (require 'json)
  (require 'seq)
  (require 'subr-x)
  (require 'thingatpt)

  (declare-function evil-visual-state-p "evil-states")
  (declare-function evil-visual-range "evil-states")
  (declare-function evil-type "evil-common")
  (declare-function evil-range-beginning "evil-common")
  (declare-function evil-range-end "evil-common")
  (declare-function posframe-workable-p "posframe")
  (declare-function posframe-show "posframe")
  (declare-function posframe-hide "posframe")

  (defvar my/hymt-system-prompt
    "Translate faithfully and naturally. Preserve formatting. Preserve every documentation comment delimiter and XML tag exactly, including the opening and closing lines. Keep XML attributes and code identifiers unchanged. Output only the translation.")

  (defun my/hymt-languages ()
    (let ((path (expand-file-name "hymt/config.toml"
                                  (or (getenv "XDG_CONFIG_HOME") "~/.config")))
          (from "English")
          (to "中文"))
      (when (file-readable-p path)
        (with-temp-buffer
          (insert-file-contents path)
          (while (re-search-forward "^[ \t]*\\(from\\|to\\)[ \t]*=[ \t]*\\(\"\\(?:[^\"\\\\\n]\\|\\\\.\\)*\"\\|[^#\n]+\\)" nil t)
            (let* ((name (match-string 1))
                   (raw (string-trim (match-string 2)))
                   (value (if (string-prefix-p "\"" raw)
                              (ignore-errors (json-parse-string raw))
                            raw)))
              (when value
                (if (equal name "from") (setq from value) (setq to value)))))))
      (list (or (getenv "HYMT_FROM") from) (or (getenv "HYMT_TO") to))))

  (defun my/hymt-bounds (word)
    (cond
     (word (or (bounds-of-thing-at-point 'word) (user-error "hymt: no word at point")))
     ((and (fboundp 'evil-visual-state-p) (evil-visual-state-p))
      (let ((range (evil-visual-range)))
        (when (eq (evil-type range) 'block)
          (user-error "hymt: rectangular selections are not supported"))
        (cons (evil-range-beginning range) (min (point-max) (evil-range-end range)))))
     ((use-region-p) (cons (region-beginning) (region-end)))
     (t (cons (line-beginning-position) (line-end-position)))))

  (defun my/hymt-trim-line (line)
    (string-trim line "[ \t]+" "[ \t]+"))

  (defun my/hymt-leading (line)
    (string-match "[ \t]*" line)
    (match-string 0 line))

  (defun my/hymt-restore-layout (original translation)
    (let* ((source (split-string original "\n" nil))
           (lines (mapcar #'my/hymt-trim-line (split-string translation "\n" nil)))
           (translated (delete "" (copy-sequence lines)))
           (bodies (delete "" (mapcar #'my/hymt-trim-line source))))
      (if (= (length bodies) (length translated))
          (mapconcat
           (lambda (line)
             (let ((body (my/hymt-trim-line line)))
               (if (string-empty-p body) line
                 (let ((leading (my/hymt-leading line)))
                   (concat leading (pop translated)
                           (substring line (+ (length leading) (length body))))))))
           source "\n")
        (let ((indent (my/hymt-leading (car source))))
          (mapconcat (lambda (line) (if (string-empty-p line) "" (concat indent line)))
                     lines "\n")))))

  (defun my/hymt-hide-bubble ()
    (remove-hook 'pre-command-hook #'my/hymt-hide-bubble)
    (posframe-hide " *hymt bubble*"))

  (defun my/hymt-place-bubble (info beg end anchor)
    (let* ((window (plist-get info :parent-window))
           (edges (window-inside-pixel-edges window))
           (first (posn-at-point beg window))
           (last (posn-at-point end window))
           (anchor-position (or (posn-at-point anchor window) first))
           (top (if first (+ (nth 1 edges) (cdr (posn-x-y first))) (nth 1 edges)))
           (bottom (if last
                       (+ (nth 1 edges) (cdr (posn-x-y last))
                          (if (display-graphic-p)
                              (max (or (cdr (posn-object-width-height last)) 0)
                                   (plist-get info :font-height))
                            1))
                     (nth 3 edges)))
           (height (plist-get info :posframe-height))
           (width (plist-get info :posframe-width))
           (gap (if (display-graphic-p) 4 0))
           (right (plist-get info :parent-frame-width))
           (x (max 0 (min (+ (car edges) (or (car (posn-x-y anchor-position)) 0))
                          (- right width))))
           (limit (plist-get info :parent-frame-height)))
      (cond
       ((<= (+ (nth 2 edges) gap width) right)
        (cons (+ (nth 2 edges) gap) (max 0 (min top (- limit height)))))
       ((<= (+ bottom gap height) limit)
        (cons x (+ bottom gap)))
       ((>= (- top gap height) 0)
        (cons x (- top gap height)))
       (t (error "No space outside the source text")))))

  (defun my/hymt-box-text (result width height)
    (with-temp-buffer
      (insert result)
      (let ((fill-column width))
        (save-excursion
          (goto-char (point-min))
          (while (not (eobp))
            (let ((end (copy-marker (line-end-position) t)))
              (fill-region-as-paragraph (point) end)
              (goto-char end)
              (set-marker end nil)
              (forward-line 1)))))
      (let* ((lines (split-string (buffer-string) "\n" nil))
             (shown (if (> (length lines) height)
                        (append (seq-take lines (1- height)) '("…"))
                      lines))
             (size (min width (apply #'max 1 (mapcar #'string-width shown)))))
        (concat "╭" (make-string (+ size 2) ?─) "╮\n"
                (mapconcat
                 (lambda (line)
                   (let ((text (truncate-string-to-width line size nil ?\s "…")))
                     (concat "│ " text (make-string (max 0 (- size (string-width text))) ?\s) " │")))
                 shown "\n")
                "\n╰" (make-string (+ size 2) ?─) "╯"))))

  (defun my/hymt-show (result origin-window origin-buffer beg end anchor)
    (with-current-buffer (get-buffer-create "*hymt*")
      (special-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert result)
        (goto-char (point-min))))
    (let ((buffer (get-buffer-create " *hymt bubble*"))
          (graphic (display-graphic-p))
          (width (max 5 (min 68 (- (frame-width) 4))))
          (height (max 3 (min 14 (- (frame-height) 4)))))
      (with-current-buffer buffer
        (special-mode)
        (setq-local cursor-type nil)
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (if graphic result (my/hymt-box-text result (- width 4) (- height 2))))
          (goto-char (point-min))))
      (unless (and (eq (selected-window) origin-window)
                   (eq (window-buffer origin-window) origin-buffer)
                   (require 'posframe nil t)
                   (posframe-workable-p)
                   (condition-case nil
                       (when (posframe-show
                              buffer :position beg
                              :poshandler (lambda (info) (my/hymt-place-bubble info beg end anchor))
                              :window-point (with-current-buffer buffer (point-min))
                              :max-width width
                              :max-height height
                              :internal-border-width (if graphic 8 0)
                              :respect-mode-line nil
                              :accept-focus nil)
                         (add-hook 'pre-command-hook #'my/hymt-hide-bubble)
                         t)
                     (error nil)))
        (message "hymt: translation bubble unavailable"))))

  (defun my/hymt-request (command from to input callback)
    (let ((out (generate-new-buffer " *hymt output*"))
          (err (generate-new-buffer " *hymt errors*"))
          proc)
      (condition-case failure
          (progn
            (setq proc
                  (make-process
                   :name "hymt" :buffer out :stderr err :coding 'utf-8-unix
                   :connection-type 'pipe :noquery t
                   :command (list command "--from" from "--to" to
                                  "--system-prompt" my/hymt-system-prompt)
                   :sentinel
                   (lambda (process _event)
                     (when (memq (process-status process) '(exit signal failed))
                       (unwind-protect
                           (condition-case problem
                               (let ((result (with-current-buffer out
                                               (string-trim (buffer-string)))))
                                 (cond
                                  ((not (and (eq (process-status process) 'exit)
                                             (zerop (process-exit-status process))))
                                   (message "hymt failed: %s"
                                            (with-current-buffer err (string-trim (buffer-string)))))
                                  ((string-empty-p result) (message "hymt: empty translation"))
                                  (t (funcall callback result))))
                             (error (message "hymt: %s" (error-message-string problem))))
                         (kill-buffer out)
                         (kill-buffer err))))))
            (process-send-string proc input)
            (process-send-eof proc))
        (error
         (when (processp proc)
           (set-process-sentinel proc #'ignore)
           (when (process-live-p proc) (delete-process proc)))
         (when (buffer-live-p out) (kill-buffer out))
         (when (buffer-live-p err) (kill-buffer err))
         (signal (car failure) (cdr failure))))))

  (defun my/hymt-run (action reverse &optional word)
    (let* ((bounds (my/hymt-bounds word))
           (beg (car bounds))
           (end (cdr bounds))
           (languages (my/hymt-languages))
           (from (if reverse (cadr languages) (car languages)))
           (to (if reverse (car languages) (cadr languages)))
           (command (or (executable-find "hymt") (user-error "hymt is not on exec-path")))
           (origin (current-buffer))
           (origin-window (selected-window))
           (anchor (point))
           (tick (buffer-chars-modified-tick)))
      (when (or (string-blank-p to) (string-equal (downcase to) "auto"))
        (user-error "hymt: configure a concrete target language"))
      (when (eq action 'replace)
        (barf-if-buffer-read-only)
        (save-excursion
          (goto-char end)
          (skip-chars-backward "\n" beg)
          (setq end (point))))
      (let* ((original (buffer-substring-no-properties beg end))
             (input (if (eq action 'replace)
                        (mapconcat #'my/hymt-trim-line (split-string original "\n" nil) "\n")
                      original)))
        (when (string-blank-p input) (user-error "hymt: no text to translate"))
        (let ((request (make-symbol "hymt-request")))
          (set-window-parameter origin-window 'my/hymt-request request)
          (my/hymt-request
           command from to input
           (lambda (result)
             (let ((current (and (window-live-p origin-window)
                                 (eq (window-parameter origin-window 'my/hymt-request)
                                     request))))
               (cond
                ((and (eq action 'replace)
                      (buffer-live-p origin)
                      (with-current-buffer origin
                        (and (not buffer-read-only)
                             (= tick (buffer-chars-modified-tick)))))
                 (with-current-buffer origin
                   (save-restriction
                     (widen)
                     (undo-boundary)
                     (atomic-change-group
                       (save-excursion
                         (goto-char beg)
                         (delete-region beg end)
                         (insert (my/hymt-restore-layout original result))))
                     (undo-boundary))))
                (current
                 (when (eq action 'copy) (kill-new result))
                 (when (eq action 'replace)
                   (message "hymt: buffer unavailable for replacement"))
                 (my/hymt-show result origin-window origin beg (max beg (1- end)) anchor))))))))))

  (provide 'hymt-translation))
