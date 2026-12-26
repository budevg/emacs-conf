(use-package markdown-mode
  :mode ("\\.md\\'" "\\.markdown\\'")
  :bind (:map markdown-mode-command-map
              ("g" . my-markdown-glow-preview))
  :config
  (require 'ansi-color)
  (require 'subr-x)

  (defun my-markdown-live-preview-window-eww (file)
    "Preview FILE with EWW and return its buffer, even if renamed."
    (eww-open-file file)
    (current-buffer))

  (defun my-markdown-glow-render (source)
    (unless (buffer-live-p source)
      (user-error "The source Markdown buffer is no longer open"))
    (let ((input (with-current-buffer source
                   (unless (derived-mode-p 'markdown-mode)
                     (user-error "Glow preview is for Markdown buffers"))
                   (unless (executable-find "glow")
                     (user-error "Install Glow and make sure Emacs can find it in exec-path"))
                   (save-restriction (widen) (buffer-string)))))
      (with-temp-buffer
        (let* ((default-directory temporary-file-directory)
               (process-environment
                (append '("TERM=xterm-256color" "CLICOLOR_FORCE=1" "NO_COLOR"
                          "GLOW_PAGER=false" "GLOW_TUI=false" "GLOW_IMAGES=false")
                        process-environment))
               (status (call-process-region
                        input nil "glow" nil t nil "--style" "dracula"
                        "--width" (number-to-string (window-body-width)) "-")))
          (unless (eql status 0)
            (user-error "Glow failed (%s): %s" status (string-trim (buffer-string))))
          ;; Glow can wrap each padding space in SGR codes. Drop those runs
          ;; before decoding, but keep the reset so styles don't leak.
          (goto-char (point-min))
          (let ((case-fold-search nil))
            (while (re-search-forward "\\(?:\e\\[[0-9;]*m +\e\\[0?m\\)+" nil t)
              (when (eolp)
                (replace-match "\e[m" t t))))
          ;; Also trim plain padding and any other forms of styled padding.
          (replace-regexp-in-string " +$" "" (ansi-color-apply (buffer-string)))))))

  (defun my-markdown-glow-revert (source &rest _)
    (let* ((output (my-markdown-glow-render source))
           (line (line-number-at-pos))
           (column (current-column))
           (window (get-buffer-window))
           (top (and window (line-number-at-pos (window-start window))))
           (inhibit-read-only t))
      (erase-buffer)
      (insert output)
      (goto-char (point-min))
      (when top
        (set-window-start window (line-beginning-position top) t))
      (forward-line (1- line))
      (move-to-column column)))

  (defun my-markdown-glow-preview ()
    "Open or redraw the Glow preview of this Markdown buffer."
    (interactive)
    (let* ((source (current-buffer))
           (output (my-markdown-glow-render source))
           (preview (get-buffer-create "*Glow Preview*")))
      (with-current-buffer preview
        (special-mode)
        (setq-local truncate-lines t
                    char-property-alias-alist '((face font-lock-face))
                    revert-buffer-function (apply-partially #'my-markdown-glow-revert source))
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert output)))
      (pop-to-buffer-same-window preview)
      (goto-char (point-min))))

  (setq markdown-live-preview-window-function #'my-markdown-live-preview-window-eww))
