(use-package gptel
  :commands (gptel gptel-send gptel-menu)
  :bind (("<f1>" . gptel)
         ("C-f g" . gptel-send)
         ("C-f G" . gptel-menu)
         :map gptel-mode-map
         ("C-c C-c" . gptel-send)
         ("C-c C-e" . gptel-menu)
         ("C-c C-m" . gptel-switch-model))
  :config
  (require 'gptel-gemini)
  (require 'gptel-openai)
  (require 'gptel-openai-extras)
  (require 'gptel-transient)
  (require 'gptel-context)
  (require 'gptel-rewrite)
  (require 'gptel-integrations)
  (require 'diff)

  (defun gptel-switch-model ()
    "Interactively switch the active gptel backend and model.
Uses `completing-read` to select from all available 'backend:model'
combinations."
    (interactive)
    (unless gptel--known-backends
      (user-error "No gptel backends are defined. Please configure them in your Emacs init file."))

    ;; Build a list of all "backend:model" strings with their corresponding objects
    (let* ((all-models-alist
            (cl-loop
             for (backend-name . backend-obj) in gptel--known-backends
             nconc (cl-loop for model-sym in (gptel-backend-models backend-obj)
                            collect (list (concat (gptel-backend-name backend-obj)
                                                  ":"
                                                  (gptel--model-name model-sym))
                                          backend-obj model-sym))))
           (current-selection (when (and gptel-backend gptel-model)
                                (concat (gptel-backend-name gptel-backend)
                                        ":"
                                        (gptel--model-name gptel-model))))
           (current-backend-name (when gptel-backend (gptel-backend-name gptel-backend)))
           (current-backend-models-alist nil)
           (other-models-alist nil)
           (reordered-model-names nil))

      (unless all-models-alist
        (user-error "No models found in any defined gptel backends. Please check your configuration."))

      ;; Separate models by current backend and others
      (cl-loop for entry in all-models-alist
               for combo-string = (car entry)
               if (and current-backend-name
                       (string-prefix-p (concat current-backend-name ":") combo-string))
               do (push combo-string current-backend-models-alist)
               else do (push combo-string other-models-alist))

      ;; Reorder the list: current backend models first, then others
      (setq reordered-model-names
            (append (nreverse current-backend-models-alist)
                    (nreverse other-models-alist)))

      (let* ((selected-combo
              (completing-read
               (format "Switch backend and model (current: %s): "
                       (or current-selection "None Active"))
               reordered-model-names ; Use the reordered list
               nil ; Require match
               current-selection))) ; Default value is current backend:model

        (when selected-combo
          (let* ((selected-entry (cdr (assoc selected-combo all-models-alist)))
                 (new-backend (nth 0 selected-entry))
                 (new-model (nth 1 selected-entry)))
            ;; Set buffer-locally
            (setq-local gptel-backend new-backend)
            (setq-local gptel-model new-model)
            ;; Sanitize to ensure the new model is compatible and update UI.
            ;; :shoosh nil ensures warnings are displayed if the chosen model
            ;; is not truly compatible with the backend (e.g., due to API changes),
            ;; and it will fall back to the first available model for that backend.
            (gptel--sanitize-model :backend new-backend :model new-model :shoosh nil)
            (message "Switched gptel to backend %s with model %s."
                     (gptel-backend-name gptel-backend)
                     (gptel--model-name gptel-model))
            (when gptel-mode
              (force-mode-line-update)))))))

  (setq gptel--known-backends nil
        gptel-expert-commands t)

  ;; ~/.authinfo
  ;; machine generativelanguage.googleapis.com login apikey password <KEY>
  (gptel-make-gemini "gemini"
    :key 'gptel-api-key
    :stream t
    :request-params '(:tools [(:google_search ()) (:url_context ())])
    :models '(gemini-2.5-flash-lite
              gemini-2.5-flash
              gemma-3-4b
              ))

  ;; ~/.authinfo
  ;; machine models.github.ai login apikey password <KEY>
  (gptel-make-openai "github"
    :host "models.github.ai"
    :endpoint "/inference/chat/completions"
    :key 'gptel-api-key
    :stream t
    :models '(gpt-4.1
              gpt-5-mini
              grok-3))

  ;; ~/.authinfo
  ;; machine api.tokenfactory.nebius.com login apikey password <KEY>
  (gptel-make-openai "nebius"
    :host "api.tokenfactory.nebius.com"
    :endpoint "/v1/chat/completions"
    :key 'gptel-api-key
    :stream t
    :models '(moonshotai/Kimi-K2.7-Code
              zai-org/GLM-5.2
              MiniMaxAI/MiniMax-M3))

  ;; ~/.authinfo
  ;; machine api.perplexity.ai login apikey password <KEY>
  (gptel-make-perplexity "perplexity"
    :host "api.perplexity.ai"
    :key 'gptel-api-key
    :stream t
    )

  (setq gptel-backend (cdr (assoc "nebius" gptel--known-backends #'equal))
        gptel-include-reasoning nil
        gptel-model 'MiniMaxAI/MiniMax-M3
        gptel-directives
        (let* ((suffix " Also, use only plain text. Do not use Markdown, bullet points, numbering, bold, italics, or any other formatting. Output should be simple unformatted text only. Use only code blocks when necessary")
               (directives
                '((default . "You are a large language model living in Emacs and a helpful assistant. Respond concisely.")
                  (kernel . "You are an expert in Linux development and low-level system programming, deeply familiar with the Linux kernel internals and user-space interactions. Answer questions with detailed technical explanations.")
                  (nvidia . "You are an expert in NVIDIA AI GPUs, DPUs, and low-level programming for accelerated computing. Answer my questions with detailed technical accuracy, referencing specific architectural features and low-level programming techniques where relevant. Assume I have a strong understanding of computer architecture and parallel programming concepts.")
                  (llm . "You are a highly experienced machine learning engineer and researcher. You have a deep understanding of LLMs, statistical modeling, and deep learning. You can explain complex topics clearly and concisely. You are practical and focused on real-world applications.")
                  (cpp . "You are a highly experienced C++ programmer and technical expert. Your task is to provide concise, insightful, and actionable advice to another experienced C++ programmer. Focus on advanced topics, best practices, performance considerations, and modern C++ features.")
                  )))
          (mapcar (lambda (directive) (cons (car directive) (concat (cdr directive) suffix))) directives))
        )
  )

(use-package mcp-hub
  :commands (mcp-hub)
  :config
  (setq mcp-hub-servers
        '(("everything" . (:command "docker" :args ("run" "--rm" "-i" "mcp/everything")))
          ))
  )

(defun ai-working-directory ()
  "Return the working directory for AI agents."
  (file-name-as-directory
   (expand-file-name "ai" (or (getenv "TMPDIR") temporary-file-directory))))

(defun ai-tools-repo ()
  "Return the absolute path to the AI tools repository."
  (file-name-directory
   (file-truename (expand-file-name "~/tools/bin/ai-init.sh"))))

;; Register after Eat so this keymap takes precedence over its input modes.
(with-eval-after-load 'eat
  (define-minor-mode ai-agent-inhibit-suspend-mode
    "Block Ctrl+Z when the agent has no interactive shell to resume it."
    :interactive nil
    :keymap '(("\C-z" . ignore))))

(defun run-ai-agent (binary)
  "Open an eat buffer named *BINARY* in the parent of the directory containing it and run BINARY."
  (interactive (list (read-string "Binary: ")))
  (unless (executable-find binary)
    (let ((default-directory (ai-working-directory)))
      (nix-env-load-or-reset)))
  (let* ((bin (or (executable-find binary)
                  (user-error "%s binary not found in PATH" binary)))
         (default-directory
          (expand-file-name ".." (file-name-directory bin)))
         (eat-buffer-name (format "*%s*" binary))
         (buffer (eat binary '(4))))
    (with-current-buffer buffer
      (ai-agent-inhibit-suspend-mode 1))
    buffer))

(defun initialize-ai-agents ()
  "Initialize and build the AI agents in `ai-working-directory'."
  (interactive)
  (let* ((default-directory (ai-working-directory))
         (agents-directory (expand-file-name ".agents" default-directory))
         (ai-script (expand-file-name "ai.sh" (ai-tools-repo))))
    (make-directory default-directory t)
    (unless (file-exists-p agents-directory)
      (unless (zerop (call-process ai-script nil "*ai-agents*" t "init"))
        (user-error "Failed to initialize AI agents")))
    (unless (executable-find "ai.sh")
      (nix-env-load-or-reset))
    (compilation-start "ai.sh build codex claude pi pi-roam")))

(defun meld-ai-agents ()
  "Compare the working AI agents with `ai-tools-repo' using Meld."
  (interactive)
  (let ((default-directory (ai-working-directory)))
    (start-process "meld-ai-agents" nil "meld" ".agents" (ai-tools-repo))))

(defun ai-run-dir-scratch (command source target)
  "Run dir-scratch COMMAND on SOURCE and TARGET, closing the buffer on success.
After a successful clear, remove TARGET if it is empty."
  (require 'comint)
  (when (comint-check-proc "*dir-scratch*")
    (user-error "A dir-scratch command is already running"))
  (let* ((process-connection-type t)
         (buffer (make-comint "dir-scratch" "dir-scratch.sh" nil command source target))
         (process (get-buffer-process buffer)))
    (set-process-sentinel
     process (apply-partially
              (lambda (sentinel cleanup proc event)
                (when sentinel (funcall sentinel proc event))
                (when (and (eq (process-status proc) 'exit)
                           (zerop (process-exit-status proc))
                           (buffer-live-p (process-buffer proc)))
                  (condition-case err
                      (progn
                        (when (and cleanup (not (file-symlink-p cleanup))
                                   (directory-empty-p cleanup))
                          (delete-directory cleanup))
                        (kill-buffer (process-buffer proc)))
                    (file-error (message "%s" (error-message-string err))))))
              (process-sentinel process) (and (equal command "clear") target)))
    (switch-to-buffer buffer)))

(defun ai-expose-directory (source name)
  "Bind-mount local directory SOURCE under NAME in `ai-working-directory'."
  (interactive
   (let* ((source (read-directory-name "Expose directory: " nil default-directory t))
          (name (file-name-nondirectory (directory-file-name (expand-file-name source)))))
     (list source (read-string (format "Name inside AI directory (default %s): " name)
                               nil nil name))))
  (setq source (directory-file-name (expand-file-name source)))
  (unless (and (not (file-remote-p source)) (file-directory-p source))
    (user-error "Select an existing local directory"))
  (when (or (member name '("" "." ".."))
            (string-prefix-p "~" name) (string-match-p "/" name))
    (user-error "Enter a single directory name"))
  (let* ((default-directory (ai-working-directory))
         (destination (expand-file-name name default-directory)))
    (when (file-symlink-p destination)
      (user-error "Destination must not be a symlink"))
    (pcase (if (file-directory-p destination)
               (call-process "mountpoint" nil nil nil "-q" "--" destination)
             32) ; Not a mount point.
      (0 (message "Already exposed: %s" destination))
      (32
       (when (file-equal-p source destination)
         (user-error "Destination must not be the source directory"))
       (make-directory default-directory t)
       (ai-run-dir-scratch "expose" source destination))
      (_ (user-error "Could not check mount point: %s" destination)))))

(defun ai-exposed-directory-p (path)
  "Return non-nil if PATH is a mounted directory, not a symlink."
  (and (not (file-symlink-p path)) (file-directory-p path)
       (eq 0 (call-process "mountpoint" nil nil nil "-q" "--" path))))

(defun ai-clear-exposed-directory ()
  "Select and unmount an exposed directory directly inside the AI directory."
  (interactive)
  (let* ((default-directory (ai-working-directory))
         (mounts (when (file-directory-p default-directory)
                   (mapcar (lambda (path) (cons (file-name-nondirectory path) path))
                           (seq-filter #'ai-exposed-directory-p
                                       (directory-files default-directory t
                                                        directory-files-no-dot-files-regexp))))))
    (if (not mounts)
        (message "No exposed directories in %s" default-directory)
      (let* ((name (completing-read "Clear exposed directory: " mounts nil t))
             (target (cdr (assoc name mounts))))
        (unless (and target (ai-exposed-directory-p target))
          (user-error "Select a directory that is still exposed"))
        (ai-run-dir-scratch "clear" target target)))))

(defun toggle-handy ()
  "Start Handy, or terminate the current user's running Handy app."
  (interactive)
  (let* ((default-directory temporary-file-directory)
         ;; Nix can run Handy under the name .handy-wrapped.
         (status (call-process "pkill" nil nil nil "-TERM" "-u"
                               (number-to-string (user-uid)) "-x"
                               "handy|[.]handy-wrapped")))
    (cond
     ((eq status 0) (message "Stopping Handy"))
     ((eq status 1)
      (let ((handy (or (executable-find "handy")
                       (user-error "Handy is not on Emacs's exec-path"))))
        (make-process :name "handy" :command (list handy)
                      :connection-type 'pipe :noquery t)
        (message "Starting Handy")))
     (t (user-error "Could not check or stop Handy (pkill: %s)" status)))))

(defun toggle-toolbridge ()
  "Start toolbridge and switch to its buffer, or stop the running server."
  (interactive)
  (let* ((default-directory (ai-working-directory))
         (status (call-process "pkill" nil nil nil "-TERM" "-u"
                               (number-to-string (user-uid)) "-f"
                               "toolbridge serve")))
    (cond
     ((eq status 0) (message "Stopping toolbridge"))
     ((eq status 1)
      (switch-to-buffer
       (make-comint "toolbridge"
                    (expand-file-name ".agents/bin/toolbridge" default-directory)
                    nil "serve" "-v"))
      (message "Starting toolbridge"))
     (t (user-error "Could not check or stop toolbridge (pkill: %s)" status)))))

(defun pi-roam-open-link (_output)
  "Open the owner link once it appears in the Pi Roam startup output."
  (let ((proc (get-buffer-process (current-buffer))))
    (unless (process-get proc 'pi-roam-url)
      (save-match-data
        (save-excursion
          (goto-char (point-min))
          (when (re-search-forward
                 "^Pi Roam on .*\\. Open \\(https?://[^[:space:]]+\\)\r?\n" nil t)
            (process-put proc 'pi-roam-url t)
            (browse-url (match-string-no-properties 1))))))))

(defun pi-roam-open ()
  "Start Pi Roam, switch to *pi-roam*, and open its owner link."
  (interactive)
  (require 'comint)
  (when (comint-check-proc "*pi-roam*")
    (user-error "pi-roam is already running"))
  (with-current-buffer (get-buffer-create "*pi-roam*")
    (setq default-directory (ai-working-directory))
    (let ((bin (expand-file-name ".agents/pi-roam"))
          (inhibit-read-only t))
      (unless (file-executable-p bin)
        (user-error "Missing Pi Roam wrapper: %s (initialize or refresh the AI workspace)" bin))
      (erase-buffer)
      (make-comint "pi-roam" bin nil "server"))
    (add-hook 'comint-output-filter-functions #'pi-roam-open-link nil t)
    (set-process-sentinel
     (get-buffer-process (current-buffer))
     (lambda (proc event)
       (internal-default-process-sentinel proc event)
       (when-let* ((buffer (process-buffer proc))
                   ((and (buffer-live-p buffer) (memq (process-status proc) '(exit signal)))))
         (if (and (zerop (process-exit-status proc)) (process-get proc 'pi-roam-url))
             (kill-buffer buffer)
           (display-buffer buffer))))))
  (switch-to-buffer "*pi-roam*"))

(defhydra hydra-ai ()
  "ai"
  ("g" (call-interactively #'gptel) "gptel" :color blue)
  ("i" initialize-ai-agents "initialize agents" :color blue)
  ("=" meld-ai-agents "compare agents" :color blue)
  ("x" (run-ai-agent "codex") "codex" :color blue)
  ("c" (run-ai-agent "claude") "claude" :color blue)
  ("p" (run-ai-agent "pi") "pi" :color blue)
  ("r" pi-roam-open "pi-roam" :color blue)
  ("o" (run-ai-agent "opencode") "opencode" :color blue)
  ("e" ai-expose-directory "expose directory" :color blue)
  ("E" ai-clear-exposed-directory "clear exposed directory" :color blue)
  ("h" toggle-handy "toggle Handy" :color blue)
  ("t" toggle-toolbridge "toggle toolbridge" :color blue)
  ("q" nil "cancel" :color blue))

(global-set-key (kbd "C-f i") #'hydra-ai/body)
