;;; init-agent-shell.el --- Agent-shell configuration -*- lexical-binding: t -*-

;;; Commentary:

;;; Code:

(require 'map)

(declare-function agent-shell--current-model-id "agent-shell-config")
(declare-function agent-shell--get-available-models "agent-shell-config")
(declare-function agent-shell--prompt-input-start "agent-shell-prompt")
(declare-function agent-shell--set-session-title "agent-shell")
(declare-function agent-shell-insert "agent-shell")
(declare-function agent-shell-make-environment-variables "agent-shell")
(declare-function agent-shell-submit "agent-shell")
(declare-function agent-shell-subscribe-to "agent-shell")
(declare-function agent-shell-unsubscribe "agent-shell")
(declare-function shell-maker-busy "shell-maker")

(defvar agent-shell--state)

(use-package agent-shell
  :ensure t
  :bind (("C-c A" . agent-shell)
         ("C-c O" . agent-shell-opencode-start-agent))
  :config
  ;; Neither effort nor model is a CLI flag: the bridge only parses --claudeai,
  ;; --cli, --console and --hide-claude-auth.  Effort comes from
  ;; ~/.claude/settings.json ("effortLevel": "xhigh"); the model comes from
  ;; ANTHROPIC_MODEL below.
  (setq agent-shell-anthropic-claude-acp-command
        '("claude-agent-acp"))
  ;; Pin the model.  claude-agent-acp resolves it as ANTHROPIC_MODEL >
  ;; settings.json "model" > resumed session > models[0]; unpinned it lands on
  ;; models[0] ("Default"), which follows whatever the bundled
  ;; @anthropic-ai/claude-agent-sdk treats as default.  Setting it here rather
  ;; than in settings.json leaves the terminal CLI on its own default.
  ;; acp.el prepends these onto `process-environment', so PATH still resolves.
  ;;
  ;; The value is the concrete id, not the picker alias.  The bridge's model
  ;; list carries no bare `claude-opus-5-5' entry -- the picker exposes
  ;; `opus[1m]', whose :name is "Opus 5.5" -- but `resolveModelPreference'
  ;; matches the pin against each entry's resolvedModel, so `claude-opus-5-5'
  ;; lands on that same 1M-context entry.  Pinning `opus[1m]' directly would
  ;; work today and silently follow the alias onto the next Opus release.
  (setq agent-shell-anthropic-claude-environment
        (agent-shell-make-environment-variables
         "ANTHROPIC_MODEL" "claude-opus-5-5"))
  (unless (executable-find "claude-agent-acp")
    (message "claude-agent-acp not found; run: npm install -g @agentclientprotocol/claude-agent-acp"))
  ;; OpenCode ACP backend for local models.  The model, and the effort levels
  ;; C-c C-t offers (the model's "variants"), are set in
  ;; ~/.config/opencode/opencode.json, not here.  Local models need no API
  ;; key: the default authentication is already
  ;; (agent-shell-opencode-make-authentication :none t).
  ;; RET inserts newline; M-RET submits — prevents accidental sends
  (define-key agent-shell-mode-map (kbd "RET") #'newline)
  (define-key agent-shell-mode-map (kbd "<return>") #'newline)
  (define-key agent-shell-mode-map (kbd "M-RET") #'agent-shell-submit)
  (define-key agent-shell-mode-map (kbd "<M-return>") #'agent-shell-submit)
  (advice-add 'agent-shell-get-model-name :around
              #'my/agent-shell-concrete-model-name)
  (setq agent-shell-chat-label-function #'my/agent-shell-chat-label))

(defun my/lmstudio-proxy-ensure (&rest _)
  "Start bin/lmstudio-toolcall-proxy unless something listens on 127.0.0.1:1235.
~/.config/opencode/opencode.json sends LM Studio requests there."
  (unless (ignore-errors
            (delete-process (make-network-process
                             :name "lmstudio-proxy-probe"
                             :host "127.0.0.1" :service 1235))
            t)
    (let ((program (expand-file-name "bin/lmstudio-toolcall-proxy"
                                     user-emacs-directory)))
      (if (file-executable-p program)
          (make-process :name "lmstudio-proxy" :buffer " *lmstudio-proxy*"
                        :command (list program) :noquery t)
        (message "%s not found; OpenCode cannot reach LM Studio" program)))))

(defun my/opencode-program ()
  "Return OpenCode 2 from ~/.local/opencode2, or \"opencode\" if it is missing."
  (let ((v2 (expand-file-name "~/.local/opencode2/node_modules/.bin/opencode2")))
    (if (file-executable-p v2) v2 "opencode")))

;; Not in the use-package :config: C-c O autoloads agent-shell-opencode,
;; which does not require agent-shell, so :config would run too late.
(with-eval-after-load 'agent-shell-opencode
  (setq agent-shell-opencode-acp-command (list (my/opencode-program) "acp"))
  (unless (executable-find (car agent-shell-opencode-acp-command))
    (message "opencode not found; run: npm install --prefix ~/.local/opencode2 @opencode/cli"))
  (advice-add 'agent-shell-opencode-start-agent :before
              #'my/lmstudio-proxy-ensure))

;;; Load the local model's system prompt before the first question
;;
;; The warm-up has to be a turn of the same session: Ollama's MLX cache
;; resumes from the end of a turn, not from a prefix two sessions share.

(defvar my/opencode-warm-up-prompt "Reply with OK."
  "Prompt sent to a new local OpenCode session, or nil to send none.")

(defun my/opencode-warm-up-p ()
  "Return non-nil if the current shell is an idle OpenCode on an Ollama model."
  (and my/opencode-warm-up-prompt
       (eq (map-nested-elt agent-shell--state '(:agent-config :identifier))
           'opencode)
       (string-prefix-p "ollama/" (or (agent-shell--current-model-id
                                       agent-shell--state)
                                      ""))
       (not (shell-maker-busy))))

(defun my/opencode-warm-up-send ()
  "Submit `my/opencode-warm-up-prompt', keeping text already typed."
  (let* ((start (agent-shell--prompt-input-start))
         (draft (if start (delete-and-extract-region start (point-max)) "")))
    (agent-shell-insert :text my/opencode-warm-up-prompt :submit t
                        :no-focus t :shell-buffer (current-buffer))
    (goto-char (point-max))
    (insert draft)))

(defun my/opencode-rename-session (title)
  "Store TITLE as the title of the current OpenCode session."
  (when-let* ((id (map-nested-elt agent-shell--state '(:session :id)))
              (line (car (split-string title "\n" t "[ \t]+"))))
    (let ((title (truncate-string-to-width line 80 nil nil "...")))
      (agent-shell--set-session-title title)
      (make-process :name "opencode-rename" :buffer " *opencode-rename*"
                    :noquery t
                    :command (list (my/opencode-program) "--standalone" "api"
                                   "PATCH" (concat "/api/session/" id)
                                   "--data" (json-serialize
                                             `((title . ,title))))))))

(defun my/opencode-warm-up-subscribe ()
  "Warm up the model once this shell has a new session.
OpenCode names a session after its first prompt, which is the warm-up, so
the first real prompt renames it."
  (let (new warmed renamed)
    (agent-shell-subscribe-to
     :shell-buffer (current-buffer) :event 'session-selected
     :on-event (lambda (event)
                 (setq new (not (map-nested-elt event '(:data :session-id))))))
    (agent-shell-subscribe-to
     :shell-buffer (current-buffer) :event 'prompt-ready
     :on-event (lambda (_event)
                 (when (and new (not warmed) (my/opencode-warm-up-p))
                   (setq warmed t)
                   (my/opencode-warm-up-send))))
    (agent-shell-subscribe-to
     :shell-buffer (current-buffer) :event 'input-submitted
     :on-event (lambda (event)
                 (let ((prompt (map-nested-elt event '(:data :prompt))))
                   (when (and warmed (not renamed)
                              (not (equal prompt my/opencode-warm-up-prompt)))
                     (setq renamed t)
                     (my/opencode-rename-session prompt)))))))

(add-hook 'agent-shell-mode-hook #'my/opencode-warm-up-subscribe)

;; Reveal the concrete model in the header.  No option's :name carries a
;; version -- they read "Default (recommended)", "Opus (1M context)",
;; "Sonnet", "Haiku" -- while every :description leads with the real one
;; ("Opus 5 with 1M context", "Sonnet 5", "Haiku 4.5") before a " · "
;; marketing tail.  So prefer the description's head for every option, not
;; just the generic "default": gating on "default" broke the moment
;; ANTHROPIC_MODEL pinned a concrete id (model-id became "opus[1m]", whose
;; :name is likewise version-less).  Falls back to :name when an option
;; carries no description.
(defun my/agent-shell-concrete-model-name (orig-fn state)
  "Around-advice for `agent-shell-get-model-name'.
Return the concrete model taken from the current option's :description
\(the segment before \" · \"), falling back to ORIG-FN's name for STATE
when no description is advertised."
  (let ((name (funcall orig-fn state))
        (model-id (agent-shell--current-model-id state)))
    (if-let* ((model (seq-find (lambda (m)
                                 (equal (map-elt m :model-id) model-id))
                               (agent-shell--get-available-models state)))
              (desc (map-elt model :description))
              (concrete (string-trim (car (split-string desc "·"))))
              ((not (string-empty-p concrete))))
        concrete
      name)))

(defun my/agent-shell-chat-label (label)
  "Draw chat LABEL like the default badge, with my first name for \"Me\"."
  (let ((user (eq (map-elt label :role) 'user)))
    (propertize (format " %s " (or (and user (car (split-string user-full-name)))
                                   (map-elt label :text)))
                'face (if user
                          'agent-shell-chat-me-label
                        'agent-shell-chat-agent-label))))


;;; Stop the graphical header from cutting its own text off
;;
;; The header is an SVG whose canvas is cropped to the width agent-shell
;; predicts the text needs: `agent-shell--render-header-model-uncached' shrinks
;; it to `agent-shell--svg-content-width' + 16.  The prediction comes from
;; `string-pixel-width' (Emacs' font backend); the drawing is done by librsvg,
;; which resolves fonts through fontconfig and FreeType.  On this machine the
;; two disagree badly and the canvas lands at roughly half the width the text
;; occupies, so the top line stopped mid-word:
;;
;;   Claude ➤ Opus 5 with 1M context ➤ Max ➤ Byp
;;
;; Cause: the only Inconsolata installed is the Google Fonts variable file
;; ~/Library/Fonts/Inconsolata[wdth,wght].ttf.  Emacs instantiates it at the
;; default width axis (wdth=100, advance 0.5em -> 9px at 18px), while pango
;; collapses the named instances to two buckets and picks wdth=200 (advance
;; ~1em -> 18px).  Ten "M" at font-size 18 measure 90px in Emacs and 179px in
;; librsvg -- and the wide instance is also why the header text looked
;; loosely spaced next to the buffer's own Inconsolata.
;;
;; Two changes, both needed.  Declaring a non-variable family alone would
;; still under-predict (Emacs would keep measuring in Inconsolata's 9px cell
;; while librsvg drew Menlo's 10.8px one); measuring in the declared family
;; alone would faithfully predict the wrong 9px, since Emacs has no way to
;; render the wdth=200 instance pango picks.

(defvar my/agent-shell-header-font-family "Menlo"
  "Font family declared in the `agent-shell' header SVG, or nil for the default.
Must be a family librsvg and Emacs measure alike: ten \"M\" at font-size
18 come to 108px under librsvg and 110px under Emacs for Menlo, against
179 vs 90 for Inconsolata.  Erring high is the safe direction -- the
canvas ends up a little wider than the text rather than cropping it.")

(defvar my/agent-shell--measure-buffers nil
  "Alist mapping (FAMILY . SIZE) to a buffer used for pixel measurement.
Buffers are reused: `string-pixel-width' consults the buffer's
`face-remapping-alist', so one throwaway buffer per font is enough.")

(defun my/agent-shell--measure-buffer (family size)
  "Return a buffer whose default face is FAMILY at pixel SIZE.
Returns nil when FAMILY is not installed, so callers fall back to
measuring in the current buffer."
  (when (and (stringp family) (find-font (font-spec :family family)))
    (let* ((size (if (numberp size) (truncate size) (frame-char-height)))
           (key (cons family size))
           (buf (alist-get key my/agent-shell--measure-buffers nil nil #'equal)))
      (unless (buffer-live-p buf)
        (setq buf (generate-new-buffer
                   (format " *agent-shell-measure %s %d*" family size) t))
        (with-current-buffer buf
          (setq-local face-remapping-alist
                      `((default (:font ,(font-spec :family family :size size))))))
        (setf (alist-get key my/agent-shell--measure-buffers nil nil #'equal) buf))
      buf)))

(defun my/agent-shell--svg-text-width (node)
  "Return the pixel width of SVG text NODE, measured in NODE's own font.
Override for `agent-shell--svg-text-width', which measures with the
current buffer's default face.  The header SVG names its font family and
pixel size on the `text' node, so honour those instead: the point of the
measurement is to predict what librsvg will draw, and librsvg draws in
the declared font, not in whatever face the calling buffer happens to
carry.  Falls back to the buffer's face when the family is unavailable."
  (let ((buf (my/agent-shell--measure-buffer (dom-attr node 'font-family)
                                             (dom-attr node 'font-size))))
    (seq-reduce (lambda (total child)
                  (if (and (consp child) (eq (dom-tag child) 'tspan))
                      (+ total
                         (string-to-number (format "%s" (or (dom-attr child 'dx) 0)))
                         (string-pixel-width (or (car (dom-children child)) "") buf))
                    total))
                (dom-children node)
                0)))

(defun my/agent-shell--header-font-family (model)
  "Declare `my/agent-shell-header-font-family' in header MODEL.
Filter-return advice for `agent-shell--make-header-model'.  MODEL's
`:font-family' otherwise follows the default face, which here is a
variable font librsvg renders at twice Emacs' advance width."
  (when (and (consp model)
             my/agent-shell-header-font-family
             (find-font (font-spec :family my/agent-shell-header-font-family)))
    (setf (alist-get :font-family model) my/agent-shell-header-font-family))
  model)

(with-eval-after-load 'agent-shell
  (advice-add 'agent-shell--svg-text-width :override
              #'my/agent-shell--svg-text-width)
  (advice-add 'agent-shell--make-header-model :filter-return
              #'my/agent-shell--header-font-family))


;;; Persistent alert stack for agent-shell

(defvar my/agent-alerts nil
  "Stack of active `agent-shell' alerts.
Each element is a plist (:type :message :buffer :time).")

(defvar my/agent-alert--subscriptions nil
  "Alist mapping shell buffers to their subscription tokens.")

(defun my/agent-alert--on-permission (event)
  "Handle permission-request EVENT by adding a persistent alert."
  (let* ((tool-call (map-nested-elt event '(:data :tool-call)))
         (kind (capitalize (or (map-elt tool-call :kind) "Permission")))
         (msg (or (map-elt tool-call :title) "")))
    (when (fboundp 'agent-shell--shorten-paths)
      (setq msg (agent-shell--shorten-paths msg)))
    (when (> (length msg) 60)
      (setq msg (concat (substring msg 0 57) "...")))
    (my/agent-alert-push kind msg (current-buffer))))

(defun my/agent-alert--on-turn-complete (event)
  "Handle turn-complete EVENT by adding a persistent alert."
  (let ((status (if (equal (map-nested-elt event '(:data :stop-reason))
                           "end_turn")
                    "Success" "Failed")))
    (my/agent-alert-push "Done" status (current-buffer))))

(defun my/agent-alert--buffer-visible-p (buf)
  "Return non-nil if BUF is shown in any window."
  (and (buffer-live-p buf)
       (get-buffer-window buf t)))

(defun my/agent-alert-push (type message shell-buffer)
  "Push an alert of TYPE with MESSAGE about SHELL-BUFFER and refresh the stack.
Skip if SHELL-BUFFER is already visible in a window."
  (unless (my/agent-alert--buffer-visible-p shell-buffer)
    (push (list :type type :message message :buffer shell-buffer
                :time (format-time-string "%H:%M"))
          my/agent-alerts)
    (my/agent-alert-refresh)))

(defun my/agent-alert-goto ()
  "Dismiss alert at point and switch to its `agent-shell' buffer."
  (interactive)
  (when-let* ((alert (get-text-property (point) 'my/alert)))
    (let ((buf (plist-get alert :buffer)))
      (setq my/agent-alerts (delq alert my/agent-alerts))
      (my/agent-alert-refresh)
      (when (buffer-live-p buf)
        (pop-to-buffer
         (or (and (fboundp 'agent-shell-viewport--buffer)
                  (agent-shell-viewport--buffer
                   :shell-buffer buf :existing-only t))
             buf))))))

(defun my/agent-alert-dismiss-all ()
  "Clear all alerts and hide the window."
  (interactive)
  (setq my/agent-alerts nil)
  (my/agent-alert-refresh))

(defvar my/agent-alert-list-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'my/agent-alert-goto)
    (define-key map [mouse-1] #'my/agent-alert-goto)
    (define-key map (kbd "d")   #'my/agent-alert-goto)
    (define-key map (kbd "q")   #'my/agent-alert-dismiss-all)
    map))

(define-derived-mode my/agent-alert-list-mode special-mode "Alerts"
  "Major mode for the `agent-shell' persistent alert stack.
\\<my/agent-alert-list-mode-map>
RET / click  dismiss alert and switch to its shell buffer
d            same as RET
q            dismiss all alerts"
  (setq-local truncate-lines t))

(defun my/agent-alert-refresh ()
  "Redraw *Agent Alerts* buffer, or hide it when empty."
  (if (null my/agent-alerts)
      (when-let* ((buf (get-buffer "*Agent Alerts*")))
        (when-let* ((win (get-buffer-window buf t)))
          (delete-window win))
        (kill-buffer buf))
    (let ((buf (get-buffer-create "*Agent Alerts*")))
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (erase-buffer)
          (unless (derived-mode-p 'my/agent-alert-list-mode)
            (my/agent-alert-list-mode))
          (dolist (alert my/agent-alerts)
            (let ((start (point)))
              (insert
               (propertize (format " %s " (plist-get alert :time))
                           'face 'shadow)
               (propertize (format "%-10s" (plist-get alert :type))
                           'face 'warning)
               (plist-get alert :message)
               "\n")
              (put-text-property start (point) 'my/alert alert)
              (put-text-property start (1- (point)) 'mouse-face 'highlight)))))
      (display-buffer-in-side-window
       buf '((side . bottom)
             (slot . 1)
             (window-height . fit-window-to-buffer)
             (window-parameters . ((no-delete-other-windows . t))))))))

(defun my/agent-alert-subscribe ()
  "Subscribe to `agent-shell' events in the current buffer."
  (let ((buf (current-buffer)))
    (my/agent-alert-unsubscribe buf)
    (setf (alist-get buf my/agent-alert--subscriptions)
          (list
           (agent-shell-subscribe-to
            :shell-buffer buf
            :event 'permission-request
            :on-event #'my/agent-alert--on-permission)
           (agent-shell-subscribe-to
            :shell-buffer buf
            :event 'turn-complete
            :on-event #'my/agent-alert--on-turn-complete)))))

(defun my/agent-alert-unsubscribe (&optional shell-buffer)
  "Unsubscribe from events in SHELL-BUFFER."
  (let ((buf (or shell-buffer (current-buffer))))
    (dolist (token (alist-get buf my/agent-alert--subscriptions))
      (agent-shell-unsubscribe :subscription token))
    (setq my/agent-alert--subscriptions
          (assq-delete-all buf my/agent-alert--subscriptions))))

(add-hook 'agent-shell-mode-hook #'my/agent-alert-subscribe)

(defun my/agent-alert-auto-dismiss (_frame)
  "Dismiss alerts whose shell buffer is now visible in a window."
  (when my/agent-alerts
    (let (dominated)
      (dolist (alert my/agent-alerts)
        (when (my/agent-alert--buffer-visible-p (plist-get alert :buffer))
          (push alert dominated)))
      (when dominated
        (dolist (a dominated)
          (setq my/agent-alerts (delq a my/agent-alerts)))
        (my/agent-alert-refresh)))))

(add-hook 'window-buffer-change-functions #'my/agent-alert-auto-dismiss)
(add-hook 'window-selection-change-functions #'my/agent-alert-auto-dismiss)

(provide 'init-agent-shell)
;;; init-agent-shell.el ends here
