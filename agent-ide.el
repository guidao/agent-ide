;;; agent-ide.el --- Agent inside Emacs -*- lexical-binding: t; -*-

;; Author: Feng
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (acp "0.11.1"))
;; Keywords: ai, agent, acp

;;; Commentary:

;; Native Emacs transcript UI for Agent over ACP.

;;; Code:

;;;###autoload
(defgroup agent-ide nil
  "Agent integration over ACP."
  :group 'tools
  :prefix "agent-ide-")

;;;###autoload
(defcustom agent-ide-command '("cursor-agent" "acp")
  "Command used to start the agent ACP backend.
The first element is the executable and the rest are arguments.
Used when `agent-ide-backends' is nil."
  :type '(repeat string)
  :group 'agent-ide)

;;;###autoload
(defcustom agent-ide-backends nil
  "Named ACP backend configurations.
Each entry is (NAME . SPEC), where NAME is a backend name string (or
symbol) and SPEC is either a plist of backend options or a command list
of strings.

Supported plist keys:
- `:command' (required): list of strings (executable and arguments).
- `:environment': extra environment variables (inherits
  `agent-ide-environment' when omitted).
- `:mcp-servers': ACP MCP servers (inherits `agent-ide-mcp-servers'
  when omitted).
- `:model': default model ID (inherits `agent-ide-model' when omitted;
  set explicitly to nil to disable a global `agent-ide-model' for this
  backend).
- `:default-config-options': default ACP config options alist (inherits
  `agent-ide-default-config-options' when omitted).

When nil, Agent IDE uses `agent-ide-command' directly without prompting.
When one backend is configured, it is used automatically.
When multiple backends are configured, starting a new session prompts
for a backend."
  :type '(alist :key-type (string :tag "Backend name")
                :value-type
                (choice
                 (plist :tag "Backend options"
                        :key-type (choice (const :tag "Command" :command)
                                          (const :tag "Environment" :environment)
                                          (const :tag "MCP servers" :mcp-servers)
                                          (const :tag "Model" :model)
                                          (const :tag "Default config options" :default-config-options))
                        :value-type sexp)
                 (repeat :tag "Command" string)))
  :group 'agent-ide)

;;;###autoload
(defcustom agent-ide-default-backend nil
  "Default backend name from `agent-ide-backends'.
Used as the initial default when prompting for a backend and as the
fallback for non-interactive callers.  When nil, defaults to the most
recently used backend or the first entry in `agent-ide-backends'."
  :type '(choice (const :tag "First or last used" nil)
                 (string :tag "Backend name"))
  :group 'agent-ide)

;;;###autoload
(defcustom agent-ide-environment nil
  "Environment variables added when starting `agent-ide-command'."
  :type '(repeat string)
  :group 'agent-ide)

;;;###autoload
(defcustom agent-ide-buffer-name-prefix "agent"
  "Prefix used when creating Agent IDE session buffers."
  :type 'string
  :group 'agent-ide)

;;;###autoload
(defcustom agent-ide-new-session-split nil
  "Window split direction for new Agent IDE sessions."
  :type '(choice (const :tag "Current window" nil)
                 (const :tag "Right side" vertical)
                 (const :tag "Bottom side" horizontal))
  :group 'agent-ide)

;;;###autoload
(defcustom agent-ide-select-window-on-open t
  "Whether opening a Agent IDE buffer selects its window."
  :type 'boolean
  :group 'agent-ide)

;;;###autoload
(defcustom agent-ide-yank-region-max-lines nil
  "Maximum lines included by `agent-ide-yank-region'.
When nil (the default), include the full selected region without truncation."
  :type '(choice (const :tag "No limit" nil)
                 (integer :tag "Maximum lines"))
  :group 'agent-ide)

;;;###autoload
(defcustom agent-ide-text-file-capabilities t
  "Whether Agent IDE advertises ACP text-file capabilities."
  :type 'boolean
  :group 'agent-ide)

(defcustom agent-ide-pre-submit-functions nil
  "Abnormal hook run before delivering a user prompt.
Each function is called as (FUNCTION SESSION PROMPT).
If any function returns non-nil, it has handled the submission and
`agent-ide-submit' must not deliver PROMPT.  If all return nil,
PROMPT is delivered with `agent-ide-deliver-prompt'."
  :type 'hook
  :group 'agent-ide)

(defcustom agent-ide-prompt-placeholder-text "Tell Agent what to do..."
  "Placeholder text shown in an empty idle Agent IDE prompt."
  :type 'string
  :group 'agent-ide)

(defcustom agent-ide-running-placeholder-text "Working..."
  "Placeholder text shown while the agent is working."
  :type 'string
  :group 'agent-ide)

(defcustom agent-ide-queue-placeholder-text
  "Queue a follow-up (C-c RET queue · C-c M-RET steer)..."
  "Placeholder text shown while busy when the activity bar is enabled."
  :type 'string
  :group 'agent-ide)

(defcustom agent-ide-status-placeholder-text-alist
  '(("interrupting" . "Interrupting...")
    ("creating-session" . "Creating session...")
    ("forking" . "Forking session...")
    ("resuming" . "Restoring session...")
    ("disconnected" . "Disconnected — C-c C-z to resume")
    ("initializing" . "Initializing..."))
  "Alist mapping Agent IDE statuses to prompt placeholder text."
  :type '(alist :key-type string :value-type string)
  :group 'agent-ide)

(defcustom agent-ide-show-header-line nil
  "When non-nil, display the session info header line in session buffers."
  :type 'boolean
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'agent-ide-renderer-refresh-all-headers)
           (agent-ide-renderer-refresh-all-headers)))
  :group 'agent-ide)

(defcustom agent-ide-header-icon-animation-interval 0.18
  "Seconds between rotations of the Agent IDE icon in session headers.
Set this to nil or zero to keep the icon stationary."
  :type '(choice (const :tag "Do not animate" nil)
                 (number :tag "Seconds"))
  :group 'agent-ide)

(defcustom agent-ide-activity-bar-enable t
  "When non-nil, show a live execution activity bar above the prompt while busy."
  :type 'boolean
  :group 'agent-ide)

(defcustom agent-ide-activity-bar-interval 0.15
  "Seconds between spinner frames in the live execution activity bar.
Set to nil or zero to disable spinner animation."
  :type '(choice (const :tag "Do not animate" nil)
                 (number :tag "Seconds"))
  :group 'agent-ide)

(defcustom agent-ide-auto-collapse-tools t
  "When non-nil, auto-collapse completed tool runs once a reply starts or ends.
Contiguous tool calls (and interleaved Thinking blocks) fold into a
single clickable summary line (e.g. `▸ 6 steps · 1 file change · 8.4s')."
  :type 'boolean
  :group 'agent-ide)

(defcustom agent-ide-auto-collapse-tools-min-count 1
  "Minimum number of tool calls in a contiguous run before auto-collapsing."
  :type 'integer
  :group 'agent-ide)

;;;###autoload
(defcustom agent-ide-model nil
  "Default model ID applied after session creation using the backend config API.
When non-nil, the model is applied immediately after each new session
is created.  Use `agent-ide-set-model' to switch models interactively."
  :type '(choice (const :tag "Agent default" nil)
                 (string :tag "Model ID"))
  :group 'agent-ide)

;;;###autoload
(defcustom agent-ide-default-config-options nil
  "Default ACP session configuration options applied after session creation.
Each entry is a cons cell (KEY . VALUE) applied in order once a new
session is ready (never when restoring an existing session).

KEY is a string matched against each backend config option's `id' first,
then its `category' (for example, \"mode\", \"model\", or
\"thought_level\").  When a backend does not expose a matching
`configOptions' entry for \"mode\" or \"model\", legacy `modes'
(`session/set_mode') and `models' (`session/set_model') are used as
fallbacks.

For select options, VALUE may be a single value string (e.g. \"auto\")
or a list of candidate value strings in preference order (e.g.
(\"auto\" \"accept-edits\" \"agent\")); the first value offered by the
backend is applied.  For boolean options, VALUE may be t, nil, or :false.

Options or values not supported by the active backend, or already equal
to the current value, are silently skipped."
  :type '(alist :key-type (string :tag "Config ID or category")
                :value-type (choice (string :tag "Value")
                                    (repeat :tag "Preferred values" string)
                                    (boolean :tag "Boolean")
                                    (const :tag "JSON false" :false)))
  :group 'agent-ide)

;;;###autoload
(defcustom agent-ide-mcp-servers []
  "ACP MCP servers passed to session creation and restoration."
  :type 'sexp
  :group 'agent-ide)

(require 'agent-ide-core)
(require 'agent-ide-project)
(require 'agent-ide-renderer)
(require 'agent-ide-queue)
(require 'agent-ide-session-mode)
(require 'agent-ide-protocol)
(require 'agent-ide-transcript)
(require 'agent-ide-session)
(require 'agent-ide-sidebar)
(require 'agent-ide-tab-line)
(require 'agent-ide-mode-line)
(require 'agent-ide-inline)
(require 'agent-ide-menu)

(provide 'agent-ide)

;;; agent-ide.el ends here
