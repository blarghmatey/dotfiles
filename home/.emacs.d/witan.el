;;; witan.el --- witan language server for lsp-mode  -*- lexical-binding: t -*-

;;; Commentary:
;; Copied from the Emacs and lsp-mode sections of
;; https://github.com/mitodl/agent-kit/blob/main/mcp/servers/witan/docs/editors.md
;; Re-copy from there rather than editing the functions here. Everything
;; after "Local additions" is ours. init.el loads this file after lsp-mode.

;;; Code:
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'url-util)

(defconst witan-launch-spec-version 1)
(defconst witan-list-commands
  '("witan.listReadyTasks" "witan.listProjects" "witan.listMyWork"
    "witan.listStaleRefs" "witan.listCallers" "witan.listCrossRepoImpact"))
(defvar witan-execute-function nil
  "Function of (COMMAND ARGUMENTS) returning the server's result. Set below
for eglot or lsp-mode.")

(defun witan--get (object key)
  "KEY of a JSON OBJECT, parsed as a plist (eglot) or a hash table (lsp-mode)."
  (let ((value (if (hash-table-p object)
                   (gethash key object)
                 (plist-get object (intern (concat ":" key))))))
    (unless (eq value :json-false) value)))

(defconst witan--uri-path-chars
  (let ((chars (copy-sequence url-path-allowed-chars)))
    ;; url-path-allowed-chars passes `%' through, so a literal `%41' in a path
    ;; would reach the server as `A'.
    (aset chars ?% nil)
    chars)
  "Characters a file URI's path carries unescaped.")

(defun witan--here ()
  "The folder a command applies to: the current file's, else `default-directory'.
Percent-encoded, so a `#' or `%' in a checkout's path stays part of the path."
  (concat "file://" (url-hexify-string (expand-file-name (or buffer-file-name default-directory))
                                       witan--uri-path-chars)))

(define-derived-mode witan-list-mode tabulated-list-mode "witan"
  "Rows a witan list command returned. RET visits a row's file."
  (setq tabulated-list-format [("Item" 70 t) ("Where" 0 t)])
  (define-key witan-list-mode-map (kbd "RET") #'witan-list-visit))

(defun witan-list-visit ()
  (interactive)
  (when-let* ((row (tabulated-list-get-id))
              (uri (witan--get row "uri")))
    ;; The server percent-encodes the path's UTF-8 bytes.
    (find-file-other-window (decode-coding-string
                             (url-unhex-string (string-remove-prefix "file://" uri))
                             'utf-8))
    (goto-char (point-min))
    (forward-line (1- (or (witan--get row "line") 1)))))

(defun witan--row-text (row)
  (cond ((witan--get row "slug")
         (format "%s (%s) %s" (witan--get row "slug")
                 (or (witan--get row "status") (witan--get row "phase") "")
                 (witan--get row "title")))
        ((witan--get row "memory")
         (format "%s %s: %s [%s]" (witan--get row "memory") (witan--get row "title")
                 (witan--get row "symbol_ref") (witan--get row "status")))
        (t (witan--get row "title"))))

(defun witan--columns (row)
  "ROW's columns: a project wave's, or a list row's item and file."
  (if (witan--get row "wave")
      (vector (format "%s" (witan--get row "wave"))
              (concat (witan--row-text row)
                      (if (witan--get row "outside") " [another project]" ""))
              (string-join (append (witan--get row "open_blockers") nil) ", "))
    (vector (witan--row-text row)
            (if (witan--get row "path")
                (format "%s %s:%s" (witan--get row "repo") (witan--get row "path")
                        (or (witan--get row "line") ""))
              ""))))

(defun witan-show-list (command result)
  "Render a list COMMAND's RESULT in a `tabulated-list-mode' buffer."
  ;; An array is a vector (eglot) or a list (lsp-mode); an object is a plist,
  ;; which starts with a keyword, or a hash table.
  (let ((rows (if (or (vectorp result) (and (consp result) (not (keywordp (car result)))))
                  (append result nil)
                (cl-loop for key in '("for_branch" "ready" "projects" "tasks" "refs")
                         append (append (witan--get result key) nil)))))
    (with-current-buffer (get-buffer-create (format "*%s*" command))
      (witan-list-mode)
      (when (and rows (witan--get (car rows) "wave"))
        ;; A project's tasks by wave, in the server's order.
        (setq tabulated-list-format [("Wave" 5 nil) ("Item" 70 t) ("Waits on" 0 t)]))
      (setq tabulated-list-entries
            (mapcar (lambda (row) (list row (witan--columns row))) rows))
      (tabulated-list-init-header)
      (tabulated-list-print)
      (pop-to-buffer (current-buffer)))))

(defun witan-list (command &optional scope)
  "Run a list COMMAND and show its rows. SCOPE is a scope or a wp- slug."
  (witan-show-list command (funcall witan-execute-function command
                                    (vector (append (list :uri (witan--here))
                                                    (witan--scope-args scope))))))

(defun witan--scope-args (scope)
  (cond ((member scope '(nil "")) nil)
        ((string-prefix-p "wp-" scope) (list :project scope))
        (t (list :scope scope))))

(defun witan--read-scope ()
  "With a prefix argument, read a work list's scope or a project's wp- slug."
  (and current-prefix-arg
       (completing-read "witan scope (or a wp- project slug): "
                        '("repo" "repo+unfiled" "all"))))

(defun witan-ready (&optional scope)
  (interactive (list (witan--read-scope)))
  (witan-list "witan.listReadyTasks" scope))
(defun witan-projects (&optional scope)
  (interactive (list (witan--read-scope)))
  (witan-list "witan.listProjects" scope))
(defun witan-my-work (&optional scope)
  (interactive (list (witan--read-scope)))
  (witan-list "witan.listMyWork" scope))
(defun witan-stale-refs () (interactive) (witan-list "witan.listStaleRefs"))
(defun witan-waves (project)
  "List PROJECT's open tasks by dependency wave."
  (interactive "sProject (wp- slug): ")
  (witan-show-list "witan.listProjectTasks"
                   (funcall witan-execute-function "witan.listProjectTasks"
                            (vector (list :uri (witan--here) :project project)))))

(defun witan-run-spec (spec uri)
  "Run a launch SPEC in a `make-term' buffer, per ADR 0012's launch contract."
  (unless (eql (witan--get spec "version") witan-launch-spec-version)
    (user-error "witan: launch spec version %s is not one this config knows (%s)"
                (witan--get spec "version") witan-launch-spec-version))
  (unless (witan--get spec "launchable")
    (user-error "witan: %s not launched: %s" (witan--get spec "slug")
                (or (witan--get spec "message") (witan--get spec "reason"))))
  (let* ((default-directory (file-name-as-directory (witan--get spec "cwd")))
         (process-environment (copy-sequence process-environment))
         (argv (append (witan--get spec "argv") nil))
         (env (witan--get spec "env"))
         (claim (witan--get spec "claim")))
    (seq-doseq (name (witan--get spec "unset_env")) (setenv name nil))
    (if (hash-table-p env)
        (maphash (lambda (k v) (setenv k v)) env)
      (cl-loop for (k v) on env by #'cddr do (setenv (substring (symbol-name k) 1) v)))
    ;; make-term starts the agent through a shell, so a missing binary would
    ;; not fail here; look it up on the PATH the terminal gets.
    (if (let ((exec-path (parse-colon-path (getenv "PATH"))))
          (executable-find (car argv)))
        ;; make-term leaves a live process in a same-named buffer alone, so a
        ;; second run of the same project while the first agent is alive
        ;; needs a name of its own to start at all.
        (let* ((base (format "witan %s" (witan--get spec "slug")))
               (name base)
               (n 1))
          (while (get-buffer (format "*%s*" name))
            (setq name (format "%s<%d>" base (cl-incf n))))
          (pop-to-buffer (apply #'make-term name (car argv) nil (cdr argv))))
      (when claim
        ;; Don't leave the task held for the lease with no agent behind it.
        (funcall witan-execute-function "witan.releaseTask"
                 (vector (list :slug (witan--get spec "slug") :uri uri
                               :claimed_at (witan--get claim "claimed_at")))))
      (user-error "witan: %s is not on PATH; %s" (car argv)
                  (if claim (format "released %s" (witan--get spec "slug")) "nothing launched")))))

(defun witan--launch (command slug)
  (let ((uri (witan--here)))
    (witan-run-spec (funcall witan-execute-function command
                             (vector (list :slug slug :uri uri)))
                    uri)))

(defun witan-run-task (slug)
  (interactive "sTask slug: ")
  (witan--launch "witan.runTask" slug))

(defun witan-run-project (slug)
  (interactive "sProject slug: ")
  (witan--launch "witan.runProject" slug))

;;; An add-on client, so it runs beside the file's own language server.
(require 'lsp-mode)

(defun witan--lsp-execute (command arguments)
  ;; To witan alone: lsp-request sends a command to every server in the
  ;; buffer, and another server's "unsupported command" error would win.
  (with-lsp-workspace
      (or (seq-find (lambda (workspace)
                      (eq (lsp--client-server-id (lsp--workspace-client workspace))
                          'witan))
                    (lsp-workspaces))
          (user-error "witan: no witan server for this buffer"))
    (lsp-request "workspace/executeCommand"
                 (list :command command :arguments arguments))))

(defun witan--lsp-show (action)
  (let ((command (witan--get action "command")))
    (witan-show-list command (witan--lsp-execute command (witan--get action "arguments")))))

(lsp-register-client
 (make-lsp-client
  :new-connection (lsp-stdio-connection '("witan" "lsp"))
  :activation-fn (lambda (&rest _) t)
  :server-id 'witan
  :add-on? t
  :multi-root t
  :action-handlers (let ((handlers (make-hash-table :test #'equal)))
                     (dolist (command witan-list-commands handlers)
                       (puthash command #'witan--lsp-show handlers)))))

(setq witan-execute-function #'witan--lsp-execute)

;;; Local additions

;; lsp-mode waits for every server in the buffer before it answers, and a graph
;; lookup takes seconds where ty takes milliseconds. So M-. and hover skip witan
;; when another server can answer; `witan-find-definition' and `witan-describe'
;; ask it too, for cross-repo definitions and the work naming a symbol.
(defvar witan-include-in-lookups nil
  "Non-nil to send definition, references and hover requests to witan as well.")

(defun witan--skip-lookups (find-workspaces message)
  "Drop witan from FIND-WORKSPACES' answer for MESSAGE if others remain."
  (let ((workspaces (funcall find-workspaces message))
        (method (if (stringp message) message (plist-get message :method))))
    (or (and (not witan-include-in-lookups)
             (member method '("textDocument/definition" "textDocument/references"
                              "textDocument/hover"))
             (seq-remove (lambda (workspace)
                           (eq (lsp--client-server-id (lsp--workspace-client workspace))
                               'witan))
                         workspaces))
        workspaces)))
(advice-add 'lsp--find-workspaces-for :around #'witan--skip-lookups)

(defun witan-find-definition ()
  "Find the definition at point, asking witan's cross-repo graph too."
  (interactive)
  (let ((witan-include-in-lookups t))
    (lsp-find-definition)))

(defun witan-describe ()
  "Describe the thing at point, including the tasks and memories naming it."
  (interactive)
  (let ((witan-include-in-lookups t))
    (lsp-describe-thing-at-point)))

;; Every command asks the witan server attached to the current buffer.
(defvar-keymap witan-map
  :doc "Witan work lists and launches."
  "d" #'witan-find-definition
  "h" #'witan-describe
  "r" #'witan-ready
  "p" #'witan-projects
  "m" #'witan-my-work
  "s" #'witan-stale-refs
  "w" #'witan-waves
  "t" #'witan-run-task
  "P" #'witan-run-project)
(keymap-global-set "C-c w" witan-map)

(provide 'witan)
;;; witan.el ends here
