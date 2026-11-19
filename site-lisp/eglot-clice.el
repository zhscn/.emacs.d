;;; eglot-clice.el --- clice extensions for Eglot -*- lexical-binding: t; -*-

;;; Commentary:
;; Register with `eglot-clice-setup', then start Eglot in C/C++ buffers.
;; A clice connection enables `clice-mode' with its buffer-local keymap.
;; Compilation contexts, build configurations, counterparts and call trees
;; use clice's extension requests.  Standard navigation and edits use Eglot.
;; In `clice-command-map': c/C explore callers/callees, b/d show base/derived types,
;; s/x/a show/switch/reset context, o toggles other contexts, f selects a
;; build configuration, h switches source/header, and r selects a refactoring.
;; Prefix C-u on c/C chooses which override families to include.
;; In call trees n/p select nodes, TAB toggles expansion, RET visits source,
;; and right/left expand or descend, collapse or ascend.  Commands operate
;; on the current row.  g refreshes the tree and q closes its window.

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'jsonrpc)
(require 'tree-widget)
(require 'xref)

(defgroup eglot-clice nil "clice extensions for Eglot." :group 'eglot)

(defcustom eglot-clice-command '("clice" "serve")
  "Command used to start clice."
  :type '(repeat string) :group 'eglot-clice)

(defcustom eglot-clice-call-type 3
  "Call tree family mask: 0 direct, 1 bases, 2 derived, 3 both."
  :type '(choice (const :tag "Direct" 0) (const :tag "Bases" 1)
                 (const :tag "Derived" 2) (const :tag "Both" 3))
  :group 'eglot-clice)

(defcustom eglot-clice-request-timeout 30
  "Seconds to wait for a clice extension request."
  :type 'number :group 'eglot-clice)

(defface eglot-clice-call-base-face
  '((t (:foreground "OrangeRed")))
  "Face for call tree nodes collected from base methods."
  :group 'eglot-clice)

(defface eglot-clice-call-derived-face
  '((t (:foreground "orange")))
  "Face for call tree nodes collected from derived methods."
  :group 'eglot-clice)

(defclass eglot-clice-server (eglot-lsp-server) ()
  :documentation "An Eglot connection supporting clice's extensions.")

(defconst eglot-clice--token-faces
  '(("character" . font-lock-string-face)
    ("escape" . font-lock-escape-face)
    ("formatSpecifier" . font-lock-constant-face)
    ("primitive" . font-lock-type-face)
    ("bracket" . font-lock-bracket-face)
    ("directive" . font-lock-preprocessor-face)
    ("header" . font-lock-string-face)
    ("module" . font-lock-constant-face)
    ("union" . font-lock-type-face)
    ("typeAlias" . font-lock-type-face)
    ("templateParameter" . font-lock-type-face)
    ("concept" . font-lock-type-face)
    ("field" . font-lock-variable-name-face)
    ("label" . font-lock-constant-face)
    ("macroParameter" . font-lock-variable-name-face)
    ("attribute" . font-lock-preprocessor-face)
    ("plain" . default)))

(dolist (entry eglot-clice--token-faces)
  (custom-declare-face
   (intern (concat "eglot-semantic-" (car entry)))
   `((t (:inherit ,(cdr entry))))
   (format "Face for clice's %s semantic tokens." (car entry))
   :group 'eglot-clice))

(defface eglot-semantic-inactive '((t (:inherit shadow)))
  "Face for preprocessor-inactive clice tokens." :group 'eglot-clice)

(cl-defmethod eglot-client-capabilities :around ((_server eglot-clice-server))
  (let* ((caps (cl-call-next-method))
         (experimental (plist-get caps :experimental))
         (text (plist-get caps :textDocument))
         (tokens (plist-get text :semanticTokens)))
    (setq experimental
          (if (hash-table-p experimental)
              (let ((copy (copy-hash-table experimental)))
                (puthash "restartServer" t copy) copy)
            (plist-put experimental :restartServer t)))
    (setq caps (plist-put caps :experimental experimental))
    (when tokens
      (setq tokens
            (plist-put tokens :tokenTypes
                       (vconcat (delete-dups
                                 (append (plist-get tokens :tokenTypes) nil
                                         (mapcar #'car eglot-clice--token-faces))))))
      (setq tokens
            (plist-put tokens :tokenModifiers
                       (vconcat (delete-dups
                                 (append (plist-get tokens :tokenModifiers)
                                         '("inactive"))))))
      (setq caps (plist-put caps :textDocument
                            (plist-put text :semanticTokens tokens))))
    caps))

(cl-defmethod eglot-handle-request
  ((server eglot-clice-server) (_method (eql clice/restartServer)) &key reason)
  ;; Reconnect after returning the JSON-RPC response: shutdown inside this
  ;; handler would close the stream before the response reaches clice.
  (run-at-time 0 nil
               (lambda ()
                 (when (jsonrpc-running-p server)
                   (message "Restarting clice: %s" reason)
                   (condition-case err (eglot-reconnect server)
                     (error (message "clice restart failed: %s"
                                     (error-message-string err)))))))
  nil)

(defun eglot-clice--server ()
  "Return the current clice server or signal a user error."
  (let ((server (eglot-current-server)))
    (unless (and server (object-of-class-p server 'eglot-clice-server)
                 (jsonrpc-running-p server))
      (user-error "This buffer has no running Eglot clice connection"))
    server))

(defun eglot-clice--request (server method params)
  "Send METHOD and PARAMS to SERVER after flushing document changes."
  (unless (jsonrpc-running-p server) (user-error "clice is no longer running"))
  (eglot--request server method params :timeout eglot-clice-request-timeout))

(defun eglot-clice--uri ()
  "Return the current file's URI."
  (unless buffer-file-name (user-error "This command needs a file buffer"))
  (eglot-path-to-uri buffer-file-name))

(defun eglot-clice--choose (prompt items label)
  "Choose one of ITEMS with PROMPT, displaying each through LABEL.
Numbering keeps distinct choices selectable even when labels coincide."
  (let* ((choices (cl-loop for item in items for i from 1
                           collect (cons (format "%d. %s" i (funcall label item)) item)))
         (answer (completing-read prompt choices nil t))
         (choice (assoc answer choices)))
    (unless choice (user-error "No item selected"))
    (cdr choice)))

(defun eglot-clice--context-label (context)
  "Describe CONTEXT for selection."
  (format "%s — %s" (plist-get context :label) (plist-get context :description)))

(defun eglot-clice-show-context ()
  "Show the current compilation context and effective compile command."
  (interactive)
  (let* ((server (eglot-clice--server))
         (current (eglot-clice--request server 'clice/currentContext
                                        (list :uri (eglot-clice--uri))))
         (context (plist-get current :context))
         (command (plist-get current :command)))
    (with-help-window "*clice context*"
      (princ (if context (eglot-clice--context-label context) "Automatic file context"))
      (princ (if (eq t (plist-get current :automatic)) "\nPicked automatically\n"
               "\nChosen explicitly\n"))
      (when-let* ((inactive (plist-get current :inactiveChoice)))
        (princ (format "\nInactive choice: %s\n" (eglot-clice--context-label inactive))))
      (when command
        (princ (format "\nCommand source: %s\nDirectory: %s\n"
                       (plist-get command :source) (plist-get command :directory)))
        (when-let* ((from (plist-get command :from))) (princ (format "From: %s\n" from)))
        (princ (mapconcat #'shell-quote-argument (plist-get command :arguments) " "))
        (when-let* ((failure (plist-get command :queryFailure)))
          (princ (format "\nCompiler query: %s\n" failure)))))))

(defun eglot-clice--contexts (server uri)
  "Read every page of SERVER's contexts for URI from one epoch.
An unstable listing is retried a bounded number of times."
  (catch 'complete
    (dotimes (_attempt 3)
      (let ((offset 0) epoch contexts changed done)
        (while (not (or changed done))
          (let* ((page (eglot-clice--request server 'clice/queryContext
                                             (list :uri uri :offset offset)))
                 (generation (plist-get page :epoch))
                 (items (append (plist-get page :contexts) nil)))
            (if (and epoch (not (equal epoch generation)))
                (setq changed t)
              (setq epoch generation contexts (append contexts items)
                    offset (+ offset (length items))
                    done (or (null items) (>= offset (plist-get page :total)))))))
        (unless changed (throw 'complete (cons epoch contexts)))))
    (user-error "Compilation contexts keep changing; try again")))

(defun eglot-clice-reset-context ()
  "Use the automatically selected compilation context."
  (interactive)
  (eglot-clice--request (eglot-clice--server) 'clice/resetContext
                        (list :uri (eglot-clice--uri)))
  (message "clice: using the automatic compilation context"))

(defun eglot-clice-switch-context ()
  "Choose a compilation context, preserving its occurrence and command hash."
  (interactive)
  (let* ((server (eglot-clice--server)) (uri (eglot-clice--uri))
         (listing (eglot-clice--contexts server uri))
         (choice (eglot-clice--choose
                  "Compilation context: " (cons 'automatic (cdr listing))
                  (lambda (item) (if (eq item 'automatic) "Automatic"
                                   (eglot-clice--context-label item))))))
    (if (eq choice 'automatic) (eglot-clice-reset-context)
      (let* ((params (list :uri uri :contextUri (plist-get choice :uri) :epoch (car listing)))
             (params (if (plist-member choice :occurrence)
                         (plist-put params :occurrence (plist-get choice :occurrence)) params))
             (params (if (plist-get choice :commandHash)
                         (plist-put params :commandHash (plist-get choice :commandHash)) params))
             (result (eglot-clice--request server 'clice/switchContext params)))
        (cond ((eq t (plist-get result :stale))
               (user-error "Compilation contexts changed; select again"))
              ((not (eq t (plist-get result :success)))
               (user-error "clice could not switch the compilation context"))
              (t (message "clice: %s" (eglot-clice--context-label choice))))))))

(defun eglot-clice-toggle-other-contexts ()
  "Toggle whether navigation includes other compilation contexts."
  (interactive)
  (let* ((server (eglot-clice--server)) (uri (eglot-clice--uri))
         (current (eglot-clice--request server 'clice/currentContext (list :uri uri)))
         (show (not (eq t (plist-get current :otherContexts)))))
    (eglot-clice--request server 'clice/showOtherContexts
                          (list :uri uri :show (if show t :json-false)))
    (message "clice: %s contexts" (if show "all compilation" "current compilation"))))

(defun eglot-clice-switch-configuration ()
  "Choose a build configuration; clice requests the restart that applies it."
  (interactive)
  (let* ((server (eglot-clice--server)) (uri (eglot-clice--uri))
         (listing (eglot-clice--request server 'clice/listConfigurations (list :uri uri)))
         (names (append (plist-get listing :configurations) nil)))
    (unless names (user-error "clice.toml declares no build configurations"))
    (let* ((name (eglot-clice--choose
                  "Build configuration: " names
                  (lambda (item)
                    (format "%s%s%s" item
                            (if (equal item (plist-get listing :active)) " (active)" "")
                            (if (equal item (plist-get listing :defaultConfiguration))
                                " (default)" "")))))
           (result (eglot-clice--request server 'clice/switchConfiguration
                                         (list :uri uri :name name))))
      (unless (eq t (plist-get result :success))
        (user-error "%s" (or (plist-get result :reason) "Configuration switch failed"))))))

(defun eglot-clice-switch-source-header ()
  "Open the preferred counterpart, or choose a source, header or module file."
  (interactive)
  (let* ((server (eglot-clice--server))
         (result (eglot-clice--request server 'clice/counterparts
                                       (list :uri (eglot-clice--uri))))
         (preferred (plist-get result :preferred))
         (items (append (plist-get result :candidates) nil)))
    (unless (or preferred items) (user-error "clice found no counterpart"))
    (let ((uri (or preferred
                   (plist-get
                    (eglot-clice--choose
                     "Counterpart: " items
                     (lambda (item)
                       (format "%s — %s" (eglot-uri-to-path (plist-get item :uri))
                               (mapconcat #'identity (plist-get item :reasons) ", "))))
                    :uri))))
      (xref-push-marker-stack)
      (find-file (eglot-uri-to-path uri)))))

(defun eglot-clice-refactor (kind)
  "Choose and apply a clice refactoring of code action KIND."
  (interactive
   (let* ((kinds (append (eglot-server-capable :codeActionProvider :codeActionKinds) nil))
          (kinds (cl-remove-if-not (lambda (kind) (string-prefix-p "refactor." kind)) kinds)))
     (list (completing-read "Refactoring kind: " kinds nil t))))
  (let* ((server (eglot-clice--server))
         (beg (if (use-region-p) (region-beginning) (point)))
         (end (if (use-region-p) (region-end) (point)))
         (params (list :textDocument (eglot--TextDocumentIdentifier)
                       :range (list :start (eglot--pos-to-lsp-position beg)
                                    :end (eglot--pos-to-lsp-position end))
                       :context (list :diagnostics [] :only (vector kind))))
         (actions (append (eglot-clice--request server 'textDocument/codeAction params) nil))
         (actions (cl-remove-if (lambda (action) (plist-get action :disabled)) actions)))
    (unless actions (user-error "No %s action available here" kind))
    (eglot-execute server (if (cdr actions)
                              (eglot-clice--choose "Refactoring: " actions
                                                   (lambda (action) (plist-get action :title)))
                            (car actions)))))

(defun eglot-clice-base ()
  "Show the standard type hierarchy's supertypes at point."
  (interactive) (eglot-clice--server) (eglot-show-type-hierarchy 'derived))

(defun eglot-clice-derived ()
  "Show the standard type hierarchy's subtypes at point."
  (interactive) (eglot-clice--server) (eglot-show-type-hierarchy 'base))

(defvar-local eglot-clice--tree-server nil)
(defvar-local eglot-clice--tree-method nil)
(defvar-local eglot-clice--tree-root nil)
(defvar-local eglot-clice--tree-call-type nil)
(defvar-local eglot-clice--tree-move-function nil)

(defun eglot-clice--visit (location)
  "Visit LOCATION with the call tree's negotiated position encoding."
  (let ((path (eglot-uri-to-path (plist-get location :uri)))
        (position (plist-get (plist-get location :range) :start))
        (move eglot-clice--tree-move-function))
    (xref-push-marker-stack)
    (pop-to-buffer (find-file-noselect path))
    (let ((eglot-move-to-linepos-function move))
      (goto-char (eglot--lsp-position-to-point position)))))

(defvar eglot-clice-tree-mode-map)

(defun eglot-clice--tree-widget (node)
  "Return an expandable widget for call tree NODE."
  (let* ((type (plist-get node :callType))
         (tag (format "%s%s" (plist-get node :name)
                      (pcase type (1 " [base]") (2 " [derived]") (_ ""))))
         (face (pcase type
                 (1 'eglot-clice-call-base-face)
                 (2 'eglot-clice-call-derived-face)
                 (_ widget-button-face)))
         (label `(push-button :tag ,tag :format "%[%t%]\n" :button-face ,face
                              :clice-node ,node :keymap ,eglot-clice-tree-mode-map
                              :notify ,(lambda (&rest _)
                                         (eglot-clice--visit (plist-get node :location))))))
    (if (zerop (or (plist-get node :numChildren) 0)) label
      `(tree-widget :node ,label :clice-node ,node
                    :open-icon (tree-widget-open-icon :keymap ,eglot-clice-tree-mode-map)
                    :close-icon (tree-widget-close-icon :keymap ,eglot-clice-tree-mode-map)
                    :empty-icon (tree-widget-empty-icon :keymap ,eglot-clice-tree-mode-map)
                    :leaf-icon (tree-widget-leaf-icon :keymap ,eglot-clice-tree-mode-map)
                    :expander
                    ,(lambda (_widget)
                       (let ((result (eglot-clice--request
                                      eglot-clice--tree-server eglot-clice--tree-method
                                      (list :id (plist-get node :id) :hierarchy t :levels 1
                                            :callType eglot-clice--tree-call-type))))
                         (mapcar #'eglot-clice--tree-widget
                                 (append (plist-get result :children) nil))))))))

(defun eglot-clice--tree-row ()
  "Return the tree or leaf widget on the current line."
  (let ((pos (line-beginning-position)) (end (line-end-position)) label)
    (while (and (< pos end) (not label))
      (let ((widget (widget-at pos)))
        (when (and widget (widget-get widget :clice-node)) (setq label widget)))
      (setq pos (1+ pos)))
    (when label
      (let ((parent (widget-get label :parent)))
        (if (and parent (tree-widget-p parent)
                 (eq label (car (widget-get parent :children))))
            parent label)))))

(defun eglot-clice--tree-focus (row)
  "Move point to ROW's name."
  (let ((label (if (tree-widget-p row) (car (widget-get row :children)) row)))
    (goto-char (widget-get label :from))))

(defun eglot-clice--tree-move (count)
  "Move COUNT visible nodes, skipping headings and blank lines."
  (let ((step (if (< count 0) -1 1)))
    (dotimes (_ (abs count))
      (let ((row (save-excursion
                   (catch 'found
                     (while (zerop (forward-line step))
                       (when-let* ((row (eglot-clice--tree-row)))
                         (throw 'found row)))))))
        (when row (eglot-clice--tree-focus row))))))

(defun eglot-clice-tree-next (&optional count)
  "Select the next COUNT visible call tree nodes."
  (interactive "p") (eglot-clice--tree-move (or count 1)))

(defun eglot-clice-tree-previous (&optional count)
  "Select the previous COUNT visible call tree nodes."
  (interactive "p") (eglot-clice--tree-move (- (or count 1))))

(defun eglot-clice--tree-current-row ()
  "Return the current row, or report that point is outside the tree."
  (or (eglot-clice--tree-row) (user-error "No call tree node on this line")))

(defun eglot-clice--tree-toggle (row)
  "Toggle ROW's children and keep point on its name."
  (when (tree-widget-p row)
    (widget-apply-action row)
    (widget-setup)
    (eglot-clice--tree-focus row)))

(defun eglot-clice-tree-toggle ()
  "Expand or collapse the current node from anywhere on its line."
  (interactive)
  (eglot-clice--tree-toggle (eglot-clice--tree-current-row)))

(defun eglot-clice-tree-expand ()
  "Expand a closed node, or select its first child when already open."
  (interactive)
  (let ((row (eglot-clice--tree-current-row)))
    (when (tree-widget-p row)
      (if (widget-get row :open)
          (when-let* ((child (cadr (widget-get row :children))))
            (eglot-clice--tree-focus child))
        (eglot-clice--tree-toggle row)))))

(defun eglot-clice-tree-collapse ()
  "Collapse an open node, or select the parent of a closed or leaf node."
  (interactive)
  (let ((row (eglot-clice--tree-current-row)))
    (if (and (tree-widget-p row) (widget-get row :open))
        (eglot-clice--tree-toggle row)
      (when-let* ((parent (widget-get row :parent)))
        (eglot-clice--tree-focus parent)))))

(defun eglot-clice-tree-visit ()
  "Visit the current node's source from anywhere on its line."
  (interactive)
  (eglot-clice--visit (plist-get (widget-get (eglot-clice--tree-current-row) :clice-node)
				 :location)))

(defun eglot-clice--render-tree ()
  "Render the current call tree root."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert (format "%s — n/p moves; TAB toggles; RET visits; h/l folds/descends; g refreshes; q quits\n\n"
                    eglot-clice--tree-method))
    (let ((root (widget-create (eglot-clice--tree-widget eglot-clice--tree-root))))
      (when (eq (widget-type root) 'tree-widget) (widget-apply-action root)))
    (widget-setup)
    (goto-char (point-min))
    (eglot-clice-tree-next)))

(defun eglot-clice-tree-refresh ()
  "Refresh the current tree using its root symbol id."
  (interactive)
  (let ((root (eglot-clice--request
               eglot-clice--tree-server eglot-clice--tree-method
               (list :id (plist-get eglot-clice--tree-root :id) :hierarchy t :levels 0
                     :callType eglot-clice--tree-call-type))))
    (unless root (user-error "The call tree root is no longer indexed"))
    (setq eglot-clice--tree-root root)
    (eglot-clice--render-tree)))

(define-derived-mode eglot-clice-tree-mode special-mode "clice calls"
  "Explore callers or callees, including base and derived method calls.
Commands operate on the entire node line.
\\{eglot-clice-tree-mode-map}"
  (setq-local tree-widget-image-enable nil)
  (hl-line-mode 1))

(dolist (binding '(("n" . eglot-clice-tree-next) ("j" . eglot-clice-tree-next)
                   ("<down>" . eglot-clice-tree-next)
                   ("p" . eglot-clice-tree-previous) ("k" . eglot-clice-tree-previous)
                   ("<up>" . eglot-clice-tree-previous)
                   ("TAB" . eglot-clice-tree-toggle) ("<tab>" . eglot-clice-tree-toggle)
                   ("SPC" . eglot-clice-tree-toggle)
                   ("l" . eglot-clice-tree-expand) ("<right>" . eglot-clice-tree-expand)
                   ("h" . eglot-clice-tree-collapse) ("<left>" . eglot-clice-tree-collapse)
                   ("<backtab>" . eglot-clice-tree-collapse)
                   ("RET" . eglot-clice-tree-visit) ("<return>" . eglot-clice-tree-visit)
                   ("g" . eglot-clice-tree-refresh)))
  (define-key eglot-clice-tree-mode-map (kbd (car binding)) (cdr binding)))
(define-key eglot-clice-tree-mode-map [down-mouse-1] #'tree-widget-button-click)

(defun eglot-clice--show-tree (method ask)
  "Show METHOD's call tree at point; with ASK, choose a family mask."
  (let* ((server (eglot-clice--server))
         (mask (if ask
                   (eglot-clice--choose "Include calls from: " '(0 1 2 3)
                                        (lambda (value) (nth value '("Direct" "Bases" "Derived" "Both"))))
                 eglot-clice-call-type))
         (root (eglot-clice--request
                server method (append (eglot--TextDocumentPositionParams)
                                      (list :hierarchy t :levels 0 :callType mask))))
         (move eglot-move-to-linepos-function))
    (unless root (user-error "No indexed function at point"))
    (with-current-buffer (get-buffer-create (format "*clice %s*" method))
      (eglot-clice-tree-mode)
      (setq eglot-clice--tree-server server eglot-clice--tree-method method
            eglot-clice--tree-root root eglot-clice--tree-call-type mask
            eglot-clice--tree-move-function move)
      (eglot-clice--render-tree)
      (pop-to-buffer (current-buffer)))))

(defun eglot-clice-caller (&optional ask)
  "Explore callers at point; with prefix ASK, choose direct/base/derived calls."
  (interactive "P") (eglot-clice--show-tree '$clice/caller ask))

(defun eglot-clice-callee (&optional ask)
  "Explore callees at point; with prefix ASK, choose direct/base/derived calls."
  (interactive "P") (eglot-clice--show-tree '$clice/callee ask))

(defvar clice-command-map
  (let ((map (make-sparse-keymap)))
    (dolist (binding '(("c" . eglot-clice-caller) ("C" . eglot-clice-callee)
                       ("s" . eglot-clice-show-context) ("x" . eglot-clice-switch-context)
                       ("a" . eglot-clice-reset-context) ("o" . eglot-clice-toggle-other-contexts)
                       ("f" . eglot-clice-switch-configuration)
                       ("h" . eglot-clice-switch-source-header)
                       ("r" . eglot-clice-refactor) ("b" . eglot-clice-base)
                       ("d" . eglot-clice-derived)))
      (define-key map (kbd (car binding)) (cdr binding)))
    map)
  "Prefix keymap for clice commands.")

(defvar clice-mode-map (make-sparse-keymap)
  "Keymap active in buffers with `clice-mode' enabled.
Bind `clice-command-map' to a prefix here in your personal configuration.")

(define-minor-mode clice-mode
  "Buffer-local commands for clice, enabled automatically on Eglot attach.
All bindings live in `clice-mode-map', with commands grouped under
`clice-command-map'.  Disabling the mode removes its key bindings.
\\{clice-mode-map}"
  :lighter " clice" :keymap clice-mode-map)

(defun eglot-clice--managed-mode ()
  "Enable clice commands and semantic faces only for clice-managed buffers."
  (let ((server (eglot-current-server)))
    (clice-mode (if (and (eglot-managed-p) server
                         (object-of-class-p server 'eglot-clice-server)) 1 -1))
    (when (and clice-mode (boundp 'eglot-semantic-token-types))
      (setq-local eglot-semantic-token-types
                  (delete-dups (append eglot-semantic-token-types
                                       (mapcar #'car eglot-clice--token-faces))))
      (setq-local eglot-semantic-token-modifiers
                  (delete-dups (append eglot-semantic-token-modifiers '("inactive"))))
      (eglot-semantic-tokens-mode 1))))

(defun eglot-clice--contact (&rest _)
  "Return the current clice command and server class."
  (cons 'eglot-clice-server eglot-clice-command))

;;;###autoload
(defun eglot-clice-setup ()
  "Register clice for C/C++ and enable its buffer commands on Eglot attach."
  (add-to-list 'eglot-server-programs
               '((c-mode c-ts-mode c++-mode c++-ts-mode objc-mode) . eglot-clice--contact))
  (add-hook 'eglot-managed-mode-hook #'eglot-clice--managed-mode))

(provide 'eglot-clice)
;;; eglot-clice.el ends here
