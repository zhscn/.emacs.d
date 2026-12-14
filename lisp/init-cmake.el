;;; init-cmake.el --- Indent CMake source lists -*- lexical-binding: t; -*-

(require 'cmake-mode)

(defun my-cmake--sources-base (open)
  "Return the indentation of target_sources if OPEN starts its argument list."
  (when open
    (save-excursion
      (goto-char open)
      (back-to-indentation)
      (let ((case-fold-search t))
        (when (and (looking-at (rx "target_sources" (* blank) "("))
                   (= (match-end 0) (1+ open)))
          (current-column))))))

(defun my-cmake--source-step (state argument)
  "Return (LEVEL NEXT-STATE [list]) for ARGUMENT in STATE.
LEVEL counts from the command.  A list can align subsequent items
with the first argument when it shares a line with the keyword."
  (cond
   ((eq state 'target) '(1 scope))
   ((member argument '("PUBLIC" "PRIVATE" "INTERFACE")) '(1 group list))
   ((eq state 'scope) '(1 scope))
   ;; The first argument of a group selects the signature.  Once a
   ;; plain source appears, only a new scope can start a file set.
   ((eq state 'sources) '(2 sources))
   ((equal argument "FILE_SET") '(2 name))
   ((eq state 'group) '(2 sources))
   ((eq state 'name) '(3 fields))
   ((equal argument "TYPE") '(3 type))
   ((member argument '("BASE_DIRS" "FILES")) '(3 paths list))
   ((eq state 'type) '(4 fields))
   ((eq state 'paths) '(4 paths))
   (t '(3 fields))))

(defun my-cmake--read-argument ()
  "Consume one CMake argument, removing literal quote or bracket delimiters."
  (cond
   ((looking-at (rx "[" (group (* "=")) "["))
    (let ((close (concat "]" (match-string 1) "]"))
          (start (match-end 0)))
      (goto-char start)
      (when (search-forward close nil 'move)
        (buffer-substring-no-properties start (match-beginning 0)))))
   ((looking-at cmake-regex-token)
    (let ((token (match-string-no-properties 0)))
      (goto-char (match-end 0))
      (if (string-prefix-p "\"" token) (substring token 1 -1) token)))
   ;; Keep moving through incomplete arguments while the user types.
   ((not (eobp)) (forward-char 1) nil)))

(defvar-local my-cmake--source-cache nil
  "Last (OPEN BOL STATE ALIGN) before the line being indented.")

(defun my-cmake--invalidate-source-cache (beg _end)
  "Discard the cached argument state if an edit at BEG affects it."
  (when (and my-cmake--source-cache (< beg (cadr my-cmake--source-cache)))
    (setq my-cmake--source-cache nil)))

(defun my-cmake--source-column (open base)
  "Compute the argument column at point in a call starting at OPEN and BASE."
  ;; Region indentation visits successive lines.  Reuse the parsed prefix
  ;; so a long list of files only has to be read once.
  (let* ((bol (line-beginning-position))
         (cache (and (eq open (car my-cmake--source-cache))
                     (<= (cadr my-cmake--source-cache) bol)
                     my-cmake--source-cache))
         (state (or (nth 2 cache) 'target))
         (align (nth 3 cache)))
    (save-excursion
      (goto-char (or (cadr cache) (1+ open)))
      (while (progn (forward-comment (point-max)) (< (point) bol))
        (let ((step (my-cmake--source-step state (my-cmake--read-argument))))
          (setq state (cadr step))
          (when (nth 2 step)
            (skip-chars-forward " \t")
            (setq align (unless (looking-at-p (rx (or eol "#"))) (current-column)))))))
    (setq my-cmake--source-cache (list open bol state align))
    ;; Gersemi places leading comments at the next argument's level and
    ;; trailing comments at the same level as the target name.
    (when (eq (char-after) ?#) (forward-comment (point-max)))
    (if (eq (char-after) ?\))
        (+ base cmake-tab-width)
      (let ((step (my-cmake--source-step state (my-cmake--read-argument))))
        (if (and align (not (nth 2 step)) (memq (cadr step) '(sources paths)))
            align
          (+ base (* cmake-tab-width (car step))))))))

(defun my-cmake--after-sources ()
  "Resume the command's indentation when the last file shares its line with )."
  (let ((closing (looking-at-p cmake-regex-close)))
    (forward-comment (- (point)))
    (when (eq (char-before) ?\))
      (when-let* ((open (nth 1 (syntax-ppss (1- (point)))))
                  (base (my-cmake--sources-base open)))
        (if closing (max 0 (- base cmake-tab-width)) base)))))

(defun my-cmake--source-indentation (open)
  "Return the source list column for OPEN, or nil for ordinary CMake code."
  (if (not open)
      (my-cmake--after-sources)
    (when-let* ((base (my-cmake--sources-base open)))
      (if (eq (char-after) ?\))
          base
        (my-cmake--source-column open base)))))

(defun my-cmake-indent-line ()
  "Indent target_sources groups and delegate other commands to cmake-mode."
  (save-match-data
    (let ((state (save-excursion (syntax-ppss (line-beginning-position)))))
      (unless (nth 8 state)
        (if-let* ((column (save-excursion
                            (back-to-indentation)
                            (my-cmake--source-indentation (nth 1 state)))))
            (cmake-indent-line-to column)
          (cmake-indent))))))

(defun my-cmake--electric-indent (char)
  "Reindent after a leading keyword and space or a closing parenthesis."
  (when (memq char '(?\s ?\)))
    (save-excursion
      (let ((end (point))
            (case-fold-search nil))
        (back-to-indentation)
        (and (looking-at (rx (or ")" (seq (or "PUBLIC" "PRIVATE" "INTERFACE"
                                              "FILE_SET" "TYPE" "BASE_DIRS" "FILES")
                                          " "))))
             (= (match-end 0) end)
             (my-cmake--sources-base (nth 1 (syntax-ppss))))))))

(defun my-cmake-setup ()
  "Enable syntax-aware target_sources indentation in the current buffer."
  (setq-local indent-line-function #'my-cmake-indent-line)
  (add-hook 'before-change-functions #'my-cmake--invalidate-source-cache nil t)
  (add-hook 'electric-indent-functions #'my-cmake--electric-indent nil t))

(add-hook 'cmake-mode-hook #'my-cmake-setup)

(defun my-cmake-format-buffer ()
  "Format the buffer with Gersemi's expanded lists and `cmake-tab-width'."
  (interactive nil cmake-mode)
  (barf-if-buffer-read-only)
  (save-restriction
    (widen)
    (let ((source (current-buffer))
          (errors (make-temp-file "gersemi-")))
      (unwind-protect
          (with-temp-buffer
            (let* ((output (current-buffer))
                   (status (with-current-buffer source
                             (call-process-region
                              nil nil "gersemi" nil (list output errors) nil
                              "--indent" (number-to-string cmake-tab-width)
                              "--list-expansion" "favour-expansion" "-"))))
              (unless (equal status 0)
                (erase-buffer)
                (insert-file-contents errors)
                (user-error "Gersemi failed (%s) %s" status (string-trim (buffer-string))))
              ;; A project can disable formatting.  Gersemi then exits
              ;; successfully with no output even for nonempty input.
              (when (and (zerop (buffer-size)) (> (buffer-size source) 0))
                (user-error "Gersemi produced no output"))
              (with-current-buffer source
                (replace-region-contents (point-min) (point-max) output))))
        (delete-file errors)))))

(provide 'init-cmake)
;;; init-cmake.el ends here
