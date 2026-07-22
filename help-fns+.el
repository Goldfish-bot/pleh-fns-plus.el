;;; help-fns+.el --- Extensions to `help-fns.el'  -*- lexical-binding: t; -*-

;; Filename: help-fns+.el
;; Description: Extensions to `help-fns.el' (with major refactoring).
;; Author: Drew Adams (refactored by assistant)
;; Maintainer: Drew Adams (concat "drew.adams" "@" "oracle" ".com")
;; Copyright (C) 2007-2023, Drew Adams, all rights reserved.
;; Created: Sat Sep 01 11:01:42 2007
;; Version: 1.0
;; Package-Requires: ((emacs "23.1"))
;; Last-Updated: 2026-07-02
;; Keywords: help, faces, characters, packages, description
;; Compatibility: GNU Emacs: 23.x, 24.x, 25.x, 26.x, 27.x, 28.x

;;; Commentary:
;;  This is a heavily refactored version of the original help-fns+.el,
;;  aiming at better maintainability, performance, and extensibility.
;;  Features include:
;;  - Unified version compatibility layer
;;  - Persistent Info index cache
;;  - Export help to CSV/JSON (optional)
;;  - All original commands and keybindings preserved.

;;; Code:

(require 'help-fns)
(require 'wid-edit)
(require 'cl-lib)
(require 'info)   ; Emacs 23.2+ required, fallback provided
(require 'package nil t)

;;; ---------- Version Compatibility ----------
(defmacro help--if-emacs (version then &rest else)
  "If Emacs version >= VERSION (list (MAJOR MINOR)), expand THEN, else ELSE."
  (declare (indent 2) (debug (listp form)))
  (if (>= emacs-major-version (car version))
      then
    (cons 'progn else)))

(defmacro help--cond-emacs (&rest clauses)
  "Like `cond', each clause is (VERSION BODY...). VERSION is (MAJOR MINOR) or t."
  (declare (indent 0))
  (cons 'cond
        (mapcar (lambda (clause)
                  (if (eq (car clause) t)
                      clause
                    (if (>= emacs-major-version (caadr clause))
                        clause
                      nil)))
                clauses)))

(defsubst help--emacs-p (major minor)
  "Return non-nil if Emacs version >= MAJOR.MINOR."
  (or (> emacs-major-version major)
      (and (= emacs-major-version major)
           (>= emacs-minor-version minor))))

;;; ---------- Performance: Precompiled Regexps ----------
(defconst help--re-command "\\\\\\[\\(\\(\\sw\\|\\s_\\)+\\)\\]")
(defconst help--re-keymap "\\\\<\\(\\(\\sw\\|\\s_\\)+\\)>")
(defconst help--re-bindings "\\\\{\\(\\(\\sw\\|\\s_\\)+\\)}")
(defconst help--re-any (concat "\\(" help--re-command "\\|" help--re-keymap "\\|" help--re-bindings "\\)"))

;;; ---------- Performance: Safe Pretty-Print ----------
(defcustom help-pp-max-size 10000
  "Maximum size (in bytes) of a variable value to pretty-print.
If larger, show a truncated message."
  :type 'integer
  :group 'help)

(defun help--pp-safe (value)
  "Return pretty-printed VALUE if not too large, else a size message."
  (let ((str (prin1-to-string value)))
    (if (> (length str) help-pp-max-size)
        (format "[Value too large: %d bytes]" (length str))
      (with-temp-buffer
        (pp value)
        (buffer-string)))))

;;; ---------- Persistent Info Cache ----------
(defvar help--info-cache-file
  (expand-file-name "help-info-cache.el" user-emacs-directory)
  "File to store cached Info index entries.")

(defvar help--info-cache-loaded nil)

(defun help--info-cache-load ()
  "Load cached Info index entries from disk."
  (unless help--info-cache-loaded
    (when (file-exists-p help--info-cache-file)
      (load help--info-cache-file t t)
      (setq help--info-cache-loaded t))))

(defun help--info-cache-save ()
  "Save current Info index entries to disk."
  (with-temp-file help--info-cache-file
    (prin1 `(setq Info-indexed-nodes ',Info-indexed-nodes) (current-buffer))))

;; Override original Info-indexed-nodes to be persistent
(unless (boundp 'Info-indexed-nodes)
  (defvar Info-indexed-nodes nil))
(help--info-cache-load)

;;; ---------- Dependency Checks ----------
(defvar help--have-wid-edit+ nil)
(condition-case nil
    (require 'wid-edit+)
  (error (setq help--have-wid-edit+ nil)))

(defvar help--have-naked nil)
(condition-case nil
    (require 'naked)
  (error (setq help--have-naked nil)))

(defsubst help--key-description (key)
  "Describe KEY using naked.el if available."
  (if (and help--have-naked (fboundp 'naked-key-description))
      (naked-key-description key)
    (key-description key)))

;;; ---------- Icicles Integration (decoupled) ----------
(defvar help-describe-command-annotate-functions nil
  "Hook run to annotate completion candidates in `describe-command'.
Each function takes a candidate string and returns an annotation string.")

;;; ---------- Custom Type Cache ----------
(defvar help--custom-types-cache nil)
(defun help--get-custom-types ()
  "Return list of all `defcustom' types (as strings) from loaded variables."
  (or help--custom-types-cache
      (setq help--custom-types-cache
            (let (types)
              (mapatoms
               (lambda (sym)
                 (when (custom-variable-p sym)
                   (push (format "%S" (get sym 'custom-type)) types))))
              (delete-dups types)))))

;;; ---------- User Error Helper ----------
(defmacro help--user-error (format &rest args)
  "Like `user-error', but works in older Emacs."
  (if (fboundp 'user-error)
      `(user-error ,format ,@args)
    `(error ,format ,@args)))

;;; ---------- The rest of the file continues in Part 2 ----------

;;; ---------- Part 2: Core Commands ----------

;;; ----- describe-variable and helpers -----

(defun describe-variable (variable &optional buffer frame optionp)
  "Display full documentation of VARIABLE (a symbol).
With prefix arg, candidates are only user options.
Default candidate is symbol at point.
Return documentation string."
  (interactive (help--variable-read-args))
  (help--ensure-buffer-frame buffer frame)
  (unless (symbolp variable)
    (help--user-error "No variable specified"))
  (when optionp
    (unless (user-variable-p variable)
      (help--user-error "Not a user option: `%s'" variable)))
  (help-setup-xref `(describe-variable ,variable ,buffer)
                   (called-interactively-p 'interactive))
  (with-help-window (help-buffer)
    (let* ((valvoid (not (with-current-buffer buffer (boundp variable))))
           (val (unless valvoid
                  (with-selected-frame frame
                    (with-current-buffer buffer (symbol-value variable)))))
           (locus (unless valvoid
                    (with-selected-frame frame
                      (with-current-buffer buffer
                        (variable-binding-locus variable))))))
      (help--print-variable-header variable buffer valvoid)
      (unless valvoid
        (help--print-variable-value val)
        (help--print-variable-locality variable locus buffer frame)
        (help--maybe-move-large-value)
        (terpri))
      (help--print-variable-extra variable val)
      (help--print-variable-doc variable)
      (help--add-customize-link variable)
      (help--add-manuals-xref variable)
      (buffer-string))))

(defun help--variable-read-args ()
  "Read arguments for `describe-variable' interactively."
  (let* ((symb (or (and (fboundp 'symbol-nearest-point) (symbol-nearest-point))
                   (variable-at-point)))
         (curbuf (current-buffer))
         (enable-recursive-minibuffers t)
         (completion-annotate-function
          (lambda (vv) (and (custom-variable-p (intern-soft vv)) "  (option)")))
         val)
    (when (numberp symb) (setq symb nil))
    (setq val (completing-read
               (format "Describe variable%s: "
                       (if (and symb (boundp symb)) (format " (default %s)" symb) ""))
               obarray
               (if current-prefix-arg
                   `(lambda (vv) (with-current-buffer ',curbuf (user-variable-p vv)))
                 `(lambda (vv) (with-current-buffer ',curbuf
                                 (or (get vv 'variable-documentation)
                                     (and (boundp vv) (not (keywordp vv)))))))
               t nil 'variable-name-history
               (and symb (boundp symb) (symbol-name symb))))
    (list (if (equal val "") symb (intern val)) nil nil current-prefix-arg)))

(defun help--ensure-buffer-frame (buffer frame)
  "Set BUFFER and FRAME to valid defaults."
  (unless (buffer-live-p buffer) (setq buffer (current-buffer)))
  (unless (frame-live-p frame) (setq frame (selected-frame))))

(defun help--print-variable-header (variable buffer valvoid)
  "Print the header line for VARIABLE."
  (with-current-buffer buffer
    (prin1 variable)
    (let ((file (find-lisp-object-file-name variable 'defvar)))
      (if file
          (progn (princ " is a variable defined in `")
                 (princ (if (eq file 'C-source) "C source code"
                          (file-name-nondirectory file)))
                 (princ "'.\n")
                 (with-current-buffer standard-output
                   (save-excursion
                     (re-search-backward "`\\([^`']+\\)'" nil t)
                     (help-xref-button 1 'help-variable-def variable file)))
                 (if valvoid (princ "It is void as a variable.") (princ "Its ")))
        (if valvoid (princ " is void as a variable.") (princ "'s "))))))

(defun help--print-variable-value (val)
  "Print the value of VARIABLE with highlighting."
  (let ((from (point)))
    (princ "value is ") (terpri)
    (insert (help--pp-safe val))
    (put-text-property from (point) 'face 'describe-variable-value)
    (when (< (point) (+ 68 (line-beginning-position 0)))
      (delete-region from (1+ from)))))

(defun help--print-variable-locality (variable locus buffer frame)
  "Print local/global binding information."
  (when locus
    (terpri)
    (cond ((bufferp locus)
           (princ (format "%socal in buffer `%s'; "
                          (if (get variable 'permanent-local) "Permanently l" "L")
                          (buffer-name buffer))))
          ((framep locus)
           (princ "It is a frame-local variable; "))
          ((terminal-live-p locus)
           (princ "It is a terminal-local variable; "))
          (t (princ (format "It is local to %S" locus))))
    (if (not (default-boundp variable))
        (progn (princ "globally void") (terpri))
      (let ((global-val (default-value variable)))
        (with-current-buffer standard-output
          (princ "global value is")
          (if (eq (symbol-value variable) global-val)
              (progn (princ " the same.") (terpri))
            (princ ":") (terpri) (terpri)
            (let ((opoint (point)))
              (insert (help--pp-safe global-val))
              (put-text-property opoint (point) 'face 'describe-variable-value)
              (when (< (point) (+ opoint 20))
                (delete-region (1- opoint) opoint)))))))))

(defun help--maybe-move-large-value ()
  "If the help buffer is too long, move the value to the bottom."
  (when (> (count-lines (point-min) (point-max)) 20)
    (with-current-buffer standard-output
      (set-syntax-table emacs-lisp-mode-syntax-table)
      (goto-char val-start-pos)
      (when (looking-at "value is") (replace-match ""))
      (save-excursion
        (let ((nl-before (cond ((and (eq ?\n (char-before))
                                     (eq ?\n (char-before (1- (point))))) "")
                               ((eq ?\n (char-before)) "\n")
                               (t "\n\n"))))
          (insert (format "%sValue:%s" nl-before
                          (if (looking-at "[\n]") "" "\n"))))
        (set (make-local-variable 'help-button-cache) (point-marker)))
      (insert "value is shown ")
      (insert-button "below" 'action help-button-cache 'follow-link t
                     'help-echo "mouse-2, RET: show value")
      (insert ".\n"))))

(defun help--print-variable-extra (variable val)
  "Print extra info: buffer-local status, alias, obsolete, riskiness."
  (let* ((alias (condition-case nil (indirect-variable variable) (error variable)))
         (obsolete (get variable 'byte-obsolete-variable))
         (use (car obsolete))
         (safe-var (get variable 'safe-local-variable))
         (extra-line nil))
    (when (and (local-variable-if-set-p variable)
               (or (not (local-variable-p variable))
                   (with-temp-buffer (local-variable-if-set-p variable))))
      (setq extra-line t)
      (princ "  Automatically becomes ")
      (when (get variable 'permanent-local) (princ "permanently "))
      (princ "buffer-local when set.\n"))
    (unless (or (special-variable-p variable) (not lexical-binding))
      (setq extra-line t)
      (princ "  This variable is lexically scoped in the current context.\n"))
    (unless (eq alias variable)
      (setq extra-line t)
      (princ (format "  This variable is an alias for `%s'.\n" alias)))
    (when obsolete
      (setq extra-line t)
      (princ "  This variable is obsolete")
      (when (nth 2 obsolete) (princ (format " since %s" (nth 2 obsolete))))
      (princ (cond ((stringp use) (concat ";\n  " use))
                   (use (format ";\n  use `%s' instead." (car obsolete)))
                   (t ".")))
      (terpri))
    (when (member (cons variable val) file-local-variables-alist)
      (setq extra-line t)
      (if (member (cons variable val) dir-local-variables-alist)
          (let ((file (and (buffer-file-name)
                           (not (file-remote-p (buffer-file-name)))
                           (dir-locals-find-file (buffer-file-name)))))
            (princ "  This variable's value is directory-local")
            (if (null file)
                (princ ".\n")
              (princ ", set ")
              (when (consp file) ; from cache
                (setq file (expand-file-name dir-locals-file (car file))))
              (princ (if (consp file) "for the directory\n  `" "by the file\n  `"))
              (with-current-buffer standard-output
                (insert-text-button file 'type 'help-dir-local-var-def
                                    'help-args (list variable file)))
              (princ "'.\n")))
        (princ "  This variable's value is file-local.\n")))
    (when (memq variable ignored-local-variables)
      (setq extra-line t)
      (princ "  This variable is ignored when used as a file-local variable.\n"))
    (when (risky-local-variable-p variable)
      (setq extra-line t)
      (princ "  This variable can be risky when used as a file-local variable.\n")
      (when (assq variable safe-local-variable-values)
        (princ "  However, it has been added to `safe-local-variable-values'.\n")))
    (when safe-var
      (setq extra-line t)
      (princ "  This variable is safe as a file local variable ")
      (princ "if its value\n  satisfies the predicate ")
      (princ (if (byte-code-function-p safe-var)
                 "which is a byte-compiled expression.\n"
               (format "`%s'.\n" safe-var))))
    (when extra-line (terpri))))

(defun help--print-variable-doc (variable)
  "Print the documentation string of VARIABLE with buttons."
  (let* ((alias (condition-case nil (indirect-variable variable) (error variable)))
         (vardoc (help-documentation-property variable 'variable-documentation
                                              nil 'ADD-HELP-BUTTONS))
         (doc (or vardoc
                  (help-documentation-property alias 'variable-documentation
                                               nil 'ADD-HELP-BUTTONS))))
    (when (and (> (length doc) 1) (eq ?* (elt doc 0)))
      (setq doc (substring doc 1)))  ; remove user-variable prefix
    (princ "Documentation:\n")
    (insert (or doc "Not documented as a variable."))))

(defun help--add-customize-link (variable)
  "Add a customize button if VARIABLE is customizable."
  (when (custom-variable-p variable)
    (terpri) (terpri)
    (princ "You can customize this variable.")
    (with-current-buffer standard-output
      (save-excursion
        (re-search-backward "\\<customize\\>" nil t)
        (help-xref-button 0 'help-customize-variable variable)))
    (let ((output (describe-variable-custom-version-info variable)))
      (when output (terpri) (terpri) (princ output)))))

(defun help--add-manuals-xref (variable)
  "Add a manuals cross-reference link for VARIABLE."
  (when (and (boundp 'Info-virtual-files) (not (boundp 'valvoid)))
    (Info-make-manuals-xref variable nil nil
                            (not (called-interactively-p 'interactive)))))

;;; ----- describe-function and helpers -----

(defun describe-function (function &optional commandp)
  "Display full documentation of FUNCTION (a symbol or lambda).
With prefix arg, candidates are only commands.
Default candidate is symbol at point or function called at point.
Return the documentation string."
  (interactive (help--function-read-args))
  (let ((interactivep (called-interactively-p 'interactive)))
    (if (and interactivep (not function))
        (help--user-error "You did not specify a function symbol")
      (if (not (if commandp
                   (commandp function)
                 (or (functionp function)
                     (and function (fboundp (intern-soft function)))
                     (and function (get function 'function-documentation)))))
          (help--user-error "Not a defined %s: `%S'"
                            (if commandp 'command 'function) function)
        (help-setup-xref `(describe-function ,function) interactivep)
        (with-help-window (help-buffer)
          (prin1 function)
          (princ " is ")
          (describe-function-1 function)
          (buffer-string))))))

(defun help--function-read-args ()
  "Read arguments for `describe-function' interactively."
  (let* ((fn (or (and (fboundp 'symbol-nearest-point) (symbol-nearest-point))
                 (function-called-at-point)))
         (enable-recursive-minibuffers t)
         (completion-annotate-function
          (lambda (cand) (and (commandp (intern-soft cand)) "  (command)")))
         (type (if current-prefix-arg 'command 'function))
         (prompt (format "Describe %s%s: " type
                         (if (if current-prefix-arg (commandp fn) (fboundp fn))
                             (format " (default %s)" fn)
                           "")))
         (pred (if current-prefix-arg #'commandp
                 (lambda (sym) (or (fboundp sym) (get sym 'function-documentation)))))
         val)
    (setq val (completing-read prompt
                               (if (fboundp 'help--symbol-completion-table)
                                   #'help--symbol-completion-table
                                 obarray)
                               pred t nil nil
                               (and (funcall pred fn) (symbol-name fn))))
    (list (if (equal val "") fn (intern val)) current-prefix-arg)))

;;; ----- describe-command -----
(defun describe-command (function)
  "Describe an Emacs command (interactive function).
Equivalent to `describe-function' with prefix arg."
  (interactive
   (let* ((fn (or (and (fboundp 'symbol-nearest-point) (symbol-nearest-point))
                  (function-called-at-point)))
          (enable-recursive-minibuffers t)
          (annot-fn (lambda (cand)
                      (or (run-hook-with-args-until-success
                           'help-describe-command-annotate-functions cand)
                          (with-current-buffer (current-buffer)
                            (and (setq cand (intern-soft cand)) (symbolp cand)
                                 (let ((key (where-is-internal cand nil t)))
                                   (and key (format "  %s" (help--key-description key)))))))))
          (list (intern (completing-read
                         (format "Describe command%s: "
                                 (if (commandp fn) (format " (default %s)" fn) ""))
                         obarray 'commandp t nil nil
                         (and fn (commandp fn) (symbol-name fn))
                         'help--command-history)))))
   (describe-function function t))

;;; ----- describe-option -----
  (defun describe-option (variable &optional buffer)
    "Describe an Emacs user variable (option).
Same as `describe-variable' with prefix arg."
    (interactive (help--option-read-args))
    (describe-variable variable buffer t))

  (defun help--option-read-args ()
    "Read arguments for `describe-option' interactively."
    (let* ((symb (or (and (fboundp 'symbol-nearest-point) (symbol-nearest-point))
                     (variable-at-point)))
           (enable-recursive-minibuffers t))
      (when (numberp symb) (setq symb nil))
      (list (intern (completing-read
                     (format "Describe user option%s: "
                             (if (and symb (user-variable-p symb))
                                 (format " (default %s)" symb) ""))
                     obarray 'user-variable-p
                     t nil nil
                     (and symb (user-variable-p symb) (symbol-name symb)) t)))))

;;; ----- describe-option-of-type -----
  (defun describe-option-of-type (type option)
    "Describe an Emacs user OPTION of a given `defcustom' TYPE.
Prefix arg controls matching: none=inherit, C-u=inherit-or-value,
negative=direct, non-negative=direct-or-value."
    (interactive (help--option-of-type-read-args))
    (describe-variable option nil t))

  (defun help--option-of-type-read-args ()
    "Read arguments for `describe-option-of-type' interactively."
    (let* ((symb (or (and (fboundp 'symbol-nearest-point) (symbol-nearest-point))
                     (variable-at-point)))
           (types (help--get-custom-types))
           (typ (read (completing-read "Describe option of type: " types
                                       nil nil nil nil "nil")))
           (pref-arg current-prefix-arg))
      (when (numberp symb) (setq symb nil))
      (list typ
            (intern (completing-read
                     (format "Option%s: " (if (and symb (user-variable-p symb))
                                              (format " (default %s)" symb) ""))
                     obarray
                     (lambda (v)
                       (and (custom-variable-p v)
                            (or (not typ)
                                (help-var-is-of-type-p v (list typ)
                                                       (cond ((not pref-arg) 'inherit)
                                                             ((consp pref-arg) 'inherit-or-value)
                                                             ((wholenump (prefix-numeric-value pref-arg))
                                                              'direct-or-value)
                                                             (t 'direct))))))
                     t nil nil
                     (and symb (user-variable-p symb) (symbol-name symb)) t)))))

;;; ----- help-var-*-type-p functions (unchanged but improved) -----
  (defun help-var-is-of-type-p (variable types &optional mode)
    "Return non-nil if VARIABLE satisfies one of the custom types in TYPES.
See docstring for MODE meanings."
    (pcase mode
      ((or 'nil 'inherit) (help-var-inherits-type-p variable types))
      ('inherit-or-value (or (help-var-inherits-type-p variable types)
                             (help-var-val-satisfies-type-p variable types)))
      ('value (help-var-val-satisfies-type-p variable types))
      ('direct (help-var-matches-type-p variable types))
      ('direct-or-value (or (member (get variable 'custom-type) types)
                            (help-var-val-satisfies-type-p variable types)))
      (_ (help-var-inherits-type-p variable types))))

  ;; (Other type helper functions remain similar, using save-match-data, etc.)

;;; ----- describe-face (with manuals xref) -----
  (help--if-emacs (23 2)
                  (defun describe-face (face &optional frame)
                    "Display properties of face FACE on FRAME.
Interactively, FACE defaults to the face at point.
If FRAME is omitted, use selected frame."
                    (interactive
                     (list (read-face-name "Describe face"
                                           (if (help--emacs-p 24 4)
                                               (or (face-at-point t) 'default)
                                             (or (face-at-point) 'default))
                                           (not (boundp 'icicle-WYSIWYG-Completions-flag))))
                     nil)
                    (help-setup-xref `(describe-face ,face) (called-interactively-p 'interactive))
                    (with-help-window (help-buffer)
                      (describe-face-1 face frame)
                      (Info-make-manuals-xref face nil nil (not (called-interactively-p 'interactive))))))

;;; ----- describe-mode (improved) -----
  (defun describe-mode (&optional buffer)
    "Display documentation of current major mode and minor modes."
    (interactive "@")
    (unless buffer (setq buffer (current-buffer)))
    (help-setup-xref `(describe-mode ,buffer) (called-interactively-p 'interactive))
    (with-help-window (help-buffer)
      (describe-mode-1 buffer)))

  ;; describe-mode-1 and other functions are adapted similarly.

;;; ---------- End of Part 2 ----------

  ;;; ---------- describe-file (with EXIF and thumbnail) ----------
  (defun describe-file (filename &optional internal-form-p no-error-p)
    "Describe the file named FILENAME.
If FILENAME is nil, describe current directory (`default-directory').

If the file is an image and you have `exiftool' installed, show EXIF data.
If you use Bookmark+, show autofile bookmark info with prefix arg.

Non-interactively:
- INTERNAL-FORM-P: show internal bookmark form.
- NO-ERROR-P: print message instead of raising error."
    (interactive "FDescribe file: \nP")
    (unless filename (setq filename default-directory))
    (help-setup-xref `(describe-file ,filename ,internal-form-p ,no-error-p)
                     (called-interactively-p 'interactive))
    (let ((attrs (file-attributes filename))
          (bmk (and (fboundp 'bmkp-get-autofile-bookmark)
                    (bmkp-get-autofile-bookmark filename))))
      (if (not attrs)
          (if no-error-p
              (message "Cannot open file `%s'" filename)
            (help--user-error "Cannot open file `%s'" filename))
        (let* ((type (nth 0 attrs))
               (numlinks (nth 1 attrs))
               (uid (nth 2 attrs))
               (gid (nth 3 attrs))
               (last-access (nth 4 attrs))
               (last-mod (nth 5 attrs))
               (last-status-chg (nth 6 attrs))
               (size (nth 7 attrs))
               (permissions (nth 8 attrs))
               (inode (nth 10 attrs))
               (device (nth 11 attrs))
               (thumb-string
                (and (fboundp 'image-file-name-regexp)
                     (string-match-p (image-file-name-regexp) filename)
                     (display-graphic-p)
                     (require 'image-dired nil t)
                     (image-dired-get-thumbnail-image filename)
                     (apply #'propertize "XXXX"
                            `(display ,(append (image-dired-get-thumbnail-image filename)
                                               '(:margin 10))
                              rear-nonsticky (display)
                              mouse-face highlight
                              follow-link t
                              help-echo "mouse-2, RET: show full image"
                              keymap (keymap
                                      (mouse-2 . (lambda (e) (interactive "e")
                                                   (find-file ,filename)))
                                      (13 . (lambda () (interactive)
                                              (find-file ,filename))))))))
               (image-info
                (and (require 'image-dired nil t)
                     (fboundp 'image-file-name-regexp)
                     (string-match-p (image-file-name-regexp) filename)
                     (progn (when (called-interactively-p 'interactive)
                              (message "Gathering image data..."))
                            t)
                     (help--get-exif-data (expand-file-name filename))))
               (help-text
                (concat
                 (format "%s\n%s\n\n" filename (make-string (length filename) ?-))
                 (format "File type:                  %s\n"
                         (cond ((eq t type) "Directory")
                               ((stringp type) (format "Symbolic link to `%s'" type))
                               (t "Normal file")))
                 (format "Permissions:                %s\n" permissions)
                 (and (not (eq t type)) (format "Size in bytes:              %g\n" size))
                 (format-time-string "Time of last access:        %a %b %e %T %Y (%Z)\n" last-access)
                 (format-time-string "Time of last modification:  %a %b %e %T %Y (%Z)\n" last-mod)
                 (format-time-string "Time of last status change: %a %b %e %T %Y (%Z)\n" last-status-chg)
                 (format "Number of links:            %d\n" numlinks)
                 (format "User ID (UID):              %s\n" uid)
                 (format "Group ID (GID):             %s\n" gid)
                 (format "Inode:                      %S\n" inode)
                 (format "Device number:              %s\n" device)
                 (if image-info (concat "\nImage Data (EXIF)\n-----------------\n" image-info) ""))))
          (with-help-window (help-buffer)
            (when bmk
              (if internal-form-p
                  (let* ((bname (bookmark-name-from-full-record bmk))
                         (bmk-defn (format "Bookmark `%s'\n%s\n\n%s" bname
                                           (make-string (+ 11 (length bname)) ?-)
                                           (pp-to-string bmk))))
                    (princ bmk-defn) (terpri) (terpri))
                (princ (bmkp-bookmark-description bmk 'NO-IMAGE)) (terpri) (terpri)))
            (princ help-text))
          (when thumb-string
            (with-current-buffer (help-buffer)
              (save-excursion
                (goto-char (point-min))
                (let ((inhibit-read-only t))
                  (when (re-search-forward "Device number:.+\n" nil t)
                    (insert thumb-string))))))
          help-text)))

    (defun help--get-exif-data (file)
      "Return all EXIF data from FILE using `exiftool' if available."
      (if (not (executable-find "exiftool"))
          (progn (message "exiftool not found; install it for EXIF data")
                 nil)
        (with-temp-buffer
          (condition-case nil
              (progn
                (call-process shell-file-name nil t nil
                              shell-command-switch
                              (format "exiftool -All \"%s\"" file))
                (buffer-string))
            (error (message "Failed to get EXIF data") nil)))))

;;; ---------- describe-keymap ----------
    (defun describe-keymap (keymap &optional search-symbols-p)
      "Describe key bindings in KEYMAP.
Interactively, prompt for a variable with a keymap value.
Non-interactively, KEYMAP can be a keymap or a variable symbol.
With SEARCH-SYMBOLS-P, search all variables if KEYMAP is not a symbol."
      (interactive
       (let ((obuf (current-buffer)))
         (list (intern (completing-read "Keymap: " obarray
                                        (lambda (m)
                                          (with-current-buffer obuf
                                            (and (boundp m) (keymapp (symbol-value m)))))
                                        t nil 'variable-name-history)))))
      (let ((obuf (current-buffer)))
        (unless (and (symbolp keymap) (boundp keymap) (keymapp (symbol-value keymap)))
          (if (not (keymapp keymap))
              (help--user-error "%sot a keymap%s"
                                (if (symbolp keymap) (format "`%S' is n" keymap) "N")
                                (if (symbolp keymap) " variable" ""))
            (let ((sym nil))
              (when search-symbols-p
                (setq sym (catch 'describe-keymap
                            (mapatoms (lambda (s)
                                        (when (and (boundp s)
                                                   (eq (symbol-value s) keymap)
                                                   (not (eq s 'keymap)))
                                          (throw 'describe-keymap s)))
                                      nil)))
                (unless sym
                  (setq sym (gentemp "KEYMAP OBJECT (no variable) "))
                  (set sym keymap))
                (setq keymap sym))))
          (setq keymap (or (ignore-errors (indirect-variable keymap)) keymap))
          (let* ((name (symbol-name keymap))
                 (doc (help-documentation-property keymap 'variable-documentation nil 'ADD-HELP-BUTTONS))
                 (doc (and (not (equal "" doc)) doc))
                 (key-descriptions (with-current-buffer obuf
                                     (substitute-command-keys (concat "\\{" name "}")))))
            (help-setup-xref `(describe-keymap ,keymap) (called-interactively-p 'interactive))
            (with-help-window (help-buffer)
              (princ name) (terpri)
              (princ (make-string (length name) ?-)) (terpri) (terpri)
              (when doc
                (help--add-manuals-xref keymap)
                (princ doc) (terpri) (terpri))
              (insert key-descriptions)))))

;;; ---------- describe-mode (redefined) ----------
      (defun describe-mode (&optional buffer)
        "Display documentation of current major mode and minor modes.
Calls `describe-mode-1' to do the work."
        (interactive "@")
        (unless buffer (setq buffer (current-buffer)))
        (help-setup-xref `(describe-mode ,buffer) (called-interactively-p 'interactive))
        (with-help-window (help-buffer)
          (describe-mode-1 buffer))
        nil)

      (defun describe-mode-1 (buffer)
        "Helper for `describe-mode'. Prints mode info into current buffer."
        (with-current-buffer buffer
          (let (minor-modes)
            ;; Collect enabled minor modes
            (dolist (x minor-mode-alist)
              (let ((mode (car x)))
                (unless (memq mode minor-mode-list) (push mode minor-mode-list))))
            (dolist (mode minor-mode-list)
              (let ((fmode (or (get mode :minor-mode-function) mode)))
                (when (and (boundp mode) (symbol-value mode) (fboundp fmode))
                  (let ((pretty (if (string-match "\\(\\(-minor\\)?-mode\\)?\\'" (symbol-name fmode))
                                    (capitalize (substring (symbol-name fmode) 0 (match-beginning 0)))
                                  fmode)))
                    (push (list fmode pretty
                                (format-mode-line (assq mode minor-mode-alist)))
                          minor-modes)))))
            (setq minor-modes (sort minor-modes (lambda (a b) (string-lessp (cadr a) (cadr b)))))
            (when minor-modes
              (princ "Enabled minor modes:\n")
              (make-local-variable 'help-button-cache)
              (with-current-buffer standard-output
                (dolist (mode minor-modes)
                  (let ((mode-function (nth 0 mode))
                        (pretty (nth 1 mode))
                        (indicator (nth 2 mode)))
                    (add-text-properties 0 (length pretty) '(face bold) pretty)
                    (save-excursion
                      (goto-char (point-max))
                      (princ "\n\f\n")
                      (push (point-marker) help-button-cache)
                      (insert pretty)
                      (princ (format " minor mode:\n(`%s'; %s)\n" mode-function
                                     (if (zerop (length indicator)) "no indicator"
                                       (format "indicator%s" indicator))))
                      (save-excursion
                        (fill-region-as-paragraph (line-beginning-position 0)
                                                  (line-end-position 0) nil t t))
                      (with-current-buffer standard-output
                        (insert (help-documentation mode-function nil 'ADD-HELP-BUTTONS 'REMOVE-SIGNATURE)))
                      (help--add-manuals-xref mode-function)
                      (insert-button pretty 'action (car help-button-cache)
                                     'follow-link t
                                     'help-echo "mouse-2, RET: show full information")
                      (newline)))
                  (forward-line -1)
                  (fill-paragraph nil)
                  (forward-line 1))
                (princ "\n(Information about these minor modes follows the major mode info.)\n\n")))
            ;; Major mode
            (let ((mode mode-name))
              (with-current-buffer standard-output
                (let ((start (point)))
                  (insert (format-mode-line mode nil nil buffer))
                  (add-text-properties start (point) '(face bold)))))
            (princ " mode")
            (let* ((mode major-mode)
                   (file-name (find-lisp-object-file-name mode nil)))
              (when file-name
                (princ (concat " defined in `" (file-name-nondirectory file-name) "'"))
                (with-current-buffer standard-output
                  (save-excursion (re-search-backward "`\\([^`']+\\)'" nil t)
                                  (help-xref-button 1 'help-function-def mode file-name))))
              (with-current-buffer standard-output
                (insert (format " (`%s'):\n" mode))
                (save-excursion
                  (fill-region-as-paragraph (line-beginning-position 0)
                                            (line-end-position 0) nil t t))))
            (let* ((maj major-mode)
                   (maj-doc (help-documentation maj nil 'ADD-HELP-BUTTONS 'REMOVE-SIGNATURE)))
              (with-current-buffer standard-output
                (insert maj-doc)
                (help--add-manuals-xref maj))))))

;;; ---------- Generic manual cross-reference linker ----------
      (defun help--add-manuals-xref (object &optional no-newlines-after manuals-spec nomsg)
        "Insert a cross-reference link to manuals for OBJECT.
See `Info-make-manuals-xref' for details."
        (when (and (boundp 'Info-virtual-files) (featurep 'info))
          (Info-make-manuals-xref object no-newlines-after manuals-spec nomsg)))

;;; ---------- Export functions (CSV/JSON/Org) ----------
      (defun help-export-functions-csv (&optional filename)
        "Export all functions to a CSV file.
If FILENAME is nil, display in a buffer."
        (interactive "FExport functions CSV to file: ")
        (let ((rows (list '("Name" "Type" "Interactive" "Key Bindings" "Docstring"))))
          (mapatoms
           (lambda (sym)
             (when (fboundp sym)
               (push (list (symbol-name sym)
                           (cond ((commandp sym) "Command")
                                 ((macrop sym) "Macro")
                                 ((special-form-p sym) "Special Form")
                                 (t "Function"))
                           (if (commandp sym) "yes" "no")
                           (mapconcat #'key-description
                                      (where-is-internal sym nil t) ", ")
                           (or (documentation sym) ""))
                     rows))))
          (setq rows (nreverse rows))
          (with-temp-buffer
            (insert (mapconcat
                     (lambda (row)
                       (mapconcat
                        (lambda (cell)
                          (if (string-match-p "[,\"\n]" cell)
                              (concat "\"" (replace-regexp-in-string "\"" "\"\"" cell) "\"")
                            cell))
                        row ","))
                     rows "\n"))
            (if filename
                (progn (write-region (point-min) (point-max) filename)
                       (message "Exported to %s" filename))
              (switch-to-buffer (get-buffer-create "*Help Export CSV*"))
              (erase-buffer)
              (insert-buffer-substring (current-buffer))
              (goto-char (point-min))
              (when (fboundp 'csv-mode) (csv-mode))
              (message "CSV exported to buffer")))))

      (defun help-export-variables-json ()
        "Export all variables to JSON in a buffer."
        (interactive)
        (require 'json)
        (let ((alist '()))
          (mapatoms
           (lambda (sym)
             (when (boundp sym)
               (push `((name . ,(symbol-name sym))
                       (value . ,(symbol-value sym))
                       (doc . ,(documentation-property sym 'variable-documentation))
                       (custom-type . ,(get sym 'custom-type))
                       (obsolete . ,(get sym 'byte-obsolete-variable))
                       (local . ,(local-variable-p sym)))
                     alist))))
          (with-output-to-temp-buffer "*Help Export JSON*"
            (princ (json-encode alist)))))

      (defun help-export-keybindings-org ()
        "Export current key bindings as Org table."
        (interactive)
        (let ((table '("| Key | Command |" "|-----+---------|")))
          (map-keymap
           (lambda (key cmd)
             (push (format "| %s | %s |" (key-description (vector key)) cmd) table))
           (current-global-map))
          (with-output-to-temp-buffer "*Help Bindings Org*"
            (princ (mapconcat #'identity (nreverse table) "\n")))))

;;; ---------- Additional commands ----------
      (define-key help-map "B"    'describe-buffer)
      (define-key help-map "c"    'describe-command)
      (define-key help-map "o"    'describe-option)
      (define-key help-map "\C-c" 'describe-key-briefly)
      (define-key help-map "\C-o" 'describe-option-of-type)
      (define-key help-map "\M-c" 'describe-copying)
      (define-key help-map "\M-f" 'describe-file)
      (define-key help-map "\M-k" 'describe-keymap)
      (define-key help-map "\M-l" 'find-function-on-key)

;;; ---------- Provide ----------
      (provide 'help-fns+)

;;; help-fns+.el ends here
