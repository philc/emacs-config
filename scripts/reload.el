;;; reload.el --- Loads changed config files into a running Emacs.  -*- lexical-binding: t; -*-

;; scripts/reload.sh loads this file into each running Emacs server, and calls `reload-config/files'.
;; See the reload target in the Makefile.

;;; Code:

(require 'cl-lib)

(defconst reload-config/fresh-object-functions
  '(lambda function make-hash-table make-sparse-keymap make-keymap define-keymap make-marker
     make-symbol gensym make-overlay make-ring)
  "Functions which, in a defvar's init form, make an object that's never `equal' to the one the
   variable holds, such as a closure or hash table. Defvars with these aren't checked for staleness.")

(defun reload-config/read-forms (file)
  "The top-level forms in FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (let (forms)
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file nil))
      (nreverse forms))))

(defun reload-config/mentions-any (tree symbols)
  "Whether TREE contains any of SYMBOLS."
  (cond ((symbolp tree) (memq tree symbols))
        ((consp tree) (or (reload-config/mentions-any (car tree) symbols)
                          (reload-config/mentions-any (cdr tree) symbols)))))

(defun reload-config/defvars (forms)
  "The (NAME . INIT-FORM) of each defvar and defvar-local in FORMS whose value is computed. One whose
   value is a constant, such as nil, is left out: it's most likely state, which code changes later."
  (cl-loop for form in forms
           when (and (memq (car-safe form) '(defvar defvar-local))
                     (cddr form)
                     (not (macroexp-const-p (nth 2 form))))
           collect (cons (nth 1 form) (nth 2 form))))

(defun reload-config/modes (forms)
  "The names of the major and minor modes FORMS define."
  (cl-loop for form in forms
           when (memq (car-safe form) '(define-derived-mode define-minor-mode))
           collect (nth 1 form)))

(defun reload-config/stale-defvars (defvars)
  "The names in DEFVARS (see `reload-config/defvars') whose variable's value isn't what its init
   form evaluates to now. Loading a file doesn't reset a defvar which already has a value, so one
   computed from something the change altered, such as a regexp in a defconst, keeps its old value."
  (cl-loop for (name . init) in defvars
           unless (or (reload-config/mentions-any init reload-config/fresh-object-functions)
                      (not (default-boundp name))
                      (equal (condition-case nil (eval init t) (error (default-value name)))
                             (default-value name)))
           collect name))

(defun reload-config/rerun-major-modes (modes)
  "Re-runs the major mode of each buffer visiting a file which uses one of MODES, as its major mode
   or a buffer-local minor mode, so that changes to its font-lock keywords take effect. Turning a
   minor mode off and on doesn't clear its old keywords. Buffers not visiting a file, such as
   Magit's, are skipped: re-running their mode would lose their contents. Returns the buffers'
   names."
  (cl-loop for buffer in (buffer-list)
           when (with-current-buffer buffer
                  (and buffer-file-name
                       (cl-some (lambda (mode)
                                  (or (eq major-mode mode)
                                      (and (local-variable-p mode) (symbol-value mode))))
                                modes)))
           collect (with-current-buffer buffer
                     (funcall major-mode)
                     (buffer-name))))

(defun reload-config/elisp-file (file forms reset)
  "Loads FILE, an elisp file whose top-level forms are FORMS, preferring its .elc, and returns lines
   reporting what it did. RESET names variables to set to their init forms' values, for stale
   defvars which hold no state."
  (let* ((defvars (reload-config/defvars forms))
         (load-prefer-newer t)
         (lines nil))
    ;; Load the file without its suffix, so the fresh .elc is loaded. Loading the .el over an .elc
    ;; adds a second copy of every lambda the file puts on a hook or advice.
    (load (file-name-sans-extension file) nil t)
    (push (format "Loaded %s" (file-name-nondirectory file)) lines)
    (dolist (name reset)
      (when-let* ((init (assq name defvars)))
        (set-default name (eval (cdr init) t))
        (push (format "Reset %s" name) lines)))
    (dolist (name (reload-config/stale-defvars defvars))
      (push (format (concat "Warning: %s's value isn't what its defvar evaluates to now. If it "
                            "holds no state, reload with RESET=%s")
                    name name)
            lines))
    (nreverse lines)))

(defun reload-config/files (files reset)
  "Reloads FILES, absolute paths of changed config files, and returns a report of what it did, one
   line per action. RESET is a list of variable names (see `reload-config/elisp-file')."
  (let ((lines nil)
        (modes nil))
    (dolist (file files)
      (let ((name (file-name-nondirectory file))
            (dir (file-name-nondirectory (directory-file-name (file-name-directory file)))))
        (cond
         ((not (string-suffix-p ".el" name)))
         ((string-suffix-p "-test.el" name))
         ((equal dir "elisp")
          (let ((forms (reload-config/read-forms file)))
            (setq lines (append lines (reload-config/elisp-file file forms reset)))
            (setq modes (append modes (reload-config/modes forms)))))
         ((equal dir "themes")
          ;; A theme's faces come from melange-faces.el, which each theme file loads, so reloading
          ;; the enabled themes picks up a change to either.
          (dolist (theme (reverse custom-enabled-themes))
            (load-theme theme t))
          (setq lines (append lines (list (format "Reloaded the theme, for %s" name)))))
         ((equal name "init.el")
          (setq lines (append lines (list "Skipped init.el: evaluate the changed forms by hand"))))
         ((member name '("early-init.el" "packages.el"))
          (setq lines (append lines (list (format "Skipped %s: it needs a restart" name))))))))
    ;; Re-run the modes after loading every file, so a buffer whose mode several files define parts
    ;; of is re-run once.
    (when-let* ((buffers (reload-config/rerun-major-modes modes)))
      (setq lines (append lines (list (format "Re-ran the major mode in %d buffer%s"
                                              (length buffers)
                                              (if (cdr buffers) "s" ""))))))
    (string-join lines "\n")))

;;; reload.el ends here
