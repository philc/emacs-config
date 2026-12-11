;;; -*- lexical-binding: t; -*-
;;
;; A minor mode for my todo list, a Markdown file of list items under "#" section headings. On top of
;; markdown-lite-mode, which marks items done with "t" in any Markdown file, it adds:
;;
;; - T, which cycles an item through the in progress and waiting status markers ("→" and "‖")
;; - the time a top-level item was marked done with t, which is hidden here, and shows in the archive
;; - archiving an item to the todo list's archive file, under the same section heading, with ;e,
;;   Gmail's key for archiving
;; - capturing a new item into a section without leaving the current one
;; - quieter colors: top-level items are plain, since in a todo list they're tasks, not sections
;; - an item with a status marker is drawn without its "*", so its marker takes the "*"'s place, and
;;   its text lines up with that of open items

(require 'cl-lib)
(require 'face-remap)
(require 'evil)
(require 'emacs-utils)
(require 'markdown-lite-mode)

(provide 'markdown-todo)

(defvar mtodo/file "~/Dropbox/notes/tasks/tasks.md"
  "The todo list, which `markdown-todo-mode' is turned on for.")

(defun mtodo/open-file ()
  "Open the todo list."
  (interactive)
  (find-file mtodo/file))

(defun mtodo/match-status-prefix (last)
  "Matches the next list item from point to LAST which has a \"*\" marker and a status marker.
   Group 1 is what comes before the status marker: the \"*\", the item's done time if it has one,
   and the whitespace after each. Group 2 is the first whitespace character after the status
   marker, which is empty if the item has no text. Any further whitespace is left out of group 2,
   so that it stays visible: after \"cw\" on an item's first word, the space before its second word
   would otherwise be drawn into the aligned space."
  (let (found)
    (while (and (not found) (re-search-forward mlm/todo-prefix-regexp last t))
      (when (and (match-beginning 5)
                 (equal (match-string 2) "*"))
        (setq found t)
        (set-match-data (list (match-beginning 0) (match-end 0)
                              (match-beginning 2) (match-beginning 5)
                              (match-end 5) (min (1+ (match-end 5)) (match-end 0))))))
    found))

(defun mtodo/status-marker-space ()
  "The font-lock properties which draw the whitespace after an item's status marker so that the
   item's text starts 2 columns after the indentation, where an open item's text starts. The status
   markers come from a fallback font, whose glyphs may not be as wide as a \"*\". The match data
   must be for `mtodo/match-status-prefix'.

   The column is in widths of the text's font. A plain number would be in widths of the frame's
   font, which are narrower when the buffer's text is scaled up with `text-scale-mode'."
  (let ((text-column (save-excursion
                       (goto-char (match-beginning 1))
                       (+ (current-column) 2))))
    `(face nil display (space :align-to (,text-column . width)))))

(defconst mtodo/font-lock-keywords
  `((,mlm/todo-prefix-regexp
     ;; Draw the in progress and waiting markers in the color of the item's "*", so the item's text
     ;; stands out from them. A done item's "✓" keeps the done item's face.
     (5 (unless (equal (match-string 5) "✓") (get-text-property (match-beginning 2) 'face))
        prepend t)
     ;; Draw the waiting marker "‖" as a clock face, which reads as waiting, where two bars don't
     ;; read as a list marker. The file keeps "‖", so that other tools which read it, such as
     ;; yakstack, needn't change. init.el picks the clock face's font. Its clock face sits lower
     ;; than "*" and "✓", so it's raised to center it on them. Drawing it any larger would make the
     ;; item's line a pixel taller than others at some text scales.
     (5 (when (equal (match-string 5) "‖")
          `(face nil display ,(propertize "◷" 'display '(raise 0.06))))
        prepend t))
    ;; Hide the "*" and done time of an item with a status marker. The wrapped lines of its text
    ;; still line up under its text: `mlm/markdown-wrap-prefix' indents them by the width of the
    ;; indentation and the "* ", which is the width of the status marker and the space drawn after
    ;; it.
    (mtodo/match-status-prefix
     (1 '(face nil display ""))
     (2 (mtodo/status-marker-space) nil t))))

(defun mtodo/font-lock-add ()
  "Adds `mtodo/font-lock-keywords' to the current buffer's font-lock. yak-mode, in yakstack, calls
   this too."
  (font-lock-add-keywords nil mtodo/font-lock-keywords 'append)
  (setq-local font-lock-extra-managed-props (cl-adjoin 'display font-lock-extra-managed-props)))

(defun mtodo/font-lock-remove ()
  "Removes what `mtodo/font-lock-add' added, and the display properties its keywords drew."
  (font-lock-remove-keywords nil mtodo/font-lock-keywords)
  ;; Clear the display properties while font-lock still manages them.
  (font-lock-unfontify-buffer)
  (setq-local font-lock-extra-managed-props (remq 'display font-lock-extra-managed-props)))

(defvar-local mtodo/face-remaps nil
  "The cookies of the face remappings which `markdown-todo-mode' made in this buffer.")

(define-minor-mode markdown-todo-mode
  "A todo list in Markdown. See markdown-todo.el."
  :keymap (make-sparse-keymap)
  (if markdown-todo-mode
      (progn
        (mtodo/font-lock-add)
        (setq mtodo/face-remaps
              (list (face-remap-add-relative 'mlm-list-item-1 'mlm-list-item-2)
                    (face-remap-add-relative 'mlm-list-marker-1 'mlm-list-marker-2))))
    (mtodo/font-lock-remove)
    (mapc #'face-remap-remove-relative mtodo/face-remaps)
    (setq mtodo/face-remaps nil))
  (font-lock-flush)
  ;; Evil doesn't activate a minor mode's normal-state keys until some later command refreshes its
  ;; keymaps, so keys typed right after the mode is turned on would otherwise fall through.
  (evil-normalize-keymaps))

(defun mtodo/maybe-enable ()
  "Turns on `markdown-todo-mode' if the current buffer is visiting `mtodo/file', and folds it to
show each section's items, with their children hidden."
  (when (and buffer-file-name
             (string= (file-truename buffer-file-name) (file-truename mtodo/file)))
    (markdown-todo-mode 1)
    (mlm/show-level 2)))

(add-hook 'markdown-lite-mode-hook #'mtodo/maybe-enable)

(defun mtodo/set-done-time (time)
  "Sets the done time of the list item at point, which comes before its status marker, to TIME, or
   removes it if TIME is nil. Point stays on the same character of the item's text."
  ;; A marker which advances when text is inserted at it, so that point at the start of the item's
  ;; text stays there.
  (let ((pos (copy-marker (point) t)))
    (goto-char (cl-first (mlm/list-item-bounds-or-error)))
    (looking-at mlm/todo-prefix-regexp)
    (goto-char (match-end 3))
    (when (match-beginning 4)
      (delete-region (point) (or (match-beginning 5) (match-end 0))))
    (when time
      (insert time " "))
    (goto-char pos)
    (set-marker pos nil)))

(defun mtodo/top-level-item-p ()
  "Whether the list item at point is a task, rather than one of a task's subtasks."
  (save-excursion
    (goto-char (cl-first (mlm/list-item-bounds-or-error)))
    (= 0 (current-indentation))))

(defun mtodo/set-status (marker)
  "Sets the status marker of the list item at point, as `mlm/todo-set-status' does. Marking a
   top-level item done also records the time, and changing its status again removes it."
  (mtodo/set-done-time (when (and (equal marker "✓") (mtodo/top-level-item-p))
                         (format-time-string "%Y-%m-%d %H:%M")))
  (mlm/todo-set-status marker))

(defun mtodo/toggle-done ()
  "Marks the list item at point as done, or if it's done already, as open."
  (interactive)
  (mtodo/set-status (unless (equal (mlm/todo-status) "✓") "✓")))

(defun mtodo/cycle-status ()
  "Cycles the status of the list item at point from open, to in progress, to waiting, and back to
   open. A done item becomes in progress."
  (interactive)
  (mtodo/set-status (pcase (mlm/todo-status)
                      ('nil "→")
                      ("→" "‖")
                      ("‖" nil)
                      ("✓" "→"))))

(defun mtodo/section-regexp (heading)
  "Matches the line of the \"#\" section heading HEADING."
  (concat "^# +" (regexp-quote heading) "[ \t]*$"))

(defun mtodo/current-section ()
  "The heading of the \"#\" section which point is in, or nil if it isn't in one."
  (save-excursion
    (end-of-line)
    (when (re-search-backward "^# +\\(.*?\\)[ \t]*$" nil t)
      (match-string-no-properties 1))))

(defun mtodo/dedent (text n)
  "TEXT with up to N spaces removed from the start of each of its lines."
  (replace-regexp-in-string (format "^ \\{0,%d\\}" n) "" text))

(defun mtodo/archive-file ()
  "The archive of the todo list in the current buffer: tasks.md's is tasks_archive.md."
  (concat (file-name-sans-extension buffer-file-name) "_archive.md"))

(defun mtodo/append-to-section (heading text)
  "Inserts TEXT, which ends in a newline, at the end of the current buffer's section HEADING, or in
   a new section at the end of the buffer if there's no such section."
  (goto-char (point-min))
  (if (re-search-forward (mtodo/section-regexp heading) nil t)
      (let ((heading-end (point)))
        (goto-char (if (re-search-forward "^# " nil t) (match-beginning 0) (point-max)))
        (skip-chars-backward " \t\n")
        ;; Leave a blank line after the heading.
        (insert (if (= (point) heading-end) "\n\n" "\n") (string-trim-right text "\n")))
    (goto-char (point-max))
    (skip-chars-backward " \t\n")
    (delete-region (point) (point-max))
    (insert (if (bobp) "" "\n\n") "# " heading "\n\n" text)))

(defun mtodo/archive ()
  "Moves the list item at point, with its children, to the end of the same section in the archive
   file (see `mtodo/archive-file'), and saves the archive. The archived item starts with the time it
   was marked done, or today's date if it has none: \"* 2026-11-25 15:32 ✓ Trip: Hawaii\"."
  (interactive)
  (let* ((heading (or (mtodo/current-section) (user-error "Not in a # section")))
         (range (mlm/a-list-item))
         (beg (evil-range-beginning range))
         (end (evil-range-end range))
         (indent (save-excursion (goto-char beg) (current-indentation)))
         (item (buffer-substring-no-properties beg end))
         (text (with-temp-buffer
                 (insert (mtodo/dedent item indent))
                 (unless (bolp) (insert "\n"))
                 (goto-char (point-min))
                 (looking-at mlm/todo-prefix-regexp)
                 (unless (match-beginning 4)
                   (goto-char (match-end 3))
                   (insert (format-time-string "%Y-%m-%d") " "))
                 (buffer-string))))
    (with-current-buffer (find-file-noselect (mtodo/archive-file))
      (save-excursion
        (save-restriction
          (widen)
          (mtodo/append-to-section heading text)))
      (save-buffer))
    (delete-region beg end)
    ;; Point is now at the start of the next line, on the hidden "*" of an item with a status
    ;; marker. After the command, Emacs would move point out of the hidden text, back to the end of
    ;; the previous line, since point moved backward.
    (setq disable-point-adjustment t)
    (message "Archived to %s" heading)))

(defun mtodo/section-headings ()
  "The headings of the buffer's \"#\" sections, in order."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (let (headings)
        (while (re-search-forward "^# +\\(.*?\\)[ \t]*$" nil t)
          (push (match-string-no-properties 1) headings))
        (nreverse headings)))))

(defun mtodo/read-capture-section ()
  "Prompts for one of the buffer's \"#\" sections, and returns its heading."
  (completing-read "Section: " (mtodo/section-headings) nil t))

(defun mtodo/capture (&optional heading item)
  "Prompts for a section and a new item, and adds the item as the section's first. HEADING and
   ITEM, if given, are used instead of prompting."
  (interactive)
  (let* ((heading (or heading (mtodo/read-capture-section)))
         (item (or item (read-from-minibuffer (concat heading " todo: "))))
         ;; A marker which advances when text is inserted at it, so that point stays on the same
         ;; text, even if the new item goes right where point is.
         (pos (copy-marker (point) t)))
    (goto-char (point-min))
    (unless (re-search-forward (mtodo/section-regexp heading) nil t)
      (goto-char pos)
      (user-error "No section named %s" heading))
    (forward-line 1)
    (while (and (not (eobp)) (looking-at "[ \t]*$"))
      (forward-line 1))
    ;; A heading on the buffer's last line, without a newline.
    (unless (bolp)
      (insert "\n\n"))
    (let ((start (point)))
      (insert "* " item "\n")
      ;; Wrap a long item at `fill-column', as typing it would.
      (fill-region start (point)))
    ;; In an empty section, keep a blank line before the next one.
    (when (looking-at "# ")
      (insert "\n"))
    (goto-char pos)
    (set-marker pos nil)
    (message "Added")))

(evil-define-key 'normal markdown-todo-mode-map
  "t" 'mtodo/toggle-done
  "T" 'mtodo/cycle-status)

(define-leader-keys 'markdown-todo-mode-map
  "e" 'mtodo/archive
  "c" 'mtodo/capture)
