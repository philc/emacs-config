;;; -*- lexical-binding: t; -*-
;;
;; Unit tests for markdown-todo.el.
;;
;; Run these with `make test`.

(require 'ert)
(require 'cl-lib)
(require 'markdown-todo)

(defun mtodo-test/at-marker (text fn)
  "Inserts TEXT into a new markdown-lite-mode buffer, moves to the \"|\" marker in it, removing it,
   and calls FN. Returns the buffer's contents afterwards, with a \"|\" where point is."
  (with-temp-buffer
    (insert text)
    (markdown-lite-mode)
    (goto-char (point-min))
    (search-forward "|")
    (delete-char -1)
    (funcall fn)
    (insert "|")
    (buffer-substring-no-properties (point-min) (point-max))))

(ert-deftest mtodo-test/cycle-status ()
  (should (equal (mtodo-test/at-marker "* |a\n" #'mtodo/cycle-status) "* → |a\n"))
  (should (equal (mtodo-test/at-marker "* → a|\n" #'mtodo/cycle-status) "* ‖ a|\n"))
  (should (equal (mtodo-test/at-marker "* ‖ a|\n" #'mtodo/cycle-status) "* a|\n"))
  (should (equal (mtodo-test/at-marker "* ✓ a|\n" #'mtodo/cycle-status) "* → a|\n")))

(ert-deftest mtodo-test/toggle-done ()
  "Marking a task done records the time, and changing its status again removes it."
  (cl-letf (((symbol-function 'format-time-string) (lambda (&rest _) "2026-12-09 15:32")))
    (should (equal (mtodo-test/at-marker "* |a\n" #'mtodo/toggle-done)
                   "* 2026-12-09 15:32 ✓ |a\n"))
    ;; A subtask has no time of its own.
    (should (equal (mtodo-test/at-marker "* a\n  * |b\n" #'mtodo/toggle-done)
                   "* a\n  * ✓ |b\n")))
  (should (equal (mtodo-test/at-marker "* 2026-12-09 15:32 ✓ |a\n" #'mtodo/toggle-done) "* |a\n"))
  (should (equal (mtodo-test/at-marker "* 2026-12-09 15:32 ✓ a|\n" #'mtodo/cycle-status)
                 "* → a|\n")))

(ert-deftest mtodo-test/capture ()
  "A captured item becomes its section's first item, and point stays on the same text."
  (should (equal (mtodo-test/at-marker "# A\n\n* |a1\n\n# B\n\n* b1\n"
                                       (lambda () (mtodo/capture "A" "new")))
                 "# A\n\n* new\n* |a1\n\n# B\n\n* b1\n"))
  ;; An empty section.
  (should (equal (mtodo-test/at-marker "|# A\n\n# B\n" (lambda () (mtodo/capture "A" "new")))
                 "|# A\n\n* new\n\n# B\n"))
  (should (equal (mtodo-test/at-marker "|# A" (lambda () (mtodo/capture "A" "new")))
                 "|# A\n\n* new\n"))
  ;; A long item wraps at fill-column.
  (should (equal (mtodo-test/at-marker "|# A\n\n* a1\n"
                                       (lambda ()
                                         (setq-local fill-column 15)
                                         (mtodo/capture "A" "one two three four")))
                 "|# A\n\n* one two three\n  four\n* a1\n"))
  (should-error (mtodo-test/at-marker "|# A\n" (lambda () (mtodo/capture "B" "new")))
                :type 'user-error))

(ert-deftest mtodo-test/section-headings ()
  "Only \"#\" headings count, in order, without trailing spaces."
  (with-temp-buffer
    (insert "# A \n\n* a\n\n## Sub\n\n#tag\n\n# B c\n")
    (should (equal (mtodo/section-headings) '("A" "B c")))))

(defun mtodo-test/archive (tasks archive)
  "Writes TASKS to a tasks.md and ARCHIVE (unless it's nil) to its tasks_archive.md, in a new
   directory, and archives the item at the \"|\" marker in TASKS. Returns the new contents of both
   files, as (TASKS . ARCHIVE), with today's date in the archive replaced by DATE."
  (let* ((dir (make-temp-file "mtodo-test" t))
         (file (expand-file-name "tasks.md" dir))
         (archive-file (expand-file-name "tasks_archive.md" dir)))
    (unwind-protect
        (progn
          (when archive
            (with-temp-file archive-file (insert archive)))
          (with-current-buffer (find-file-noselect file)
            (insert tasks)
            (markdown-lite-mode)
            (goto-char (point-min))
            (search-forward "|")
            (delete-char -1)
            (mtodo/archive)
            (cons (buffer-substring-no-properties (point-min) (point-max))
                  (with-temp-buffer
                    (insert-file-contents archive-file)
                    (replace-regexp-in-string (format-time-string "%Y-%m-%d") "DATE"
                                              (buffer-string))))))
      (dolist (f (list file archive-file))
        (when-let* ((b (get-file-buffer f)))
          (with-current-buffer b (set-buffer-modified-p nil))
          (kill-buffer b)))
      (delete-directory dir t))))

(ert-deftest mtodo-test/archive ()
  "An archived item and its children move to the end of their section in the archive, dedented to
   the top level, and dated."
  (let ((tasks "# A\n\n* a1\n  * |a2\n    * a3\n* a4\n\n# B\n\n* b1\n"))
    ;; Into an existing section.
    (should (equal (mtodo-test/archive tasks "# A\n\n* DATE ✓ old\n\n# B\n\n* DATE ✓ old\n")
                   (cons "# A\n\n* a1\n* a4\n\n# B\n\n* b1\n"
                         "# A\n\n* DATE ✓ old\n* DATE a2\n  * a3\n\n# B\n\n* DATE ✓ old\n")))
    ;; Into a new section, and a new archive file.
    (should (equal (cdr (mtodo-test/archive tasks "# B\n\n* DATE ✓ old\n"))
                   "# B\n\n* DATE ✓ old\n\n# A\n\n* DATE a2\n  * a3\n"))
    (should (equal (cdr (mtodo-test/archive tasks nil))
                   "# A\n\n* DATE a2\n  * a3\n")))
  ;; An item with a done time keeps it.
  (should (equal (cdr (mtodo-test/archive "# A\n\n* 2026-12-09 15:32 ✓ |a1\n  * a2\n" nil))
                 "# A\n\n* 2026-12-09 15:32 ✓ a1\n  * a2\n"))
  ;; The last item, without a newline, and an empty section.
  (should (equal (mtodo-test/archive "# A\n\n* ✓ |a1" "# A\n")
                 (cons "# A\n\n" "# A\n\n* DATE ✓ a1\n"))))

(ert-deftest mtodo-test/marker-faces ()
  (with-temp-buffer
    (insert "* ✓ a\n* ‖ b\n")
    (markdown-lite-mode)
    (markdown-todo-mode 1)
    (font-lock-ensure)
    (cl-flet ((face-of (marker)
                (goto-char (point-min))
                (search-forward marker)
                (get-text-property (match-beginning 0) 'face)))
      (should (eq (face-of "✓") 'mlm-todo-done))
      (should (equal (face-of "‖") (list (face-of "* ‖") (face-of "b")))))))

(defun mtodo-test/displayed (text)
  "Fontifies TEXT in a `markdown-todo-mode' buffer, and returns each of its lines as it's drawn: the
   text with a display string is drawn as that string, and the alignment of a stretch of space is
   shown as \"<N>\"."
  (with-temp-buffer
    (insert text)
    (markdown-lite-mode)
    (markdown-todo-mode 1)
    (font-lock-ensure)
    (let ((result "")
          (pos (point-min)))
      (while (< pos (point-max))
        (let ((display (get-text-property pos 'display))
              (next (next-single-property-change pos 'display nil (point-max))))
          (setq result
                (concat result
                        (pcase display
                          ('nil (buffer-substring-no-properties pos next))
                          ((pred stringp) display)
                          (`(space :align-to (,column . width)) (format "<%d>" column)))))
          (setq pos next)))
      result)))

(ert-deftest mtodo-test/status-hides-bullet ()
  (should (equal (mtodo-test/displayed "* a\n* ✓ b\n  * → c\n* ‖ d\n")
                 "* a\n✓<2>b\n  →<4>c\n◷<2>d\n"))
  ;; The done time is hidden too.
  (should (equal (mtodo-test/displayed "* 2026-12-09 15:32 ✓ a\n") "✓<2>a\n"))
  ;; An item with another list marker keeps its marker.
  (should (equal (mtodo-test/displayed "- ✓ b\n") "- ✓ b\n")))

(ert-deftest mtodo-test/status-display-follows-edits ()
  (with-temp-buffer
    (insert "* ✓ a\n")
    (markdown-lite-mode)
    (markdown-todo-mode 1)
    (font-lock-ensure)
    (goto-char (point-max))
    (forward-line -1)
    (mlm/todo-set-status nil)
    (font-lock-ensure)
    (should-not (text-property-not-all (point-min) (point-max) 'display nil))))
