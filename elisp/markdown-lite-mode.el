;;; -*- lexical-binding: t; -*-
;;
;; Markdown lite mode
;; TODO(philc): Document what this mode does.
;;

(provide 'markdown-lite-mode)
(require 'evil)
(require 'evil-ext)
(require 's)
(require 'markdown-tables)
(require 'emacs-utils)
(require 'outline)
(require 'cl-lib)
(require 'consult) ; For consult-outline.

;; Spell checking. Don't spell check preformatted/code blocks (mlm-pre), or the URL
;; portion of inline image links, e.g. the "images/keylayout-column-staggered.svg" in
;; ![Column-staggered](images/keylayout-column-staggered.svg). That text is fontified with
;; mlm-url by mlm/markdown-mode-font-lock-keywords-basic, below.
(defvar jinx-exclude-faces)
(with-eval-after-load 'jinx
  (add-to-list 'jinx-exclude-faces '(markdown-lite-mode mlm-pre mlm-url)))

(defconst mlm/outline-regexp "[ ]*\\*\\(?: \\|$\\)\\|#+ "
  "The `outline-regexp' for markdown-lite-mode. It matches a leading bullet point, or an ATX
   heading. A bullet's \"*\" is followed by a space or the end of the line, so that a line starting
   with **bold** text isn't a bullet.")

(defconst mlm/outline-search-regexp (concat "^\\(?:" mlm/outline-regexp "\\)")
  "`mlm/outline-regexp' at the start of a line.")

(define-derived-mode markdown-lite-mode text-mode "Markdown-lite"
  "Major mode for editing Markdown files."
  (setq tab-width 4)
  (setq-local font-lock-defaults '(mlm/markdown-mode-font-lock-keywords-basic))
  (setq-local font-lock-multiline t)
  (setq-local font-lock-extra-managed-props '(wrap-prefix))

  ;; Soft-wrap a line too long for the window onto the next screen line, at a word boundary, rather
  ;; than cutting it off at the window's edge, as `truncate-lines' does elsewhere. Text is
  ;; hard-wrapped by filling it, so this matters while editing a filled line: typing in its middle
  ;; pushes its end past the window's edge until it's refilled, and without this, what's being typed
  ;; there can't be seen. The wrapped part lines up under the start of the line's text; see
  ;; `mlm/markdown-wrap-prefix'.
  (setq-local truncate-lines nil)
  (setq-local word-wrap t)

  ;; Paragraph filling
  (set (make-local-variable 'paragraph-start)
       "\f\\|[ \t]*$\\|[ \t]*[*+-] \\|[ \t]*[0-9]+\\.[ \t]\\|[ \t]*: ")
  ;; Only a blank line separates paragraphs. Markdown's hard line break, a line ending in two spaces,
  ;; doesn't, because `delete-trailing-whitespace' removes those spaces on save. Treating it as one
  ;; made filling skip such lines until the buffer was saved.
  (set (make-local-variable 'paragraph-separate) "[ \t\f]*$")
  (set (make-local-variable 'adaptive-fill-first-line-regexp)
       "\\`[ \t]*>[ \t]*?\\'")
  ;; Without this, Emacs's default adaptive-fill-regexp (which treats "*" as a
  ;; bullet/comment-continuation character) can misparse a "**bold**" span that
  ;; starts a wrapped line as a list marker, corrupting the asterisks on refill.
  (set (make-local-variable 'adaptive-fill-regexp) "\\s-*")

  (set (make-local-variable 'adaptive-fill-function)
       'mlm/markdown-adaptive-fill-function)

  ;; Outline mode
  ;; markdown-mode has support for outline mode, but in that implementations, only headings are
  ;; folded. My preference is to also fold subtrees in bulleted lists, akin to Org mode and
  ;; Workflowy.
  (setq-local outline-regexp mlm/outline-regexp)

  (make-local-variable 'outline-level)
  (setq outline-level 'mlm/outline-level)
  (setq-local outline-search-function 'mlm/outline-search)

  ;; Cause use of ellipses for invisible text.
  (add-to-invisibility-spec '(outline . t))

  ;; Indentation and filling
  (make-local-variable 'fill-nobreak-predicate)
  (add-hook 'fill-nobreak-predicate 'mlm/markdown-nobreak-p)

  ;; Don't fill code blocks and tables.
  (setq-local fill-forward-paragraph-function 'mlm/markdown-fill-forward-paragraph)

  ;; Compute and store list levels, used by mlm/markdown-calculate-list-levels.
  (setq-local syntax-propertize-function 'mlm/syntax-propertize)

  )

(add-to-list 'auto-mode-alist '("\\.markdown\\'" . markdown-lite-mode))
(add-to-list 'auto-mode-alist '("\\.md\\'" . markdown-lite-mode))

(defun mlm/get-next-list-marker (list-marker)
  "When appending a new item to an existing list, this returns the character to be used for that
   list item. If we're appending to a numbered list, increment the list-marker by one."
  (cond
   ;; Ordered list
   ((string-match "[0-9]" list-marker)
    (concat (int-to-string (+ 1 (string-to-number list-marker))) "."))
   ;; Unordered list
   ((string-match "[*+-]" list-marker)
    (concat (s-trim-right list-marker)))))

(defun mlm/insert-list-item-below ()
  "Inserts a new list item under the current one. If the cursor is not in a list item, an error
   message is shown."
  (interactive)
  ;; When the current list item has a trailing space at the end of the current line, the end of the
  ;; list item is not properly calculated, and so ultimately an exception is thrown. This is
  ;; disruptive. It was more expedient to just trim the current line than to change the way list
  ;; items are detected, which proved involved.
  (delete-trailing-whitespace (line-beginning-position) (line-end-position))
  (let* ((bounds (mlm/markdown-cur-list-item-bounds))
         (indent (nth 2 bounds))
         (marker (nth 4 bounds))
         (new-marker (-?> marker mlm/get-next-list-marker))
         (inside-list-item (not (null new-marker))))
    (if (not inside-list-item)
        (message "Not currently inside a list item.")
      (let* ((space-char 32)
             (new-indent (make-string indent space-char))
             (is-collapsed (invisible-p (cl-second bounds))))
        (goto-char (+ (cl-second bounds) (if is-collapsed 1 0)))
        (newline)
        (insert new-indent new-marker " ")
        (evil-append nil)))))

(defun mlm/markdown-create-list-item ()
  "Takes the current visualize line and makes it into a list item."
  (interactive)
  (save-excursion
    (beginning-of-line)
    (insert "* ")))

(defun mlm/insert-markdown-setext-header (setext-type)
  "With the cursor focused on the header's text, insert a setext header line below that text.
   setet-string: either '==' or '--'"
  (let* ((text-of-line (lambda ()
                         (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
         (line-length (length (funcall text-of-line)))
         (setext-str (make-string line-length (get-byte 0 setext-type)))
         (next-line (save-excursion (forward-line) (funcall text-of-line))))
    ;; If there's already a setext header, delete it, so we don't add two. It's useful to support
    ;; this because the existing setext header may be the incorrect length (i.e. not equal to
    ;; line-length).
    (when (or (s-starts-with? "--" next-line) (s-starts-with? "==" next-line))
      (save-excursion
        (forward-line 1)
        (beginning-of-line)
        (delete-region (- (point) 1) (line-end-position))))
    (save-excursion
      (end-of-line)
      (insert (concat "\n" setext-str)))))

(defun mlm/preview-markdown (&optional markdown-stylesheet show-in-browser)
  "Pipes the buffer's contents into a script which renders the markdown as HTML."
  (interactive)
  (let* ((beg (if (use-region-p)
                  (region-beginning)
                (point-min)))
         (end (if (use-region-p)
                  (region-end)
                (point-max)))
         (stylesheet (or markdown-stylesheet "github"))
         ;; I used to need to copy from an actual browser window to get a good
         ;; export ready for Google Docs, but I think this is no longer the case.
         ;; (use-clipboard (not (string= stylesheet "google-docs")))
         (use-clipboard (not show-in-browser))
         ;; NOTE(philc): line-number-at-pos is 1-indexed.
         ;; The HTML is written to a temp file, so pass the buffer's directory for resolving
         ;; relative image and link paths.
         (command (format "~/scripts/publishing/markdown_page.js %s --css %s --scroll-to-line %s --base-dir %s"
                          (if use-clipboard "--clipboard" "")
                          stylesheet
                          (- (line-number-at-pos) 1)
                          (shell-quote-argument (expand-file-name default-directory))))
         (markdown (buffer-substring-no-properties beg end))
         ;; This will throw an error if there's any issue with the mardkown->html conversion.
         (html (util/call-process-and-check "/bin/bash" markdown "-c" command)))
    ;; Show markdown in a browser
    (when (not use-clipboard)
      (util/call-process-and-check "browser" html))))

(defun mlm/markdown-get-list-item-region ()
  "Returns (start end) for the markdown list item under the cursor, excluding subtrees."
  (interactive)
  (save-excursion
    (let ((start (line-beginning-position))
          (end (line-end-position))
          (end-of-file nil))
      (forward-line 1)
      ;; Stop the search at left-aligned text (which is an approximation for detecting headings).
      (while (not (or ; (string/blank? (util/get-current-line)) ; TODO(philc): Remove this.
                   end-of-file
                   (string-match "^[ ]*\\*\\(?: \\|$\\)" (util/get-current-line))
                   (string-match "^[^ ]" (util/get-current-line))))
        (setq end (line-end-position))
        (when (> (forward-line 1) 0) (setq end-of-file t)))
      (list start end))))

(defun mlm/markdown-perform-promote (should-promote)
  "Promotes the list item under the cursor, excluding subtrees"
  (let* ((region (mlm/markdown-get-list-item-region))
         (indent-amount (if should-promote -2 2))
         (is-collapsed-subtree (invisible-p (cl-second region))))
    (if is-collapsed-subtree
        (let ((inhibit-redisplay t))
          (outline-show-subtree)
          (mlm/markdown-perform-promote-subtree should-promote)
          (outline-hide-subtree))
      (indent-rigidly (cl-first region) (cl-second region) indent-amount))))

(defun mlm/markdown-perform-promote-subtree (should-promote)
  "Promotes the list item under the cursor, and also promotes all subtrees."
  ;; This show-subtree call is important because this indentation code does not work with collapsed
  ;; subtrees, which are represented as overlays. The hidden overlays get lost upon indention.
  (outline-show-subtree)
  (let* ((indent-amount (if should-promote -2 2))
         (region-start (line-beginning-position))
         (region-end (mlm/list-item-children-end region-start (line-end-position))))
    (indent-rigidly region-start (min (1+ region-end) (point-max)) indent-amount)))

(defun mlm/markdown-promote () (interactive) (mlm/markdown-perform-promote t))
(defun mlm/markdown-demote () (interactive) (mlm/markdown-perform-promote nil))
(defun mlm/markdown-promote-subtree () (interactive) (mlm/markdown-perform-promote-subtree t))
(defun mlm/markdown-demote-subtree () (interactive) (mlm/markdown-perform-promote-subtree nil))

(defun mlm/markdown-up-heading ()
  (interactive)
  (outline-up-heading 1)
  (back-to-indentation)) ; Move the cursor to the first non-whitespace character.

(defun mlm/bounds-of-space-delimitted-word ()
  "Returns a cons list of coordinates of the boundary of the word under the cursor, where a word is
   defined as any sequence of non-whitespace characters."
  (let* ((start nil)
         (end nil))
    (save-excursion
      (while (and (not (bolp))
                  (not (string= (char-to-string (char-before)) " ")))
        (backward-char))
      (setq start (point)))
    (save-excursion
      (while (and (not (eolp))
                  (not (string= (char-to-string (char-after)) " "))
                  (not (string= (char-to-string (char-after)) "\n")))
        (forward-char))
      (setq end (point)))
    (cons start end)))

(defun mlm/replace-region-with-contents (fn)
  "Replace the currently selected region (or the current word if no region is selected) with the
   given text. `fn` takes the currently selected text and returns the text it should be replaced
   with."
  ;; TODO(philc): I think a better approach is to change mlm/bounds-of-space-delimitted-word to
  ;; ignore punctuation.
  (let* ((is-region (region-active-p))
         (word-boundary (mlm/bounds-of-space-delimitted-word))
         (start (if is-region (region-beginning) (car word-boundary)))
         (end (if is-region (region-end) (cdr word-boundary)))
         (last-char (buffer-substring-no-properties (- end 1) end))
         ;; Typical usage for e.g. markdown's bold markers is to surround the contents of
         ;; the replaced region before any punctuation characters, not after them. "\n" is
         ;; here because it allows you to visually select the whole line and surround it
         ;; with text without having the surrounded text appear on the next line.
         (special-last-char? (-contains? '("\n" ":" "." "," ";") last-char))
         (contents (buffer-substring-no-properties start end))
         (contents (if special-last-char?
                       (->> contents (s-chop-suffix last-char) s-trim-right)
                     contents)))
    (delete-region start end)
    (insert (concat (funcall fn contents)
                    (when special-last-char? last-char)))))

(defun mlm/markdown-create-link ()
  "Converts the currently selected text into a link, using what's the clipboard as the URL."
  (interactive)
  (let ((url (s-trim (util/call-process-and-check "pbpaste" nil))))
    (mlm/replace-region-with-contents (lambda (existing-text)
                                        (concat "[" existing-text "](" url ")")))))

(defun mlm/markdown-bold ()
  "Surrounds the currently selected text or the word under the cursor in bold asterisks."
  (interactive)
  (mlm/replace-region-with-contents (lambda (existing-text)
                                      (concat "**" existing-text "**"))))

(defvar mlm/dprint-fallback-config (expand-file-name "dprint.json" user-emacs-directory)
  "The dprint config `mlm/format-buffer' uses for a file with no dprint config of its own.")

(defun mlm/format-buffer ()
  "Format the buffer, or the selected region, with dprint. dprint uses the config in the file's
   directory or one of its parents, or if there isn't one, `mlm/dprint-fallback-config'."
  (interactive)
  (setenv "NO_COLOR" "1")
  (let* ((file (buffer-file-name))
         (has-config (locate-dominating-file
                      default-directory
                      (lambda (dir)
                        (cl-some (lambda (name) (file-exists-p (expand-file-name name dir)))
                                 '("dprint.json" ".dprint.json" "dprint.jsonc" ".dprint.jsonc"))))))
    (util/replace-region-with-command-output
     (concat "dprint fmt --stdin "
             ;; dprint needs the file to exist to use its path. For a new file, the extension is
             ;; enough to pick the markdown plugin.
             (if (and file (file-exists-p file)) (shell-quote-argument file) "md")
             (unless has-config
               (concat " --config " (shell-quote-argument mlm/dprint-fallback-config)))))))

(defun mlm/setup-markdown-mode ()
  (interactive)
  (define-leader-keys 'markdown-lite-mode-map
    "SPC" 'mlm/fill-paragraph-or-code-block-comment
    "i" 'mlm/format-buffer
    "0" 'outline-show-all
    "1" (cons "show level 1" (lambda () (interactive) (mlm/show-level 1)))
    "2" (cons "show level 2" (lambda () (interactive) (mlm/show-level 2)))
    "3" (cons "show level 3" (lambda () (interactive) (mlm/show-level 3)))
    "4" (cons "show level 4" (lambda () (interactive) (mlm/show-level 4)))
    "5" (cons "show level 5" (lambda () (interactive) (mlm/show-level 5)))
    "l" 'mlm/markdown-create-link
    ;; This keymap shadows the global "a" (annotate) prefix's label, but not its keys.
    "a" (cons "annotate / add" (make-sparse-keymap))
    "ad" 'mlm/markdown-insert-date
    "r" (cons "render" (make-sparse-keymap))
    "re" (cons "render for Gmail" (lambda ()
                                    (interactive)
                                    (mlm/preview-markdown "gmail")))
    "rd" (cons "render for Google Docs" (lambda ()
                                          (interactive)
                                          (mlm/preview-markdown "google-docs")))
    "rr" (cons "preview in browser" (lambda ()
                                      (interactive)
                                      (mlm/preview-markdown nil t))))

  (evil-define-key 'visual markdown-lite-mode-map
    (kbd "M-b") 'mlm/markdown-bold
    "gq" 'mlm/fill)

  (evil-define-key 'normal markdown-lite-mode-map
    ;; Autocomplete setext headers by typing "==" or "--" on the header's line in normal mode.
    (kbd "==") (lambda () (interactive) (mlm/insert-markdown-setext-header "=="))
    (kbd "--") (lambda () (interactive) (mlm/insert-markdown-setext-header "--"))
    (kbd "C-k") 'mlm/backward-same-level
    (kbd "C-j") 'mlm/forward-same-level
    (kbd "A-h") 'outline-previous-visible-heading
    (kbd "A-l") 'outline-next-visible-heading
    (kbd "TAB") 'mlm/markdown-cycle
    (kbd "A-o") 'mlm/markdown-cycle
    (kbd "C-S-L") 'mlm/markdown-demote
    (kbd "C-S-H") 'mlm/markdown-promote
    (kbd "C-S-A-L") 'mlm/markdown-demote-subtree
    (kbd "C-S-A-H") 'mlm/markdown-promote-subtree
    "gh" 'mlm/navigate-to-top-level-heading
    "gH" 'mlm/navigate-to-any-heading
    "gu" 'mlm/markdown-up-heading
    ;; This shadows Evil's "t" motion in normal state, but not after an operator, as in "dt)".
    "t" 'mlm/todo-toggle-done
    ;; Like Gmail's and Superhuman's "#" for deleting a message.
    "#" 'mlm/delete-list-item
    "J" 'mlm/join
    "gq" 'mlm/fill)

  ;; "ai" selects a list item with its children, e.g. `dai' deletes it.
  (evil-define-key '(operator visual) markdown-lite-mode-map "ai" 'mlm/a-list-item)

  (evil-define-key 'insert markdown-lite-mode-map
    (kbd "C-S-H") 'mlm/markdown-promote
    (kbd "C-S-L") 'mlm/markdown-demote)
  (mapc (lambda (state)
          (evil-define-key state markdown-lite-mode-map
            (kbd "M-b") 'mlm/markdown-bold
            (kbd "C-S-K") 'mlm/move-item-up
            (kbd "C-S-J") 'mlm/move-item-down
            ;; Note for this C-S-I keybinding to work, you must (define-key input-decode-map [?\C-i]
            ;; [C-i]) https://emacs.stackexchange.com/a/221
            (kbd "C-S-I") 'mlm/markdown-create-list-item
            ;; C-return creates a new list item and enters insert mode.
            (kbd "<C-return>") 'mlm/insert-list-item-below))
        '(normal insert)))

(mlm/setup-markdown-mode)

(defun mlm/atx-heading-level (hashes)
  "The outline level of an ATX heading beginning with HASHES. \"#\" and \"##\" are both treated as
   level 1, since \"#\" is typically only used for the document's title, and \"##\" for its
   sections."
  (pcase hashes
    ("#" 1)
    ("##" 1)
    (_ (1- (length hashes)))))

(defvar-local mlm/outline-cache nil
  "(TICK HEADINGS . FENCED-BLOCKS). This is a cache of `mlm/outline-structure'. It becomes stale
   when the buffer is modified and (buffer-chars-modified-tick) advances.

   HEADINGS is a vector with a (POS . LEVEL) pair for each ATX heading in the buffer. POS is the
   position of the start of the heading's line, and LEVEL is its outline level, per
   `mlm/atx-heading-level'. E.g. for this buffer:

     # Title
     ## A
     * a1
     ### A.1

   HEADINGS is [(1 . 1) (9 . 1) (19 . 2)].

   FENCED-BLOCKS is a vector with a (START . END) pair for each fenced code block, from the start of
   its opening fence's line to the end of its closing fence's line, including the newline.")

(defun mlm/outline-structure ()
  "Returns (HEADINGS . FENCED-BLOCKS); see `mlm/outline-cache'. A \"#\" line in a fenced code block
   isn't a heading."
  (let ((tick (buffer-chars-modified-tick)))
    (unless (eql (car mlm/outline-cache) tick)
      (let (headings blocks fence block-start)
        (save-excursion
          (save-match-data
            (goto-char (point-min))
            ;; Visit each line which could be a heading or a fence.
            (while (re-search-forward "^\\(?:#+ \\|[ \t]*\\(?:```\\|~~~\\)\\)" nil t)
              (beginning-of-line)
              (if (and (null fence) (looking-at "\\(#+\\) "))
                  (push (cons (point) (mlm/atx-heading-level (match-string 1))) headings)
                (let ((fence-after (mlm/markdown-fence-after-line fence)))
                  (cond ((and (null fence) fence-after)
                         (setq block-start (point)))
                        ((and fence (null fence-after))
                         (push (cons block-start (line-beginning-position 2)) blocks)))
                  (setq fence fence-after)))
              (forward-line 1))
            (when fence
              (push (cons block-start (point-max)) blocks))))
        (setq mlm/outline-cache (cons tick (cons (vconcat (nreverse headings))
                                                 (vconcat (nreverse blocks))))))))
  (cdr mlm/outline-cache))

(defun mlm/atx-headings ()
  "A vector of (POS . LEVEL) for each of the buffer's ATX headings, in buffer order."
  (car (mlm/outline-structure)))

(defun mlm/in-fenced-code-block-p (pos blocks)
  "Whether POS is in one of BLOCKS, the buffer's fenced code blocks (see `mlm/outline-cache')."
  ;; The number of blocks which start at or before POS.
  (let ((i (mlm/bisect-left blocks (1+ pos) #'car)))
    (and (> i 0) (< pos (cdr (aref blocks (1- i)))))))

(defun mlm/outline-search (&optional bound move backward looking-at)
  "The `outline-search-function' for markdown-lite-mode. It searches for `mlm/outline-regexp' like
   outline-mode does by default, but skips the lines in fenced code blocks."
  ;; outline-mode calls this for every heading, e.g. when folding the whole buffer with
  ;; `mlm/show-level', and so does the `gh' menu. Since this file isn't byte-compiled, every form
  ;; here costs noticeably, and so most buffers, which have no fenced code blocks, take a fast path.
  ;; Neither path needs `save-match-data': `mlm/outline-structure' wraps its own searches in it.
  (let ((blocks (cdr (mlm/outline-structure)))
        (noerror (if move 'move t)))
    (cond
     ((= (length blocks) 0)
      (cond (looking-at (looking-at mlm/outline-regexp))
            (backward (re-search-backward mlm/outline-search-regexp bound noerror))
            (t (re-search-forward mlm/outline-search-regexp bound noerror))))
     (looking-at
      (and (looking-at mlm/outline-regexp)
           (not (mlm/in-fenced-code-block-p (point) blocks))))
     (t
      (let (found)
        (while (and (not found)
                    (if backward
                        (re-search-backward mlm/outline-search-regexp bound noerror)
                      (re-search-forward mlm/outline-search-regexp bound noerror)))
          (setq found (not (mlm/in-fenced-code-block-p (match-beginning 0) blocks))))
        found)))))

(defun mlm/bisect-left (vec value &optional key)
  "Returns the number of elements of the sorted vector VEC which are less than VALUE, i.e. the index
   at which VALUE must be inserted to keep VEC sorted. KEY, if given, is applied to each element to
   get the number to compare with VALUE. Modeled after Python's bisect.bisect_left."
  (let ((lo 0)
        ;; Invariant: elements before lo are < VALUE; elements from hi on aren't.
        (hi (length vec)))
    (while (< lo hi)
      (let* ((mid (/ (+ lo hi) 2))
             (elem (aref vec mid)))
        (if (< (if key (funcall key elem) elem) value)
            (setq lo (1+ mid))
          (setq hi mid))))
    lo))

(defun mlm/enclosing-atx-heading-level (pos)
  "The level of the last ATX heading before POS, or 0 if there isn't one."
  ;; A binary search is materially faster than a linear search in a document with many headings.
  (let* ((headings (mlm/atx-headings))
         (i (mlm/bisect-left headings pos #'car)))
    (if (> i 0) (cdr (aref headings (1- i))) 0)))

(defun mlm/outline-level ()
  "The `outline-level' of the heading or list item on the current line. List items are considered
   to be on the level of the ATX heading they appear under, and then further based on their
   indentation.

   Outline modes commands call this function for every heading and list item they visit, so this
   function needs to be fast. Most of a line's level can be read off the line itself: a heading's
   \"#\"s, or a list item's indentation. The one exception is the heading a list item appears under,
   which could be anywhere earlier in the buffer. That's the only part which isn't local to the
   line, and so it's looked up from a per-buffer cache of the headings; see
   `mlm/outline-cache'."
  (save-excursion
    (save-match-data
      (beginning-of-line)
      (if (looking-at "\\(#+\\) ")
          (mlm/atx-heading-level (match-string 1))
        (+ (mlm/enclosing-atx-heading-level (point))
           1
           (/ (current-indentation) 2))))))

(defun mlm/show-level (level)
  "Show all headings and list items at or above LEVEL. Level 1 is the top-level headings, or the
   top-level list items if the doc has no headings. Each list item's indentation adds another level."
  (outline-hide-sublevels level))

(defun mlm/markdown-cycle ()
  "Cycle the visibility of the list under the cursor."
  (interactive)
  (save-excursion (outline-cycle)))

(defun mlm/forward-same-level ()
  (interactive)
  (condition-case nil (outline-forward-same-level 1)
    (error (outline-next-visible-heading 1)))
  ;; Move the cursor to the first non-whitespace character.
  (back-to-indentation))

(defun mlm/backward-same-level ()
  (interactive)
  (condition-case nil (outline-backward-same-level 1)
    (error (outline-previous-visible-heading 1)))
  ;; Move the cursor to the first non-whitespace character.
  (back-to-indentation))

;;
;; Much of this code is taken from markdown-mode.el.
;;

(defconst mlm/markdown-regex-list
  "^\\([ \t]*\\)\\([0-9]+\\.\\|[*+-]\\)\\([ \t]+\\)"
  "Regular expression for matching list items.")

;; In a todo list, a list item's status is a marker after its list marker: "* ✓ Done", "* ‖ Waiting",
;; or "* → In progress". An open item has none. markdown-todo.el puts the time an item was marked
;; done before its marker, "* 2026-11-25 15:32 ✓ Done", or when archiving an item without one, the
;; date.

(defconst mlm/todo-markers '("✓" "‖" "→")
  "The status markers of todo list items: done, waiting, and in progress.")

(defconst mlm/todo-date-regexp
  "[0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9]\\(?: [0-9][0-9]:[0-9][0-9]\\)?"
  "Matches the date, and the time if it has one, before a todo item's status marker.")

(defconst mlm/todo-prefix-regexp
  (concat mlm/markdown-regex-list
          "\\(?:\\(" mlm/todo-date-regexp "\\)[ \t]+\\)?"
          "\\(?:\\(" (regexp-opt mlm/todo-markers) "\\)\\(?:[ \t]+\\|$\\)\\)?")
  "Matches a list item's marker line, up to the start of its text. Groups 1 to 3 are those of
   `mlm/markdown-regex-list'. Group 4 is the item's date, with any time, and group 5 its
   status marker.")

(defconst mlm/markdown-regex-list-item
  (concat "^\\(\\(?:  \\|\t\\)*\\)\\(\\*\\) [ \t]*"
          "\\(?:" mlm/todo-date-regexp "[ \t]+\\)?"
          "\\(?:\\([✓‖]\\)\\(?:[ \t]\\|$\\)\\)?"
          ".*$")
  "Regular expression matching the marker line of a highlighted list item: one with a \"*\" marker,
   and an indentation of whole levels (two spaces or a tab each). Group 1 is the indentation, group
   2 the marker, and group 3 the status marker of a done or waiting todo item, \"✓\" or \"‖\".")

(defconst mlm/markdown-regex-line-lead
  "^\\([ \t>]*\\(?:\\(?:[0-9]+\\.\\|[*+-]\\)[ \t]+\\)?\\)[^ \t\n].*"
  "Regular expression matching a non-blank line. Group 1 is what comes before its text: indentation,
   blockquote markers, and a list marker.")

(defconst mlm/markdown-regex-list-or-blank-line
  "^[ \t]*\\(?:$\\|\\(?:[0-9]+\\.\\|[*+-]\\)[ \t]\\)"
  "Regular expression matching a list item's marker line, or a blank line. These are the lines which
   end a run of list item continuation lines (see `mlm/markdown-match-list-item-continuation').")

(defconst mlm/markdown-list-item-faces
  [mlm-list-item-1
   mlm-list-item-2
   mlm-list-item-3
   mlm-list-item-4
   mlm-list-item-5
   mlm-list-item-6]
  "The face for each level of list item, from level 1 to 6. Deeper items get the level 6 face.")

(defconst mlm/markdown-list-marker-faces
  [mlm-list-marker-1
   mlm-list-marker-2
   mlm-list-marker-3
   mlm-list-marker-4
   mlm-list-marker-5
   mlm-list-marker-6]
  "The face for each level of list item's \"*\" marker, from level 1 to 6. Deeper items get the level
   6 face.")

(defun mlm/markdown-list-face (faces)
  "The face in FACES (see `mlm/markdown-list-item-faces') for the level of the list item whose
   marker line `mlm/markdown-regex-list-item' just matched, or `mlm-todo-done' or `mlm-todo-waiting'
   if it's done or waiting."
  (pcase (match-string 3)
    ("✓" 'mlm-todo-done)
    ("‖" 'mlm-todo-waiting)
    (_ (let ((indentation (match-string 1)))
         (aref faces (min 5 (+ (cl-count ?\t indentation) (/ (cl-count ?\s indentation) 2))))))))

(defconst mlm/markdown-regex-code
  "\\(\\`\\|[^\\]\\)\\(\\(`+\\)\\(\\(.\\|\n[^\n]\\)*?[^`]\\)\\3\\)\\([^`]\\|\\'\\)"
  "Regular expression for matching inline code fragments.

The first group ensures that the leading backquote character
is not escaped.  The group \\(.\\|\n[^\n]\\) matches any
character, including newlines, but not two newlines in a row.
The final group requires that the character following the code
fragment is not a backquote.")

(defconst mlm/markdown-regex-image-url
  "!\\[[^]\n]*\\](\\([^)\n]*\\))"
  "Regular expression matching the URL portion of an inline image link,
e.g. the \"images/foo.svg\" in ![alt](images/foo.svg).")

(defconst mlm/markdown-regex-block-separator
  "\\(\\`\\|\\(\n[ \t]*\n\\)[^\n \t]\\)"
  "Regular expression for matching block boundaries.")

(defconst mlm/markdown-regex-hr
  (rx line-start
      (group (or (and (repeat 3 (and "*" (? " "))) (* (any "* ")))
                 (and (repeat 3 (and "-" (? " "))) (* (any "- ")))
                 (and (repeat 3 (and "_" (? " "))) (* (any "_ ")))))
      line-end)
  "Regular expression for matching Markdown horizontal rules.")

(defconst mlm/markdown-regex-fence
  "^[ \t]*\\(?:\\(`\\{3,\\}\\)[^`\n]*$\\|\\(~\\{3,\\}\\)\\)"
  "Regular expression for matching the line which opens a fenced code block. Group 1 or 2 is the
   fence. A backtick fence can't be followed by another backtick on its line, so that e.g. ```x```
   at the start of a line is inline code.")

(defconst mlm/markdown-regex-header
  "^\\(?:\\(.+\\)\n\\(=+\\)\\|\\(.+\\)\n\\(-+\\)\\|\\(#+\\)[ \t]+\\(.*?\\)\\s-*?\\(#*\\)\\)$"
  "Regexp identifying Markdown headers.")

(defconst mlm/markdown-regex-header-atx
  "^\\(#\\{1,6\\}\\)[ \t]+\\(.+?\\)[ \t]*\\(#*\\)$"
  "Regular expression for atx-style (hash mark) headers. The number of \"#\"s in group 1 is the
   header's level.")

(defconst mlm/markdown-header-faces
  [mlm-header-1
   mlm-header-2
   mlm-header-3
   mlm-header-4
   mlm-header-5
   mlm-header-6]
  "The face for each level of header, from level 1 to 6.")

(defconst mlm/markdown-regex-header-1-setext
  "^\\(.*\\)\n\\(=+\\)$"
  "Regular expression for level 1 setext-style (underline) headers.")

(defconst mlm/markdown-regex-header-2-setext
  "^\\(.*\\)\n\\(-+\\)$"
  "Regular expression for level 2 setext-style (underline) headers.")

(defun mlm/move-item-up ()
  "Move the heading or list item under the cursor, along with its subtree, above its previous
   sibling."
  (interactive)
  (if (mlm/on-atx-heading-p)
      (mlm/move-heading -1)
    (mlm/markdown-move-list-item-up)))

(defun mlm/move-item-down ()
  "Move the heading or list item under the cursor, along with its subtree, below its next sibling."
  (interactive)
  (if (mlm/on-atx-heading-p)
      (mlm/move-heading 1)
    (mlm/markdown-move-list-item-down)))

(defun mlm/on-atx-heading-p ()
  "Whether the current line is an ATX heading, and not a line in a fenced code block."
  (save-excursion
    (beginning-of-line)
    (and (looking-at "#+ ")
         (not (mlm/in-fenced-code-block-p (point) (cdr (mlm/outline-structure)))))))

(defun mlm/move-heading (direction)
  "Swap the section of the heading on the current line with the adjacent section of a heading with
   the same number of \"#\"s, in DIRECTION: 1 for down, -1 for up. Does nothing if there's no such
   section before reaching a parent heading."
  (let* ((offset (- (point) (line-beginning-position)))
         (hashes (lambda () (save-excursion
                              (beginning-of-line)
                              (looking-at "#+")
                              (match-string 0))))
         (own-hashes (funcall hashes)))
    ;; `mlm/outline-level' treats "#" and "##" as the same level, so outline-mode considers a "#"
    ;; title to be a sibling of the "##" sections. Don't swap the sections with the title.
    (when (save-excursion
            (and (if (> direction 0) (outline-get-next-sibling) (outline-get-last-sibling))
                 (equal (funcall hashes) own-hashes)))
      ;; A section is moved along with the blank lines at its end, so that sections stay separated.
      ;; The buffer's last section may not end in a blank line, so temporarily add one.
      (let ((added (save-excursion
                     (goto-char (point-max))
                     (let ((n (cond ((looking-back "\n\n" 2) 0)
                                    ((bolp) 1)
                                    (t 2))))
                       (insert (make-string n ?\n))
                       n))))
        (outline-move-subtree-down direction)
        (save-excursion
          (goto-char (point-max))
          (delete-char (- added))))
      (forward-char offset))))

(defun mlm/outline-folds (beg end)
  "The folds in BEG to END, as (START . END) of each outline overlay which starts there. A fold
   which goes past END is cut off there: at the end of the buffer, a fold also hides the final
   newline, which isn't part of the list item."
  (cl-loop for o in (overlays-in beg end)
           when (and (eq (overlay-get o 'invisible) 'outline)
                     (<= beg (overlay-start o) end))
           collect (cons (overlay-start o) (min (overlay-end o) end))))

(defun mlm/refold (folds shift)
  "Hides each of FOLDS (see `mlm/outline-folds') again, moved by SHIFT characters."
  (dolist (fold folds)
    (outline-flag-region (+ (car fold) shift) (+ (cdr fold) shift) t)))

;; Moving a list item swaps its text with its sibling's using `transpose-regions', which would
;; corrupt folded text, so both items are unfolded first. Their folds are then restored where the
;; items moved to, as Org does, so that moving an item through a folded list doesn't unfold it.

(defun mlm/swap-list-items (a b)
  "Swaps the text of list items A and B, as `mlm/markdown-cur-list-item-bounds' returns them, where
   A comes before B. Each item keeps its folds, and point stays on the same text of its item."
  (let* ((old (point))
         (a-folds (mlm/outline-folds (nth 0 a) (nth 1 a)))
         (b-folds (mlm/outline-folds (nth 0 b) (nth 1 b)))
         ;; After the swap, B starts where A did, and A ends where B did.
         (a-shift (- (nth 1 b) (nth 1 a)))
         (b-shift (- (nth 0 a) (nth 0 b))))
    (outline-flag-region (nth 0 a) (nth 1 b) nil)
    (condition-case nil
        (progn
          (transpose-regions (nth 0 a) (nth 1 a) (nth 0 b) (nth 1 b))
          (goto-char (+ old (if (< old (nth 0 b)) a-shift b-shift)))
          (mlm/refold a-folds a-shift)
          (mlm/refold b-folds b-shift))
      ;; Catch error in case regions overlap.
      (error (goto-char old)
             (mlm/refold a-folds 0)
             (mlm/refold b-folds 0)))))

(defun mlm/markdown-move-list-item-up ()
  "Move the current list item up in the list when possible."
  (when-let* ((cur (mlm/markdown-cur-list-item-bounds))
              (prev (save-excursion
                      (goto-char (nth 0 cur))
                      (and (mlm/markdown-prev-list-item (nth 3 cur))
                           (mlm/markdown-cur-list-item-bounds)))))
    (mlm/swap-list-items prev cur)))

(defun mlm/markdown-move-list-item-down ()
  "Move the current list item down in the list when possible."
  (when-let* ((cur (mlm/markdown-cur-list-item-bounds))
              (next (save-excursion
                      (and (mlm/markdown-next-list-item (nth 3 cur))
                           (mlm/markdown-cur-list-item-bounds)))))
    (mlm/swap-list-items cur next)))

(defun mlm/markdown-prev-list-item (level)
  "Search backward from point for a list item with indentation LEVEL.
Set point to the beginning of the item, and return point, or nil
upon failure."
  (let (bounds indent prev)
    (setq prev (point))
    (forward-line -1)
    (setq indent (current-indentation))
    (while
        (cond
         ;; List item
         ((and (looking-at mlm/markdown-regex-list)
               (setq bounds (mlm/markdown-cur-list-item-bounds)))
          (cond
           ;; Stop and return point at item of equal indentation
           ((= (nth 3 bounds) level)
            (setq prev (point))
            nil)
           ;; Stop and return nil at item with lesser indentation
           ((< (nth 3 bounds) level)
            (setq prev nil)
            nil)
           ;; Continue at item with greater indentation, unless we've
           ;; hit the beginning of the buffer and can't go further
           ((bobp) (setq prev nil))
           (t t)))
         ;; Stop at beginning of buffer
         ((bobp) (setq prev nil))
         ;; Continue if current line is blank
         ((mlm/markdown-cur-line-blank-p) t)
         ;; Continue while indentation is the same or greater
         ((>= indent level) t)
         ;; Stop if current indentation is less than list item
         ;; and the next is blank
         ((and (< indent level)
               (mlm/markdown-next-line-blank-p))
          (setq prev nil))
         ;; Stop at a header
         ((looking-at mlm/markdown-regex-header) (setq prev nil))
         ;; Stop at a horizontal rule
         ((looking-at mlm/markdown-regex-hr) (setq prev nil))
         ;; Otherwise, continue.
         (t t))
      (forward-line -1)
      (setq indent (current-indentation)))
    prev))

(defun mlm/markdown-next-line-blank-p ()
  "Return t if the next line is blank and nil otherwise.
   If we are at the last line, then consider the next line to be blank."
  (or (= (line-end-position) (point-max))
      (save-excursion
        (forward-line 1)
        (mlm/markdown-cur-line-blank-p))))

(defun mlm/markdown-next-list-item (level)
  "Search forward from point for the next list item with indentation LEVEL.
Set point to the beginning of the item, and return point, or nil
upon failure."
  (let (bounds indent next)
    (setq next (point))
    (forward-line)
    (setq indent (current-indentation))
    (while
        (cond
         ;; Stop at end of the buffer.
         ((eobp) nil)
         ;; Continue if the current line is blank
         ((mlm/markdown-cur-line-blank-p) t)
         ;; List item
         ((and (looking-at mlm/markdown-regex-list)
               (setq bounds (mlm/markdown-cur-list-item-bounds)))
          (cond
           ;; Continue at item with greater indentation
           ((> (nth 3 bounds) level) t)
           ;; Stop and return point at item of equal indentation
           ((= (nth 3 bounds) level)
            (setq next (point))
            nil)
           ;; Stop and return nil at item with lesser indentation
           ((< (nth 3 bounds) level)
            (setq next nil)
            nil)))
         ;; Continue while indentation is the same or greater
         ((>= indent level) t)
         ;; Stop if current indentation is less than list item
         ;; and the previous line was blank.
         ((and (< indent level)
               (mlm/markdown-prev-line-blank-p))
          (setq next nil))
         ;; Stop at a header
         ((looking-at mlm/markdown-regex-header) (setq next nil))
         ;; Stop at a horizontal rule
         ((looking-at mlm/markdown-regex-hr) (setq next nil))
         ;; Otherwise, continue.
         (t t))
      (forward-line)
      (setq indent (current-indentation)))
    next))

(defun mlm/markdown-cur-list-item-bounds ()
  "Return bounds and indentation of the current list item.
Return a list of the form (begin end indent nonlist-indent marker).
If the point is not inside a list item, return nil.
Leave match data intact for `mlm/markdown-regex-list'."
  (let (cur prev-begin prev-end indent nonlist-indent marker)
    ;; Store current location
    (setq cur (point))
    ;; Verify that cur is between beginning and end of item
    (save-excursion
      (end-of-line)
      (when (re-search-backward mlm/markdown-regex-list nil t)
        (setq prev-begin (match-beginning 0))
        (setq indent (length (match-string 1)))
        (setq nonlist-indent (length (match-string 0)))
        (setq marker (concat (match-string 2) (match-string 3)))
        (save-match-data
          (mlm/markdown-cur-list-item-end nonlist-indent)
          (setq prev-end (point)))
        (when (and (>= cur prev-begin)
                   (<= cur prev-end)
                   nonlist-indent)
          (list prev-begin prev-end indent nonlist-indent marker))))))

(defun mlm/markdown-cur-list-item-end (level)
  "Move to the end of the current list item with nonlist indentation LEVEL.
If the point is not in a list item, do nothing."
  (let (indent)
    (forward-line)
    (setq indent (current-indentation))
    (while
        (cond
         ;; Stop at end of the buffer.
         ((eobp) nil)
         ;; Continue if the current line is blank
         ((mlm/markdown-cur-line-blank-p) t)
         ;; Continue while indentation is the same or greater
         ((>= indent level) t)
         ;; Stop if current indentation is less than list item
         ;; and the previous line was blank.
         ((and (< indent level)
               (mlm/markdown-prev-line-blank-p))
          nil)
         ;; Stop at a new list item of the same or lesser indentation
         ((looking-at mlm/markdown-regex-list) nil)
         ;; Stop at a header
         ((looking-at mlm/markdown-regex-header) nil)
         ;; Stop at a horizontal rule
         ;; ((looking-at mlm/markdown-regex-hr) nil)
         ;; Otherwise, continue.
         (t t))
      (forward-line)
      (setq indent (current-indentation)))
    ;; Don't skip over whitespace for empty list items (marker and
    ;; whitespace only), just move to end of whitespace.
    (if (looking-back (concat mlm/markdown-regex-list "\\s-*") (line-beginning-position))
        (goto-char (match-end 3))
      (skip-syntax-backward "-")
      ;; If that backed up into an empty list item on a previous line, the skip also consumed the
      ;; whitespace after its marker, which is where point usually sits. Include it in the item.
      (when (looking-back "^[ \t]*\\([0-9]+\\.\\|[*+-]\\)" (line-beginning-position))
        (skip-chars-forward " \t")))))

(defun mlm/markdown-cur-line-blank-p ()
  "Return t if the current line is blank and nil otherwise."
  (save-excursion
    (beginning-of-line)
    (re-search-forward "^\\s *$" (line-end-position) t)))

(defun mlm/list-item-bounds-or-error ()
  "Returns `mlm/markdown-cur-list-item-bounds', or signals a `user-error' if point isn't in a list
   item."
  (or (mlm/markdown-cur-list-item-bounds)
      (user-error "Not in a list item")))

(defun mlm/todo-status ()
  "The status marker of the list item at point (one of `mlm/todo-markers'), or nil if it has none.
   Signals a `user-error' if point isn't in a list item."
  (let ((bounds (mlm/list-item-bounds-or-error)))
    (save-excursion
      (goto-char (cl-first bounds))
      (looking-at mlm/todo-prefix-regexp)
      (match-string-no-properties 5))))

(defun mlm/todo-set-status (marker)
  "Sets the status marker of the list item at point to MARKER, one of `mlm/todo-markers', or removes
   it if MARKER is nil. Point stays on the same character of the item's text."
  (let ((bounds (mlm/list-item-bounds-or-error))
        ;; A marker which advances when text is inserted at it, so that if point is at the start of
        ;; the item's text, it stays there rather than moving onto the new status marker.
        (pos (copy-marker (point) t)))
    (goto-char (cl-first bounds))
    (looking-at mlm/todo-prefix-regexp)
    (let ((beg (or (match-beginning 5) (match-end 0)))
          (end (match-end 0)))
      (delete-region beg end)
      (goto-char beg)
      (when marker
        (insert marker " ")))
    ;; Font-lock refontifies only the edited line, but the item's continuation lines take their face
    ;; from it too. Fontify the item now, rather than during the next redisplay: markdown-todo-mode
    ;; hides the "*" of an item with a status marker, and when redisplay's fontifying removed the
    ;; hiding, redisplay didn't redraw the line, which kept showing the "*" without its space.
    (font-lock-flush (cl-first bounds) (cl-second bounds))
    (font-lock-ensure (cl-first bounds) (cl-second bounds))
    (goto-char pos)
    (set-marker pos nil)))

(defun mlm/todo-toggle-done ()
  "Marks the todo list item at point as done, replacing any other status marker it has, or if it's
   done already, marks it as open."
  (interactive)
  (mlm/todo-set-status (unless (equal (mlm/todo-status) "✓") "✓")))

(defun mlm/markdown-nobreak-p ()
  "Return nil if it is acceptable to break the current line at the point."
  (or
   ;; inside in square brackets (e.g., link anchor text)
   (looking-back "\\[[^]]*" (line-beginning-position))
   ;; Right after a list marker, and the item's archive date and status marker if it has them. When
   ;; the item's first word is too long to fit (e.g. a URL), keep it on the marker's line, as dprint
   ;; does, rather than leaving the marker alone on its line.
   (save-excursion
     (skip-chars-backward " \t")
     (let ((pos (point)))
       (beginning-of-line)
       (and (looking-at mlm/todo-prefix-regexp)
            (<= pos (match-end 0)))))))

;; Filling joins a paragraph's lines, which would mangle code blocks and tables. dprint leaves them
;; alone, and so does filling, by treating their lines as paragraph separators.

(defun mlm/markdown-indented-code-line-p ()
  "Whether the line at point is in an indented code block: it's indented at least as far as a code
   block must be here (see `mlm/markdown-required-pre-column'), and it doesn't continue a
   paragraph, since an indented code block can't interrupt one."
  (let ((column (mlm/markdown-required-pre-column (mlm/markdown-calculate-list-levels))))
    (save-excursion
      (and (>= (current-indentation) column)
           (not (mlm/markdown-cur-line-blank-p))
           (progn
             ;; Look back past the block's previous lines, for the blank line which must precede it.
             (while (and (= 0 (forward-line -1))
                         (not (mlm/markdown-cur-line-blank-p))
                         (>= (current-indentation) column)))
             (mlm/markdown-cur-line-blank-p))))))

(defun mlm/markdown-fill-protected-line-p ()
  "Whether the line at point is part of a fenced code block, an indented code block, or a table."
  (save-excursion
    (beginning-of-line)
    (or (looking-at "[ \t]*|")
        (looking-at mlm/markdown-regex-fence)
        (mlm/markdown-fence-at-line-start)
        (mlm/markdown-indented-code-line-p))))

(defun mlm/markdown-fill-separator-line-p ()
  "Whether filling should treat the line at point as a paragraph separator."
  (save-excursion
    (beginning-of-line)
    (or (looking-at paragraph-separate)
        (mlm/markdown-fill-protected-line-p))))

(defun mlm/markdown-fill-protected-lines-p (beg end)
  "Whether every line from BEG to END is a line which filling skips (see
   `mlm/markdown-fill-protected-line-p')."
  (save-excursion
    (goto-char beg)
    (while (and (< (point) end) (mlm/markdown-fill-protected-line-p))
      (forward-line 1))
    (>= (point) end)))

(evil-define-operator mlm/fill (beg end)
  "Like `evil-fill' (gq), but when every line from BEG to END is in a code block or table, which
   filling skips, fills them anyway. This lets gql wrap a long line of a code block."
  :move-point nil
  :type line
  (let ((fill-forward-paragraph-function (if (mlm/markdown-fill-protected-lines-p beg end)
                                             #'forward-paragraph
                                           fill-forward-paragraph-function)))
    (evil-fill beg end)))

(defconst mlm/code-block-comment-markers
  '(("//" "c" "c++" "cpp" "go" "java" "javascript" "js" "jsx" "kotlin" "rust" "scala" "swift" "ts"
     "tsx" "typescript")
    ("#" "bash" "conf" "dockerfile" "make" "makefile" "perl" "py" "python" "r" "rb" "ruby" "sh"
     "shell" "toml" "yaml" "yml" "zsh")
    (";" "clj" "cljs" "clojure" "el" "elisp" "emacs-lisp" "lisp" "scheme")
    ("--" "haskell" "lua" "sql"))
  "Each line comment marker, followed by the code block languages which use it. A table, rather
   than each language's major mode, because starting a mode can be slow, or prompt (e.g. a
   tree-sitter mode offering to install its grammar).")

(defun mlm/fenced-block-at (pos)
  "The (START . END) of the fenced code block containing POS (see `mlm/outline-cache'), or nil."
  (let* ((blocks (cdr (mlm/outline-structure)))
         ;; The number of blocks which start at or before POS.
         (i (mlm/bisect-left blocks (1+ pos) #'car))
         (block (and (> i 0) (aref blocks (1- i)))))
    (and block (< pos (cdr block)) block)))

(defun mlm/fill-code-block-comment (block)
  "Fills the comment surrounding point in BLOCK, the fenced code block at point (see
   `mlm/fenced-block-at'): the adjacent lines which start with the same indentation and comment
   marker, up to a line holding only the marker. Does nothing if point isn't on a comment line, or
   the block's fence names no language whose comment marker is known."
  (when-let* ((language (save-excursion
                          (goto-char (car block))
                          (when (looking-at
                                 "[ \t]*\\(?:`\\{3,\\}\\|~\\{3,\\}\\)[ \t]*\\([^ \t\n`{]+\\)")
                            (downcase (match-string-no-properties 1)))))
              (marker (car (cl-find language mlm/code-block-comment-markers
                                    :key #'cdr :test #'member)))
              ;; Group 1 is the indentation and marker, which may repeat its last char (e.g. ";;"
              ;; for ";"). Group 2 is the whitespace after it. A line holding only the marker
              ;; doesn't match.
              (regexp (concat "^\\([ \t]*" (regexp-quote marker)
                              (regexp-quote (substring marker -1)) "*\\)"
                              "\\([ \t]+\\)[^ \t\n]"))
              ((save-excursion (beginning-of-line) (looking-at regexp))))
    (let* ((lead (match-string-no-properties 1))
           (prefix (concat lead (match-string-no-properties 2)))
           ;; The fence lines don't match REGEXP, so the scans below stay inside the block.
           (comment-line-p (lambda ()
                             (and (looking-at regexp)
                                  (equal (match-string-no-properties 1) lead))))
           (beg (save-excursion
                  (beginning-of-line)
                  (while (and (= 0 (forward-line -1)) (funcall comment-line-p)))
                  (unless (funcall comment-line-p) (forward-line 1))
                  (point)))
           (end (save-excursion
                  (beginning-of-line)
                  (while (and (= 0 (forward-line 1)) (funcall comment-line-p)))
                  (point))))
      (evil-ext/preserve-cursor-after-fill
       (lambda ()
         (let ((fill-prefix prefix)
               (adaptive-fill-mode nil))
           (fill-region-as-paragraph beg end)))))))

(defun mlm/fill-paragraph-or-code-block-comment ()
  "Like `evil-ext/fill-inside-paragraph-or-comment-block', but in a fenced code block, fills the
   comment at point (see `mlm/fill-code-block-comment') rather than doing nothing."
  (interactive)
  (let ((block (and (not (use-region-p)) (mlm/fenced-block-at (point)))))
    (if block
        (mlm/fill-code-block-comment block)
      (evil-ext/fill-inside-paragraph-or-comment-block))))

;; Joining list items

(defun mlm/list-marker-line-p ()
  "Whether the line at point is the first line of a list item. Sets the match data for
   `mlm/markdown-regex-list' if so."
  (save-excursion
    (beginning-of-line)
    (and (not (mlm/markdown-fill-protected-line-p))
         (looking-at mlm/markdown-regex-list))))

(defun mlm/paragraph-text-line-p ()
  "Whether the line at point is a line of a paragraph's text, other than a list item's first line."
  (save-excursion
    (beginning-of-line)
    (not (or (mlm/markdown-cur-line-blank-p)
             (looking-at mlm/markdown-regex-list)
             (looking-at mlm/markdown-regex-header)
             (looking-at "[ \t]*>")
             (mlm/markdown-fill-protected-line-p)))))

(defun mlm/paragraph-beginning ()
  "The start of the first line of the list item or paragraph whose text includes the line at point,
   or nil if that line isn't a list item's or paragraph's text."
  (save-excursion
    (beginning-of-line)
    (let ((start nil))
      (while (and (mlm/paragraph-text-line-p)
                  (progn (setq start (point))
                         (= 0 (forward-line -1)))))
      (if (mlm/list-marker-line-p) (point) start))))

(defun mlm/paragraph-end (beg)
  "The end of the last line of the list item or paragraph whose first line starts at BEG, excluding
   the item's children and any later paragraphs."
  (save-excursion
    (goto-char beg)
    (let ((end (line-end-position)))
      (while (and (= 0 (forward-line 1))
                  (mlm/paragraph-text-line-p))
        (setq end (line-end-position)))
      end)))

(defun mlm/paragraph-text-start (beg)
  "The position after the indentation, and the list marker if any, of the line which starts at BEG."
  (save-excursion
    (goto-char beg)
    (if (mlm/list-marker-line-p)
        (match-end 0)
      (back-to-indentation)
      (point))))

(defun mlm/list-item-children-end (beg end)
  "The end of the last line nested under the list item which starts at BEG and whose text ends at END,
   or END if there's none."
  (save-excursion
    (goto-char beg)
    (let ((indentation (current-indentation))
          (children-end end))
      (goto-char end)
      (while (and (= 0 (forward-line 1))
                  (not (eobp))
                  (or (mlm/markdown-cur-line-blank-p)
                      (> (current-indentation) indentation)))
        (unless (mlm/markdown-cur-line-blank-p)
          (setq children-end (line-end-position))))
      children-end)))

(evil-define-text-object mlm/a-list-item (count &optional _beg _end _type)
  "Select the list item under the cursor, with its continuation lines and children, as `ai'."
  :type line
  (let* ((bounds (mlm/list-item-bounds-or-error))
         (beg (save-excursion (goto-char (cl-first bounds)) (line-beginning-position)))
         (text-end (save-excursion (goto-char (cl-second bounds)) (line-end-position))))
    ;; End after the last line's newline. With an end before it, `dai' leaves a blank line.
    (list beg (min (1+ (mlm/list-item-children-end beg text-end)) (point-max)))))

(evil-define-command mlm/delete-list-item ()
  "Deletes the list item under the cursor, with its continuation lines and children, as `dai' does."
  (let ((range (mlm/a-list-item)))
    (evil-delete (evil-range-beginning range) (evil-range-end range) 'line)))

(defun mlm/end-with-punctuation (beg end)
  "Adds a period at END if the text from BEG to END isn't empty and doesn't end in punctuation,
   ignoring closing quotes, brackets and markup. Also deletes the text's trailing whitespace."
  (save-excursion
    (goto-char end)
    (delete-region (point) (progn (skip-chars-backward " \t" beg) (point)))
    (unless (or (= (point) beg)
                (looking-back "[.!?:;,…—–][])}\"'”’*_`~]*" beg))
      (insert "."))))

(defun mlm/next-item-to-join (beg limit)
  "The start of the list item which directly follows the text of the list item or paragraph starting
   at BEG, or nil if there's none which starts before LIMIT. It may be a child of the item at BEG."
  (save-excursion
    (goto-char (mlm/paragraph-end beg))
    (and (= 0 (forward-line 1))
         (< (point) limit)
         (mlm/list-marker-line-p)
         (point))))

(defun mlm/join-next-item (beg next-beg)
  "Moves the text of the list item which starts at NEXT-BEG to the end of the list item or paragraph
   which starts at BEG and directly precedes it, and indents the moved item's children to match.
   Adds a period to either's text if it has no ending punctuation."
  (let* ((end (mlm/paragraph-end beg))
         (text-start (mlm/paragraph-text-start beg))
         (next-end (mlm/paragraph-end next-beg))
         (next-text-start (mlm/paragraph-text-start next-beg))
         (children-end (mlm/list-item-children-end next-beg next-end))
         (column (save-excursion (goto-char text-start) (current-column)))
         (next-column (save-excursion (goto-char next-text-start) (current-column))))
    ;; Expand both items if they're folded, because indenting hidden lines corrupts the fold.
    (outline-flag-region end (max children-end (mlm/list-item-children-end beg end)) nil)
    ;; Edit from the bottom up, so that the positions above each edit stay valid.
    (indent-rigidly next-end children-end (- column next-column))
    (mlm/end-with-punctuation next-text-start next-end)
    (delete-region end next-text-start)
    (goto-char end)
    (unless (= text-start end)
      (insert " "))
    (mlm/end-with-punctuation text-start end)))

(defun mlm/join ()
  "Like `evil-ext/join', but in a list item, joins the next item to this one: moves its text to the
   end of this item, without its list marker, and fills the result. Also does so on the last line of
   a paragraph which a list item follows. With a count N, joins N items. When several lines are
   selected, joins the items in the selection."
  (interactive)
  (let* ((selected (and (use-region-p)
                        (> (count-lines (region-beginning) (region-end)) 1)))
         ;; In visual state, point may be past a selected line, even when only one is selected.
         ;; A marker, because filling can move the text before it.
         (pos (copy-marker (if (use-region-p) (region-beginning) (point))))
         (limit (copy-marker (if selected (region-end) (point-max))))
         (joins (if selected
                    most-positive-fixnum
                  (max 1 (1- (prefix-numeric-value current-prefix-arg)))))
         (beg (save-excursion (goto-char pos) (mlm/paragraph-beginning)))
         (joinable (and beg
                        (or selected
                            (save-excursion (goto-char beg) (mlm/list-marker-line-p))
                            (= (line-end-position) (mlm/paragraph-end beg)))
                        (mlm/next-item-to-join beg limit))))
    (if (not joinable)
        (evil-ext/join)
      (cl-loop repeat joins
               for next-beg = (mlm/next-item-to-join beg limit)
               while next-beg
               do (mlm/join-next-item beg next-beg))
      (fill-region beg (mlm/paragraph-end beg))
      (evil-exit-visual-state)
      (goto-char pos))))

(defun mlm/wrapped-line-p ()
  "Whether the line at point continues the text of the list item or paragraph on the line before it,
   which doesn't end in a hard line break (two spaces or a backslash)."
  (and (mlm/paragraph-text-line-p)
       (save-excursion
         (and (= 0 (forward-line -1))
              (or (mlm/list-marker-line-p) (mlm/paragraph-text-line-p))
              (not (looking-at ".*\\(?:  \\|\\\\\\)$"))))))

(defun mlm/unwrap (text)
  "TEXT with each list item and paragraph joined onto one line. Leaves code blocks, tables,
   headings, blockquotes, and hard line breaks alone."
  (with-temp-buffer
    (insert text)
    (markdown-lite-mode)
    (goto-char (point-min))
    (let ((wrapped-lines nil))
      (while (= 0 (forward-line 1))
        (when (mlm/wrapped-line-p)
          (push (point) wrapped-lines)))
      ;; `push' leaves the lines in reverse order, so these joins go from the bottom up, which keeps
      ;; the positions of the lines above each one valid.
      (dolist (line wrapped-lines)
        (goto-char line)
        (delete-region (1- line) (progn (skip-chars-forward " \t") (point)))
        (insert " ")))
    (buffer-substring-no-properties (point-min) (point-max))))

(defun mlm/copy-unwrapped ()
  "Copies the region, or the whole buffer if there's none, to the clipboard with its hard wrapping
   removed (see `mlm/unwrap'), e.g. to paste into a GitHub comment, which renders every newline."
  (interactive)
  (let* ((beg (if (use-region-p) (region-beginning) (point-min)))
         (end (if (use-region-p) (region-end) (point-max)))
         (text (buffer-substring-no-properties beg end)))
    (kill-new (mlm/unwrap text))
    (when (use-region-p)
      (deactivate-mark))
    (message "Copied unwrapped text")))

(defun mlm/markdown-fill-forward-paragraph (arg)
  "The `fill-forward-paragraph-function'. Like `forward-paragraph', but treats code blocks and
   tables as paragraph separators (see `mlm/markdown-fill-protected-line-p'). Returns the number of
   paragraphs left to move."
  (let ((n (abs arg)))
    (while (and (> n 0)
                (if (> arg 0)
                    (mlm/markdown-fill-forward-one-paragraph)
                  (mlm/markdown-fill-backward-one-paragraph)))
      (setq n (1- n)))
    (if (> arg 0) n (- n))))

(defun mlm/markdown-fill-forward-one-paragraph ()
  "Moves to the end of the paragraph at or after point. Returns nil if there's no paragraph."
  (while (and (not (eobp)) (mlm/markdown-fill-separator-line-p))
    (forward-line 1))
  (unless (eobp)
    (let ((end (save-excursion (forward-paragraph 1) (point))))
      ;; End the paragraph early at a code block or table, which forward-paragraph doesn't know of.
      (forward-line 1)
      (while (and (< (point) end) (not (mlm/markdown-fill-protected-line-p)))
        (forward-line 1))
      (goto-char (min (point) end))
      t)))

(defun mlm/markdown-fill-backward-one-paragraph ()
  "Moves to the start of the paragraph at or before point. Returns nil if there's no paragraph. It
   doesn't move back past a code block or table to find one, because when `fill-region' does that
   from the start of the region, it fills from the region's start, including the code block."
  (let ((orig (point)))
    (when (and (bolp) (not (bobp)))
      (forward-line -1))
    (while (and (not (bobp))
                (mlm/markdown-fill-separator-line-p)
                (not (mlm/markdown-fill-protected-line-p)))
      (forward-line -1))
    (when (mlm/markdown-fill-protected-line-p)
      (goto-char orig)))
  (unless (or (eobp) (mlm/markdown-fill-separator-line-p))
    (end-of-line)
    (let ((start (save-excursion (backward-paragraph 1) (point))))
      ;; Start the paragraph after a code block or table, which backward-paragraph doesn't know of.
      (beginning-of-line)
      (while (and (> (point) start)
                  (= 0 (forward-line -1))
                  (not (mlm/markdown-fill-protected-line-p))))
      (when (mlm/markdown-fill-protected-line-p)
        (forward-line 1))
      (goto-char (max (point) start))
      t)))

(defun mlm/markdown-adaptive-fill-function ()
  "Return prefix for filling paragraph or nil if not determined."
  (cond
   ;; List item inside blockquote
   ((looking-at "^[ \t]*>[ \t]*\\([0-9]+\\.\\|[*+-]\\)[ \t]+")
    (replace-regexp-in-string
     "[0-9\\.*+-]" " " (match-string-no-properties 0)))
   ;; Blockquote
   ((looking-at "^[ \t]*>[ \t]*")
    (match-string-no-properties 0))
   ;; The line at point is a list item's marker line: continuation lines should align under the
   ;; item's text, not repeat the marker itself.
   ((looking-at mlm/markdown-regex-list)
    (make-string (length (match-string-no-properties 0)) ?\s))
   ;; A line inside an existing list item that doesn't itself start with a marker (e.g. a wrapped or
   ;; pasted continuation line). Align it under the item's text instead of preserving whatever
   ;; indentation it happened to already have -- unless the line is in an indented code block nested
   ;; inside the list item (which `mlm/fill' can fill), in which case its deeper indentation is kept.
   ((let ((bounds (mlm/markdown-cur-list-item-bounds)))
      (when bounds
        (let* ((text-column (nth 3 bounds))
               (column (if (mlm/markdown-indented-code-line-p)
                           (max text-column (current-indentation))
                         text-column)))
          (make-string column ?\s)))))
   ;; No match
   (t nil)))

(defun mlm/markdown-prev-line-blank-p ()
  "Return t if the previous line is blank and nil otherwise.
If we are at the first line, then consider the previous line to be blank."
  (or (= (line-beginning-position) (point-min))
      (save-excursion
        (forward-line -1)
        (mlm/markdown-cur-line-blank-p))))


;;; Font Lock =================================================================

(defgroup mlm-faces nil
  "Faces used in markdown-lite-mode."
  :group 'faces)

(defface mlm-header-rule
  '((t (:inherit font-lock-function-name-face :weight bold)))
  "Base face for headers rules."
  :group 'mlm-faces)

(defface mlm-header-delimiter
  '((t (:inherit font-lock-function-name-face :weight bold)))
  "Base face for headers hash delimiter."
  :group 'mlm-faces)

(defface mlm-header
  '((t (:inherit font-lock-function-name-face :weight bold)))
  "Base face for headers."
  :group 'mlm-faces)

(defface mlm-header-1
  '((t (:inherit mlm-header)))
  "Face for level-1 headers."
  :group 'mlm-faces)

(defface mlm-header-2
  '((t (:inherit mlm-header)))
  "Face for level-2 headers."
  :group 'mlm-faces)

(defface mlm-header-3
  '((t (:inherit mlm-header)))
  "Face for level-3 headers."
  :group 'mlm-faces)

(defface mlm-header-4
  '((t (:inherit mlm-header)))
  "Face for level-4 headers."
  :group 'mlm-faces)

(defface mlm-header-5
  '((t (:inherit mlm-header)))
  "Face for level-5 headers."
  :group 'mlm-faces)

(defface mlm-header-6
  '((t (:inherit mlm-header)))
  "Face for level-6 headers."
  :group 'mlm-faces)

(defface mlm-inline-code
  '((t (:inherit font-lock-constant-face)))
  "Face for inline code."
  :group 'mlm-faces)

(defface mlm-pre
  '((t (:inherit font-lock-constant-face)))
  "Face for preformatted text."
  :group 'mlm-faces)

(defface mlm-url
  '((t (:inherit font-lock-string-face)))
  "Face for URLs."
  :group 'mlm-faces)

;; TODO(philc):
(defface mlm-list-item-1
  '((t (:inherit font-lock-builtin-face)))
  "For first-level list items."
  :group 'mlm-faces)

(defface mlm-list-item-2
  '((t (:inherit font-lock-type-face)))
  "For second-level list items."
  :group 'mlm-faces)

(defface mlm-list-item-3
  '((t (:inherit font-lock-builtin-face)))
  "For second-level list items."
  :group 'mlm-faces)

(defface mlm-list-item-4
  '((t (:inherit font-lock-type-face)))
  "For second-level list items."
  :group 'mlm-faces)

(defface mlm-list-item-5
  '((t (:inherit font-lock-builtin-face)))
  "For second-level list items."
  :group 'mlm-faces)

(defface mlm-list-item-6
  '((t (:inherit font-lock-type-face)))
  "For second-level list items."
  :group 'mlm-faces)

(defface mlm-list-marker-1
  '((t (:inherit mlm-list-item-1)))
  "For the \"*\" marker of first-level list items. A theme can color the markers by level, and leave
   the items' text plain."
  :group 'mlm-faces)

(defface mlm-list-marker-2
  '((t (:inherit mlm-list-item-2)))
  "For the \"*\" marker of second-level list items."
  :group 'mlm-faces)

(defface mlm-list-marker-3
  '((t (:inherit mlm-list-item-3)))
  "For the \"*\" marker of third-level list items."
  :group 'mlm-faces)

(defface mlm-list-marker-4
  '((t (:inherit mlm-list-item-4)))
  "For the \"*\" marker of fourth-level list items."
  :group 'mlm-faces)

(defface mlm-list-marker-5
  '((t (:inherit mlm-list-item-5)))
  "For the \"*\" marker of fifth-level list items."
  :group 'mlm-faces)

(defface mlm-list-marker-6
  '((t (:inherit mlm-list-item-6)))
  "For the \"*\" marker of list items at the sixth level or deeper."
  :group 'mlm-faces)

(defface mlm-todo-done
  '((t (:inherit shadow)))
  "For a done todo list item, one whose status marker is \"✓\": its marker line and continuation
   lines."
  :group 'mlm-faces)

(defface mlm-todo-waiting
  '((t (:inherit shadow)))
  "For a waiting todo list item, one whose status marker is \"‖\": its marker line and continuation
   lines. It's less prominent than an open item's text, since the item isn't actionable until
   something else happens."
  :group 'mlm-faces)

;; A defconst, so that reloading this file picks up changes to the regexps it's made from.
(defconst mlm/markdown-mode-font-lock-keywords-basic
  (list
   (cons 'mlm/markdown-match-pre-blocks '((0 'mlm-pre)))
   (cons 'mlm/markdown-match-fenced-code-blocks '((0 'mlm-pre)))
   (cons mlm/markdown-regex-header-1-setext '((1 'mlm-header-1)
                                              (2 'mlm-header-rule)))
   (cons mlm/markdown-regex-header-2-setext '((1 'mlm-header-2)
                                              (2 'mlm-header-rule)))
   (cons mlm/markdown-regex-header-atx
         '((1 'mlm-header-delimiter)
           (2 (aref mlm/markdown-header-faces (1- (length (match-string 1)))))
           (3 'mlm-header-delimiter)))
   (cons mlm/markdown-regex-list-item
         '((0 (mlm/markdown-list-face mlm/markdown-list-item-faces))
           (2 (mlm/markdown-list-face mlm/markdown-list-marker-faces) t)))
   (cons 'mlm/markdown-match-list-item-continuation '((0 mlm/markdown-list-item-continuation-face)))
   ;; Prepend, so inline code stands out in list items and headings, which already have a face,
   ;; and keeps a heading's height.
   (cons 'mlm/markdown-match-code '((0 'mlm-inline-code prepend)))
   (cons mlm/markdown-regex-image-url '((1 'mlm-url)))
   (cons mlm/markdown-regex-line-lead '((0 (mlm/markdown-wrap-prefix)))))
  "Syntax highlighting for Markdown files.")

;; `visual-wrap-prefix-mode' also does this, but it calls `mlm/markdown-adaptive-fill-function' on
;; each line, which searches back for a list item. That makes scrolling slow in a long file.
(defun mlm/markdown-wrap-prefix ()
  "The font-lock properties which align a line's wrapped text under the start of its text. The match
   data must be for `mlm/markdown-regex-line-lead'. The width is in widths of the text's font. A
   plain number would be in widths of the frame's font, which are narrower when the buffer's text is
   scaled up with `text-scale-mode'."
  (let ((width (save-excursion
                 (goto-char (match-end 1))
                 (current-column))))
    (when (> width 0)
      `(face nil wrap-prefix (space :width (,width . width))))))

(defun mlm/markdown-match-code (last)
  "Match inline code from the point to LAST. Skips backticks in code blocks, which are highlighted
   with `mlm-pre' already."
  (unless (bobp)
    (backward-char 1))
  (let (found)
    (while (and (not found) (re-search-forward mlm/markdown-regex-code last t))
      (let ((code-start (match-beginning 2)))
        (if (eq (get-text-property code-start 'face) 'mlm-pre)
            ;; Resume at the end of the line, so that the next match can't start at a backtick of
            ;; the block's closing fence, and pair it with one after the block.
            (progn (goto-char code-start)
                   (end-of-line))
          (goto-char (match-end 0))
          (set-match-data (list code-start (match-end 2)
                                (match-beginning 4) (match-end 4)))
          (setq found t))))
    (unless found
      (goto-char last))
    found))

;; A list item's text can continue onto the lines after its marker line, e.g. when it's wrapped.
;; These continuation lines are highlighted with the item's face. A continuation line is in the run
;; of non-blank, non-marker lines after the item's marker line, and is indented at least to the
;; item's text. A paragraph after a blank line within an item isn't highlighted.
;;
;; Editing a marker line can change the highlighting of the lines after it. font-lock doesn't
;; refontify those lines right away, but jit-lock does after `jit-lock-context-time': this mode's
;; font-lock does syntactic fontification, which turns on `jit-lock-contextually'.

(defvar mlm/markdown-list-item-continuation-face nil
  "The face for the line matched by `mlm/markdown-match-list-item-continuation'.")

(defun mlm/markdown-match-list-item-continuation (last)
  "Match the next list item continuation line from point to LAST, and set
   `mlm/markdown-list-item-continuation-face' to the item's face. This matches one line at a time,
   and leaves point at the end of the line, because font-lock refontifies a multiline match as a
   whole when any part of it is edited (see `font-lock-multiline')."
  (let (face)
    (while (and (not face) (re-search-forward "^[ \t]+[^ \t\n]" last t))
      (let ((indent (current-indentation)))
        (save-excursion
          (forward-line 0)
          (when (and (not (looking-at mlm/markdown-regex-list))
                     (not (bobp))
                     ;; Find the line which starts this run of lines.
                     (progn (backward-char)
                            (re-search-backward mlm/markdown-regex-list-or-blank-line nil t))
                     (looking-at mlm/markdown-regex-list)
                     (>= indent (mlm/markdown-cur-non-list-indent)))
            (setq face (and (looking-at mlm/markdown-regex-list-item)
                            (mlm/markdown-list-face mlm/markdown-list-item-faces)))))))
    (when face
      (set-match-data (list (line-beginning-position) (line-end-position)))
      (end-of-line)
      (setq mlm/markdown-list-item-continuation-face face)
      t)))

;; A fenced code block starts at a line of 3 or more backticks or tildes, and ends at a line of at
;; least as many of the same character, or at the end of the buffer if there's no such line. Whether
;; a line is in a fenced code block depends on all of the lines before it, so `mlm/syntax-propertize'
;; stores the fence each line starts in, in an `mlm-fence' text property.
;;
;; Like `mlm/markdown-match-list-item-continuation', the font-lock matcher matches one line at a
;; time, so that an edit refontifies only its own line, and a block can be highlighted in jit-lock
;; chunks. Editing a fence line changes the highlighting of the lines after it, which jit-lock
;; refontifies after `jit-lock-context-time'.

(defun mlm/markdown-fence-after-line (fence)
  "Given the FENCE at the start of the line at point (the string of backticks or tildes which opened
   the enclosing fenced code block, or nil if there isn't one), returns the fence after that line."
  (cond
   ((null fence)
    (when (looking-at mlm/markdown-regex-fence)
      (or (match-string-no-properties 1) (match-string-no-properties 2))))
   ((looking-at (concat "[ \t]*" (regexp-quote fence) (substring fence 0 1) "*[ \t]*$"))
    nil)
   (t fence)))

(defun mlm/markdown-fence-at-line-start ()
  "The fence (see `mlm/markdown-fence-after-line') at the start of the line at point."
  (if (and (eq syntax-propertize-function 'mlm/syntax-propertize)
           (< (point) (point-max))
           ;; syntax-propertize can't propertize text outside of a narrowed region.
           (not (buffer-narrowed-p)))
      (progn
        (syntax-propertize (1+ (point)))
        (get-text-property (point) 'mlm-fence))
    (let ((end (point))
          fence)
      (save-excursion
        (goto-char (point-min))
        (while (< (point) end)
          (setq fence (mlm/markdown-fence-after-line fence))
          (forward-line 1)))
      fence)))

(defun mlm/markdown-match-fenced-code-blocks (last)
  "Match the next non-blank line of a fenced code block, including its fence lines, from point to
   LAST. This matches one line at a time, and leaves point at the end of the line."
  (unless (bolp)
    (forward-line 1))
  (let ((fence (when (< (point) last) (mlm/markdown-fence-at-line-start)))
        found)
    (while (and (not found) (< (point) last))
      (cond
       ;; Outside of a block, skip to the line which opens the next one. Most text isn't in a block,
       ;; and one regexp search is much faster than checking each line.
       ((null fence)
        (if (re-search-forward mlm/markdown-regex-fence last t)
            (progn (beginning-of-line)
                   (setq found t))
          (goto-char last)))
       ((looking-at "[ \t]*$") (forward-line 1))
       (t (setq found t))))
    (when found
      (set-match-data (list (point) (line-end-position)))
      (end-of-line)
      t)))

(defun mlm/markdown-match-pre-blocks (last)
  "Match Markdown pre blocks from point to LAST."
  (let ((levels (mlm/markdown-calculate-list-levels))
        required-column begin end)
    (while (and (< (point) last) (not end))
      ;; The column a line must be indented to in order to count as pre-formatted text here.
      (setq required-column (mlm/markdown-required-pre-column levels))

      (cond
       ;; If not at the beginning of a line, move forward
       ((not (bolp)) (forward-line))
       ;; Move past blank lines
       ((mlm/markdown-cur-line-blank-p) (forward-line))
       ;; At headers and horizontal rules, reset levels
       ((mlm/markdown-new-baseline-p) (forward-line) (setq levels nil))
       ;; If the current line has sufficient indentation, mark out pre block
       ((>= (current-indentation) required-column)
        (setq begin (point))
        (while (and (or (>= (current-indentation) required-column)
                        (mlm/markdown-cur-line-blank-p))
                    (not (eobp)))
          (forward-line))
        (setq end (point)))
       ;; If current line has a list marker, update levels, move to end of block
       ((looking-at mlm/markdown-regex-list)
        (setq levels (mlm/markdown-update-list-levels
                      (mlm/markdown-cur-non-list-indent) (current-indentation) levels))
        (mlm/markdown-end-of-block-element))
       ;; If this is the end of the indentation level, adjust levels accordingly.
       ;; Only match end of indentation level if levels is not the empty list.
       ((and (car levels) (< (current-indentation) required-column))
        (setq levels (mlm/markdown-update-list-levels
                      nil (current-indentation) levels))
        (mlm/markdown-end-of-block-element))
       (t (mlm/markdown-end-of-block-element))))

    (if (not (and begin end))
        ;; Return nil if no pre block was found
        nil
      ;; Set match data and return t upon success
      (set-match-data (list begin end))
      t)))

(defun mlm/markdown-end-of-block-element ()
  "Move the point to the start of the next block unit.
Stops at blank lines, list items, headers, and horizontal rules."
  (interactive)
  (forward-line)
  (while (and (or (not (mlm/markdown-prev-line-blank-p))
                  (mlm/markdown-cur-line-blank-p))
              (not (or (looking-at mlm/markdown-regex-list)
                       (looking-at mlm/markdown-regex-header)
                       ;; (looking-at mlm/markdown-regex-hr)
                       ))
              (not (eobp)))
    (forward-line)))

(defun mlm/markdown-calculate-list-levels ()
  "Calculate list levels at point. Return a list of (MARKER-COLUMN . CONTENT-COLUMN) pairs (see
   `mlm/markdown-update-list-levels'), one per open list level: the first pair is the deepest
   nested list item in the branch of the list at the point, the second is its parent list item, and
   so on. The depth of the list item is therefore the length of the returned list. If the point is
   not at or immediately after a list item, return nil."
  (save-excursion
    (if (and (eq syntax-propertize-function 'mlm/syntax-propertize)
             (bolp)
             (< (point) (point-max))
             ;; syntax-propertize can't propertize text outside of a narrowed region.
             (not (buffer-narrowed-p)))
        (let ((pos (point)))
          (if (or (< pos syntax-propertize--done)
                  ;; Before propertizing up to pos, look for a baseline after the propertized
                  ;; region. If there's one, replaying from it is cheaper than propertizing the rest
                  ;; of the region, e.g. when a large buffer is first opened at its end.
                  (not (mlm/markdown-search-backward-baseline
                        (max (point-min) (1- syntax-propertize--done)))))
              (progn
                (syntax-propertize (1+ pos))
                (get-text-property pos 'mlm-list-levels))
            (mlm/markdown-replay-list-levels pos nil)))
      (let ((end (point)))
        (mlm/markdown-search-backward-baseline)
        (mlm/markdown-replay-list-levels end nil)))))

;; Computing the list levels at a position from scratch requires replaying every list item from the
;; preceding baseline, which in a long list (e.g. a notes file which is one big outline) can be the
;; start of the buffer. Font-lock needs the list levels for every region it fontifies (see
;; `mlm/markdown-match-pre-blocks'), which makes fontifying a large list quadratic.
;;
;; Instead, `mlm/syntax-propertize' computes the list levels in a single forward pass, and stores
;; them as a text property on each line. Emacs runs it lazily, from the last propertized position up
;; to wherever is needed, and discards the results from the start of a buffer change onward (see
;; `syntax-propertize'). The list levels at a line depend only on that line and the text before it,
;; so the results before a change remain valid.
;;
;; Changes made with `inhibit-modification-hooks' bound bypass that invalidation, so after such
;; changes, call `syntax-ppss-flush-cache' from the start of the change.

(defun mlm/syntax-propertize (start end)
  "The `syntax-propertize-function' for markdown-lite-mode. For each line from START to END, sets
   the `mlm-list-levels' text property on the line to the value of
   `mlm/markdown-calculate-list-levels' at the start of the line, and the `mlm-fence' text property
   to the fenced code block's fence at the start of the line (see
   `mlm/markdown-fence-after-line')."
  (goto-char start) ; `syntax-propertize-wholelines' ensures this is the start of a line.
  ;; `syntax-propertize' turns this on before calling us. It makes every syntax-aware operation
  ;; (e.g. a regexp search using \s-, as `delete-trailing-whitespace' does on save) propertize up to
  ;; wherever it reaches, which in a large buffer can mean the rest of the buffer. This mode doesn't
  ;; set `syntax-table' properties, so it doesn't need them looked up.
  (setq-local parse-sexp-lookup-properties nil)
  (let (;; When first viewing the end of a large buffer, this propertizes all of it. Most of that
        ;; time would be spent garbage collecting at the default threshold.
        (gc-cons-threshold (max gc-cons-threshold (* 64 1024 1024)))
        levels fence)
    (unless (bobp)
      ;; Continue from the previous line, which has already been propertized.
      (save-excursion
        (forward-line -1)
        (setq levels (mlm/markdown-list-levels-after-line
                      (get-text-property (point) 'mlm-list-levels)))
        (setq fence (mlm/markdown-fence-after-line (get-text-property (point) 'mlm-fence)))))
    (while (< (point) end)
      (let ((line-start (point)))
        (when (mlm/markdown-baseline-line-p)
          (setq levels nil))
        (let ((line-levels levels)
              (line-fence fence))
          (setq levels (mlm/markdown-list-levels-after-line levels))
          (setq fence (mlm/markdown-fence-after-line fence))
          (forward-line 1)
          ;; Set the properties on the whole line, not just its first character. Consecutive lines
          ;; often have the same (eq) properties, and then Emacs merges them into a single text
          ;; property interval. With one interval per line, operations which scan text
          ;; properties, like skipping over folded text during redisplay, get noticeably slower in
          ;; large buffers.
          (add-text-properties line-start (max (point) (1+ line-start))
                               (list 'mlm-list-levels line-levels 'mlm-fence line-fence)))))))

(defun mlm/markdown-baseline-line-p ()
  "Whether the line at point is a baseline: one where list levels reset to nil. This is where
   `mlm/markdown-search-backward-baseline' stops: an unindented line after a blank line, which is a
   header or not a list item."
  (and (looking-at "[^\n \t]")
       (save-excursion
         (and (= 0 (forward-line -1))
              (looking-at "[ \t]*$")
              ;; The blank line can't be the first line; `mlm/markdown-regex-block-separator'
              ;; requires a newline before it.
              (not (bobp))))
       (or (mlm/markdown-new-baseline-p)
           (not (looking-at mlm/markdown-regex-list)))))

(defun mlm/markdown-list-levels-after-line (levels)
  "Given the LEVELS at the start of the line at point, returns the levels after that line."
  (if (not (looking-at mlm/markdown-regex-list))
      levels
    (cond
     ;; Make sure this is not a header or hr
     ((mlm/markdown-new-baseline-p) nil)
     ;; Make sure this is not a line from a pre block
     ((>= (current-indentation) (mlm/markdown-required-pre-column levels)) levels)
     ;; If not, then update levels
     (t (mlm/markdown-update-list-levels
         (mlm/markdown-cur-non-list-indent) (current-indentation) levels)))))

(defun mlm/markdown-replay-list-levels (end levels)
  "Update LEVELS (see `mlm/markdown-calculate-list-levels') for each of the list items from point
   to END, and return the result. Point should be at a baseline, or at a position where LEVELS were
   the list levels."
  ;; Search for all list items between the start and END.
  (while (and (< (point) end)
              (re-search-forward mlm/markdown-regex-list end t))
    (beginning-of-line)
    (setq levels (mlm/markdown-list-levels-after-line levels))
    (end-of-line))
  levels)

(defun mlm/markdown-search-backward-baseline (&optional limit)
  "Search backward to a baseline point with no indentation and not a list item. Returns non-nil,
   with point at the baseline, if one is found (the start of the buffer counts as one). If LIMIT is
   given and the search reaches it first, returns nil, with point at LIMIT."
  (end-of-line)
  (let (found)
    (while (not (or found (bobp)))
      (if (re-search-backward mlm/markdown-regex-block-separator limit t)
          (when (match-end 2)
            (goto-char (match-end 2))
            (cond
             ((mlm/markdown-new-baseline-p) (setq found t))
             ((looking-at mlm/markdown-regex-list))
             (t (setq found t))))
        (goto-char limit)
        (setq found 'limit)))
    (not (eq found 'limit))))

(defun mlm/markdown-update-list-levels (content-column indent levels)
  "Update the stack of open list levels given a new line at column INDENT.

   LEVELS is a list of (MARKER-COLUMN . CONTENT-COLUMN) pairs, one per currently open list level,
   innermost first. CONTENT-COLUMN is the column at which a nested list item or code block must
   start to belong to that level. This is computed per level from that level's own marker and
   trailing whitespace (see `mlm/markdown-cur-non-list-indent'), rather than assumed to be a fixed
   number of columns past the marker: list markers are not all the same width (\"* \" is 2 columns,
   \"10. \" is 4), and nesting conventions vary (this project nests lists 2 columns per level, via
   dprint, rather than the traditional 4). LEVELS is nil at baseline (outside of any list).

   If CONTENT-COLUMN (the argument) is non-nil, the current line is itself a new list item marker,
   whose own content begins at that column; INDENT is its marker's column. Otherwise, the current
   line is plain, non-marker text, used only to detect that indentation has dropped below an open
   level's content column, ending it."
  (cond
   ;; A new list item at baseline (no list open yet): open the first level.
   ((and content-column (null levels))
    (list (cons indent content-column)))
   ;; A new list item whose marker starts at or past the innermost open
   ;; level's content column: it's a child of that level. Open a new, deeper
   ;; level.
   ((and content-column (>= indent (cdar levels)))
    (cons (cons indent content-column) levels))
   ;; A new list item whose marker starts at the same column as the
   ;; innermost open level's own marker: a sibling item at the same level.
   ;; Leave the stack as-is.
   ((and content-column (>= indent (caar levels)))
    levels)
   ;; Indentation has dropped below the innermost open level's own marker
   ;; column (whether or not this line is itself a list item): close levels
   ;; until we reach one this line still belongs to. A level is closed when
   ;; the line isn't indented enough to be nested inside that level's parent,
   ;; i.e. it's to the left of the parent's content column.
   ((and levels (< indent (caar levels)))
    (while (and (> (length levels) 1)
                (< indent (cdr (cadr levels))))
      (setq levels (cdr levels)))
    levels)
   ;; Otherwise, do nothing.
   (t levels)))

(defun mlm/markdown-required-pre-column (levels)
  "Return the column at which an indented code block must start, given the currently open list
   LEVELS (see `mlm/markdown-update-list-levels'). Per CommonMark, a code block nested in a list
   item requires 4 columns past that item's own content column; outside of any list, the ordinary
   top-level rule of 4 columns applies."
  (+ 4 (if levels (cdar levels) 0)))

(defun mlm/markdown-new-baseline-p ()
  "Determine if the current line begins a new baseline level."
  (save-excursion
    (beginning-of-line)
    (save-match-data
      (or (looking-at mlm/markdown-regex-header)
          ;; (looking-at mlm/markdown-regex-hr)
          (and (null (mlm/markdown-cur-non-list-indent))
               (= (current-indentation) 0)
               (mlm/markdown-prev-line-blank-p))))))

(defun mlm/markdown-cur-non-list-indent ()
  "Return beginning position of list item text (not including the list marker).
Return nil if the current line is not the beginning of a list item."
  (save-match-data
    (save-excursion
      (beginning-of-line)
      (when (re-search-forward mlm/markdown-regex-list (line-end-position) t)
        (current-column)))))

(defun mlm/consult-outline (&optional level)
  "Show a menu of outline headings (from `mlm/outline-level') and jump to the one selected. If
   LEVEL is given, the menu starts out narrowed to headings at or above that level."
  ;; Normally, Vertico will match completions using fuzzy matching. For headings in Markdown, that's
  ;; not appropriate, given the headings can be very long. Use plain substring matching instead.
  (let ((completion-styles '(substring)))
    (consult-outline level)))

(defun mlm/navigate-to-top-level-heading ()
  (interactive)
  (mlm/consult-outline 1))

(defun mlm/navigate-to-any-heading ()
  (interactive)
  (mlm/consult-outline))
