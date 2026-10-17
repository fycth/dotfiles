;;; markdown.el --- Markdown (markdown-mode, wc-mode, block movement)  -*- lexical-binding: t; -*-

;; Markdown support
(use-package markdown-mode
  :mode (("\\.md\\'" . markdown-mode)
         ("\\.markdown\\'" . markdown-mode))
  :custom
  (markdown-command (if (eq system-type 'darwin) "marked" "pandoc"))
  (markdown-header-scaling t)
  (markdown-enable-wiki-links t)
  (markdown-enable-math t)
  :bind (:map markdown-mode-map
              ;; org-mode-like structure editing.  The M-<up>/M-<down> pair
              ;; moves the smallest block at point; M-S-<up>/M-S-<down> moves
              ;; the whole enclosing section (cf. org-shiftmetaup/down).
              ("M-<up>"     . my/markdown-move-block-up)
              ("M-<down>"   . my/markdown-move-block-down)
              ("M-S-<up>"   . my/markdown-move-section-up)
              ("M-S-<down>" . my/markdown-move-section-down)
              ;; Arrow-key-free aliases, for terminals where M-<up> is not
              ;; delivered as a single key event.
              ("C-c <up>"     . my/markdown-move-block-up)
              ("C-c <down>"   . my/markdown-move-block-down)
              ("C-c C-x u"    . my/markdown-move-block-up)
              ("C-c C-x d"    . my/markdown-move-block-down)))

;;; Structure editing -------------------------------------------------------
;;
;; `markdown-mode' ships `markdown-move-up'/`markdown-move-down', but they
;; (a) route through outline.el, which destroys the blank lines between the
;; moved heading and its neighbours, and (b) only know headings, list items,
;; and table rows.  The commands below dispatch on the smallest enclosing
;; Markdown block and normalise the spacing around the block they move.
;;
;; Rules (see README):
;;   * Headings move with their whole subtree.
;;   * List items move with their children, and ordered siblings are
;;     renumbered.
;;   * Table rows move within their table.
;;   * Paragraphs, fenced code blocks, blockquotes, HTML blocks, and
;;     horizontal rules move within their section.
;;   * Blocks never cross their parent (a section boundary, or the edge of
;;     a list); at the edges the command is a no-op with a message.
;;   * YAML front matter is immovable and nothing moves above it.
;;   * An active region moves as one unit.

;;; Generic helpers -----------------------------------------------------------

(defun my/markdown--content-end (pos)
  "Position just after the newline ending the last non-blank line at/before POS."
  (save-excursion
    (goto-char pos)
    (skip-chars-backward " \t\n")
    (unless (bobp) (forward-line 1))
    (point)))

(defun my/markdown--ensure-newline (text)
  "Return TEXT with exactly one trailing newline."
  (if (string-suffix-p "\n" text) text (concat text "\n")))

(defun my/markdown--replace (beg end text)
  "Replace the buffer text between BEG and END with TEXT."
  (goto-char beg)
  (delete-region beg end)
  (insert text))

(defun my/markdown--refresh ()
  "Recompute `markdown-mode' syntax properties after a move.
`markdown-mode' stores list item and heading bounds in text
properties, so those must be recalculated after the text has been
rearranged."
  (save-excursion
    (markdown-syntax-propertize (point-min) (point-max))))

;;; Front matter -------------------------------------------------------------

(defun my/markdown--yaml-bounds ()
  "Return the bounds of YAML front matter at the start of the buffer, or nil."
  (save-excursion
    (goto-char (point-min))
    (when (looking-at "^---[ \t]*$")
      (let ((beg (point)))
        (forward-line 1)
        (when (re-search-forward "^\\(?:---\\|\\.\\.\\.\\)[ \t]*$" nil t)
          (cons beg (line-beginning-position 2)))))))

(defun my/markdown--in-yaml-p (pos)
  "Non-nil if POS is inside YAML front matter."
  (when-let* ((bounds (my/markdown--yaml-bounds)))
    (and (>= pos (car bounds)) (< pos (cdr bounds)))))

;;; Headings -----------------------------------------------------------------

(defun my/markdown--heading-begin ()
  "Return the beginning of the heading at point, or nil."
  (when (markdown-heading-at-point)
    (match-beginning 0)))

(defun my/markdown--enclosing-heading-begin ()
  "Return the beginning of the heading enclosing point, or nil."
  (or (my/markdown--heading-begin)
      (save-excursion
        (markdown-back-to-heading-over-code-block t t)
        (my/markdown--heading-begin))))

(defun my/markdown--heading-level (beg)
  "Return the outline level of the heading at BEG, or nil."
  (save-excursion
    (goto-char beg)
    (when (markdown-heading-at-point)
      (markdown-outline-level))))

(defun my/markdown--heading-subtree-end (beg)
  "Return the end of the subtree of the heading at BEG."
  (save-excursion
    (goto-char beg)
    (markdown-end-of-subtree t)
    (my/markdown--content-end (point))))

(defun my/markdown--prev-heading-sibling (beg)
  "Return the beginning of the previous heading at the same level as BEG, or nil."
  (let ((level (my/markdown--heading-level beg))
        found)
    (save-excursion
      (goto-char beg)
      (while (and (not found) (markdown-previous-heading))
        (let ((l (my/markdown--heading-level (line-beginning-position))))
          (cond ((and l (< l level)) (setq found 'none))
                ((and l (= l level)) (setq found (line-beginning-position)))))))
    (when (number-or-marker-p found) found)))

(defun my/markdown--next-heading-sibling (beg)
  "Return the beginning of the next heading at the same level as BEG, or nil."
  (let ((level (my/markdown--heading-level beg))
        found)
    (save-excursion
      (goto-char beg)
      (while (and (not found) (markdown-next-heading))
        (let ((l (my/markdown--heading-level (line-beginning-position))))
          (cond ((and l (< l level)) (setq found 'none))
                ((and l (= l level)) (setq found (line-beginning-position)))))))
    (when (number-or-marker-p found) found)))

(defun my/markdown--move-heading (beg up)
  "Move the heading subtree starting at BEG up or down."
  (let* ((ce (my/markdown--heading-subtree-end beg))
         (cur (my/markdown--ensure-newline
               (buffer-substring-no-properties beg ce)))
         (off (- (point) beg)))
    (if up
        (let ((pb (my/markdown--prev-heading-sibling beg)))
          (if (not pb)
              (message "No previous heading at this level")
            (let* ((pe (my/markdown--content-end beg))
                   (prev (my/markdown--ensure-newline
                          (buffer-substring-no-properties pb pe))))
              (my/markdown--replace pb ce (concat cur "\n" prev))
              (goto-char (+ pb off))
              (my/markdown--refresh))))
      (let ((nb (my/markdown--next-heading-sibling beg)))
        (if (not nb)
            (message "No next heading at this level")
          (let* ((ne (my/markdown--heading-subtree-end nb))
                 (next (my/markdown--ensure-newline
                        (buffer-substring-no-properties nb ne))))
            (my/markdown--replace beg ne (concat next "\n" cur))
            (goto-char (+ beg (length next) 1 off))
            (my/markdown--refresh)))))))

;;; Leaf blocks --------------------------------------------------------------

(defun my/markdown--list-block-line-p ()
  "Non-nil if the line at point can belong to a list block."
  (or (markdown-cur-line-blank-p)
      (and (not (my/markdown--in-yaml-p (point)))
           (not (markdown-on-heading-p))
           (not (looking-at markdown-regex-hr))
           (or (markdown-cur-list-item-bounds)
               (> (current-indentation) 0)))))

(defun my/markdown--list-block-bounds (pos)
  "Return the bounds of the whole list block containing POS.
A change of list kind (bullet character, or ordered delimiter) at
the block's own indentation starts a new list block."
  (save-excursion
    (goto-char pos)
    (beginning-of-line)
    (let* ((pos-line (point))
           (raw-beg (point))
           (raw-end (line-beginning-position 2))
           (done nil))
      ;; Find the raw run of list-ish lines, ignoring blanks.
      (while (not done)
        (if (zerop (forward-line -1))
            (cond
             ((markdown-cur-line-blank-p) nil)
             ((my/markdown--list-block-line-p) (setq raw-beg (point)))
             (t (setq done t)))
          (setq done t)))
      (goto-char raw-beg)
      (setq done nil)
      (while (not done)
        (if (zerop (forward-line 1))
            (cond
             ((markdown-cur-line-blank-p)
              (setq raw-end (line-beginning-position 2)))
             ((my/markdown--list-block-line-p)
              (setq raw-end (line-beginning-position 2)))
             (t (setq done t)))
          (setq done t)))
      ;; The base indentation is the least indentation of any item
      ;; in the run.
      (let ((base nil))
        (save-excursion
          (goto-char raw-beg)
          (let ((stop nil))
            (while (not stop)
              (when (and (looking-at markdown-regex-list)
                         (not (markdown-code-block-at-point-p)))
                (let* ((b (my/markdown--line-list-bounds (point)))
                       (i (and b (nth 2 b))))
                  (when (and i (or (null base) (< i base)))
                    (setq base i))))
              (if (zerop (forward-line 1)) nil (setq stop t)))))
        ;; Walk backward to the first item of this list, stopping at a
        ;; different list kind at the base indentation.
        (let ((beg raw-beg)
              (type nil)
              (stop nil))
          (save-excursion
            (goto-char pos-line)
            (while (not stop)
              (when (and (looking-at markdown-regex-list)
                         (not (markdown-code-block-at-point-p)))
                (let ((b (my/markdown--line-list-bounds (point))))
                  (when (and b (equal (nth 2 b) base))
                    (let ((ty (my/markdown--list-type b)))
                      (cond ((null type)
                             (setq type ty beg (line-beginning-position)))
                            ((equal ty type)
                             (setq beg (line-beginning-position)))
                            (t (setq stop t)))))))
              (if (zerop (forward-line -1)) nil (setq stop t))))
          ;; Walk forward to the end of this list.
          (let ((end raw-end))
            (save-excursion
              (goto-char pos-line)
              (let ((stop nil))
                (while (not stop)
                  (when (and (looking-at markdown-regex-list)
                             (not (markdown-code-block-at-point-p)))
                    (let ((b (my/markdown--line-list-bounds (point))))
                      (when (and b (equal (nth 2 b) base))
                        (let ((ty (my/markdown--list-type b)))
                          (cond ((null type) (setq type ty))
                                ((not (equal ty type))
                                 (setq end (line-beginning-position))
                                 (setq stop t)))))))
                  (if (zerop (forward-line 1)) nil (setq stop t)))))
            (list beg (my/markdown--content-end end))))))))

(defun my/markdown--simple-block-continuation-p ()
  "Non-nil if the line at point belongs to a non-list block."
  (and (not (markdown-cur-line-blank-p))
       (not (my/markdown--in-yaml-p (point)))
       (not (markdown-on-heading-p))
       (not (markdown-cur-list-item-bounds))
       (not (markdown-table-at-point-p))
       (not (looking-at markdown-regex-hr))))

(defun my/markdown--simple-block-bounds ()
  "Return the bounds of the contiguous non-list block at point."
  (save-excursion
    (beginning-of-line)
    (let ((beg (point))
          (end (line-beginning-position 2))
          (done nil))
      (while (not done)
        (if (zerop (forward-line -1))
            (if (my/markdown--simple-block-continuation-p)
                (setq beg (point))
              (setq done t))
          (setq done t)))
      (goto-char beg)
      (setq end (line-beginning-position 2))
      (setq done nil)
      (while (not done)
        (if (zerop (forward-line 1))
            (if (my/markdown--simple-block-continuation-p)
                (setq end (line-beginning-position 2))
              (setq done t))
          (setq done t)))
      (list beg (my/markdown--content-end end)))))

(defun my/markdown--skip-blank-lines-backward ()
  "Move to the previous non-blank line.  Return nil if there is none."
  (let ((done nil))
    (while (not done)
      (if (zerop (forward-line -1))
          (unless (markdown-cur-line-blank-p)
            (setq done 'found))
        (setq done 'none)))
    (eq done 'found)))

(defun my/markdown--skip-blank-lines-forward ()
  "Move to the next non-blank line.  Return nil if there is none."
  (let ((done nil))
    (while (not done)
      (if (zerop (forward-line 1))
          (unless (markdown-cur-line-blank-p)
            (setq done 'found))
        (setq done 'none)))
    (eq done 'found)))

(defun my/markdown--block-bounds-at-line ()
  "Return the bounds of the block whose line point is on."
  (if (markdown-cur-list-item-bounds)
      (my/markdown--list-block-bounds (point))
    (my/markdown--simple-block-bounds)))

(defun my/markdown--prev-block-bounds (beg)
  "Return the bounds of the block preceding the one starting at BEG, or nil."
  (save-excursion
    (goto-char beg)
    (when (my/markdown--skip-blank-lines-backward)
      (my/markdown--block-bounds-at-line))))

(defun my/markdown--next-block-bounds (end)
  "Return the bounds of the block following the one ending at END, or nil."
  (save-excursion
    (goto-char end)
    (when (my/markdown--skip-blank-lines-forward)
      (my/markdown--block-bounds-at-line))))

(defun my/markdown--protected-pos-p (pos)
  "Non-nil if POS starts a block that must not be moved across."
  (or (my/markdown--in-yaml-p pos)
      (save-excursion
        (goto-char pos)
        (markdown-on-heading-p))))

(defun my/markdown--move-leaf (up)
  "Move the non-list, non-heading block at point up or down."
  (let* ((bounds (my/markdown--simple-block-bounds))
         (beg (nth 0 bounds))
         (end (nth 1 bounds))
         (cur (my/markdown--ensure-newline
               (buffer-substring-no-properties beg end)))
         (off (- (point) beg)))
    (if up
        (let ((pb (my/markdown--prev-block-bounds beg)))
          (if (or (not pb) (my/markdown--protected-pos-p (car pb)))
              (message "No previous block")
            (let ((prev (my/markdown--ensure-newline
                         (buffer-substring-no-properties (car pb) (cadr pb)))))
              (my/markdown--replace (car pb) end (concat cur "\n" prev))
              (goto-char (+ (car pb) off))
              (my/markdown--refresh))))
      (let ((nb (my/markdown--next-block-bounds end)))
        (if (or (not nb) (my/markdown--protected-pos-p (car nb)))
            (message "No next block")
          (let ((next (my/markdown--ensure-newline
                       (buffer-substring-no-properties (car nb) (cadr nb)))))
            (my/markdown--replace beg (cadr nb) (concat next "\n" cur))
            (goto-char (+ beg (length next) 1 off))
            (my/markdown--refresh)))))))

;;; List items ---------------------------------------------------------------

(defun my/markdown--list-type (bounds)
  "Return a key identifying the list kind of BOUNDS.
Ordered lists are keyed by their delimiter (\".\" or \")\"), bullet
lists by their bullet character."
  (let ((marker (nth 4 bounds)))
    (if (string-match "\\`[0-9]+\\([.)]\\)" marker)
        (match-string 1 marker)
      (substring marker 0 1))))

(defun my/markdown--ordered-list-p (bounds)
  "Non-nil if BOUNDS belongs to an ordered list."
  (string-match-p "\\`[0-9]" (nth 4 bounds)))

(defun my/markdown--line-list-bounds (pos)
  "Return the bounds of the list item beginning at POS, or nil."
  (save-excursion
    (goto-char pos)
    (when (and (looking-at markdown-regex-list)
               (not (markdown-code-block-at-point-p)))
      (markdown-cur-list-item-bounds))))

(defun my/markdown--list-item-end (bounds)
  "Return the end of the list item BOUNDS, including its descendants.
Unlike `markdown-cur-list-item-bounds', this uses indentation alone,
so it also handles list items whose children are indented less than
`markdown-list-indent-width'."
  (let ((indent (nth 2 bounds)))
    (save-excursion
      (goto-char (nth 0 bounds))
      (let ((end (line-beginning-position 2))
            (done nil))
        (while (not done)
          (if (zerop (forward-line 1))
              (cond
               ((markdown-cur-line-blank-p) nil)
               ((and (looking-at markdown-regex-list)
                     (not (markdown-code-block-at-point-p)))
                (let* ((b (my/markdown--line-list-bounds (point)))
                       (i (and b (nth 2 b))))
                  (if (and i (<= i indent))
                      (setq done t)
                    (setq end (line-beginning-position 2)))))
               ((or (markdown-on-heading-p)
                    (looking-at markdown-regex-hr))
                (setq done t))
               ((<= (current-indentation) indent)
                (setq done t))
               (t (setq end (line-beginning-position 2))))
            (setq done t)))
        (my/markdown--content-end end)))))

(defun my/markdown--prev-list-sibling (bounds)
  "Return the bounds of the previous sibling of list item BOUNDS, or nil."
  (let ((indent (nth 2 bounds))
        (type (my/markdown--list-type bounds))
        found)
    (save-excursion
      (goto-char (nth 0 bounds))
      (while (and (not found) (zerop (forward-line -1)))
        (cond
         ((markdown-code-block-at-point-p) nil)
         ((markdown-cur-line-blank-p) nil)
         ((looking-at markdown-regex-list)
          (let ((b (my/markdown--line-list-bounds (line-beginning-position))))
            (when b
              (let ((i (nth 2 b)))
                (cond
                 ((> i indent) nil)
                 ((< i indent) (setq found 'none))
                 ((equal (my/markdown--list-type b) type) (setq found b))
                 (t (setq found 'none)))))))
         (t
          (when (<= (current-indentation) indent)
            (setq found 'none))))))
    (when (consp found) found)))

(defun my/markdown--next-list-sibling (bounds)
  "Return the bounds of the next sibling of list item BOUNDS, or nil."
  (let ((indent (nth 2 bounds))
        (type (my/markdown--list-type bounds))
        found)
    (save-excursion
      (goto-char (nth 1 bounds))
      (while (and (not found) (zerop (forward-line 1)))
        (cond
         ((markdown-code-block-at-point-p) nil)
         ((markdown-cur-line-blank-p) nil)
         ((looking-at markdown-regex-list)
          (let ((b (my/markdown--line-list-bounds (line-beginning-position))))
            (when b
              (let ((i (nth 2 b)))
                (cond
                 ((> i indent) nil)
                 ((< i indent) (setq found 'none))
                 ((equal (my/markdown--list-type b) type) (setq found b))
                 (t (setq found 'none)))))))
         (t
          (when (<= (current-indentation) indent)
            (setq found 'none))))))
    (when (consp found) found)))

(defun my/markdown--list-start-number (bounds)
  "Return the starting number of the ordered list containing BOUNDS."
  (when (my/markdown--ordered-list-p bounds)
    (let ((top bounds))
      (while (let ((p (my/markdown--prev-list-sibling top)))
               (when p (setq top p) t)))
      (string-to-number (nth 4 top)))))

(defun my/markdown--renumber-list (bounds start)
  "Renumber ordered siblings of list item BOUNDS from START.
Only items at the same indentation and with the same ordered-list
delimiter are touched; nested lists keep their own numbering."
  (when (and start (my/markdown--ordered-list-p bounds))
    (let ((indent (nth 2 bounds))
          (top bounds)
          last)
      (while (let ((p (my/markdown--prev-list-sibling top)))
               (when p (setq top p) t)))
      (setq last bounds)
      (while (let ((n (my/markdown--next-list-sibling last)))
               (when n (setq last n) t)))
      (save-excursion
        (goto-char (nth 0 top))
        (let ((end (nth 1 last))
              (n start))
          (while (re-search-forward "^[ \t]*\\([0-9]+\\)\\([.)]\\)[ \t]+" end t)
            (let ((num-beg (match-beginning 1))
                  (num-end (match-end 1))
                  (line-beg (match-beginning 0)))
              (save-match-data
                (unless (markdown-code-block-at-point-p)
                  (when (= (save-excursion (goto-char line-beg) (current-indentation))
                           indent)
                    (let ((b (save-excursion
                               (goto-char line-beg)
                               (my/markdown--line-list-bounds (line-beginning-position)))))
                      (when (and b (= (nth 2 b) indent) (my/markdown--ordered-list-p b))
                        (goto-char num-beg)
                        (delete-region num-beg num-end)
                        (insert (number-to-string n))
                        (setq n (1+ n))))))))))))))

(defun my/markdown--move-list-item (up)
  "Move the list item at point up or down."
  (let* ((bounds (markdown-cur-list-item-bounds))
         (beg (nth 0 bounds))
         (end (my/markdown--list-item-end bounds))
         (old (point))
         (start (my/markdown--list-start-number bounds)))
    (if up
        (let ((pb (my/markdown--prev-list-sibling bounds)))
          (if (not pb)
              (message "No previous list item")
            (let ((pend (my/markdown--list-item-end pb)))
              (transpose-regions (nth 0 pb) pend beg end t)
              (goto-char (+ (nth 0 pb) (- old beg)))
              (my/markdown--refresh)
              (my/markdown--renumber-list (markdown-cur-list-item-bounds) start)
              (my/markdown--refresh))))
      (let ((nb (my/markdown--next-list-sibling bounds)))
        (if (not nb)
            (message "No next list item")
          (let ((nend (my/markdown--list-item-end nb)))
            (transpose-regions beg end (nth 0 nb) nend nil)
            (goto-char (+ old (- nend end)))
            (my/markdown--refresh)
            (my/markdown--renumber-list (markdown-cur-list-item-bounds) start)
            (my/markdown--refresh)))))))

;;; Tables -------------------------------------------------------------------

(defun my/markdown--move-table-row (up)
  "Move the table row at point up or down."
  (condition-case err
      (if up (markdown-table-move-row-up) (markdown-table-move-row-down))
    (user-error (message "%s" (error-message-string err)))))

;;; Region -------------------------------------------------------------------

(defun my/markdown--region-bounds ()
  "Return the region expanded to whole lines, without trailing blank lines."
  (let ((beg (save-excursion (goto-char (region-beginning)) (line-beginning-position)))
        (end (save-excursion (goto-char (region-end))
                             (if (bolp) (point) (line-beginning-position 2)))))
    (list beg (my/markdown--content-end end))))

(defun my/markdown--move-region (up)
  "Move the active region up or down as one block."
  (let* ((bounds (my/markdown--region-bounds))
         (rb (nth 0 bounds))
         (re (nth 1 bounds))
         (text (my/markdown--ensure-newline (buffer-substring-no-properties rb re)))
         (pt-off (- (point) rb))
         (mk-off (- (mark) rb)))
    (if up
        (let ((pb (my/markdown--prev-block-bounds rb)))
          (if (or (not pb) (my/markdown--protected-pos-p (car pb)))
              (message "No previous block")
            (let ((prev (my/markdown--ensure-newline
                         (buffer-substring-no-properties (car pb) (cadr pb)))))
              (my/markdown--replace (car pb) re (concat text "\n" prev))
              (goto-char (+ (car pb) pt-off))
              (set-mark (+ (car pb) mk-off))
              (setq deactivate-mark nil)
              (my/markdown--refresh))))
      (let ((nb (my/markdown--next-block-bounds re)))
        (if (or (not nb) (my/markdown--protected-pos-p (car nb)))
            (message "No next block")
          (let ((next (my/markdown--ensure-newline
                       (buffer-substring-no-properties (car nb) (cadr nb)))))
            (my/markdown--replace rb (cadr nb) (concat next "\n" text))
            (goto-char (+ rb (length next) 1 pt-off))
            (set-mark (+ rb (length next) 1 mk-off))
            (setq deactivate-mark nil)
            (my/markdown--refresh)))))))

;;; Commands ----------------------------------------------------------------

(defun my/markdown--move-block (up)
  "Move the block at point up or down.  UP non-nil means up."
  (cond
   ((my/markdown--in-yaml-p (point))
    (message "Front matter is not movable"))
   ((and (use-region-p)
         (or (my/markdown--in-yaml-p (region-beginning))
             (my/markdown--in-yaml-p (region-end))))
    (message "Front matter is not movable"))
   ((use-region-p) (my/markdown--move-region up))
   ((my/markdown--heading-begin)
    (my/markdown--move-heading (my/markdown--heading-begin) up))
   ((markdown-cur-list-item-bounds) (my/markdown--move-list-item up))
   ((markdown-table-at-point-p) (my/markdown--move-table-row up))
   (t (my/markdown--move-leaf up))))

(defun my/markdown-move-block-up (&optional arg)
  "Move the Markdown block at point up one sibling position.
A heading moves with its subtree, a list item with its children, a
table row within its table.  Paragraphs, fenced code blocks,
blockquotes, HTML blocks, and horizontal rules move within their
section.  Blocks never cross their parent: at the first position
this is a no-op.  With prefix ARG, move ARG times."
  (interactive "p")
  (dotimes (_ (max 1 (or arg 1))) (my/markdown--move-block t)))

(defun my/markdown-move-block-down (&optional arg)
  "Move the Markdown block at point down one sibling position.
See `my/markdown-move-block-up' for the block hierarchy rules.
With prefix ARG, move ARG times."
  (interactive "p")
  (dotimes (_ (max 1 (or arg 1))) (my/markdown--move-block nil)))

(defun my/markdown-move-section-up (&optional arg)
  "Move the enclosing Markdown section (heading subtree) up.
Unlike `my/markdown-move-block-up', this always moves the whole
section, no matter where point is inside it.  With prefix ARG,
move ARG times."
  (interactive "p")
  (dotimes (_ (max 1 (or arg 1)))
    (let ((beg (my/markdown--enclosing-heading-begin)))
      (if (not beg)
          (message "No enclosing heading")
        (my/markdown--move-heading beg t)))))

(defun my/markdown-move-section-down (&optional arg)
  "Move the enclosing Markdown section (heading subtree) down.
See `my/markdown-move-section-up'.  With prefix ARG, move ARG times."
  (interactive "p")
  (dotimes (_ (max 1 (or arg 1)))
    (let ((beg (my/markdown--enclosing-heading-begin)))
      (if (not beg)
          (message "No enclosing heading")
        (my/markdown--move-heading beg nil)))))
