;;; markdown-move-test.el --- ERT tests for Markdown block movement  -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Tests for the org-mode-like structure editing commands defined in
;; config/languages/markdown.el.
;;
;; Run from the dotfiles root with:
;;
;;   make test-emacs

;;; Code:

(require 'ert)
(require 'package)

(defconst my/markdown-test--emacs-dir
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Directory holding this test file's .emacs.d tree.")

(setq package-user-dir (expand-file-name "elpa" my/markdown-test--emacs-dir))
(package-initialize)

(require 'markdown-mode)
(load (expand-file-name "config/languages/markdown.el" my/markdown-test--emacs-dir)
      nil t)

;;; Helpers -------------------------------------------------------------------

(defun my/markdown-test--call (text fn &optional arg)
  "Insert TEXT, put point where ¤ is, and call FN with ARG.
Return the resulting buffer string."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (unless (search-forward "¤" nil t)
      (error "Test text has no ¤ point marker"))
    (delete-char -1)
    (let ((pos (point)))
      (markdown-mode)
      (goto-char pos)
      (if arg (funcall fn arg) (funcall fn)))
    (buffer-string)))

(defun my/markdown-test--plain (text)
  "Return TEXT with the ¤ point marker removed."
  (replace-regexp-in-string "¤" "" text t t))

(defun my/markdown-test--region (text fn)
  "Insert TEXT with « and » delimiting the region, then call FN.
Return (BUFFER-STRING ACTIVE-REGION-CONTENTS)."
  (with-temp-buffer
    (let ((transient-mark-mode t))
      (insert text)
      (markdown-mode)
      (goto-char (point-min))
      (search-forward "«")
      (let ((beg (1- (point))))
        (delete-char -1)
        (goto-char beg)
        (set-mark beg)
        (goto-char (point-min))
        (search-forward "»")
        (delete-char -1)
        (setq deactivate-mark nil)
        (funcall fn)
        (list (buffer-string)
              (and (region-active-p)
                   (buffer-substring-no-properties
                    (region-beginning) (region-end))))))))

;;; Headings ------------------------------------------------------------------

(ert-deftest my/markdown-move-heading-down ()
  "A heading moves below its next sibling, with blank-line spacing."
  (should (equal
           (my/markdown-test--call
            "## A¤\n\na text\n\n### A1\n\na1 text\n\n## B\n\nb text\n"
            #'my/markdown-move-block-down)
           "## B\n\nb text\n\n## A\n\na text\n\n### A1\n\na1 text\n")))

(ert-deftest my/markdown-move-heading-up ()
  "A heading moves above its previous sibling."
  (should (equal
           (my/markdown-test--call
            "## A\n\na text\n\n### A1\n\na1 text\n\n## B¤\n\nb text\n"
            #'my/markdown-move-block-up)
           "## B\n\nb text\n\n## A\n\na text\n\n### A1\n\na1 text\n")))

(ert-deftest my/markdown-move-heading-first-child-noop ()
  "A first child cannot move above its parent."
  (let ((text "## A\n\na text\n\n### A1¤\n\na1 text\n\n## B\n\nb text\n"))
    (should (equal (my/markdown-test--call text #'my/markdown-move-block-up)
                   (my/markdown-test--plain text)))))

(ert-deftest my/markdown-move-heading-last-child-noop ()
  "A last child cannot move below its parent's next sibling."
  (let ((text "## A\n\na text\n\n### A1¤\n\na1 text\n\n## B\n\nb text\n"))
    (should (equal (my/markdown-test--call text #'my/markdown-move-block-down)
                   (my/markdown-test--plain text)))))

(ert-deftest my/markdown-move-heading-at-eof-without-newline ()
  "Moving a heading at the end of a buffer without a final newline works."
  (should (equal
           (my/markdown-test--call "## A\n\na\n\n## B¤\n\nb"
                                   #'my/markdown-move-block-up)
           "## B\n\nb\n\n## A\n\na\n")))

(ert-deftest my/markdown-move-setext-heading-down ()
  "Setext headings move as units, underline included."
  (should (equal
           (my/markdown-test--call
            "Title\n=====\n\nbody\n\nSub¤\n---\n\nsub body\n\nOther\n-----\n\nother body\n"
            #'my/markdown-move-block-down)
           "Title\n=====\n\nbody\n\nOther\n-----\n\nother body\n\nSub\n---\n\nsub body\n")))

(ert-deftest my/markdown-move-heading-containing-fence ()
  "A heading subtree moves with a fence whose contents look like headings."
  (should (equal
           (my/markdown-test--call
            "## A¤\n\n```\n## fake heading\n```\n\n## B\n\nb\n"
            #'my/markdown-move-block-down)
           "## B\n\nb\n\n## A\n\n```\n## fake heading\n```\n")))

(ert-deftest my/markdown-move-section-from-body ()
  "M-S-<up>/<down> move the enclosing section from anywhere inside it."
  (should (equal
           (my/markdown-test--call
            "## A\n\na text¤\n\n### A1\n\na1 text\n\n## B\n\nb text\n"
            #'my/markdown-move-section-down)
           "## B\n\nb text\n\n## A\n\na text\n\n### A1\n\na1 text\n")))

(ert-deftest my/markdown-move-section-without-heading ()
  "Section movement is a no-op when there is no enclosing heading."
  (let ((text "plain¤\n\ntext\n"))
    (should (equal (my/markdown-test--call text #'my/markdown-move-section-up)
                   (my/markdown-test--plain text)))))

;;; List items ----------------------------------------------------------------

(ert-deftest my/markdown-move-list-item-down-with-children ()
  "A list item moves with its children."
  (should (equal
           (my/markdown-test--call
            "- one\n- two¤\n  - two.a\n  - two.b\n- three\n"
            #'my/markdown-move-block-down)
           "- one\n- three\n- two\n  - two.a\n  - two.b\n")))

(ert-deftest my/markdown-move-list-item-up-with-children ()
  "A list item moves up with its children."
  (should (equal
           (my/markdown-test--call
            "- one\n- two\n  - two.a\n  - two.b\n- three¤\n"
            #'my/markdown-move-block-up)
           "- one\n- three\n- two\n  - two.a\n  - two.b\n")))

(ert-deftest my/markdown-move-nested-list-item-up ()
  "Nested items swap with their siblings, not with the parent item."
  (should (equal
           (my/markdown-test--call
            "- p1\n  - a\n  - b\n- p2\n  - c\n  - d¤\n"
            #'my/markdown-move-block-up)
           "- p1\n  - a\n  - b\n- p2\n  - d\n  - c\n")))

(ert-deftest my/markdown-move-first-nested-item-noop ()
  "The first item of a nested list cannot leave its list."
  (let ((text "- p1\n  - a\n  - b\n- p2\n  - c¤\n  - d\n"))
    (should (equal (my/markdown-test--call text #'my/markdown-move-block-up)
                   (my/markdown-test--plain text)))))

(ert-deftest my/markdown-move-list-item-with-two-space-children ()
  "Children indented by two spaces move with their ordered parent."
  (should (equal
           (my/markdown-test--call "1. one¤\n  1. one.a\n  2. one.b\n2. two\n"
                                   #'my/markdown-move-block-down)
           "1. two\n2. one\n  1. one.a\n  2. one.b\n")))

(ert-deftest my/markdown-move-list-item-up-with-two-space-children ()
  "A previous sibling's two-space children move with it."
  (should (equal
           (my/markdown-test--call "1. one\n  1. one.a\n  2. one.b\n2. two¤\n"
                                   #'my/markdown-move-block-up)
           "1. two\n2. one\n  1. one.a\n  2. one.b\n")))

(ert-deftest my/markdown-move-ordered-list-renumbers ()
  "Ordered siblings are renumbered after a move."
  (should (equal
           (my/markdown-test--call "1. first¤\n2. second\n3. third\n"
                                   #'my/markdown-move-block-down)
           "1. second\n2. first\n3. third\n")))

(ert-deftest my/markdown-move-ordered-list-preserves-start-number ()
  "Renumbering starts from the list's original first number."
  (should (equal
           (my/markdown-test--call "9. nine\n10. ten¤\n11. eleven\n"
                                   #'my/markdown-move-block-up)
           "9. ten\n10. nine\n11. eleven\n")))

(ert-deftest my/markdown-move-does-not-cross-list-kind ()
  "An ordered item does not move into a preceding bullet list."
  (let ((text "- a\n- b\n\n1. x¤\n2. y\n"))
    (should (equal (my/markdown-test--call text #'my/markdown-move-block-up)
                   (my/markdown-test--plain text)))))

(ert-deftest my/markdown-move-list-item-with-fence-moves-item ()
  "A fence inside a list item moves with the item, not on its own."
  (should (equal
           (my/markdown-test--call
            "- item one\n\n  ```\n  code¤\n  ```\n\n- item two\n"
            #'my/markdown-move-block-down)
           "- item two\n\n- item one\n\n  ```\n  code\n  ```\n")))

;;; Leaf blocks ---------------------------------------------------------------

(ert-deftest my/markdown-move-paragraph-down-past-list ()
  "A paragraph moves past a whole list as one block."
  (should (equal
           (my/markdown-test--call "para A¤\n\n- x\n- y\n\npara B\n"
                                   #'my/markdown-move-block-down)
           "- x\n- y\n\npara A\n\npara B\n")))

(ert-deftest my/markdown-move-paragraph-up-past-list ()
  "A paragraph moves above a whole list as one block."
  (should (equal
           (my/markdown-test--call "para A\n\n- x\n- y\n\npara B¤\n"
                                   #'my/markdown-move-block-up)
           "para A\n\npara B\n\n- x\n- y\n")))

(ert-deftest my/markdown-move-paragraph-past-list-of-different-kind ()
  "A paragraph only swaps with the adjacent list, not a following one of another kind."
  (should (equal
           (my/markdown-test--call "para¤\n\n- a\n\n- b\n\n1. x\n"
                                   #'my/markdown-move-block-down)
           "- a\n\n- b\n\npara\n\n1. x\n")))

(ert-deftest my/markdown-move-fence-up ()
  "A fenced code block moves as one block."
  (should (equal
           (my/markdown-test--call "para one\nline two\n\n```\ncode¤\n```\n\n> q\n"
                                   #'my/markdown-move-block-up)
           "```\ncode\n```\n\npara one\nline two\n\n> q\n")))

(ert-deftest my/markdown-move-blockquote-down ()
  "A blockquote moves as one block, including quoted blank lines."
  (should (equal
           (my/markdown-test--call "para\n\n> a\n>\n> b¤\n\nlast\n"
                                   #'my/markdown-move-block-down)
           "para\n\nlast\n\n> a\n>\n> b\n")))

(ert-deftest my/markdown-move-html-block ()
  "An HTML block moves as one block."
  (should (equal
           (my/markdown-test--call "para¤\n\n<div>\nraw\n</div>\n\n> q\n"
                                   #'my/markdown-move-block-down)
           "<div>\nraw\n</div>\n\npara\n\n> q\n")))

(ert-deftest my/markdown-move-horizontal-rule ()
  "A horizontal rule moves as its own block."
  (should (equal
           (my/markdown-test--call "para one¤\n\n---\n\npara two\n"
                                   #'my/markdown-move-block-down)
           "---\n\npara one\n\npara two\n")))

(ert-deftest my/markdown-move-heading-like-line-inside-fence ()
  "A line starting with hashes inside a fence is not a heading."
  (should (equal
           (my/markdown-test--call "```\n## not a heading¤\n```\n\npara\n"
                                   #'my/markdown-move-block-down)
           "para\n\n```\n## not a heading\n```\n")))

(ert-deftest my/markdown-move-paragraph-in-headingless-document ()
  "Top-level paragraphs are movable when the document has no headings."
  (should (equal
           (my/markdown-test--call "intro¤\n\nbody\n"
                                   #'my/markdown-move-block-down)
           "body\n\nintro\n")))

(ert-deftest my/markdown-move-first-block-noop ()
  "The first block of a document cannot move up."
  (let ((text "intro¤\n\nbody\n"))
    (should (equal (my/markdown-test--call text #'my/markdown-move-block-up)
                   (my/markdown-test--plain text)))))

;;; Tables --------------------------------------------------------------------

(ert-deftest my/markdown-move-table-row-down ()
  "Table rows move within their table."
  (should (equal
           (my/markdown-test--call
            "| a | b |\n|---|---|\n| 1 | 2¤ |\n| 3 | 4 |\n"
            #'my/markdown-move-block-down)
           "| a | b |\n|---|---|\n| 3 | 4 |\n| 1 | 2 |\n")))

(ert-deftest my/markdown-move-table-row-up ()
  "Table rows move up within their table."
  (should (equal
           (my/markdown-test--call
            "| a | b |\n|---|---|\n| 1 | 2 |\n| 3 | 4¤ |\n"
            #'my/markdown-move-block-up)
           "| a | b |\n|---|---|\n| 3 | 4 |\n| 1 | 2 |\n")))

;;; Front matter --------------------------------------------------------------

(ert-deftest my/markdown-move-front-matter-protected ()
  "Point in front matter cannot move it."
  (let ((text "---\ntitle: x¤\n---\n\n# Doc\n\npara\n"))
    (should (equal (my/markdown-test--call text #'my/markdown-move-block-up)
                   (my/markdown-test--plain text)))))

(ert-deftest my/markdown-move-nothing-above-front-matter ()
  "The first heading cannot move above front matter."
  (let ((text "---\ntitle: x\n---\n\n# Doc¤\n\npara\n"))
    (should (equal (my/markdown-test--call text #'my/markdown-move-block-up)
                   (my/markdown-test--plain text)))))

;;; Repetition and regions ----------------------------------------------------

(ert-deftest my/markdown-move-with-prefix-argument ()
  "A numeric prefix moves the block several times."
  (should (equal
           (my/markdown-test--call "- a¤\n- b\n- c\n- d\n"
                                   #'my/markdown-move-block-down 2)
           "- b\n- c\n- a\n- d\n")))

(ert-deftest my/markdown-move-region-up ()
  "An active region moves as one unit and stays active."
  (let ((result (my/markdown-test--region
                 "one\n\ntwo\n\n«three\n\nfour»\n\nfive\n"
                 #'my/markdown-move-block-up)))
    (should (equal (car result) "one\n\nthree\n\nfour\n\ntwo\n\nfive\n"))
    (should (equal (cadr result) "three\n\nfour"))))

(ert-deftest my/markdown-move-region-down ()
  "An active region moves down as one unit and stays active."
  (let ((result (my/markdown-test--region
                 "one\n\n«two\n\nthree»\n\nfour\n"
                 #'my/markdown-move-block-down)))
    (should (equal (car result) "one\n\nfour\n\ntwo\n\nthree\n"))
    (should (equal (cadr result) "two\n\nthree"))))

(ert-deftest my/markdown-move-is-one-undo-step ()
  "A move can be undone in a single step."
  (with-temp-buffer
    (insert "## A\n\na\n\n## B\n\nb\n")
    (setq buffer-undo-list nil)
    (markdown-mode)
    (goto-char (point-min))
    (search-forward "## B")
    (goto-char (line-beginning-position))
    (let ((before (buffer-string)))
      (undo-boundary)
      (my/markdown-move-block-up)
      (undo-boundary)
      (should-not (equal (buffer-string) before))
      (undo 1)
      (should (equal (buffer-string) before)))))

(provide 'markdown-move-test)
;;; markdown-move-test.el ends here
