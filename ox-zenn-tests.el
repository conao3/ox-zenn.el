;;; ox-zenn-tests.el --- Test definitions for ox-zenn  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/ox-zenn.el

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Test definitions for `ox-zenn'.


;;; Code:

(require 'cort)
(require 'ox-zenn)


(defun org-zenn-test-export (source &optional body-only)
  "Export Org SOURCE to Zenn Markdown, optionally with BODY-ONLY."
  (let ((org-export-with-toc nil)
        (org-export-with-section-numbers nil))
    (org-export-string-as source 'zennmd body-only)))

(defun org-zenn-test-contains-p (output &rest excerpts)
  "Return non-nil if OUTPUT contains all EXCERPTS."
  (cl-every (lambda (excerpt)
              (string-search excerpt output))
            excerpts))

(cort-deftest org-zenn/frontmatter
  '((:eq
     (org-zenn-test-contains-p
      (org-zenn-test-export
       "#+TITLE: An *Org* article with \"quotes\" and a [[https://example.com][link]]\n#+GFM_TAGS: emacs true 42\n#+GFM_CUSTOM_FRONT_MATTER: :emoji 📝 :type tech\n#+GFM_CUSTOM_FRONT_MATTER: :published false\n")
      "title: \"An Org article with \\\"quotes\\\" and a link\"\n"
      "topics: [\"emacs\", \"true\", \"42\"]\n"
      "emoji: 📝\ntype: tech\npublished: false\n")
     t)))

(cort-deftest org-zenn/custom-frontmatter-types
  '((:eq
     (org-zenn-test-contains-p
      (org-zenn-test-export
       (concat "#+TITLE: Demo\n"
               "#+GFM_CUSTOM_FRONT_MATTER: :description \"Example: with a colon\" :published false :price 12.5\n"
               "#+GFM_CUSTOM_FRONT_MATTER: :label \"false\" :count 42 :empty \"\"\n"
               "#+GFM_CUSTOM_FRONT_MATTER: :quote \"Say \\\"hello\\\" :world\" :enabled true\n"
               "#+GFM_CUSTOM_FRONT_MATTER: :path \"C:\\\\\" :after \"next\"\n"))
      (concat "description: \"Example: with a colon\"\n"
              "published: false\nprice: 12.5\nlabel: \"false\"\ncount: 42\n"
              "empty: \"\"\nquote: \"Say \\\"hello\\\" :world\"\nenabled: true\n"
              "path: \"C:\\\\\"\nafter: \"next\"\n"))
     t)))

(cort-deftest org-zenn/source-fence
  '((:equal
     (org-zenn-test-export
      "#+BEGIN_SRC markdown\n```sh\necho hello\n```\n#+END_SRC\n" t)
     "````markdown\n```sh\necho hello\n```\n````\n")
    (:equal
     (org-zenn-test-export "#+BEGIN_SRC js:sample.js\n  echo  x\n#+END_SRC\n" t)
     "```js:sample.js\necho  x\n```\n")))

(cort-deftest org-zenn/math-and-breaks
  '((:eq
     (org-zenn-test-contains-p
      (org-zenn-test-export
       "Inline \\(a^2\\).\nwrapped line.\n\n\\[\nx = y + 1\n\\]\n\nAfter.\n" t)
      "Inline $a^2$. wrapped line."
      "$$\nx = y + 1\n$$\n\nAfter.")
     t)
    (:equal
     (org-zenn-test-export "Keep  spaces.\\\\\nNext.\n" t)
     "Keep  spaces.  \nNext.\n")))

(cort-deftest org-zenn/links-and-images
  '((:eq
     (org-zenn-test-contains-p
      (org-zenn-test-export
       "[[https://example.com/article]]\n\n[[card://https://example.com/a_b]]\n\nSee [[https://example.com/article]] or [[https://example.com][this site]].\n\n#+ATTR_HTML: :alt Diagram [1] :width 250px\n[[https://example.com/uploads/abc]]\n\n[[file:diagram.png]]\n" t)
      "https://example.com/article\n\n@[card](https://example.com/a_b)"
      "See <https://example.com/article> or [this site](https://example.com)."
      "![Diagram \\[1\\]](https://example.com/uploads/abc =250x)"
      "![](diagram.png)")
     t)))

(cort-deftest org-zenn/containers
  '((:eq
     (org-zenn-test-contains-p
      (org-zenn-test-export
       "#+ATTR_HTML: :x-type message\n#+BEGIN_QUOTE\nHello.\n#+END_QUOTE\n\n#+ATTR_HTML: :x-type details :x-summary Outer\n#+BEGIN_QUOTE\n#+BEGIN_EXPORT md\n:::message alert\nWarning.\n:::\n#+END_EXPORT\n#+END_QUOTE\n" t)
      ":::message\nHello.\n:::"
      "::::details Outer\n:::message alert\nWarning.\n:::\n::::")
     t)))

(cort-deftest org-zenn/tables
  '((:equal
     (org-zenn-test-export "| Name | Value |\n| 日本語 | 31.1 |\n" t)
     "| Name | Value |\n| --- | --- |\n| 日本語 | 31.1 |\n")
    (:equal
     (org-zenn-test-export
      "|   | Name | Value |\n|---+------+-------|\n| / | <>   | <>    |\n|   | Org  | 9.8   |\n|---+------+-------|\n|   | Test | 1     |\n" t)
     "| Name | Value |\n| --- | --- |\n| Org | 9.8 |\n| Test | 1 |\n")))

(cort-deftest org-zenn/footnotes
  '((:eq
     (org-zenn-test-contains-p
      (org-zenn-test-export
       "An inline note[fn::Inline.] and a reference[fn:ref].\n\n[fn:ref] First paragraph.\n\nSecond paragraph.\n" t)
      "An inline note[^1] and a reference[^2]."
      "[^1]: Inline.\n[^2]: First paragraph.\n\n    Second paragraph.")
     t)))

(cort-deftest org-zenn/headings
  '((:eq
     (org-zenn-test-contains-p
      (org-zenn-test-export
       "#+OPTIONS: toc:t headline-offset:1\n* A *heading*\n:PROPERTIES:\n:CUSTOM_ID: here\n:END:\n[[#here][Jump]]\n\n* A *heading*\n" t)
      "- [A **heading**](#a-heading)"
      "- [A **heading**](#a-heading-1)"
      "## A **heading**"
      "[Jump](#a-heading)")
     t)))

(cort-deftest org-zenn/local-table-of-contents
  '((:eq
     (org-zenn-test-contains-p
      (org-zenn-test-export "* Main\n#+TOC: headlines 1 local\n** Child\n*** Grandchild\n" t)
      "# Main\n\n- [Child](#child)\n\n\n## Child")
     t)))

(cort-deftest org-zenn/dispatcher-body-only
  '((:equal
     (with-temp-buffer
       (org-mode)
       (insert "#+TITLE: Demo\n\nBody.\n")
       (let* ((org-export-show-temporary-export-buffer nil)
              (menu (org-export-backend-menu (org-export-get-backend 'zennmd)))
              (action (nth 2 (assq ?Z (nth 2 menu))))
              (output (funcall action nil nil nil t)))
         (unwind-protect
             (with-current-buffer output (buffer-string))
           (kill-buffer output))))
     "Body.\n")))

;;; ox-zenn-tests.el ends here
