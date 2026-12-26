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

(require 'ert)
(require 'ox-zenn)


(defun org-zenn-test-export (source &optional body-only)
  "Export Org SOURCE to Zenn Markdown, optionally with BODY-ONLY."
  (let ((org-export-with-toc nil)
        (org-export-with-section-numbers nil))
    (org-export-string-as source 'zennmd body-only)))

(defun org-zenn-test-contains-p (output &rest excerpts)
  "Check whether OUTPUT includes every string in EXCERPTS."
  (cl-every (lambda (excerpt)
              (string-search excerpt output))
            excerpts))

(ert-deftest org-zenn/frontmatter ()
  (should
   (org-zenn-test-contains-p
    (org-zenn-test-export
     "#+TITLE: An *Org* article with \"quotes\" and a [[https://example.com][link]]\n#+GFM_TAGS: emacs true 42\n#+GFM_CUSTOM_FRONT_MATTER: :emoji 📝 :type tech\n#+GFM_CUSTOM_FRONT_MATTER: :published false\n")
    "title: \"An Org article with \\\"quotes\\\" and a link\"\n"
    "topics: [\"emacs\", \"true\", \"42\"]\n"
    "emoji: 📝\ntype: tech\npublished: false\n")))

(ert-deftest org-zenn/custom-frontmatter-types ()
  (should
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
            "path: \"C:\\\\\"\nafter: \"next\"\n"))))

(ert-deftest org-zenn/source-fence ()
  (should
   (equal
    (org-zenn-test-export
     "#+BEGIN_SRC markdown\n```sh\necho hello\n```\n#+END_SRC\n" t)
    "````markdown\n```sh\necho hello\n```\n````\n"))
  (should
   (equal
    (org-zenn-test-export "#+BEGIN_SRC js:sample.js\n  echo  x\n#+END_SRC\n" t)
    "```js:sample.js\necho  x\n```\n")))

(ert-deftest org-zenn/math-and-breaks ()
  (should
   (org-zenn-test-contains-p
    (org-zenn-test-export
     "Inline \\(a^2\\).\nwrapped line.\n\n\\[\nx = y + 1\n\\]\n\nAfter.\n" t)
    "Inline $a^2$. wrapped line."
    "$$\nx = y + 1\n$$\n\nAfter."))
  (should
   (equal
    (org-zenn-test-export "Keep  spaces.\\\\\nNext.\n" t)
    "Keep  spaces.  \nNext.\n")))

(ert-deftest org-zenn/links-and-images ()
  (should
   (org-zenn-test-contains-p
    (org-zenn-test-export
     "[[https://example.com/article]]\n\n[[card://https://example.com/a_b]]\n\nSee [[https://example.com/article]] or [[https://example.com][this site]].\n\n#+ATTR_HTML: :alt Diagram [1] :width 250px\n[[https://example.com/uploads/abc]]\n\n[[file:diagram.png]]\n" t)
    "https://example.com/article\n\n@[card](https://example.com/a_b)"
    "See <https://example.com/article> or [this site](https://example.com)."
    "![Diagram \\[1\\]](https://example.com/uploads/abc =250x)"
    "![](diagram.png)")))

(ert-deftest org-zenn/containers ()
  (should
   (org-zenn-test-contains-p
    (org-zenn-test-export
     "#+ATTR_HTML: :x-type message\n#+BEGIN_QUOTE\nHello.\n#+END_QUOTE\n\n#+ATTR_HTML: :x-type details :x-summary Outer\n#+BEGIN_QUOTE\n#+BEGIN_EXPORT md\n:::message alert\nWarning.\n:::\n#+END_EXPORT\n#+END_QUOTE\n" t)
    ":::message\nHello.\n:::"
    "::::details Outer\n:::message alert\nWarning.\n:::\n::::")))

(ert-deftest org-zenn/tables ()
  (should
   (equal
    (org-zenn-test-export "| Name | Value |\n| 日本語 | 31.1 |\n" t)
    "| Name | Value |\n| --- | --- |\n| 日本語 | 31.1 |\n"))
  (should
   (equal
    (org-zenn-test-export
     "|   | Name | Value |\n|---+------+-------|\n| / | <>   | <>    |\n|   | Org  | 9.8   |\n|---+------+-------|\n|   | Test | 1     |\n" t)
    "| Name | Value |\n| --- | --- |\n| Org | 9.8 |\n| Test | 1 |\n")))

(ert-deftest org-zenn/footnotes ()
  (should
   (org-zenn-test-contains-p
    (org-zenn-test-export
     "An inline note[fn::Inline.] and a reference[fn:ref].\n\n[fn:ref] First paragraph.\n\nSecond paragraph.\n" t)
    "An inline note[^1] and a reference[^2]."
    "[^1]: Inline.\n[^2]: First paragraph.\n\n    Second paragraph.")))

(ert-deftest org-zenn/headings ()
  (should
   (org-zenn-test-contains-p
    (org-zenn-test-export
     "#+OPTIONS: toc:t headline-offset:1\n* A *heading*\n:PROPERTIES:\n:CUSTOM_ID: here\n:END:\n[[#here][Jump]]\n\n* A *heading*\n" t)
    "- [A **heading**](#a-heading)"
    "- [A **heading**](#a-heading-1)"
    "## A **heading**"
    "[Jump](#a-heading)")))

(ert-deftest org-zenn/repeated-heading-anchors ()
  (let ((output (org-zenn-test-export
                 (concat "#+OPTIONS: toc:t\n* Same-1\n* Same\n* Same\n* Other\n"
                         "* Same-3\n* Same\n* Same\n* Same-1\n* Other\n* Same\n")
                 t))
        (start 0)
        anchors)
    (while (string-match "](#\\([^)]+\\))" output start)
      (push (match-string 1 output) anchors)
      (setq start (match-end 0)))
    (should
     (equal (nreverse anchors)
            '("same-1" "same" "same-2" "other" "same-3" "same-4" "same-5"
              "same-1-1" "other-1" "same-6")))))

(ert-deftest org-zenn/timestamps-in-titles ()
  (let ((system-time-locale "C")
        (source (concat "#+TITLE: Due <2026-01-01 Thu> now\n"
                        "#+OPTIONS: toc:t\n%s"
                        "* Due <2026-01-01 Thu> now\n"
                        ":PROPERTIES:\n:CUSTOM_ID: due\n:END:\n[[#due][Jump]]\n")))
    (should
     (org-zenn-test-contains-p
      (org-zenn-test-export (format source ""))
      "title: \"Due <2026-01-01 Thu> now\"\n"
      " now](#due-now)"
      "[Jump](#due-now)"))
    (should
     (org-zenn-test-contains-p
      (org-zenn-test-export
       (format source "#+GFM_CUSTOM_FRONT_MATTER: :title Custom\n"))
      "---\ntitle: Custom\n---\n"))))

(ert-deftest org-zenn/local-table-of-contents ()
  (should
   (org-zenn-test-contains-p
    (org-zenn-test-export "* Main\n#+TOC: headlines 1 local\n** Child\n*** Grandchild\n" t)
    "# Main\n\n- [Child](#child)\n\n\n## Child")))

(ert-deftest org-zenn/dispatcher-body-only ()
  (should
   (equal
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

(ert-deftest org-zenn/frontmatter-overrides ()
  (should
   (equal (org-zenn-test-export
           (concat "#+TITLE: Generated title\n"
                   "#+GFM_TAGS: generated topic\n"
                   "#+LAST_MODIFIED: <2026-01-01 Thu>\n"
                   "#+GFM_CUSTOM_FRONT_MATTER: :published false :description 'It''s a :literal key'\n"
                   "#+GFM_CUSTOM_FRONT_MATTER: :title \"Custom title\" :topics [\"emacs\", \"org\"] :published true\n"
                   "#+GFM_CUSTOM_FRONT_MATTER: :label it's plain :metadata {items: ['a ] :marker', {value: 42}]} :last_modified 2026-01-01\n"
                   "\nBody.\n"))
          (concat "---\n"
                  "title: \"Custom title\"\n"
                  "topics: [\"emacs\", \"org\"]\n"
                  "published: true\n"
                  "description: 'It''s a :literal key'\n"
                  "label: it's plain\n"
                  "metadata: {items: ['a ] :marker', {value: 42}]}\n"
                  "last_modified: 2026-01-01\n"
                  "---\n\nBody.\n"))))

(ert-deftest org-zenn/no-generated-last-modified ()
  (should
   (equal (org-zenn-test-export
           "#+TITLE: Demo\n#+LAST_MODIFIED: <2026-01-01 Thu>\n\nBody.\n")
          "---\ntitle: \"Demo\"\n---\n\nBody.\n")))

(ert-deftest org-zenn/named-source-blocks ()
  (should
   (equal
    (org-zenn-test-export
     (concat "#+ATTR_ZENN: :filename src/demo.js\n"
             "#+BEGIN_SRC js\nconsole.log(1);\n#+END_SRC\n\n"
             "#+ATTR_ZENN: :filename ignored.js\n"
             "#+BEGIN_SRC js:legacy.js\nconsole.log(2);\n#+END_SRC\n") t)
    (concat "```js:src/demo.js\nconsole.log(1);\n```\n\n"
            "```js:legacy.js\nconsole.log(2);\n```\n"))))

(ert-deftest org-zenn/examples-in-details ()
  (should
   (equal
    (org-zenn-test-export
     (concat "#+ATTR_HTML: :x-type details :x-summary Example\n"
             "#+BEGIN_QUOTE\n"
             "#+BEGIN_EXAMPLE\n  code\n  ```\n#+END_EXAMPLE\n\n"
             ": transcript\n:  next line\n"
             "#+END_QUOTE\n") t)
    (concat ":::details Example\n"
            "````\ncode\n```\n````\n\n"
            "```\ntranscript\n next line\n```\n"
            ":::\n"))))

(ert-deftest org-zenn/cjk-soft-lines ()
  (should
   (equal (org-zenn-test-export
           "これは\n日本語です。\n続きます。\n\nWrap this\nEnglish line.\n\n日本語。\\\\\n次の行。\n" t)
          "これは日本語です。続きます。\n\nWrap this English line.\n\n日本語。  \n次の行。\n"))
  (should
   (equal (org-zenn-test-export "#+OPTIONS: \\n:t\n\nこれは\n日本語です。\n" t)
          "これは  \n日本語です。\n")))

(ert-deftest org-zenn/japanese-article ()
  (should
   (equal (org-zenn-test-export
           (concat "#+TITLE: 日本語 snake_case 📝\n"
                   "#+GFM_TAGS: 日本語 emacs\n"
                   "#+GFM_CUSTOM_FRONT_MATTER: :emoji 📝 :published_at :type tech\n"
                   "\n本文です。\n"))
          (concat "---\n"
                  "title: \"日本語 snake_case 📝\"\n"
                  "topics: [\"日本語\", \"emacs\"]\n"
                  "emoji: 📝\npublished_at: null\ntype: tech\n"
                  "---\n\n本文です。\n"))))

(ert-deftest org-zenn/heading-closing-hashes ()
  (dolist (case '(("a # b #" . "a # b \\#")
                  ("a ##" . "a \\##")
                  ("#" . "\\#")
                  ("C#" . "C#")
                  ("=#=" . "`#`")))
    (should
     (equal (string-trim (org-zenn-test-export (concat "* " (car case) "\n") t))
            (concat "# " (cdr case))))))

(ert-deftest org-zenn/subscripts-and-superscripts ()
  (should
   (equal (org-zenn-test-export "snake_case H_{2}O x^2 y^{ab}\n" t)
          "snake_case H_{2}O x^2 y^{ab}\n"))
  (should
   (org-zenn-test-contains-p
    (org-zenn-test-export "#+OPTIONS: toc:t\n* A snake_case\n" t)
    "- [A snake_case](#a-snake_case)"
    "# A snake_case")))

(ert-deftest org-zenn/latex-environment ()
  (should
   (equal (org-zenn-test-export
           "Before.\n\\begin{align}\na &= b \\\\\nc &= d\n\\end{align}\nAfter.\n" t)
          "Before.\n\n$$\n\\begin{align}\na &= b \\\\\nc &= d\n\\end{align}\n$$\n\nAfter.\n"))
  (should-not
   (string-search
    "align"
    (org-zenn-test-export
     "#+OPTIONS: tex:nil\n\\begin{align}\na\n\\end{align}\n" t))))

(ert-deftest org-zenn/empty-container ()
  (should
   (equal (org-zenn-test-export
           "#+ATTR_HTML: :x-type message\n#+BEGIN_QUOTE\n#+END_QUOTE\n" t)
          ":::message\n:::\n")))

(ert-deftest org-zenn/export-to-file ()
  (let* ((directory (make-temp-file "ox-zenn-test-" t))
         (source (expand-file-name "article.org" directory))
         (markdown (expand-file-name "article.md" directory)))
    (unwind-protect
        (progn
          (with-temp-file source
            (insert "#+TITLE: File export\n#+GFM_TAGS: org emacs\n\n"
                    "#+ATTR_ZENN: :filename hello.sh\n"
                    "#+BEGIN_SRC sh\nprintf hello\n#+END_SRC\n"))
          (let ((buffer (find-file-noselect source)))
            (unwind-protect
                (with-current-buffer buffer
                  (should (equal (expand-file-name (org-zenn-export-to-markdown))
                                 markdown)))
              (kill-buffer buffer)))
          (with-temp-buffer
            (insert-file-contents markdown)
            (should (equal (buffer-string)
                           (concat "---\ntitle: \"File export\"\n"
                                   "topics: [\"org\", \"emacs\"]\n---\n\n"
                                   "```sh:hello.sh\nprintf hello\n```\n")))))
      (delete-directory directory t))))

;;; ox-zenn-tests.el ends here
