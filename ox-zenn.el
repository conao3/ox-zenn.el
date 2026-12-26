;;; ox-zenn.el --- Export Org files to Zenn Markdown  -*- lexical-binding: t; -*-

;; Copyright (C) 2020  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 0.0.1
;; Keywords: convenience
;; Package-Requires: ((emacs "29.1") (org "9.0"))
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

;; Zenn flavored markdown backend for org export engine.
;; Load this library, then use C-c C-e z to export an Org buffer to Zenn.
;; Zenn: https://zenn.dev/


;;; Code:

(require 'cl-lib)
(require 'json)
(require 'ox-md)
(require 'ox-publish)
(require 'seq)
(require 'url-util)

(defgroup org-zenn nil
  "Zenn flavored markdown backend for org export engine.
Zenn: https://zenn.dev/"
  :group 'convenience
  :link '(url-link :tag "Github" "https://github.com/conao3/ox-zenn.el"))

(org-export-define-derived-backend 'zennmd 'md
  :menu-entry
  '(?z "Export to Zenn Flavored Markdown"
       ((?Z "To temporary buffer"
            (lambda (a s v b) (org-zenn-export-as-markdown a s v b)))
        (?z "To file"
            (lambda (a s v b) (org-zenn-export-to-markdown a s v b)))
        (?o "To file and open"
            (lambda (a s v b)
              (if a
                  (org-zenn-export-to-markdown t s v b)
                (org-open-file (org-zenn-export-to-markdown nil s v b)))))))
  :translate-alist
  '((headline . org-zenn-headline)
    (paragraph . org-zenn-paragraph)
    (plain-text . org-zenn-plain-text)
    (strike-through . org-zenn-strike-through)
    (src-block . org-zenn-src-block)
    (example-block . org-zenn-example-block)
    (fixed-width . org-zenn-fixed-width)
    (link . org-zenn-link)
    (keyword . org-zenn-keyword)
    (quote-block . org-zenn-quote-block)
    (latex-fragment . org-zenn-latex-fragment)
    (latex-environment . org-zenn-latex-environment)
    (subscript . org-zenn-subscript)
    (superscript . org-zenn-superscript)
    (footnote-reference . org-zenn-footnote-reference)
    (table-cell . org-zenn-table-cell)
    (table-row . org-zenn-table-row)
    (table . org-zenn-table)
    (inner-template . org-zenn-inner-template)
    (template . org-zenn-template))
  :options-alist
  ;; KEY KEYWORD OPTION DEFAULT BEHAVIOR
  '((:last-modified "LAST_MODIFIED" nil nil)
    (:with-last-modified nil "last-modified" org-zenn-with-last-modified)
    (:gfm-headline-offset nil "headline-offset" org-zenn-headline-offset)
    (:zenn-headline-anchors nil nil nil)
    (:gfm-layout "GFM_LAYOUT" nil org-zenn-layout)
    (:gfm-category "GFM_CATEGORY" nil org-zenn-category)
    (:gfm-tags "GFM_TAGS" nil org-zenn-tags)
    (:gfm-preamble "GFM_PREAMBLE" nil org-zenn-preamble)
    (:gfm-postamble "GFM_POSTAMBLE" nil org-zenn-postamble)
    (:gfm-custom-front-matter "GFM_CUSTOM_FRONT_MATTER" nil nil space)))


;;; variables

(defcustom org-zenn-headline-offset 0
  "Headline offset."
  :group 'org-zenn
  :type 'integer)

(defcustom org-zenn-date-format "%Y-%m-%d"
  "Legacy GFM date format, retained for compatibility.
Zenn export does not generate a date field."
  :group 'org-zenn
  :type 'string)

(defcustom org-zenn-layout ""
  "Default layout for GFM frontmatter."
  :group 'org-zenn
  :type 'string)

(defcustom org-zenn-preamble ""
  "Default header."
  :group 'org-zenn
  :type 'string)

(defcustom org-zenn-postamble ""
  ;; "\
  ;; <!--
  ;; This file is generated from org file.
  ;; Please edit that org source instead of this file.

  ;; ;; Local Variables:
  ;; ;; buffer-read-only: t
  ;; ;; End:
  ;; -->"
  "Default footer."
  :group 'org-zenn
  :type 'string)

(defcustom org-zenn-category ""
  "Default gfm category."
  :group 'org-zenn
  :type 'string)

(defcustom org-zenn-tags ""
  "Default space-separated Zenn topics."
  :group 'org-zenn
  :type 'string)

(defcustom org-zenn-with-last-modified t
  "Legacy GFM last-modified setting, retained for compatibility.
Zenn export does not generate a last_modified field.  To include
one for a downstream tool, add it to GFM_CUSTOM_FRONT_MATTER."
  :group 'org-zenn
  :type 'boolean)


;;; functions

(defun org-zenn--yaml-string (str)
  "Return STR as a double-quoted YAML scalar in multibyte text."
  (let ((json (json-serialize str)))
    (if (multibyte-string-p json)
        json
      (decode-coding-string json 'utf-8))))

(defun org-zenn--parse-property-arguments (str)
  "Return keys and literal YAML values from STR of the form :KEY VALUE.
A key without a value is null.
Recognize new keys only outside quoted scalars and flow collections."
  (let ((index 0)
        (end (length str))
        (field-regexp ":\\([^ \t]+\\)")
        (scalar-start t)
        entries key value-start quote flow)
    (cl-labels ((save-field
                  (boundary)
                  (when key
                    (push (cons key (or (org-string-nw-p
                                         (string-trim
                                          (substring str value-start boundary)))
                                        "null"))
                          entries))))
      (while (< index end)
        (let ((char (aref str index)))
          (cond
           (quote
            (cond
             ((and (eq quote ?\") (eq char ?\\))
              (cl-incf index))
             ((eq char quote)
              (if (and (eq quote ?') (< (1+ index) end)
                       (eq (aref str (1+ index)) ?'))
                  (cl-incf index)
                (setq quote nil)))))
           ((memq char '(?\s ?\t)))
           ((and (not flow)
                 (or (zerop index) (memq (aref str (1- index)) '(?\s ?\t)))
                 (eq char ?:)
                 (eq index (string-match field-regexp str index)))
            (let ((next-key (match-string 1 str))
                  (next-start (match-end 0)))
              (save-field index)
              (setq key next-key
                    value-start next-start
                    index (1- next-start)
                    scalar-start t)))
           ((and scalar-start (memq char '(?\" ?')))
            (setq quote char scalar-start nil))
           ((and scalar-start (memq char '(?\[ ?{)))
            (push (if (eq char ?\[) ?\] ?}) flow))
           ((eq char (car flow))
            (pop flow)
            (setq scalar-start nil))
           ((and flow (memq char '(?, ?:)))
            (setq scalar-start t))
           (t (setq scalar-start nil))))
        (cl-incf index))
      (save-field end))
    (nreverse entries)))

(defun org-zenn--headline-level (headline info)
  "Return the Markdown heading level for HEADLINE using INFO."
  (let* ((level (+ (org-export-get-relative-level headline info)
                   (1- (or (plist-get info :md-toplevel-hlevel) 1))
                   (or (plist-get info :gfm-headline-offset) 0)))
         (style (plist-get info :md-headline-style)))
    (unless (org-export-low-level-p headline info)
      (cond
       ((and (memq style '(atx mixed)) (<= level 6)) (max 1 level))
       ((and (eq style 'setext) (<= level 2)) (max 1 level))))))

(defun org-zenn--headline-parts (headline title info)
  "Return heading text and tags for HEADLINE with TITLE and INFO."
  (let ((todo (and (plist-get info :with-todo-keywords)
                   (org-element-property :todo-keyword headline)))
        (priority (and (plist-get info :with-priority)
                       (org-element-property :priority headline)))
        (tags (and (plist-get info :with-tags)
                   (org-export-get-tags headline info))))
    (list (concat (and todo (concat todo " "))
                  (and priority (format "[#%s] " (if (characterp priority)
                                                    (char-to-string priority)
                                                  priority)))
                  title)
          (and tags (concat "     " (org-make-tag-string tags))))))

(defun org-zenn--escape-closing-hashes (heading)
  "Escape the trailing hash run in HEADING to keep it from closing the line."
  (if (string-match "\\(?:\\`\\|[ \t]\\)\\(#+\\)[ \t]*\\'" heading)
      (replace-match "\\\\\\1" nil nil heading 1)
    heading))

(defun org-zenn-headline (headline contents info)
  "Transcode HEADLINE and its CONTENTS using export options INFO."
  (unless (org-element-property :footnote-section-p headline)
    (pcase-let* ((title (org-export-data (org-element-property :title headline) info))
                 (`(,heading ,tags) (org-zenn--headline-parts headline title info))
                 (level (org-zenn--headline-level headline info)))
      (if level
          (concat (org-md--headline-title
                   (if (and (eq (plist-get info :md-headline-style) 'mixed)
                            (<= level 2))
                       'setext
                     (plist-get info :md-headline-style))
                   level
                   (if tags heading (org-zenn--escape-closing-hashes heading))
                   nil tags)
                  contents)
        (let ((bullet
               (if (org-export-numbered-headline-p headline info)
                   (format "%d." (car (last (org-export-get-headline-number headline info))))
                 "-")))
          (concat bullet (make-string (max 1 (- 4 (length bullet))) ?\s)
                  heading tags "\n\n"
                  (and contents (replace-regexp-in-string "^" "    " contents))))))))

(defconst org-zenn--plain-text-backend
  (org-export-create-backend
   :transcoders
   `((plain-text . ,(lambda (text _info) text))
     (link . ,(lambda (link desc _info)
                (or desc (org-element-property :raw-link link))))
     (entity . ,(lambda (entity _contents _info)
                  (org-element-property :utf-8 entity)))
     ,@(mapcar (lambda (type)
                 (cons type (lambda (datum _contents _info)
                              (org-element-property :value datum))))
               '(code verbatim latex-fragment))
     ,@(mapcar (lambda (type)
                 (cons type (lambda (_datum contents _info) contents)))
               '(bold italic strike-through underline))
     (subscript . org-zenn-subscript)
     (superscript . org-zenn-superscript)))
  "Backend for plain text titles and Markdown heading anchor text.")

(defconst org-zenn--title-backend
  (org-export-create-backend
   :transcoders
   (cons (cons 'timestamp (lambda (timestamp _contents _info)
                            (org-trim (org-timestamp-translate timestamp))))
         (org-export-backend-transcoders org-zenn--plain-text-backend)))
  "Plain text backend for frontmatter titles, which keeps timestamps.")

(defun org-zenn--headline-anchors (info)
  "Return Zenn heading anchors keyed by Org headline in INFO."
  (or (plist-get info :zenn-headline-anchors)
      (let ((anchors (make-hash-table :test #'eq))
            (used (make-hash-table :test #'equal)))
        (dolist (headline (org-export-collect-headlines info))
          (let ((level (org-zenn--headline-level headline info)))
            (when (and level (<= level 4))
              (let* ((title (org-export-data-with-backend
                             (org-element-property :title headline)
                             org-zenn--plain-text-backend info))
                     (heading (apply #'concat
                                     (org-zenn--headline-parts headline title info)))
                     (base (url-hexify-string
                            (replace-regexp-in-string
                             "[[:space:]]+" "-" (downcase (string-trim heading)))
                            (append '(?! ?' ?\( ?\) ?~) url-unreserved-chars)))
                     (slug base)
                     ;; Used slugs map to the last suffix tried for them.
                     (suffix (gethash base used 0)))
                (while (gethash slug used)
                  (setq slug (format "%s-%d" base (cl-incf suffix))))
                (puthash slug 0 used)
                (puthash base suffix used)
                (puthash headline slug anchors)))))
        (plist-put info :zenn-headline-anchors anchors)
        anchors)))

(defun org-zenn-link (link contents info)
  "Transcode LINK with description CONTENTS using export options INFO."
  (let* ((type (org-element-property :type link))
         (path (org-element-property :path link))
         (parent (org-export-get-parent link))
         (attr (org-export-read-attribute :attr_html parent))
         (http-link-p (member type '("http" "https")))
         (url (if http-link-p (concat type ":" path) path))
         (standalone (and (eq 'paragraph (org-element-type parent))
                          (eq link (car (org-element-contents parent)))
                          (cl-every (lambda (object)
                                      (and (stringp object) (string-blank-p object)))
                                    (cdr (org-element-contents parent))))))
    (cond
     ((or (org-export-inline-image-p link org-html-inline-image-rules)
          (and standalone http-link-p (not contents)
               (or (plist-get attr :alt) (plist-get attr :width))))
      (let ((alt (plist-get attr :alt))
            (width (plist-get attr :width))
            (caption (and standalone (org-export-get-caption parent))))
        (concat
         (format "![%s](%s%s)"
                 (or (and alt (replace-regexp-in-string "[][\\\\]" "\\\\\\&" alt)) "")
                 (replace-regexp-in-string "[ ()]" #'url-hexify-string url t t)
                 (if (and width (string-match "\\`\\([0-9]+\\)\\(?:px\\|x\\)?\\'" width))
                     (concat " =" (match-string 1 width) "x")
                   ""))
         (when caption
           (format "\n*%s*" (org-export-data caption info))))))
     ((and http-link-p standalone (not contents))
      url)
     ((and (equal type "fuzzy")
           (string-match "\\`\\([a-z0-9-]+\\)://\\(.+\\)\\'" path))
      (format "@[%s](%s)" (match-string 1 path) (match-string 2 path)))
     ((member type '("custom-id" "id" "fuzzy"))
      (let* ((destination (if (equal type "fuzzy")
                              (org-export-resolve-fuzzy-link link info)
                            (org-export-resolve-id-link link info)))
             (anchor (and (eq 'headline (org-element-type destination))
                          (gethash destination (org-zenn--headline-anchors info)))))
        (if anchor
            (format "[%s](#%s)"
                    (cond
                     (contents contents)
                     ((org-export-numbered-headline-p destination info)
                      (mapconcat #'number-to-string
                                 (org-export-get-headline-number destination info) "."))
                     (t (org-export-data (org-element-property :title destination) info)))
                    anchor)
          (org-md-link link contents info))))
     (t (org-md-link link contents info)))))

(defun org-zenn-quote-block (quote-block contents info)
  "Transcode QUOTE-BLOCK and its CONTENTS using export options INFO."
  (let* ((attr (org-export-read-attribute :attr_html quote-block))
         (label (pcase (plist-get attr :x-type)
                  ("message" "message")
                  ("alert" "message alert")
                  ("details" (concat "details " (or (plist-get attr :x-summary) "details"))))))
    (if (not label)
        (org-md-quote-block quote-block contents info)
      (let ((length 3)
            (start 0))
        (while (string-match "^[ \t]*\\(:\\{3,\\}\\)" (or contents "") start)
          (setq length (max length (1+ (- (match-end 1) (match-beginning 1))))
                start (match-end 0)))
        (let ((fence (make-string length ?:)))
          (concat fence label "\n"
                  (if contents (concat (org-trim contents) "\n") "")
                  fence))))))

(defun org-zenn-latex-fragment (latex-fragment _contents info)
  "Transcode LATEX-FRAGMENT as Zenn math when enabled in INFO."
  (when (plist-get info :with-latex)
    (let ((value (org-element-property :value latex-fragment)))
      (cond
       ((or (string-prefix-p "\\[" value) (string-prefix-p "$$" value))
        (concat "\n\n$$\n" (string-trim (substring value 2 -2)) "\n$$\n\n"))
       ((string-prefix-p "\\(" value)
        (concat "$" (substring value 2 -2) "$"))
       (t value)))))

(defun org-zenn-latex-environment (latex-environment _contents info)
  "Transcode LATEX-ENVIRONMENT as a Zenn math block when enabled in INFO."
  (when (plist-get info :with-latex)
    (concat "$$\n"
            (string-trim (org-remove-indentation
                          (org-element-property :value latex-environment)))
            "\n$$")))

(defun org-zenn-subscript (subscript contents _info)
  "Transcode SUBSCRIPT with CONTENTS as literal text.
Zenn escapes HTML and has no Markdown syntax for subscripts."
  (format (if (org-element-property :use-brackets-p subscript) "_{%s}" "_%s")
          contents))

(defun org-zenn-superscript (superscript contents _info)
  "Transcode SUPERSCRIPT with CONTENTS as literal text.
Zenn escapes HTML and has no Markdown syntax for superscripts."
  (format (if (org-element-property :use-brackets-p superscript) "^{%s}" "^%s")
          contents))

(defun org-zenn-strike-through (_strike-through contents _info)
  "Transcode STRIKE-THROUGH from Org to Markdown (GFM).
CONTENTS is the text with strike-through markup.  INFO is a plist
holding contextual information."
  (format "~~%s~~" contents))

(defun org-zenn--fenced-code (body &optional info-string)
  "Wrap BODY in a Markdown code fence with optional INFO-STRING."
  (let* ((marker (if (string-search "`" (or info-string "")) ?~ ?`))
         (pattern (concat (char-to-string marker) "+"))
         (length 3)
         (start 0))
    (while (string-match pattern body start)
      (setq length (max length (1+ (- (match-end 0) (match-beginning 0))))
            start (match-end 0)))
    (let ((fence (make-string length marker)))
      (concat fence info-string "\n" body
              (unless (or (string-empty-p body) (string-suffix-p "\n" body)) "\n")
              fence))))

(defun org-zenn-src-block (src-block _contents info)
  "Transcode SRC-BLOCK as fenced Markdown code using INFO."
  (let* ((language (org-element-property :language src-block))
         (filename (org-export-read-attribute :attr_zenn src-block :filename)))
    (org-zenn--fenced-code
     (org-export-format-code-default src-block info)
     (if (and language filename (not (string-blank-p filename))
              (not (string-search ":" language)))
         (concat language ":" filename)
       language))))

(defun org-zenn-example-block (example-block _contents info)
  "Transcode EXAMPLE-BLOCK as a fenced literal example using INFO."
  (org-zenn--fenced-code (org-export-format-code-default example-block info)))

(defun org-zenn-fixed-width (fixed-width _contents _info)
  "Transcode FIXED-WIDTH text as a fenced literal example."
  (org-zenn--fenced-code (org-element-property :value fixed-width)))

(defun org-zenn--join-prose-lines (text)
  "Join soft breaks in TEXT without adding spaces within CJK text."
  (let ((start 0) parts)
    (while (string-match "[ \t]*\n[ \t]*" text start)
      (let ((before (match-beginning 0))
            (after (match-end 0)))
        (push (substring text start before) parts)
        ;; The line-breakable category covers Han, kana, and CJK
        ;; punctuation, but not scripts that use ordinary word spaces.
        (unless (and (> before 0) (< after (length text))
                     (aref (char-category-set (aref text (1- before))) ?|)
                     (aref (char-category-set (aref text after)) ?|))
          (push " " parts))
        (setq start after)))
    (push (substring text start) parts)
    (apply #'concat (nreverse parts))))

(defun org-zenn-plain-text (text info)
  "Transcode TEXT as Markdown using export options INFO."
  (org-md-plain-text
   (if (plist-get info :preserve-breaks)
       text
     (org-zenn--join-prose-lines text))
   info))

(defun org-zenn-paragraph (paragraph contents _info)
  "Transcode PARAGRAPH and preserve Markdown blocks in CONTENTS."
  (when contents
    (let ((text (string-trim contents))
          (first-object (car (org-element-contents paragraph))))
      (if (and (stringp first-object) (string-prefix-p "#" first-object))
          (concat "\\" text)
        text))))

(defun org-zenn-toc (depth info &optional scope)
  "Build a table of contents to DEPTH in SCOPE using INFO."
  (let* ((anchors (org-zenn--headline-anchors info))
         (headlines (seq-filter (lambda (headline) (gethash headline anchors))
                                (org-export-collect-headlines info depth scope)))
         (base-level (when headlines
                       (apply #'min (mapcar (lambda (headline)
                                              (org-export-get-relative-level headline info))
                                            headlines)))))
    (mapconcat
     (lambda (headline)
       (format "%s- [%s](#%s)"
               (make-string (* 2 (- (org-export-get-relative-level headline info)
                                    base-level))
                            ?\s)
               (concat
                (when (org-export-numbered-headline-p headline info)
                  (concat (mapconcat #'number-to-string
                                     (org-export-get-headline-number headline info) ".")
                          ". "))
                (org-export-data-with-backend
                 (org-export-get-alt-title headline info)
                 (org-export-toc-entry-backend 'zennmd) info))
               (gethash headline anchors)))
     headlines "\n")))

(defun org-zenn-keyword (keyword contents info)
  "Transcode KEYWORD with CONTENTS using export options INFO."
  (let ((value (org-element-property :value keyword))
        (case-fold-search t))
    (if (and (equal (org-element-property :key keyword) "TOC")
             (string-match "\\`headlines\\(?:[ \t]+\\([0-9]+\\)\\)?" value))
        (let ((depth (and (match-string 1 value)
                          (string-to-number (match-string 1 value))))
              (scope (cond
                      ((string-match ":target +\\(\".+?\"\\|\\S-+\\)" value)
                       (org-export-resolve-link (org-strip-quotes (match-string 1 value))
                                                info))
                      ((string-match-p "\\<local\\>" value) keyword))))
          (org-zenn-toc depth info scope))
      (org-md-keyword keyword contents info))))

(defun org-zenn-table-cell (_cell contents _info)
  "Transcode a Markdown table cell containing CONTENTS."
  (concat " " (replace-regexp-in-string "|" "\\|" (or contents "") nil t) " |"))

(defun org-zenn-table-row (_row contents _info)
  "Return Markdown row cell CONTENTS."
  contents)

(defun org-zenn-table (table _contents info)
  "Transcode TABLE as a Markdown table using INFO."
  (if (eq (org-element-property :type table) 'table.el)
      (org-export-with-backend 'md table nil info)
    (let ((columns (cdr (org-export-table-dimensions table info)))
          (rows (org-element-map table 'table-row
                  (lambda (row)
                    (when (eq 'standard (org-element-property :type row))
                      (concat "| " (org-trim (org-export-data row info)))))
                  info)))
      (when rows
        (string-join
         (cons (pop rows)
               (cons (concat "|" (apply #'concat (make-list columns " --- |")))
                     rows))
         "\n")))))

(defun org-zenn-footnote-reference (footnote-reference _contents info)
  "Transcode a FOOTNOTE-REFERENCE element from Org to Markdown.
CONTENTS is nil.  INFO is a plist holding contextual information."
  (format "[^%d]" (org-export-get-footnote-number footnote-reference info)))

(defun org-zenn-footnote-section (info)
  "Format the footnote section.
INFO is a plist used as a communication channel."
  (concat
   (mapconcat
    (lambda (definition)
      (pcase definition
        (`(,n ,_ ,def)
         (format "[^%d]: %s" n
                 (replace-regexp-in-string
                  "\n[^\n]"
                  (lambda (match) (concat "\n    " (substring match 1)))
                  (org-trim (org-export-data def info)) t t)))))
    (org-export-collect-footnote-definitions info)
    "\n")
   "\n"))

(defun org-zenn-inner-template (contents info)
  "Return body of document after converting it to Markdown syntax.
CONTENTS is the transcoded contents string.  INFO is a plist
holding export options."
  (concat
   ;; Table of contents.
   (when-let* ((depth (plist-get info :with-toc))
               (toc (org-string-nw-p (org-zenn-toc depth info))))
     (concat toc "\n\n"))

   ;; Document contents.
   contents

   ;; Footnotes section.
   (when (org-export-collect-footnote-definitions info)
     (concat
      "\n\n"
      (org-zenn-footnote-section info)))))

(defun org-zenn--frontmatter (info)
  "Return the YAML fields to export using INFO.
Custom fields override generated fields; the last value wins."
  (let* ((title (plist-get info :title))
         (topics (split-string (or (plist-get info :gfm-tags) "")))
         (custom (plist-get info :gfm-custom-front-matter))
         (entries (append
                   (when title
                     (list (cons "title"
                                 (org-zenn--yaml-string
                                  (org-export-data-with-backend
                                   title org-zenn--title-backend info)))))
                   (when topics
                     (list (cons "topics"
                                 (format "[%s]"
                                         (mapconcat #'org-zenn--yaml-string
                                                    topics ", ")))))
                   (and custom (org-zenn--parse-property-arguments custom))))
         fields)
    (dolist (entry entries)
      (setf (alist-get (car entry) fields nil nil #'equal) (cdr entry)))
    (mapconcat (lambda (entry) (format "%s: %s\n" (car entry) (cdr entry)))
               (nreverse fields) "")))

(defun org-zenn-template (contents info)
  "Add frontmatter and surrounding text to CONTENTS using INFO."
  (let ((preamble (org-string-nw-p (plist-get info :gfm-preamble)))
        (postamble (org-string-nw-p (plist-get info :gfm-postamble))))
    (concat "---\n" (org-zenn--frontmatter info) "---\n"
            (if preamble (concat preamble "\n") "\n")
            contents
            (when postamble (concat "\n\n" postamble "\n")))))


;;; frontend

;;;###autoload
(defun org-zenn-export-as-markdown (&optional async subtreep visible-only body-only)
  "Export current buffer to a Zenn Flavored Markdown buffer.

If narrowing is active in the current buffer, only export its
narrowed part.

If a region is active, export that region.

A non-nil optional argument ASYNC means the process should happen
asynchronously.  The resulting buffer should be accessible
through the `org-export-stack' interface.

When optional argument SUBTREEP is non-nil, export the sub-tree
at point, extracting information from the headline properties
first.

When optional argument VISIBLE-ONLY is non-nil, don't export
contents of hidden elements.

When BODY-ONLY is non-nil, omit the frontmatter and surrounding text.

Export is done in a buffer named \"*Org ZennMD Export*\", which will
be displayed when `org-export-show-temporary-export-buffer' is
non-nil."
  (interactive)
  (org-export-to-buffer 'zennmd "*Org ZennMD Export*"
    async subtreep visible-only body-only nil #'text-mode))

;;;###autoload
(defun org-zenn-convert-region-to-md ()
  "Assume `org-mode' syntax, and convert it to Zenn Flavored Markdown.
This can be used in any buffer.  For example, you can write an
itemized list in `org-mode' syntax in a Markdown buffer and use
this command to convert it."
  (interactive)
  (org-export-replace-region-by 'zennmd))

;;;###autoload
(defun org-zenn-export-to-markdown (&optional async subtreep visible-only body-only)
  "Export current buffer to a Zenn Flavored Markdown file.

If narrowing is active in the current buffer, only export its
narrowed part.

If a region is active, export that region.

A non-nil optional argument ASYNC means the process should happen
asynchronously.  The resulting file should be accessible through
the `org-export-stack' interface.

When optional argument SUBTREEP is non-nil, export the sub-tree
at point, extracting information from the headline properties
first.

When optional argument VISIBLE-ONLY is non-nil, don't export
contents of hidden elements.

When BODY-ONLY is non-nil, omit the frontmatter and surrounding text.

Return output file's name."
  (interactive)
  (let ((outfile (org-export-output-file-name ".md" subtreep)))
    (org-export-to-file 'zennmd outfile async subtreep visible-only body-only)))

;;;###autoload
(defun org-zenn-publish-to-markdown (plist filename pub-dir)
  "Publish an org file to Markdown.
FILENAME is the filename of the Org file to be published.  PLIST
is the property list for the given project.  PUB-DIR is the
publishing directory.
Return output file name."
  (org-publish-org-to 'zennmd filename ".md" plist pub-dir))

(provide 'ox-zenn)

;;; ox-zenn.el ends here
