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
    (link . org-zenn-link)
    (keyword . org-zenn-keyword)
    (quote-block . org-zenn-quote-block)
    (latex-fragment . org-zenn-latex-fragment)
    (footnote-reference . org-zenn-footnote-reference)
    (table-cell . org-zenn-table-cell)
    (table-row . org-zenn-table-row)
    (table . org-zenn-table)
    (inner-template . org-zenn-inner-template)
    (template . org-zenn-template))
  :options-alist
  ;; KEY KEYWORD OPTION DEFAULT BEHAVIOR
  '((:last-modified "LAST_MODIFIED" nil (format-time-string "<%Y-%m-%d %a>"))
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
  "Date format for `org-zenn--create-date-string'."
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
  "Non-nil means adding `last_modefied' property in frontmatter."
  :group 'org-zenn
  :type 'boolean)


;;; functions

(defun org-zenn--parse-property-arguments (str)
  "Return keys and literal YAML values from STR of the form :KEY VALUE."
  (with-temp-buffer
    (let ((table (make-syntax-table)))
      (modify-syntax-entry ?\; "." table)
      (set-syntax-table table))
    (insert str)
    (goto-char (point-min))
    (let (entries key value-start)
      (while (re-search-forward "\\(?:^\\|[ \t]+\\):\\([^ \t]+\\)" nil t)
        (let ((boundary (match-beginning 0))
              (field (match-string 1)))
          (when (save-excursion
                  (save-match-data
                    (let ((state (syntax-ppss boundary)))
                      (and (zerop (car state)) (not (nth 8 state))))))
            (when key
              (push (cons key (or (org-string-nw-p
                                   (string-trim (buffer-substring value-start boundary)))
                                  "nil"))
                    entries))
            (setq key field
                  value-start (point)))))
      (when key
        (push (cons key (or (org-string-nw-p
                             (string-trim (buffer-substring value-start (point-max))))
                            "nil"))
              entries))
      (nreverse entries))))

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
                   level heading nil tags)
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
               '(bold italic strike-through underline subscript superscript))))
  "Backend for plain text titles and Markdown heading anchor text.")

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
                     (suffix 0))
                (while (gethash slug used)
                  (setq slug (format "%s-%d" base (cl-incf suffix))))
                (puthash slug t used)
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
          (concat fence label "\n" (org-trim contents) "\n" fence))))))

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

(defun org-zenn-strike-through (_strike-through contents _info)
  "Transcode STRIKE-THROUGH from Org to Markdown (GFM).
CONTENTS is the text with strike-through markup.  INFO is a plist
holding contextual information."
  (format "~~%s~~" contents))

(defun org-zenn-src-block (src-block _contents info)
  "Transcode SRC-BLOCK as fenced Markdown code using INFO."
  (let ((language (org-element-property :language src-block))
        (body (org-export-format-code-default src-block info))
        (length 3)
        (start 0))
    (while (string-match "`+" body start)
      (setq length (max length (1+ (- (match-end 0) (match-beginning 0))))
            start (match-end 0)))
    (let ((fence (make-string length ?`)))
      (concat fence language "\n" body
              (unless (or (string-empty-p body) (string-suffix-p "\n" body)) "\n")
              fence))))

(defun org-zenn-plain-text (text info)
  "Transcode TEXT as Markdown using export options INFO."
  (org-md-plain-text
   (if (plist-get info :preserve-breaks)
       text
     (replace-regexp-in-string "[ \t]*\n[ \t]*" " " text))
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
                 (org-export-toc-entry-backend 'md) info))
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
  "Transcode a FOOTNOTE-REFERENCE element from Org to HTML.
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

(defun org-zenn-template (contents info)
  "Add frontmatter in Zenn Flavoured Markdown format.
CONTENTS is the Markdown body.  INFO holds the export options."
  (cl-flet ((strgen (key fmt &optional fn)
                    (let ((val (plist-get info key)))
                      (when (and val
                                 (if (stringp val)
                                     (not (string-empty-p val))
                                   t))
                        (format fmt (funcall (or fn #'identity) (plist-get info key)))))))
    (concat
     "---\n"
     ;; Zenn article properties are emitted below.
     ;; (strgen :gfm-layout "layout: %s\n")
     ;; (strgen :author "author: %s\n"
     ;;         (lambda (elm)
     ;;           (if (= 1 (length elm))
     ;;               (car elm)
     ;;             (format "[%s]" (string-join elm ", ")))))
     (strgen :title "title: %s\n"
             (lambda (title)
               (json-serialize
                (org-export-data-with-backend title org-zenn--plain-text-backend info))))
     ;; (strgen :description "description: \"%s\"\n")
     ;; (strgen :gfm-category "category: %s\n")
     (strgen :gfm-tags "topics: [%s]\n"
             (lambda (tags)
               (mapconcat #'json-serialize (split-string tags) ", ")))
     ;; (strgen :keywords "keywords: [%s]\n"
     ;;         (lambda (elm) (string-join (split-string elm " " 'omit) ", ")))
     ;; (strgen :date "date: %s\n"
     ;;         (lambda (elm)
     ;;           (let ((val (if (listp elm) (car elm) elm)))
     ;;             (if (eq 'timestamp (car-safe val))
     ;;                 (org-timestamp-format val org-zenn-date-format)
     ;;               (format-time-string org-zenn-date-format val)))))
     ;; (when (plist-get info :with-last-modified)
     ;;   (strgen :last-modified "last_modified: %s\n"
     ;;           (lambda (elm)
     ;;             (let ((val (if (listp elm) (car elm) elm)))
     ;;               (if (eq 'timestamp (car-safe val))
     ;;                   (org-timestamp-format val org-zenn-date-format)
     ;;                 (format-time-string org-zenn-date-format (date-to-time val)))))))
     (strgen :gfm-custom-front-matter
             "%s\n"
             (lambda (elm)
               (mapconcat
                (lambda (elm)
                  (format "%s: %s" (car elm) (cdr elm)))
                (org-zenn--parse-property-arguments elm)
                "\n")))
     "---\n"
     (or (strgen :gfm-preamble "%s\n") "\n")
     contents
     (strgen :gfm-postamble "\n\n%s\n"))))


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
