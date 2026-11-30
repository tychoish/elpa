;;; orgx-maintenance.el --- Read-only Org structural lint -*- lexical-binding: t; -*-

;;; Commentary:
;; Deterministic, bounded structural findings from the native Org AST.

;;; Code:

(require 'orgx)
(require 'map)
(require 'seq)

(defun orgx-lint-file (file &optional limit)
  "Return read-only structural findings for FILE, bounded by LIMIT (default 100).
Inspect the visiting buffer, including unsaved text.  External link targets
are reported as unverified; they are never opened."
  (setq limit (or limit 100)
        file (expand-file-name file))
  (unless (and (integerp limit) (<= 1 limit 500))
    (user-error "Limit must be between 1 and 500"))
  (with-current-buffer (orgx--entry-visit file)
    (org-with-wide-buffer
     (when (> (buffer-size) (* 5 1024 1024))
       (user-error "Lint scope exceeds 5 MiB"))
     (let* ((tree (org-element-parse-buffer))
            (headings (org-element-map tree 'headline #'identity))
            (ids (make-hash-table :test #'equal))
            (custom-ids (make-hash-table :test #'equal))
            findings)
       (cl-labels
           ((emit (element rule severity evidence)
              (let* ((position (org-element-property :begin element))
                     (heading (if (eq (org-element-type element) 'headline)
                                  element
                                (org-element-lineage element '(headline) t))))
                (push (list :file file :line (line-number-at-pos position)
                            :identity (when heading
                                        (or (org-element-property :ID heading)
                                            (org-element-property :CUSTOM_ID heading)))
                            :heading_path
                            (when heading
                              (save-excursion
                                (goto-char (org-element-property :begin heading))
                                (vconcat (org-get-outline-path t t))))
                            :rule rule :severity severity
                            :evidence (truncate-string-to-width evidence 240))
                      findings))))
         (dolist (heading headings)
           (dolist (entry (list (cons :ID ids) (cons :CUSTOM_ID custom-ids)))
             (when-let* ((value (org-element-property (car entry) heading)))
               (push heading (map-elt (cdr entry) value)))))
         (dolist (heading headings)
           (dolist (entry (list (cons :ID ids) (cons :CUSTOM_ID custom-ids)))
             (when-let* ((value (org-element-property (car entry) heading))
                         (matches (map-elt (cdr entry) value))
                         (duplicate (cdr matches)))
               (emit heading "duplicate-id" "error"
                     (format "%s %s occurs %d times" (car entry) value
                             (length matches)))))
           (let ((line (save-excursion
                         (goto-char (org-element-property :begin heading))
                         (buffer-substring-no-properties (line-beginning-position)
                                                         (line-end-position)))))
             (when (>= (string-width line) 80)
               (emit heading "heading-width" "warning" line))))
         (org-element-map tree 'keyword
           (lambda (keyword)
             (when (member (org-element-property :key keyword)
                           '("TODO" "SEQ_TODO" "TYP_TODO"))
               (emit keyword "file-todo-declaration" "error"
                     (org-element-property :key keyword)))))
         (org-element-map tree 'statistics-cookie
           (lambda (cookie)
             (let ((heading (org-element-lineage cookie '(headline))))
               (when (and heading
                          (save-excursion
                            (goto-char (org-element-property :begin heading))
                            (< (org-element-property :begin cookie) (line-end-position)))
                          (not (string-prefix-p
                                (org-element-property :value cookie)
                                (org-element-property :raw-value heading))))
                 (emit cookie "statistics-cookie-placement" "warning"
                       "Place the statistics cookie before the heading title")))))
         (org-element-map tree 'link
           (lambda (link)
             (let ((type (org-element-property :type link))
                   (path (org-element-property :path link)))
               (cond
                ((equal type "custom-id")
                 (unless (map-elt custom-ids path)
                   (emit link "missing-local-target" "error" path)))
                ((equal type "fuzzy")
                 (if (or (string-prefix-p "/" path) (string-prefix-p "(" path))
                     (emit link "unverified-target" "info" path)
                   (unless (or (and (string-prefix-p "*" path)
                                    ;; Org < 9.7 matches headline searches
                                    ;; case-sensitively; match them here.
                                    (let ((words (split-string (substring path 1))))
                                      (org-element-map tree 'headline
                                        (lambda (headline)
                                          (equal (mapcar #'downcase words)
                                                 (mapcar #'downcase
                                                         (split-string
                                                          (org-element-property
                                                           :raw-value headline)))))
                                        nil t)))
                               (save-excursion
                             (save-match-data
                               (let ((case-fold-search t)
                                     (org-link-search-must-match-exact-headline nil)
                                     (org-execute-file-search-functions nil))
                                 (condition-case nil
                                     (org-link-search path
                                                      (+ 2 (org-element-property :begin link)) t)
                                   (error nil))))))
                     (emit link "missing-local-target" "error" path))))
                ((and (member type '("id" "file" "denote"))
                      (not (and (equal type "id") (map-elt ids path))))
                 (emit link "unverified-target" "info" (concat type ":" path)))))))
         (setq findings (sort (nreverse findings)
                                     (lambda (left right)
                                       (< (plist-get left :line)
                                          (plist-get right :line)))))
         (list :file file :findings (vconcat (seq-take findings limit))
               :total (length findings)
               :truncated (if (> (length findings) limit) t :json-false)))))))

(provide 'orgx-maintenance)
;;; orgx-maintenance.el ends here
