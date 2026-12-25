;;; mcpkit.el --- Model Context Protocol (MCP) service framework -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (web-server "0.1.2") (compat "30.0.0.0") (gen "0.1.0") (logx "0.1.0"))
;; Keywords: comm, tools, mcp, rpc
;; URL: https://github.com/tychoish/mcpkit.el

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;; mcpkit.el is a registration-based framework for defining Model Context
;; Protocol (MCP) services and tools in Emacs and exposing them over HTTP
;; JSON-RPC 2.0 via web-server.el.

;;; Code:

(require 'compat nil t)

(require 'cl-lib)
(require 'subr-x)
(require 'map)
(require 'seq)
(require 'logx)
(require 'web-server)
(require 'mcpkit-tasks)

(defvar mcpkit--active-services)

(declare-function mcpkit-search-make-search-tool "mcpkit-search" (&optional active-services))
(declare-function mcpkit-search-make-invoke-tool "mcpkit-search")
(declare-function mcpkit-search-make-discover-services-tool "mcpkit-search")

;;; Default Encoders and Decoders

(defun mcpkit--content-plist-p (value)
  "Return non-nil when VALUE is a nonempty JSON object plist."
  (and (proper-list-p value)
       (keywordp (car value))
       (zerop (% (length value) 2))))

(defun mcpkit--content-block-p (item)
  "Return non-nil when ITEM has an MCP content type and required fields."
  (when (mcpkit--content-plist-p item)
    (pcase (plist-get item :type)
      ("text" (stringp (plist-get item :text)))
      ((or "image" "audio")
       (and (stringp (plist-get item :data))
            (stringp (plist-get item :mimeType))))
      ("resource_link"
       (and (stringp (plist-get item :uri))
            (stringp (plist-get item :name))))
      ("resource"
       (let ((resource (plist-get item :resource)))
         (and (mcpkit--content-plist-p resource)
              (stringp (plist-get resource :uri))
              (or (stringp (plist-get resource :text))
                  (stringp (plist-get resource :blob)))))))))

(defun mcpkit--default-encode (result)
  "Encode RESULT into an MCP content array."
  (cond
   ((mcpkit--content-block-p result)
    (list result))
   ((and (proper-list-p result)
         (seq-every-p #'mcpkit--content-block-p result))
    result)
   ((stringp result)
    (list (list :type "text" :text result)))
   (t
    (list (list :type "text" :text (format "%S" result))))))

;;; Core Structs

(cl-defstruct (mcpkit-tool
               (:constructor make-mcpkit-tool)
               (:conc-name mcpkit-tool-))
  "Structure representing a tool registered on an MCP service."
  (name "" :type string :documentation "Tool name string.")
  (description "" :type string :documentation "Human-readable description of the tool.")
  (input-schema nil :type list :documentation "Plist JSON Schema literal for input arguments.")
  (handler nil :documentation "Tool handler function (lambda (args done) ...).")
  (decode #'identity :type function :documentation "Function to decode raw arguments plist before calling handler.")
  (encode #'mcpkit--default-encode :type function :documentation "Function to encode handler return value into content array.")
  (service nil :type (or null symbol) :documentation "Symbol naming the owning service.")
  (source-file nil :type (or null string) :documentation "Path to defining source file.")
  (source-line nil :type (or null integer) :documentation "Line number where tool was defined.")
  (log-name nil :type (or null function)
            :documentation "Optional (lambda (args active-services)).
Returns the name to log for a call, or nil.  Wrapper tools use it to be
logged as the tool they invoke.")
  (task-support nil :type (or null symbol function)
                :documentation "Task policy: nil/forbidden, optional, or fn.")
  (async nil :type boolean
         :documentation "Non-nil when handler calls DONE asynchronously.")
  (blocking nil :type boolean
            :documentation "Non-nil when tool opts into synchronous blocking."))

(cl-defstruct (mcpkit-prompt
               (:constructor make-mcpkit-prompt)
               (:conc-name mcpkit-prompt-))
  "Structure representing an MCP prompt template registered on a service."
  (name "" :type string :documentation "Prompt name string.")
  (title nil :type (or null string) :documentation "Optional human-readable title.")
  (description "" :type string :documentation "Human-readable description of the prompt.")
  (arguments nil :type list :documentation "List of argument spec plists (:name :description :required).")
  (handler nil :documentation "Prompt handler function (lambda (args) ...) or async (lambda (args done) ...).")
  (async nil :type boolean :documentation "Non-nil when handler takes (ARGS DONE) callback.")
  (service nil :type (or null symbol) :documentation "Symbol naming the owning service.")
  (source-file nil :type (or null string) :documentation "Path to defining source file.")
  (source-line nil :type (or null integer) :documentation "Line number where prompt was defined."))

(cl-defstruct (mcpkit-resource
               (:constructor make-mcpkit-resource)
               (:conc-name mcpkit-resource-))
  "Structure representing an MCP resource registered on a service."
  (uri "" :type string :documentation "Resource URI string.")
  (name "" :type string :documentation "Resource name string.")
  (title nil :type (or null string) :documentation "Optional display title.")
  (description "" :type string :documentation "Human-readable description.")
  (mime-type "text/plain" :type string :documentation "MIME type string.")
  (handler nil :documentation "Handler (lambda (uri) ...) returning string or content plist.")
  (service nil :type (or null symbol) :documentation "Symbol naming the owning service."))

(cl-defstruct (mcpkit-resource-template
               (:constructor make-mcpkit-resource-template)
               (:conc-name mcpkit-resource-template-))
  "Structure representing an MCP URI template registered on a service."
  (uri-template "" :type string :documentation "RFC 6570 URI template string.")
  (name "" :type string :documentation "Template name string.")
  (title nil :type (or null string) :documentation "Optional display title.")
  (description "" :type string :documentation "Human-readable description.")
  (mime-type "text/plain" :type string :documentation "Default MIME type string.")
  (match-fn nil :documentation "Predicate (lambda (uri) ...) returning non-nil when URI matches.")
  (handler nil :documentation "Handler (lambda (uri) ...) returning content plist or nil.")
  (service nil :type (or null symbol) :documentation "Symbol naming the owning service."))

(cl-defstruct (mcpkit-service
               (:constructor make-mcpkit-service--raw)
               (:conc-name mcpkit-service-))
  "Structure representing an MCP service definition."
  (name nil :type symbol :documentation "Symbol naming the service.")
  (port 8765 :type integer :documentation "TCP port to listen on.")
  (description "" :type string :documentation "Description of the service.")
  (enabled-predicate nil :documentation "Optional predicate for automatic service startup.")
  (tools (make-hash-table :test #'equal) :documentation "Hash table mapping tool name strings to `mcpkit-tool' structs.")
  (prompts (make-hash-table :test #'equal) :documentation "Hash table mapping prompt name strings to `mcpkit-prompt' structs.")
  (resources (make-hash-table :test #'equal) :documentation "Hash table mapping URI strings to `mcpkit-resource' structs.")
  (resource-templates (make-hash-table :test #'equal) :documentation "Hash table mapping template URI strings to `mcpkit-resource-template' structs.")
  (server nil :documentation "Live `ws-server' struct instance, or nil when inactive.")
  (log-buffer-name nil :type (or null string) :documentation "Name of the log buffer for this service."))

;;; Registry

(defvar mcpkit-registry nil
  "Alist mapping service name symbols to `mcpkit-service' instances.")

;;;###autoload
(defun mcpkit-register-service (service &optional name)
  "Register SERVICE in `mcpkit-registry' under NAME.
NAME defaults to the service's name symbol."
  (let ((key (or name (mcpkit-service-name service))))
    (setf (map-elt mcpkit-registry key) service)))

;;;###autoload
(defun mcpkit-set-service-enabled-predicate (service predicate)
  "Set SERVICE's automatic startup PREDICATE and return SERVICE."
  (setf (mcpkit-service-enabled-predicate service) predicate)
  service)

;;;###autoload
(cl-defun mcpkit-define-service (name &key (port 8765) (description "") enabled-predicate)
  "Define service NAME and register it in `mcpkit-registry'.
ENABLED-PREDICATE, if non-nil, controls whether automatic startup includes it."
  (let ((service (make-mcpkit-service--raw
                  :name name
                  :port port
                  :description description
                  :enabled-predicate enabled-predicate
                  :log-buffer-name (format " *mcpkit-%s*" name))))
    (mcpkit-register-service service name)
    service))

;;;###autoload
(defun mcpkit-get-service (name-or-service)
  "Retrieve registered service by NAME (symbol or string).
Alternatively returns NAME-OR-SERVICE if already a SERVICE instance."
  (cond
   ((mcpkit-service-p name-or-service) name-or-service)
   ((symbolp name-or-service) (map-elt mcpkit-registry name-or-service))
   ((stringp name-or-service) (map-elt mcpkit-registry (intern name-or-service)))))

;;;###autoload
(defun mcpkit-remove-service (name-or-service)
  "Remove service by NAME or instance from `mcpkit-registry'."
  (when-let* ((svc (mcpkit-get-service name-or-service)))
    (setq mcpkit-registry (map-delete mcpkit-registry (mcpkit-service-name svc)))))

;;;###autoload
(defun mcpkit-registered-services ()
  "Return a list of registered MCP service name symbols."
  (mapcar #'car (and (boundp 'mcpkit-registry) mcpkit-registry)))

(defalias 'mcpkit--registered-services #'mcpkit-registered-services)

;;; Tool Registration

(defcustom mcpkit-blocking-policy 'allow
  "Policy for tools registered without `:async t' or `:blocking t'.
- `allow': Register silently.
- `warn': Log a warning via `logx-warn'.
- `error': Signal `user-error' unless `:async t' or `:blocking t'."
  :type '(choice (const :tag "Allow silently" allow)
                 (const :tag "Warn via logx" warn)
                 (const :tag "Signal user-error" error))
  :group 'mcpkit)

(defconst mcpkit--tool-registration-keywords
  '(:description :input-schema :decode :encode :async :blocking
                 :aliases :task-support)
  "Valid leading keyword arguments accepted by `mcpkit-register-tool'.")

(defun mcpkit-tool-execution-mode (tool)
  "Return TOOL's declared execution mode: `async', `blocking', or `default'."
  (cond
   ((mcpkit-tool-async tool) 'async)
   ((mcpkit-tool-blocking tool) 'blocking)
   (t 'default)))

(defun mcpkit-blocking-tools (&optional active-services)
  "Return names of tools in ACTIVE-SERVICES opting into `:blocking t'."
  (seq-map #'mcpkit-tool-name
           (seq-filter #'mcpkit-tool-blocking
                       (mcpkit--normalize-tools
                        (or active-services mcpkit--active-services)))))

(cl-defun mcpkit--register-tool (service-or-name tool-name-sym description input-schema decode encode async handler-fn
                                                  &key source-file source-line aliases task-support blocking)
  "Register tool TOOL-NAME-SYM on SERVICE-OR-NAME with HANDLER-FN.
ASYNC non-nil records an asynchronous handler.  BLOCKING non-nil marks
an explicit opt-in to synchronous blocking execution.
ALIASES is an optional list of old tool names to redirect to this tool.
TASK-SUPPORT controls task augmentation (nil, \\='forbidden, \\='optional,
or a predicate function)."
  (unless (or (memq task-support '(nil forbidden optional))
              (functionp task-support))
    (user-error "Invalid :task-support %S" task-support))
  (when (and async blocking)
    (user-error "Tool `%s' cannot set both :async and :blocking" tool-name-sym))
  (let ((service (mcpkit-get-service service-or-name)))
    (unless service
      (user-error "Service `%s' not found" service-or-name))
    (let* ((name-str (cond
                      ((symbolp tool-name-sym) (symbol-name tool-name-sym))
                      ((stringp tool-name-sym) tool-name-sym)
                      ((and (listp tool-name-sym) (eq (car tool-name-sym) 'quote))
                       (symbol-name (cadr tool-name-sym)))
                      (t (format "%s" tool-name-sym))))
           (svc-sym (mcpkit-service-name service))
           (canonical (if svc-sym
                          (format "%s__%s" svc-sym name-str)
                        name-str))
           (tool (make-mcpkit-tool
                  :name name-str
                  :description (or description "")
                  :input-schema (or input-schema '(:type "object" :properties () :required []))
                  :decode (or decode #'identity)
                  :encode (or encode #'mcpkit--default-encode)
                  :handler handler-fn
                  :service svc-sym
                  :source-file source-file
                  :source-line source-line
                  :task-support task-support
                  :async (not (null async))
                  :blocking (not (null blocking)))))
      (when (and (not async) (not blocking))
        (pcase mcpkit-blocking-policy
          ('error
           (user-error "Tool `%s' must declare :async t or :blocking t" canonical))
          ('warn
           (logx-warn :cat 'mcpkit
                      :msg (format "Tool `%s' declares neither :async t nor :blocking t"
                                   canonical)))))
      (setf (map-elt (mcpkit-service-tools service) name-str) tool)
      (dolist (alias aliases)
        (mcpkit-register-tool-alias
         (if (symbolp alias) (symbol-name alias) alias)
         canonical))
      tool)))

;;;###autoload
(cl-defmacro mcpkit-register-tool (name service-or-name &rest rest &key description input-schema decode encode async blocking aliases task-support &allow-other-keys)
  "Register a tool NAME on SERVICE-OR-NAME with BODY.
DESCRIPTION is a human-readable docstring.
INPUT-SCHEMA is a JSON schema plist.
DECODE is a function to decode arguments.
ENCODE is a function to encode results.
ASYNC if non-nil means BODY handles calling DONE asynchronously.
BLOCKING if non-nil explicitly opts into synchronous blocking execution.
ALIASES is an optional list of legacy tool names redirected here via
`mcpkit-register-tool-alias'.
TASK-SUPPORT controls task augmentation (nil, \\='forbidden, \\='optional,
or a predicate of decoded ARGS).
BODY is the tool implementation, with ARGS (and DONE if ASYNC) bound."
  (declare (indent 2) (doc-string 3))
  (let* ((tool-sym (if (and (listp name) (eq (car name) 'quote))
                       (cadr name)
                     name))
         (src-file (or (macroexp-file-name)
                       (and (boundp 'byte-compile-current-file)
                            byte-compile-current-file)
                       load-file-name
                       (and (boundp 'buffer-file-name) buffer-file-name)))
         (src-line (when (fboundp 'line-number-at-pos)
                     (ignore-errors (line-number-at-pos))))
         (body rest))
    (while (and body (keywordp (car body)))
      (unless (memq (car body) mcpkit--tool-registration-keywords)
        (error "Unknown keyword %S in `mcpkit-register-tool' for `%s'"
               (car body) tool-sym))
      (setq body (cddr body)))
    (when (and (stringp (car body)) (cdr body) (not description))
      (setq description (car body)
            body (cdr body)))
    (let ((handler
           (if async
               `(lambda (args done)
                  (condition-case err
                      (progn ,@body)
                    (error (funcall done (error-message-string err) nil))))
             `(lambda (args done)
                (condition-case err
                    (let ((res (progn ,@body)))
                      (funcall done nil res))
                  (error (funcall done (error-message-string err) nil)))))))
      `(mcpkit--register-tool
        ,service-or-name
        ',tool-sym
        ,description
        ,input-schema
        ,decode
        ,encode
        ,async
        ,handler
        :source-file ,src-file
        :source-line ,src-line
        :aliases ,aliases
        :task-support ,task-support
        :blocking ,blocking))))

;;; JSON-RPC 2.0 Codec & Error Constants

(defconst mcpkit-error-parse-error -32700
  "Invalid JSON was received by the server.")

(defconst mcpkit-error-invalid-request -32600
  "The JSON sent is not a valid Request object.")

(defconst mcpkit-error-method-not-found -32601
  "The method does not exist / is not available.")

(defconst mcpkit-error-invalid-params -32602
  "Invalid method parameter(s).")

(defconst mcpkit-error-internal-error -32603
  "Internal JSON-RPC error.")

(defconst mcpkit-error-resource-not-found -32002
  "Requested MCP resource URI was not found.")

;;; Prompt, Resource, and Skill Registration

(defun mcpkit--ensure-service (service-name-or-instance)
  "Resolve SERVICE-NAME-OR-INSTANCE to a registered `mcpkit-service'."
  (or (mcpkit-get-service service-name-or-instance)
      (error "MCP service not found: %S" service-name-or-instance)))

;;;###autoload
(cl-defun mcpkit-register-prompt (name service &key title (description "")
                                       arguments handler async)
  "Register an MCP prompt NAME on SERVICE.
HANDLER receives ARGS plist (or ARGS and DONE callback when ASYNC is non-nil)
and returns either a string (wrapped into one user text message) or a plist
with `:messages' and optional `:description'."
  (let* ((svc (mcpkit--ensure-service service))
         (pname (if (symbolp name) (symbol-name name) name))
         (prompt (make-mcpkit-prompt
                  :name pname
                  :title title
                  :description description
                  :arguments arguments
                  :handler handler
                  :async (not (null async))
                  :service (mcpkit-service-name svc))))
    (setf (map-elt (mcpkit-service-prompts svc) pname) prompt)
    prompt))

;;;###autoload
(cl-defun mcpkit-register-resource (uri service &key name title (description "")
                                        (mime-type "text/plain") handler)
  "Register an MCP resource at URI on SERVICE."
  (let* ((svc (mcpkit--ensure-service service))
         (res (make-mcpkit-resource
               :uri uri
               :name (or name uri)
               :title title
               :description description
               :mime-type mime-type
               :handler handler
               :service (mcpkit-service-name svc))))
    (setf (map-elt (mcpkit-service-resources svc) uri) res)
    res))

;;;###autoload
(cl-defun mcpkit-register-resource-template (uri-template service &key name title
                                                          (description "")
                                                          (mime-type "text/plain")
                                                          match-fn handler)
  "Register an MCP resource URI-TEMPLATE on SERVICE."
  (let* ((svc (mcpkit--ensure-service service))
         (tpl (make-mcpkit-resource-template
               :uri-template uri-template
               :name (or name uri-template)
               :title title
               :description description
               :mime-type mime-type
               :match-fn match-fn
               :handler handler
               :service (mcpkit-service-name svc))))
    (setf (map-elt (mcpkit-service-resource-templates svc) uri-template) tpl)
    tpl))

(defun mcpkit--parse-skill-frontmatter (file)
  "Extract (:name STR :description STR) from YAML frontmatter of FILE."
  (with-temp-buffer
    (insert-file-contents file nil 0 4096)
    (goto-char (point-min))
    (let (name desc)
      (when (looking-at "^---[ \t]*\n")
        (forward-line 1)
        (let ((end (save-excursion
                     (if (re-search-forward "^---[ \t]*$" nil t)
                         (match-beginning 0)
                       (point-max)))))
          (while (< (point) end)
            (cond
             ((looking-at "^name:[ \t]*\\(.+\\)$")
              (setq name (string-trim (match-string 1))))
             ((looking-at "^description:[ \t]*\\(.*\\)$")
              (let ((val (string-trim (match-string 1))))
                (if (member val '("|" ">" "|-" ">-"))
                    (let (lines)
                      (forward-line 1)
                      (while (and (< (point) end) (looking-at "^[ \t]+\\(.+\\)$"))
                        (push (string-trim (match-string 1)) lines)
                        (forward-line 1))
                      (setq desc (string-join (nreverse lines) " "))
                      (forward-line -1))
                  (setq desc val)))))
            (forward-line 1))))
      (list :name name :description (or desc "")))))

(defun mcpkit--safe-skill-file-path (skill-dir rel-path)
  "Resolve REL-PATH under SKILL-DIR, returning canonical path or nil if unsafe.
Rejects empty paths, absolute paths, `..' segments, null bytes, and symlinks
that resolve outside SKILL-DIR."
  (when (and (stringp rel-path)
             (not (string-empty-p rel-path))
             (not (string-prefix-p "/" rel-path))
             (not (string-match-p "\0" rel-path))
             (not (string-match-p "\\(?:^\\|/\\)\\.\\.$\\|\\(?:^\\|/\\)\\.\\./" rel-path)))
    (let* ((root (file-name-as-directory (file-truename skill-dir)))
           (candidate (expand-file-name rel-path root)))
      (when (and (file-exists-p candidate)
                 (not (file-directory-p candidate)))
        (let ((real (file-truename candidate)))
          (when (string-prefix-p root real)
            real))))))

(defun mcpkit--mime-type-for-path (path)
  "Guess a reasonable MIME type for skill file PATH."
  (pcase (downcase (or (file-name-extension path) ""))
    ("md" "text/markdown")
    ("org" "text/org")
    ("json" "application/json")
    ("el" "text/x-elisp")
    ((or "sh" "bash") "text/x-shellscript")
    (_ "text/plain")))

;;;###autoload
(cl-defun mcpkit-register-skill-directory (directory service &key (prefix "skill://"))
  "Scan DIRECTORY for skill subdirectories containing SKILL.md and register them.
Each valid skill is registered on SERVICE as a resource at
`<PREFIX><name>/SKILL.md', and a resource template `<PREFIX>{name}/{path}' is
registered to serve companion files strictly inside each skill root."
  (let* ((svc (mcpkit--ensure-service service))
         (base (file-name-as-directory (expand-file-name directory)))
         (skill-map (make-hash-table :test #'equal))
         (registered nil))
    (when (file-directory-p base)
      (dolist (entry (directory-files base t "\\`[^.]"))
        (let ((skill-md (expand-file-name "SKILL.md" entry)))
          (when (and (file-directory-p entry) (file-regular-p skill-md))
            (let* ((meta (mcpkit--parse-skill-frontmatter skill-md))
                   (sname (or (plist-get meta :name) (file-name-nondirectory entry)))
                   (sdesc (plist-get meta :description))
                   (uri (format "%s%s/SKILL.md" prefix sname))
                   (dir-true (file-truename entry)))
              (setf (map-elt skill-map sname) dir-true)
              (mcpkit-register-resource
               uri svc
               :name sname
               :title (format "Skill: %s" sname)
               :description sdesc
               :mime-type "text/markdown"
               :handler (let ((f (file-truename skill-md)))
                          (lambda (_u)
                            (with-temp-buffer
                              (insert-file-contents f)
                              (buffer-string)))))
              (push sname registered))))))
    (mcpkit-register-resource-template
     (format "%s{name}/{path}" prefix)
     svc
     :name "skills"
     :title "Agent Skills"
     :description "Read SKILL.md or companion files from registered agent skills."
     :mime-type "text/markdown"
     :match-fn (lambda (uri) (string-prefix-p prefix uri))
     :handler (lambda (uri)
                (let* ((rest (substring uri (length prefix)))
                       (slash (string-search "/" rest)))
                  (if (not slash)
                      (list :error mcpkit-error-invalid-params
                            :message (format "Invalid skill URI: %s" uri))
                    (let* ((sname (substring rest 0 slash))
                           (rel (substring rest (1+ slash)))
                           (sdir (map-elt skill-map sname)))
                      (cond
                       ((null sdir)
                        (list :error mcpkit-error-resource-not-found
                              :message (format "Unknown skill: %s" sname)))
                       ((or (string-prefix-p "/" rel)
                            (string-match-p "\\(?:^\\|/\\)\\.\\.$\\|\\(?:^\\|/\\)\\.\\./" rel))
                        (list :error mcpkit-error-invalid-params
                              :message (format "Unsafe skill path: %s" rel)))
                       (t
                        (if-let* ((real (mcpkit--safe-skill-file-path sdir rel)))
                            (list :uri uri
                                  :mimeType (mcpkit--mime-type-for-path real)
                                  :text (with-temp-buffer
                                          (insert-file-contents real)
                                          (buffer-string)))
                          (list :error mcpkit-error-resource-not-found
                                :message (format "Skill resource not found: %s" uri))))))))))
    (nreverse registered)))

(defun mcpkit--parse-request (json-string)
  "Parse raw JSON-RPC request JSON-STRING into a plist."
  (json-parse-string json-string :object-type 'plist :false-object nil))

(defun mcpkit--make-error-response (id code message &optional data)
  "Construct a JSON-RPC 2.0 error response plist for ID, CODE, MESSAGE, and DATA."
  (let ((err (if data
                 (list :code code :message message :data data)
               (list :code code :message message))))
    (list :jsonrpc "2.0" :id id :error err)))

(defun mcpkit--make-success-response (id result-plist)
  "Construct a JSON-RPC 2.0 success response plist for ID and RESULT-PLIST."
  (list :jsonrpc "2.0" :id id :result result-plist))

(defun mcpkit--serialize-response (response-plist)
  "Serialize RESPONSE-PLIST to a JSON string."
  (json-serialize response-plist :false-object :json-false :null-object nil))

;;; Tool Resolution

(defun mcpkit--upgrade-tool-struct (tool &optional service-name)
  "Ensure TOOL has all slots of current `mcpkit-tool' definition."
  (if (and (mcpkit-tool-p tool) (< (length tool) 14))
      (make-mcpkit-tool
       :name (aref tool 1)
       :description (aref tool 2)
       :input-schema (aref tool 3)
       :handler (aref tool 4)
       :decode (aref tool 5)
       :encode (aref tool 6)
       :service (or service-name (and (>= (length tool) 8) (aref tool 7)))
       :source-file (and (>= (length tool) 9) (aref tool 8))
       :source-line (and (>= (length tool) 10) (aref tool 9))
       :log-name (and (>= (length tool) 11) (aref tool 10))
       :task-support (and (>= (length tool) 12) (aref tool 11))
       :async (and (>= (length tool) 13) (aref tool 12))
       :blocking (and (>= (length tool) 14) (aref tool 13)))
    tool))

(defun mcpkit--service-tools-normalized (svc policy)
  "Return list of `mcpkit-tool' structs from SVC.
Tools are namespaced with service prefix if POLICY is \\='namespace."
  (let (tools)
    (when (mcpkit-service-p svc)
      (maphash
       (lambda (tname raw-tool)
         (let ((tool (mcpkit--upgrade-tool-struct raw-tool (mcpkit-service-name svc))))
           (setf (gethash tname (mcpkit-service-tools svc)) tool)
           (unless (mcpkit-tool-service tool)
             (setf (mcpkit-tool-service tool) (mcpkit-service-name svc)))
           (let ((exposed-name (if (eq policy 'namespace)
                                   (format "%s__%s" (mcpkit-service-name svc) tname)
                                 tname)))
             (if (equal exposed-name (mcpkit-tool-name tool))
                 (push tool tools)
               (let ((cloned (copy-mcpkit-tool tool)))
                 (setf (mcpkit-tool-name cloned) exposed-name)
                 (push cloned tools))))))
       (mcpkit-service-tools svc)))
    (nreverse tools)))

(defun mcpkit--normalize-tools (tools-or-services)
  "Return a list of `mcpkit-tool' structs from TOOLS-OR-SERVICES."
  (cond
   ((null tools-or-services) nil)
   ((hash-table-p tools-or-services)
    (let (tools)
      (maphash (lambda (_k tool)
                 (push (mcpkit--upgrade-tool-struct tool) tools))
               tools-or-services)
      (nreverse tools)))
   ((mcpkit-service-p tools-or-services)
    (mcpkit--service-tools-normalized tools-or-services 'error))
   ((and (listp tools-or-services) (seq-every-p #'mcpkit-tool-p tools-or-services))
    (mapcar #'mcpkit--upgrade-tool-struct tools-or-services))
   ((listp tools-or-services)
    (let (tools)
      (seq-do
       (lambda (item)
         (cond
          ((mcpkit-tool-p item)
           (push (mcpkit--upgrade-tool-struct item) tools))
          ((consp item)
           (seq-do (lambda (t-item) (push t-item tools))
                   (mcpkit--service-tools-normalized (mcpkit-get-service (car item)) (cdr item))))
          (t
           (when-let* ((svc (mcpkit-get-service item)))
             (seq-do (lambda (t-item) (push t-item tools))
                     (mcpkit--service-tools-normalized svc 'error))))))
       tools-or-services)
      (nreverse tools)))
   (t nil)))

(defcustom mcpkit-search-mode 'auto
  "Controls tool search gating for MCP tools/list requests.
- `auto': Gate tools/list behind `search_tools' when tool count
  exceeds `mcpkit-search-threshold'.
- `always': Always gate tools/list behind `search_tools' and pinned tools.
- `never': Always return the full tools catalog."
  :type '(choice (const :tag "Adaptive (gate when threshold exceeded)" auto)
                 (const :tag "Always gate with search_tools" always)
                 (const :tag "Never gate (full catalog)" never))
  :group 'mcpkit)

(defcustom mcpkit-search-threshold 25
  "Maximum tools emitted before activating search gating in `auto' mode."
  :type 'integer
  :group 'mcpkit)

(defcustom mcpkit-search-pinned-tools '("search_tools" "invoke_tool" "discover_services")
  "List of tool names visible in `tools/list' when search gating is active."
  :type '(repeat string)
  :group 'mcpkit)

;;; Tool Name Resolution

(defcustom mcpkit-search-pinned-services nil
  "List of service symbols whose tools are all pinned in gated `tools/list'.
Applies in addition to `mcpkit-search-pinned-tools'."
  :type '(repeat symbol)
  :group 'mcpkit)

(defcustom mcpkit-tool-aliases
  '(("emacs_eval" . "eval")
    ("mcp_buffer_list" . "emacs_list_buffers")
    ("mcp_buffer_kill" . "emacs_kill_buffer")
    ("mcp_buffer_save" . "emacs_save_buffer")
    ("mcp_buffer_revert" . "emacs_revert_buffer")
    ("mcp_get_messages" . "emacs_get_messages"))
  "Alist mapping OLD-NAME to CURRENT-NAME for renamed or removed tools.
Aliases are consulted only by `mcpkit-resolve-tool-name' (and so by
`invoke_tool', `tools/call' and pinning).  They are never registered as
tools, so they do not appear in search results or `tools/list'.  Either
name may be given with or without its `<service>__' prefix."
  :type '(alist :key-type string :value-type string)
  :group 'mcpkit)

;;;###autoload
(defun mcpkit-register-tool-alias (old new)
  "Make tool name OLD resolve to tool name NEW.
Replaces an existing alias for OLD.  Return the updated
`mcpkit-tool-aliases'."
  (setf (alist-get old mcpkit-tool-aliases nil nil #'equal) new)
  mcpkit-tool-aliases)

(defconst mcpkit--gateway-tool-names '("search_tools" "invoke_tool" "discover_services")
  "Names of the synthetic gateway tools.")

(defun mcpkit--tool-name-candidates (name tools)
  "Return exposed names in TOOLS that NAME uniquely denotes without aliases.
A list with one element is an exact (or unambiguous unprefixed) match; more
than one means NAME is ambiguous.  TOOLS is a list of `mcpkit-tool'."
  (if (seq-some (lambda (tool) (equal (mcpkit-tool-name tool) name)) tools)
      (list name)
    (let (found)
      (dolist (tool tools)
        (let ((svc (mcpkit-tool-service tool)))
          (when (and svc (equal (mcpkit-tool-name tool) (format "%s__%s" svc name)))
            (push (mcpkit-tool-name tool) found))))
      (nreverse found))))

(defun mcpkit--alias-target (name)
  "Return the alias target for NAME, trying it without a service prefix too."
  (or (cdr (assoc name mcpkit-tool-aliases))
      (and (string-match "\\`[^_][^ ]*?__\\(.+\\)\\'" name)
           (cdr (assoc (match-string 1 name) mcpkit-tool-aliases)))))

(defun mcpkit--resolve-in-tools (name tools)
  "Resolve NAME against TOOLS (list of `mcpkit-tool'), or return nil.
Return nil if NAME is unknown or ambiguous."
  (let ((depth 0)
        (current name)
        (result nil)
        (done nil))
    (while (and (not done) (<= depth 8))
      (let ((cands (mcpkit--tool-name-candidates current tools)))
        (cond
         ((= (length cands) 1) (setq result (car cands) done t))
         ((cdr cands) (setq done t))
         ((member current mcpkit--gateway-tool-names) (setq result current done t))
         (t (let ((target (mcpkit--alias-target current)))
              (if target
                  (setq current target depth (1+ depth))
                (setq done t)))))))
    result))

(defun mcpkit-resolve-tool-name (name &optional active-services)
  "Return the canonical exposed tool name for NAME, or nil.
NAME may be the exact (namespaced) name, an unprefixed name that uniquely
maps to one tool via the `<service>__<name>' rule, or an entry of
`mcpkit-tool-aliases'.  ACTIVE-SERVICES defaults to
`mcpkit--active-services'.  Ambiguous names resolve to nil."
  (when (and (stringp name) (not (string-empty-p name)))
    (mcpkit--resolve-in-tools
     name (mcpkit--normalize-tools (or active-services mcpkit--active-services)))))

(defcustom mcpkit-search-pinned-by-usage t
  "When non-nil, also pin the most used tools in gated `tools/list'.
Usage comes from `mcpkit-stats' (decayed call score).  With no recorded
usage nothing extra is pinned.  The set is a snapshot, see
`mcpkit-search-refresh-usage-pins'."
  :type 'boolean
  :group 'mcpkit)

(defcustom mcpkit-search-pinned-usage-limit 8
  "Maximum number of tools pinned by usage."
  :type 'integer
  :group 'mcpkit)

(defcustom mcpkit-search-pinned-usage-min-calls 5
  "Minimum raw call count before a tool may be pinned by usage."
  :type 'integer
  :group 'mcpkit)

(defcustom mcpkit-search-pinned-usage-exclude
  '("search_tools" "invoke_tool" "discover_services" "eval" "emacs__eval")
  "Tool names never pinned by usage.
Names in `mcpkit-stats-hidden-tools' are excluded as well.  Entries may be
bare, namespaced or aliased names."
  :type '(repeat string)
  :group 'mcpkit)

(defvar mcpkit--usage-pins nil
  "Snapshot of usage pins as (ACTIVE-SERVICES . NAMES), or nil when stale.
Computed lazily by `mcpkit--usage-pin-names' and kept so that the tool
list stays stable (a changing list invalidates client prompt caches).")

(defvar mcpkit--catalog-snapshot nil
  "Snapshot of the `search_tools' service catalog as (ACTIVE-SERVICES . STRING).
Nil when stale.  See `mcpkit-search--catalog'.")

(declare-function mcpkit-stats-usage-entries "mcpkit-stats")

(defun mcpkit--invalidate-snapshots ()
  "Discard the cached usage pins and `search_tools' catalog."
  (setq mcpkit--usage-pins nil
        mcpkit--catalog-snapshot nil))

(defun mcpkit--compute-usage-pins (tools)
  "Return the names of TOOLS that qualify for usage pinning, best first.
Ranks by decayed score, ties by name, honoring the
`mcpkit-search-pinned-usage-*' options."
  (when (and mcpkit-search-pinned-by-usage
             (> mcpkit-search-pinned-usage-limit 0)
             (require 'mcpkit-stats nil t)
             (fboundp 'mcpkit-stats-usage-entries))
    (let* ((names (mapcar #'mcpkit-tool-name tools))
           (excluded (append
                      mcpkit-search-pinned-usage-exclude
                      (and (boundp 'mcpkit-stats-hidden-tools) mcpkit-stats-hidden-tools)))
           (excluded (append excluded
                             (delq nil (mapcar (lambda (n) (mcpkit--resolve-in-tools n tools))
                                               excluded))))
           (cands nil))
      (dolist (entry (mcpkit-stats-usage-entries))
        (let ((name (nth 0 entry)))
          (when (and (>= (nth 1 entry) mcpkit-search-pinned-usage-min-calls)
                     (> (nth 2 entry) 0)
                     (member name names)
                     (not (member name excluded)))
            (push (cons name (nth 2 entry)) cands))))
      (mapcar #'car
              (seq-take (sort cands (lambda (a b)
                                      (or (> (cdr a) (cdr b))
                                          (and (= (cdr a) (cdr b))
                                               (string< (car a) (car b))))))
                        mcpkit-search-pinned-usage-limit)))))

(defun mcpkit--usage-pin-names (tools &optional services)
  "Return the snapshot of usage-pinned names for TOOLS.
SERVICES is the active services list the snapshot is keyed on; it defaults
to `mcpkit--active-services'.  The snapshot is computed on first use and
reused until `mcpkit--invalidate-snapshots' or the services list changes."
  (let ((key (or services mcpkit--active-services)))
    (unless (and mcpkit--usage-pins (eq (car mcpkit--usage-pins) key))
      (setq mcpkit--usage-pins (cons key (mcpkit--compute-usage-pins tools))))
    (cdr mcpkit--usage-pins)))

(defun mcpkit--tool-pin-kind (tool tools usage-pins)
  "Return how TOOL is pinned: \"static\", \"service\", \"usage\" or nil.
TOOLS is the full tool list used to resolve pinned names; USAGE-PINS the
usage snapshot."
  (let* ((name (mcpkit-tool-name tool))
         (pinned-names (or mcpkit-search-pinned-tools mcpkit--gateway-tool-names)))
    (cond
     ((or (member name pinned-names)
          (seq-some (lambda (n) (equal (mcpkit--resolve-in-tools n tools) name))
                    pinned-names))
      "static")
     ((memq (mcpkit-tool-service tool) mcpkit-search-pinned-services) "service")
     ((member name usage-pins) "usage")
     (t nil))))

(defun mcpkit-search-pin-kind (name &optional active-services)
  "Return how the tool named NAME is pinned in gated `tools/list'.
The value is \"static\", \"service\", \"usage\" or nil.  ACTIVE-SERVICES
defaults to `mcpkit--active-services'."
  (let* ((tools (mcpkit--normalize-tools (or active-services mcpkit--active-services)))
         (tool (or (seq-find (lambda (x) (equal (mcpkit-tool-name x) name)) tools)
                   (make-mcpkit-tool :name name))))
    (mcpkit--tool-pin-kind tool tools
                           (mcpkit--usage-pin-names tools active-services))))

(defun mcpkit--find-tool (name active-services)
  "Find `mcpkit-tool' with NAME string in ACTIVE-SERVICES."
  (let ((tname (format "%s" (or name ""))))
    (or (seq-find (lambda (tool)
                    (let ((tn (mcpkit-tool-name tool)))
                      (or (equal tn tname)
                          (and (string-match-p "__" tn)
                               (equal (cadr (split-string tn "__")) tname)))))
                  (mcpkit--normalize-tools active-services))
        ;; Also inspect active-services tool tables directly
        (let ((svc-items (cond
                          ((null active-services) nil)
                          ((listp active-services) active-services)
                          (t (list active-services)))))
          (seq-some (lambda (item)
                      (let* ((svc (if (consp item) (mcpkit-get-service (car item)) (mcpkit-get-service item)))
                             (tools (and svc (mcpkit-service-tools svc))))
                        (and tools
                             (or (map-elt tools tname)
                                 (and (string-match-p "__" tname)
                                      (map-elt tools (cadr (split-string tname "__"))))))))
                    svc-items))
        (when (and (member tname '("search_tools" "invoke_tool" "discover_services"))
                   (require 'mcpkit-search nil t))
          (cond
           ((equal tname "search_tools")
            (mcpkit-search-make-search-tool active-services))
           ((equal tname "invoke_tool")
            (mcpkit-search-make-invoke-tool))
           ((equal tname "discover_services")
            (mcpkit-search-make-discover-services-tool)))))))

;;; Sessions & Task Negotiation

(defcustom mcpkit-enable-tasks nil
  "When non-nil, advertise and dispatch `io.modelcontextprotocol/tasks'.
Disabled by default until protocol traces and session isolation pass."
  :type 'boolean
  :group 'mcpkit)

(defcustom mcpkit-task-allow-stateless-localhost nil
  "When non-nil, bind task callers omitting `Mcp-Session-Id' to localhost.
Disabled by default so task creation and `tasks/*' require a session."
  :type 'boolean
  :group 'mcpkit)

(defcustom mcpkit-session-max-count 128
  "Maximum number of concurrent in-memory MCP HTTP sessions."
  :type 'integer
  :group 'mcpkit)

(defcustom mcpkit-session-idle-ttl 3600
  "Idle session expiration time in seconds."
  :type 'integer
  :group 'mcpkit)

(cl-defstruct (mcpkit-session
               (:constructor make-mcpkit-session--raw)
               (:conc-name mcpkit-session-))
  "In-memory record for an initialized MCP HTTP session."
  (id "" :type string :documentation "Session identifier.")
  (protocol-version "2024-11-05" :type string
                    :documentation "Negotiated MCP protocol version.")
  (client-tasks-p nil :type boolean
                  :documentation "Non-nil when client supports tasks.")
  (created-at 0.0 :type number :documentation "Creation epoch time.")
  (last-seen 0.0 :type number :documentation "Last activity epoch time."))

(defvar mcpkit--sessions (make-hash-table :test #'equal)
  "Map from session ID string to `mcpkit-session' struct.")

(defvar mcpkit--current-session nil
  "Active `mcpkit-session' for the request being dispatched, or nil.")

(defvar mcpkit--invalid-session-header-p nil
  "Non-nil when the request carried an unknown `Mcp-Session-Id'.")

(defvar mcpkit--issued-session-cell nil
  "One-element cons cell receiving a newly minted session ID.")

(defvar mcpkit--current-request-params nil
  "Parsed JSON-RPC `:params' of the request currently executing.")

(defvar mcpkit--suppress-tasks-p nil
  "When non-nil, suppress task creation inside nested calls.")

(defun mcpkit--generate-session-id ()
  "Generate an unguessable MCP session identifier."
  (let ((raw (mcpkit-tasks-generate-id)))
    (if (string-prefix-p "tsk_" raw)
        (concat "sess_" (substring raw 4))
      (concat "sess_" raw))))

(defun mcpkit--delete-session (sid)
  "Delete session SID and cancel any tasks it owns."
  (when (stringp sid)
    (map-delete mcpkit--sessions sid)
    (mcpkit-tasks-delete-session (mcpkit-tasks-default-store) sid)))

(defun mcpkit--evict-sessions ()
  "Expire idle sessions and enforce `mcpkit-session-max-count'."
  (let ((now (float-time))
        (ttl (max 1 mcpkit-session-idle-ttl))
        expired)
    (map-do (lambda (sid sess)
              (when (> (- now (mcpkit-session-last-seen sess)) ttl)
                (push sid expired)))
            mcpkit--sessions)
    (dolist (sid expired)
      (mcpkit--delete-session sid))
    (while (>= (map-length mcpkit--sessions) (max 1 mcpkit-session-max-count))
      (let ((oldest (car (sort (map-values mcpkit--sessions)
                               (lambda (a b)
                                 (< (mcpkit-session-last-seen a)
                                    (mcpkit-session-last-seen b)))))))
        (if oldest
            (mcpkit--delete-session (mcpkit-session-id oldest))
          (clrhash mcpkit--sessions))))))

(defun mcpkit--create-session (protocol-version client-tasks-p)
  "Create, store, and return a new `mcpkit-session'."
  (mcpkit--evict-sessions)
  (let* ((now (float-time))
         (sid (mcpkit--generate-session-id))
         (sess (make-mcpkit-session--raw
                :id sid
                :protocol-version protocol-version
                :client-tasks-p (and client-tasks-p t)
                :created-at now
                :last-seen now)))
    (setf (map-elt mcpkit--sessions sid) sess)
    sess))

(defun mcpkit--lookup-session (sid)
  "Return active `mcpkit-session' for SID, expiring if idle."
  (when (and (stringp sid) (not (string-empty-p sid)))
    (when-let* ((sess (map-elt mcpkit--sessions sid)))
      (let ((now (float-time)))
        (if (> (- now (mcpkit-session-last-seen sess))
               (max 1 mcpkit-session-idle-ttl))
            (progn
              (mcpkit--delete-session sid)
              nil)
          (setf (mcpkit-session-last-seen sess) now)
          sess)))))

(defun mcpkit--session-id-from-headers (headers)
  "Return the `Mcp-Session-Id' value from `web-server' HEADERS, or nil."
  (or (cdr (assq :MCP-SESSION-ID headers))
      (cl-loop for pair in headers
               when (and (consp pair)
                         (stringp (car pair))
                         (equal (downcase (car pair)) "mcp-session-id"))
               return (cdr pair))))

(defun mcpkit--resolve-task-session-id ()
  "Return owning session ID for task operations, or nil."
  (cond
   (mcpkit--current-session
    (mcpkit-session-id mcpkit--current-session))
   ((and mcpkit-task-allow-stateless-localhost
         (not mcpkit--invalid-session-header-p))
    "__localhost__")
   (t nil)))

(defun mcpkit--capabilities-have-tasks-p (caps)
  "Return non-nil if capability plist CAPS declares tasks extension."
  (when (listp caps)
    (let ((exts (plist-get caps :extensions)))
      (and (listp exts)
           (plist-member exts :io.modelcontextprotocol/tasks)))))

;;; MCP Protocol Handlers

(defconst mcpkit--supported-protocol-versions
  '("2024-11-05" "2025-03-26" "2025-06-18" "2025-11-25")
  "Base MCP protocol versions supported by mcpkit.")

(defun mcpkit--supported-versions ()
  "Return supported MCP protocol versions for current configuration."
  (if mcpkit-enable-tasks
      (append mcpkit--supported-protocol-versions '("2026-07-28"))
    mcpkit--supported-protocol-versions))

(defun mcpkit--server-capabilities (&optional protocol-version)
  "Return MCP server capabilities plist for PROTOCOL-VERSION."
  (let ((caps (list :tools (list :listChanged :json-false)
                    :prompts (list :listChanged :json-false)
                    :resources (list :subscribe :json-false :listChanged :json-false))))
    (when (and mcpkit-enable-tasks
               (or (null protocol-version)
                   (equal protocol-version "2026-07-28")))
      (setq caps (plist-put caps :extensions
                            (list :io.modelcontextprotocol/tasks
                                  (make-hash-table :test #'equal)))))
    caps))

(defun mcpkit--handle-initialize (id &optional params)
  "Handle MCP initialize request for ID and PARAMS and return response plist."
  (let* ((req-ver (and (listp params) (plist-get params :protocolVersion)))
         (version (if (and (stringp req-ver)
                           (member req-ver (mcpkit--supported-versions)))
                      req-ver
                    "2024-11-05"))
         (client-tasks-p (mcpkit--capabilities-have-tasks-p
                          (and (listp params) (plist-get params :capabilities))))
         (sess (mcpkit--create-session version client-tasks-p)))
    (setq mcpkit--current-session sess)
    (when (consp mcpkit--issued-session-cell)
      (setcar mcpkit--issued-session-cell (mcpkit-session-id sess)))
    (mcpkit--make-success-response
     id
     (list :protocolVersion version
           :capabilities (mcpkit--server-capabilities version)
           :serverInfo (list :name "mcpkit" :version "0.1.0")))))

;; Clients (Claude Code) probe `server/discover' before `initialize'; without
;; a handler every connection logs a "Method not found" error.
(defconst mcpkit--server-instructions
  "Use search_tools to find tools, invoke_tool to call them, and discover_services to list services."
  "Guidance returned to clients by `server/discover'.")

(defun mcpkit--handle-server-discover (id &optional _params)
  "Handle MCP server/discover request for ID and return response plist."
  (let* ((info (list :name "mcpkit" :version "0.1.0"))
         (versions (mcpkit--supported-versions))
         (caps (mcpkit--server-capabilities
                (when mcpkit-enable-tasks "2026-07-28"))))
    (mcpkit--make-success-response
     id
     (list :resultType "complete"
           :supportedVersions (vconcat versions)
           :capabilities caps
           :serverInfo info
           :_meta (list :io.modelcontextprotocol/serverInfo info)
           :instructions mcpkit--server-instructions))))

(defun mcpkit--active-service-instances (active-services)
  "Extract unique `mcpkit-service' instances from ACTIVE-SERVICES."
  (let (services)
    (cond
     ((mcpkit-service-p active-services)
      (push active-services services))
     ((listp active-services)
      (dolist (item active-services)
        (let ((svc (cond
                    ((mcpkit-service-p item) item)
                    ((consp item) (mcpkit-get-service (car item)))
                    (t (mcpkit-get-service item)))))
          (when (and svc (not (memq svc services)))
            (push svc services))))))
    (nreverse services)))

(defun mcpkit--collect-prompts (active-services)
  "Return list of all `mcpkit-prompt' structs registered on ACTIVE-SERVICES."
  (let (out)
    (dolist (svc (mcpkit--active-service-instances active-services))
      (map-do (lambda (_k prompt) (push prompt out))
              (mcpkit-service-prompts svc)))
    (nreverse out)))

(defun mcpkit--find-prompt (name active-services)
  "Find `mcpkit-prompt' named NAME across ACTIVE-SERVICES."
  (cl-loop for svc in (mcpkit--active-service-instances active-services)
           for found = (map-elt (mcpkit-service-prompts svc) name)
           when found return found))

(defun mcpkit--handle-prompts-list (id active-services)
  "Handle MCP prompts/list request for ID and ACTIVE-SERVICES."
  (let* ((prompts (mcpkit--collect-prompts active-services))
         (descriptors
          (vconcat
           (mapcar
            (lambda (p)
              (let ((entry (list :name (mcpkit-prompt-name p)
                                 :description (mcpkit-prompt-description p))))
                (when (mcpkit-prompt-title p)
                  (setq entry (plist-put entry :title (mcpkit-prompt-title p))))
                (when (mcpkit-prompt-arguments p)
                  (setq entry
                        (plist-put
                         entry :arguments
                         (vconcat
                          (mapcar (lambda (arg)
                                    (list :name (plist-get arg :name)
                                          :description (or (plist-get arg :description) "")
                                          :required (if (plist-get arg :required) t :json-false)))
                                  (mcpkit-prompt-arguments p))))))
                entry))
            prompts))))
    (mcpkit--make-success-response id (list :prompts descriptors))))

(defun mcpkit--normalize-prompt-result (prompt result)
  "Normalize handler RESULT for PROMPT into MCP prompts/get result plist."
  (cond
   ((stringp result)
    (list :description (mcpkit-prompt-description prompt)
          :messages (vector (list :role "user"
                                  :content (list :type "text" :text result)))))
   ((and (listp result) (plist-member result :messages))
    (let ((msgs (plist-get result :messages)))
      (list :description (or (plist-get result :description)
                             (mcpkit-prompt-description prompt))
            :messages (if (vectorp msgs) msgs (vconcat msgs)))))
   (t
    (list :description (mcpkit-prompt-description prompt)
          :messages (vector (list :role "user"
                                  :content (list :type "text" :text (format "%S" result))))))))

(defun mcpkit--handle-prompts-get (id params active-services done-callback start-time)
  "Handle MCP prompts/get request for ID, PARAMS, and ACTIVE-SERVICES."
  (let* ((pname (and (listp params) (plist-get params :name)))
         (pargs (and (listp params) (plist-get params :arguments)))
         (prompt (and (stringp pname) (mcpkit--find-prompt pname active-services))))
    (cond
     ((not (and (stringp pname) (not (string-empty-p pname))))
      (let* ((dur (* (- (float-time) start-time) 1000.0))
             (msg "Missing required parameter: name")
             (resp (mcpkit--make-error-response id mcpkit-error-invalid-params msg)))
        (funcall done-callback 'error resp "prompts/get" dur msg)))
     ((null prompt)
      (let* ((dur (* (- (float-time) start-time) 1000.0))
             (msg (format "Prompt not found: %s" pname))
             (resp (mcpkit--make-error-response id mcpkit-error-invalid-params msg)))
        (funcall done-callback 'error resp "prompts/get" dur msg)))
     (t
      (let ((missing
             (seq-filter
              (lambda (arg)
                (and (plist-get arg :required)
                     (let ((kw (intern (concat ":" (plist-get arg :name)))))
                       (not (plist-member pargs kw)))))
              (mcpkit-prompt-arguments prompt))))
        (if missing
            (let* ((dur (* (- (float-time) start-time) 1000.0))
                   (msg (format "Missing required prompt argument(s): %s"
                                (mapconcat (lambda (a) (plist-get a :name)) missing ", ")))
                   (resp (mcpkit--make-error-response id mcpkit-error-invalid-params msg)))
              (funcall done-callback 'error resp "prompts/get" dur msg))
          (let ((finish
                 (lambda (result)
                   (let* ((dur (* (- (float-time) start-time) 1000.0))
                          (norm (mcpkit--normalize-prompt-result prompt result))
                          (resp (mcpkit--make-success-response id norm)))
                     (funcall done-callback 'success resp "prompts/get" dur nil)))))
            (condition-case err
                (if (mcpkit-prompt-async prompt)
                    (funcall (mcpkit-prompt-handler prompt) pargs finish)
                  (funcall finish (funcall (mcpkit-prompt-handler prompt) pargs)))
              (error
               (let* ((dur (* (- (float-time) start-time) 1000.0))
                      (msg (format "Prompt handler error: %s" (error-message-string err)))
                      (resp (mcpkit--make-error-response id mcpkit-error-internal-error msg)))
                 (funcall done-callback 'error resp "prompts/get" dur msg)))))))))))

(defun mcpkit--collect-resources (active-services)
  "Return list of all `mcpkit-resource' structs registered on ACTIVE-SERVICES."
  (let (out)
    (dolist (svc (mcpkit--active-service-instances active-services))
      (map-do (lambda (_k res) (push res out))
              (mcpkit-service-resources svc)))
    (nreverse out)))

(defun mcpkit--collect-resource-templates (active-services)
  "Return list of all `mcpkit-resource-template' structs on ACTIVE-SERVICES."
  (let (out)
    (dolist (svc (mcpkit--active-service-instances active-services))
      (map-do (lambda (_k tpl) (push tpl out))
              (mcpkit-service-resource-templates svc)))
    (nreverse out)))

(defun mcpkit--handle-resources-list (id active-services)
  "Handle MCP resources/list request for ID and ACTIVE-SERVICES."
  (let* ((resources (mcpkit--collect-resources active-services))
         (descriptors
          (vconcat
           (mapcar
            (lambda (r)
              (let ((entry (list :uri (mcpkit-resource-uri r)
                                 :name (mcpkit-resource-name r)
                                 :description (mcpkit-resource-description r)
                                 :mimeType (mcpkit-resource-mime-type r))))
                (when (mcpkit-resource-title r)
                  (setq entry (plist-put entry :title (mcpkit-resource-title r))))
                entry))
            resources))))
    (mcpkit--make-success-response id (list :resources descriptors))))

(defun mcpkit--handle-resources-templates-list (id active-services)
  "Handle MCP resources/templates/list request for ID and ACTIVE-SERVICES."
  (let* ((templates (mcpkit--collect-resource-templates active-services))
         (descriptors
          (vconcat
           (mapcar
            (lambda (tpl)
              (let ((entry (list :uriTemplate (mcpkit-resource-template-uri-template tpl)
                                 :name (mcpkit-resource-template-name tpl)
                                 :description (mcpkit-resource-template-description tpl)
                                 :mimeType (mcpkit-resource-template-mime-type tpl))))
                (when (mcpkit-resource-template-title tpl)
                  (setq entry (plist-put entry :title (mcpkit-resource-template-title tpl))))
                entry))
            templates))))
    (mcpkit--make-success-response id (list :resourceTemplates descriptors))))

(defun mcpkit--handle-resources-read (id params active-services)
  "Handle MCP resources/read request for ID, PARAMS, and ACTIVE-SERVICES."
  (let ((uri (and (listp params) (plist-get params :uri))))
    (if (not (and (stringp uri) (not (string-empty-p uri))))
        (mcpkit--make-error-response id mcpkit-error-invalid-params
                                     "Missing required parameter: uri")
      (let* ((services (mcpkit--active-service-instances active-services))
             (exact (cl-loop for svc in services
                             for found = (map-elt (mcpkit-service-resources svc) uri)
                             when found return found)))
        (if exact
            (let* ((val (funcall (mcpkit-resource-handler exact) uri))
                   (item (if (stringp val)
                             (list :uri uri
                                   :mimeType (mcpkit-resource-mime-type exact)
                                   :text val)
                           val)))
              (mcpkit--make-success-response id (list :contents (vector item))))
          (let ((matched
                 (cl-loop for tpl in (mcpkit--collect-resource-templates active-services)
                          when (and (mcpkit-resource-template-match-fn tpl)
                                    (funcall (mcpkit-resource-template-match-fn tpl) uri))
                          return tpl)))
            (if (not matched)
                (mcpkit--make-error-response id mcpkit-error-resource-not-found
                                             (format "Resource not found: %s" uri))
              (let ((res (funcall (mcpkit-resource-template-handler matched) uri)))
                (cond
                 ((and (listp res) (plist-get res :error))
                  (mcpkit--make-error-response id (plist-get res :error)
                                               (or (plist-get res :message)
                                                   "Resource error")))
                 ((stringp res)
                  (mcpkit--make-success-response
                   id (list :contents (vector (list :uri uri
                                                    :mimeType (mcpkit-resource-template-mime-type matched)
                                                    :text res)))))
                 ((listp res)
                  (mcpkit--make-success-response id (list :contents (vector res))))
                 (t
                  (mcpkit--make-error-response id mcpkit-error-resource-not-found
                                               (format "Resource not found: %s" uri))))))))))))

(defun mcpkit--wire-input-schema (schema)
  "Return SCHEMA suitable for JSON encoding.
A nil `:properties' would encode as null; encode it as an empty object."
  (if (and (plist-member schema :properties) (null (plist-get schema :properties)))
      (plist-put (copy-sequence schema) :properties (make-hash-table :test #'equal))
    schema))

(defun mcpkit--search-gating-active-p (tool-count)
  "Return non-nil if tool search gating should be activated for TOOL-COUNT."
  (cond
   ((eq mcpkit-search-mode 'never) nil)
   ((eq mcpkit-search-mode 'always) t)
   ((eq mcpkit-search-mode 'auto) (> tool-count mcpkit-search-threshold))
   (t nil)))

(defvar mcpkit-role-policies (make-hash-table :test #'eq)
  "Map of role symbol to policy plist.
Keys: `:allowed-services', `:allowed-tools', `:denied-tools', `:token'.")

(defvar mcpkit--request-role nil
  "Dynamically bound role symbol for the active MCP HTTP request, or nil.")

(defvar mcpkit--request-token nil
  "Dynamically bound bearer/query token for the active MCP HTTP request.")

(cl-defun mcpkit-register-role-policy
    (role &key allowed-services allowed-tools denied-tools token)
  "Register an opt-in tool visibility and call policy for ROLE symbol.
ALLOWED-SERVICES, ALLOWED-TOOLS, and DENIED-TOOLS restrict visible and
callable tools when a request includes `role=ROLE'.  When TOKEN is set,
requests for ROLE must supply a matching Bearer or query token."
  (let ((sym (cond
              ((symbolp role) role)
              ((stringp role) (intern role))
              (t (user-error "Role must be a symbol or string: %S" role)))))
    (setf (map-elt mcpkit-role-policies sym)
          (list :allowed-services allowed-services
                :allowed-tools allowed-tools
                :denied-tools denied-tools
                :token token))
    sym))

(defun mcpkit-unregister-role-policy (role)
  "Remove registered role policy for ROLE symbol or string."
  (let ((sym (if (symbolp role) role (intern role))))
    (map-delete mcpkit-role-policies sym)))

(defun mcpkit--name-matches-p (entry target)
  "Return non-nil when policy ENTRY matches TARGET name or symbol."
  (let ((entry-str (if (symbolp entry) (symbol-name entry) entry))
        (target-str (if (symbolp target) (symbol-name target) target)))
    (and (stringp entry-str)
         (stringp target-str)
         (equal entry-str target-str))))

(defun mcpkit-tool-allowed-for-role-p (tool-name service-name role)
  "Return non-nil when TOOL-NAME on SERVICE-NAME is permitted for ROLE.
When ROLE is nil, all tools are allowed.  Unknown ROLE symbols fail closed."
  (if (null role)
      t
    (let* ((sym (if (symbolp role) role (intern role)))
           (policy (map-elt mcpkit-role-policies sym)))
      (when policy
        (let* ((svc-str (and service-name
                             (if (symbolp service-name)
                                 (symbol-name service-name)
                               service-name)))
               (base (if (and svc-str
                              (string-prefix-p (concat svc-str "__") tool-name))
                         (substring tool-name (+ 2 (length svc-str)))
                       tool-name))
               (canon (if svc-str (format "%s__%s" svc-str base) base))
               (denied (plist-get policy :denied-tools))
               (allowed-tools (plist-get policy :allowed-tools))
               (allowed-svcs (plist-get policy :allowed-services))
               (gateway-p (member base '("search_tools" "invoke_tool")))
               (matches-fn (lambda (item)
                             (or (mcpkit--name-matches-p item base)
                                 (mcpkit--name-matches-p item canon)))))
          (and (not (seq-some matches-fn denied))
               (or gateway-p
                   (and (or (null allowed-tools)
                            (seq-some matches-fn allowed-tools))
                        (or (null allowed-svcs)
                            (and svc-str
                                 (seq-some (lambda (s)
                                             (mcpkit--name-matches-p s svc-str))
                                           allowed-svcs)))))))))))

(defun mcpkit--request-role-from-headers (headers)
  "Extract role symbol from web-server HEADERS query parameter, or nil."
  (when-let* ((val (cdr (assoc "role" headers)))
              ((and (stringp val) (not (string-empty-p val)))))
    (intern val)))

(defun mcpkit--request-token-from-headers (headers)
  "Extract Bearer or query token string from web-server HEADERS, or nil."
  (let ((auth (cdr (assoc :AUTHORIZATION headers)))
        (query-tok (cdr (assoc "token" headers))))
    (cond
     ((and (stringp auth)
           (string-match "\\`[Bb]earer[[:space:]]+\\(.+\\)\\'" auth))
      (string-trim (match-string 1 auth)))
     ((and (stringp query-tok) (not (string-empty-p query-tok)))
      query-tok))))

(defun mcpkit--role-auth-error (role token)
  "Return error string if ROLE requires a token not matching TOKEN, else nil."
  (when role
    (let ((policy (map-elt mcpkit-role-policies role)))
      (cond
       ((null policy)
        (format "Forbidden: unknown role `%s'" role))
       ((when-let* ((expected (plist-get policy :token)))
          (not (and (stringp token) (equal token expected))))
        (format "Forbidden: invalid token for role `%s'" role))))))

(defun mcpkit--handle-tools-list (id active-tools)
  "Handle MCP tools/list request for ID and ACTIVE-TOOLS."
  (let* ((raw-tools (mcpkit--normalize-tools active-tools))
         (tools (if mcpkit--request-role
                    (seq-filter
                     (lambda (tool)
                       (mcpkit-tool-allowed-for-role-p
                        (mcpkit-tool-name tool)
                        (mcpkit-tool-service tool)
                        mcpkit--request-role))
                     raw-tools)
                  raw-tools))
         (tool-count (length tools))
         (gated-p (mcpkit--search-gating-active-p tool-count))
         (effective-tools
          (if (not gated-p)
              tools
            (let* ((pinned-names (or mcpkit-search-pinned-tools
                                     mcpkit--gateway-tool-names))
                   (usage-pins (mcpkit--usage-pin-names tools active-tools))
                   (pinned (seq-filter
                            (lambda (tool)
                              (mcpkit--tool-pin-kind tool tools usage-pins))
                            tools))
                   (synthetic (seq-keep
                               (lambda (name)
                                 (when (and (member name pinned-names)
                                            (not (seq-some (lambda (tool)
                                                             (equal (mcpkit-tool-name tool) name))
                                                           pinned)))
                                   (mcpkit--find-tool name active-tools)))
                               mcpkit--gateway-tool-names)))
              (append synthetic pinned))))
         (descriptors (vconcat
                       (seq-map (lambda (tool)
                                  (when tool
                                    (list :name (mcpkit-tool-name tool)
                                          :description (mcpkit-tool-description tool)
                                          :inputSchema (mcpkit--wire-input-schema
                                                        (or (mcpkit-tool-input-schema tool)
                                                            '(:type "object"))))))
                                (delq nil effective-tools)))))
    (mcpkit--make-success-response id (list :tools descriptors))))

(defun mcpkit--request-protocol-version (&optional params)
  "Return effective MCP protocol version for PARAMS and active session."
  (let* ((p (or params mcpkit--current-request-params))
         (meta (and (listp p) (plist-get p :_meta)))
         (meta-ver (and (listp meta)
                        (plist-get meta :io.modelcontextprotocol/protocolVersion))))
    (cond
     ((and (stringp meta-ver) (member meta-ver (mcpkit--supported-versions)))
      meta-ver)
     (mcpkit--current-session
      (mcpkit-session-protocol-version mcpkit--current-session))
     (t "2024-11-05"))))

(defun mcpkit--request-client-tasks-p (&optional params)
  "Return non-nil if caller for PARAMS supports `io.modelcontextprotocol/tasks'."
  (let* ((p (or params mcpkit--current-request-params))
         (meta (and (listp p) (plist-get p :_meta))))
    (if (and (listp meta)
             (plist-member meta :io.modelcontextprotocol/clientCapabilities))
        (mcpkit--capabilities-have-tasks-p
         (plist-get meta :io.modelcontextprotocol/clientCapabilities))
      (and mcpkit--current-session
           (mcpkit-session-client-tasks-p mcpkit--current-session)))))

(defun mcpkit--tool-allows-task-p (tool decoded-args)
  "Return non-nil if TOOL permits task augmentation for DECODED-ARGS."
  (let ((policy (mcpkit-tool-task-support tool)))
    (cond
     ((eq policy 'optional) t)
     ((functionp policy) (and (funcall policy decoded-args) t))
     (t nil))))

(defun mcpkit--should-create-task-p (tool decoded-args params)
  "Return non-nil if `tools/call' should create a task for TOOL."
  (and mcpkit-enable-tasks
       (not mcpkit--suppress-tasks-p)
       (mcpkit--tool-allows-task-p tool decoded-args)
       (equal (mcpkit--request-protocol-version params) "2026-07-28")
       (mcpkit--request-client-tasks-p params)
       (mcpkit--resolve-task-session-id)))

(defun mcpkit--normalize-tool-result (tool result &optional protocol-version)
  "Encode RESULT using TOOL's encoder into a `CallToolResult' plist.
Includes `:resultType \"complete\"' when PROTOCOL-VERSION is \"2026-07-28\"."
  (let* ((encode-fn (or (mcpkit-tool-encode tool) #'mcpkit--default-encode))
         (encoded (funcall encode-fn result))
         (content-list (cond
                        ((vectorp encoded) (append encoded nil))
                        ((mcpkit--content-block-p encoded)
                         (list encoded))
                        ((listp encoded) encoded)
                        (t (list encoded))))
         (result-plist (list :content (vconcat content-list)
                             :isError :json-false)))
    (when (equal protocol-version "2026-07-28")
      (setq result-plist (plist-put result-plist :resultType "complete")))
    result-plist))

(defun mcpkit--task-create-result (task)
  "Format TASK as a 2026-07-28 `CreateTaskResult' plist."
  (let ((res (list :resultType "task"
                   :taskId (mcpkit-task-id task)
                   :status (symbol-name (mcpkit-task-status task))
                   :createdAt (mcpkit-task-created-at task)
                   :lastUpdatedAt (mcpkit-task-last-updated-at task)
                   :ttlMs (mcpkit-task-ttl-ms task)
                   :pollIntervalMs (mcpkit-task-poll-interval-ms task))))
    (when (mcpkit-task-status-message task)
      (setq res (plist-put res :statusMessage (mcpkit-task-status-message task))))
    res))

(defun mcpkit--task-ack-result (task)
  "Format TASK as a 2026-07-28 `TaskAckResult' plist."
  (let ((res (list :resultType "complete"
                   :taskId (mcpkit-task-id task)
                   :status (symbol-name (mcpkit-task-status task))
                   :createdAt (mcpkit-task-created-at task)
                   :lastUpdatedAt (mcpkit-task-last-updated-at task)
                   :ttlMs (mcpkit-task-ttl-ms task)
                   :pollIntervalMs (mcpkit-task-poll-interval-ms task))))
    (when (mcpkit-task-status-message task)
      (setq res (plist-put res :statusMessage (mcpkit-task-status-message task))))
    (pcase (mcpkit-task-status task)
      ('completed
       (setq res (plist-put res :result (mcpkit-task-result task))))
      ('failed
       (setq res (plist-put res :error (mcpkit-task-error task)))))
    res))

(defun mcpkit--finish-tool-call (id tool tool-name result start-time done-callback
                                  &optional protocol-version)
  "Complete tool call for ID and TOOL with RESULT, invoking DONE-CALLBACK.
PROTOCOL-VERSION overrides dynamic request version when non-nil."
  (let ((dur (* (- (float-time) start-time) 1000.0)))
    (if (and (listp result) (equal (plist-get result :resultType) "task"))
        (funcall done-callback 'success
                 (mcpkit--make-success-response id result)
                 tool-name dur nil)
      (condition-case enc-err
          (let* ((ver (or protocol-version (mcpkit--request-protocol-version)))
                 (result-plist (mcpkit--normalize-tool-result tool result ver))
                 (resp (mcpkit--make-success-response id result-plist)))
            (funcall done-callback 'success resp tool-name dur nil))
        (error
         (let* ((msg (format "Encode error: %s" (error-message-string enc-err)))
                (resp (mcpkit--make-error-response id mcpkit-error-internal-error msg)))
           (funcall done-callback 'error resp tool-name dur msg)))))))

(defun mcpkit--missing-required-argument (tool arguments)
  "Return name of first missing required parameter for TOOL in ARGUMENTS, or nil."
  (when-let* ((schema (mcpkit-tool-input-schema tool))
              (req (plist-get schema :required)))
    (let ((req-list (if (vectorp req) (append req nil) req)))
      (cl-some (lambda (prop)
                 (let* ((name (if (symbolp prop) (symbol-name prop) (format "%s" prop)))
                        (clean-name (if (string-prefix-p ":" name) (substring name 1) name))
                        (key (intern (concat ":" clean-name))))
                   (unless (plist-member arguments key)
                     clean-name)))
               req-list))))

(defun mcpkit--coerce-vector-to-list (val)
  "Recursively coerce VAL from vector to list.
Recurses through vectors, lists, and plists so all vectors become lists
while preserving strings, numbers, booleans, and null values."
  (cond
   ((vectorp val)
    (mapcar #'mcpkit--coerce-vector-to-list (append val nil)))
   ((and (listp val) (keywordp (car val)))
    (let ((res (copy-sequence val))
          (tail val))
      (while tail
        (let* ((k (car tail))
               (v (cadr tail))
               (coerced (mcpkit--coerce-vector-to-list v)))
          (unless (eq v coerced)
            (setq res (plist-put res k coerced))))
        (setq tail (cddr tail)))
      res))
   ((and (listp val) (not (null val)))
    (mapcar #'mcpkit--coerce-vector-to-list val))
   (t val)))

(defun mcpkit--default-decode-args (_tool args)
  "Normalize ARGS by recursively converting JSON array vectors to lists.
Preserves data fidelity for numbers, booleans, strings, nulls, and
nested structures."
  (if (or (null args) (not (listp args)))
      args
    (mcpkit--coerce-vector-to-list args)))

(defvar mcpkit-post-tool-call-functions nil
  "Hook run after a tool call completes.
Functions are called with five arguments:
TOOL-NAME STATUS DURATION-MS ERR-MSG ARGUMENTS.")

(defun mcpkit--canonical-call-name (name active-services)
  "Return the canonical name for a tools/call NAME on ACTIVE-SERVICES.
Return NAME unchanged when it is not a string, already names a tool, or
cannot be resolved."
  (if (and (stringp name) active-services
           (not (mcpkit--find-tool name active-services)))
      (or (mcpkit-resolve-tool-name name active-services) name)
    name))

(defun mcpkit--tool-log-name (tool-name arguments active-services)
  "Return the log name for a call to TOOL-NAME with ARGUMENTS, or nil.
Delegates to the tool's `log-name' function when it defines one."
  (when-let* (((stringp tool-name))
              (tool (mcpkit--find-tool tool-name active-services))
              (fn (mcpkit-tool-log-name tool)))
    (funcall fn arguments active-services)))

(defun mcpkit--run-tool-as-task (id tool tool-name decoded-args params start wrapped-done)
  "Start TOOL as an async task for ID and reply immediately with handle."
  (let* ((session-id (mcpkit--resolve-task-session-id))
         (meta (and (listp params) (plist-get params :_meta)))
         (ttl-ms (and (listp meta) (plist-get meta :io.modelcontextprotocol/ttlMs)))
         (store (mcpkit-tasks-default-store)))
    (condition-case cap-err
        (let* ((task (mcpkit-tasks-create store session-id tool-name :ttl-ms ttl-ms))
               (task-id (mcpkit-task-id task))
               (called nil)
               (task-done
                (lambda (&rest cb-args)
                  (unless called
                    (setq called t)
                    (cond
                     ((and (car cb-args) (eq (car cb-args) 'success))
                      (let ((res (plist-get (cadr cb-args) :result)))
                        (mcpkit-tasks-complete store task-id res)))
                     ((and (car cb-args) (eq (car cb-args) 'error))
                      (let* ((err-pl (plist-get (cadr cb-args) :error))
                             (msg (or (plist-get err-pl :message) "Tool failed")))
                        (mcpkit-tasks-fail store task-id
                                           (or (plist-get err-pl :code)
                                               mcpkit-error-internal-error)
                                           msg)))
                     ((and (>= (length cb-args) 2) (car cb-args))
                      (let* ((err-val (car cb-args))
                             (msg (if (stringp err-val) err-val
                                    (format "%s" err-val))))
                        (mcpkit-tasks-fail store task-id
                                           mcpkit-error-internal-error msg)))
                     (t
                      (let ((val (cond
                                  ((>= (length cb-args) 2) (cadr cb-args))
                                  ((= (length cb-args) 1) (car cb-args))
                                  (t nil))))
                        (condition-case enc-err
                            (let ((norm (mcpkit--normalize-tool-result
                                         tool val "2026-07-28")))
                              (mcpkit-tasks-complete store task-id norm))
                          (error
                           (mcpkit-tasks-fail
                            store task-id mcpkit-error-internal-error
                            (format "Encode error: %s"
                                    (error-message-string enc-err))))))))))))
          (with-mcpkit-task task
            (condition-case handler-err
                (funcall (mcpkit-tool-handler tool) decoded-args task-done)
              (error
               (unless called
                 (setq called t)
                 (mcpkit-tasks-fail store task-id mcpkit-error-internal-error
                                    (error-message-string handler-err))))))
          (let ((dur (* (- (float-time) start) 1000.0))
                (resp (mcpkit--make-success-response
                       id (mcpkit--task-create-result task))))
            (funcall wrapped-done 'success resp tool-name dur nil)))
      (mcpkit-task-capacity-error
       (let* ((dur (* (- (float-time) start) 1000.0))
              (msg (error-message-string cap-err))
              (resp (mcpkit--make-error-response
                     id mcpkit-error-internal-error msg)))
         (funcall wrapped-done 'error resp tool-name dur msg))))))

(defun mcpkit--handle-tools-call (id params active-services done-callback &optional start-time)
  "Handle MCP tools/call request for ID and PARAMS on ACTIVE-SERVICES.
Invoke DONE-CALLBACK with status, response-plist, tool-name, dur, msg."
  (let* ((start (or start-time (float-time)))
         (mcpkit--current-request-params (or params mcpkit--current-request-params))
         (requested-name (plist-get params :name))
         (tool-name (mcpkit--canonical-call-name requested-name active-services))
         (arguments (plist-get params :arguments))
         (wrapped-done
          (lambda (status resp tname dur msg &rest rest)
            (when tname
              (run-hook-with-args 'mcpkit-post-tool-call-functions
                                  tname status dur msg arguments))
            (apply done-callback status resp
                   (or (mcpkit--tool-log-name tool-name arguments active-services)
                       tname)
                   dur msg rest)))
         (tool (when (stringp tool-name) (mcpkit--find-tool tool-name active-services))))
    (cond
     ((or (null tool-name) (not (stringp tool-name)))
      (let* ((dur (* (- (float-time) start) 1000.0))
             (msg "Invalid params: missing or invalid tool name")
             (resp (mcpkit--make-error-response id mcpkit-error-invalid-params msg)))
        (funcall wrapped-done 'error resp tool-name dur msg)))
     ((null tool)
      (let* ((dur (* (- (float-time) start) 1000.0))
             (msg (format "Tool not found: %s" tool-name))
             (resp (mcpkit--make-error-response id mcpkit-error-invalid-params msg)))
        (funcall wrapped-done 'error resp tool-name dur msg)))
     ((and mcpkit--request-role
           (not (mcpkit-tool-allowed-for-role-p
                 (mcpkit-tool-name tool)
                 (mcpkit-tool-service tool)
                 mcpkit--request-role)))
      (let* ((dur (* (- (float-time) start) 1000.0))
             (msg (format "Forbidden: tool %s not permitted for role %s"
                          tool-name mcpkit--request-role))
             (resp (mcpkit--make-error-response id -32003 msg)))
        (funcall wrapped-done 'error resp tool-name dur msg)))
     ((when-let* ((missing (mcpkit--missing-required-argument tool arguments)))
        (let* ((dur (* (- (float-time) start) 1000.0))
               (msg (format "Invalid params: missing required parameter: %s" missing))
               (resp (mcpkit--make-error-response id mcpkit-error-invalid-params msg)))
          (funcall wrapped-done 'error resp tool-name dur msg)
          t)))
     (t
      (condition-case decode-err
          (let* ((decode-fn (mcpkit-tool-decode tool))
                 (decoded-args (if (or (null decode-fn) (eq decode-fn #'identity))
                                   (mcpkit--default-decode-args tool (or arguments nil))
                                 (funcall decode-fn (or arguments nil)))))
            (if (mcpkit--should-create-task-p tool decoded-args params)
                (mcpkit--run-tool-as-task
                 id tool tool-name decoded-args params start wrapped-done)
              (let* ((called nil)
                     (req-ver (mcpkit--request-protocol-version params))
                     (tool-done
                      (lambda (&rest cb-args)
                        (unless called
                          (setq called t)
                          (let ((dur (* (- (float-time) start) 1000.0)))
                            (cond
                             ((and (car cb-args) (memq (car cb-args) '(success error)))
                              (apply wrapped-done cb-args))
                             ((and (>= (length cb-args) 2) (car cb-args))
                              (let* ((err-val (car cb-args))
                                     (msg (if (stringp err-val) err-val (format "%s" err-val)))
                                     (resp (mcpkit--make-error-response id mcpkit-error-internal-error msg)))
                                (funcall wrapped-done 'error resp tool-name dur msg)))
                             ((>= (length cb-args) 2)
                              (mcpkit--finish-tool-call id tool tool-name (cadr cb-args) start wrapped-done req-ver))
                             ((= (length cb-args) 1)
                              (mcpkit--finish-tool-call id tool tool-name (car cb-args) start wrapped-done req-ver))
                             (t
                              (mcpkit--finish-tool-call id tool tool-name nil start wrapped-done req-ver))))))))
                (condition-case handler-err
                    (funcall (mcpkit-tool-handler tool) decoded-args tool-done)
                  (error
                   (unless called
                     (setq called t)
                     (let* ((dur (* (- (float-time) start) 1000.0))
                            (msg (error-message-string handler-err))
                            (resp (mcpkit--make-error-response id mcpkit-error-internal-error msg)))
                       (funcall wrapped-done 'error resp tool-name dur msg))))))))
        (error
         (let* ((dur (* (- (float-time) start) 1000.0))
                (msg (format "Decode error: %s" (error-message-string decode-err)))
                (resp (mcpkit--make-error-response id mcpkit-error-invalid-params msg)))
           (funcall wrapped-done 'error resp tool-name dur msg))))))))

(defun mcpkit--format-payload (payload)
  "Format PAYLOAD for log output."
  (cond
   ((null payload) "")
   ((stringp payload) payload)
   (t
    (condition-case nil
        (mcpkit--serialize-response payload)
      (error (format "%S" payload))))))

(defun mcpkit--invoke-done-callback (callback status resp tool-name dur msg &optional req resp-pl)
  "Invoke CALLBACK with STATUS, RESP, TOOL-NAME, DUR, MSG, and REQ, RESP-PL."
  (let ((max-args (cdr (func-arity callback))))
    (if (and (numberp max-args) (<= max-args 5))
        (funcall callback status resp tool-name dur msg)
      (funcall callback status resp tool-name dur msg req resp-pl))))

(defun mcpkit--handle-tasks-get (id params done-callback start-time)
  "Handle MCP `tasks/get' request for ID and PARAMS."
  (let* ((session-id (mcpkit--resolve-task-session-id))
         (task-id (and (listp params) (plist-get params :taskId)))
         (wait-p (and (listp params)
                      (let ((w (plist-get params :wait)))
                        (and w (not (eq w :json-false))))))
         (wait-ms (and (listp params) (plist-get params :waitMs)))
         (reply-err
          (lambda (code msg)
            (let ((dur (* (- (float-time) start-time) 1000.0)))
              (funcall done-callback 'error
                       (mcpkit--make-error-response id code msg)
                       "tasks/get" dur msg)))))
    (cond
     ((not mcpkit-enable-tasks)
      (funcall reply-err mcpkit-error-method-not-found
               "Method not found: tasks/get"))
     ((null session-id)
      (funcall reply-err mcpkit-error-invalid-params
               "Invalid params: task not found"))
     ((not (and (stringp task-id) (not (string-empty-p task-id))))
      (funcall reply-err mcpkit-error-invalid-params
               "Invalid params: missing or invalid taskId"))
     ((or wait-p (and (integerp wait-ms) (> wait-ms 0)))
      (let* ((req-secs (if (and (integerp wait-ms) (> wait-ms 0))
                           (/ wait-ms 1000.0)
                         mcpkit-task-wait-timeout))
             (timeout (min (max 0.01 req-secs)
                           (max 0.01 mcpkit-task-wait-timeout))))
        (mcpkit-tasks-await
         (mcpkit-tasks-default-store) session-id task-id
         (lambda (outcome task)
           (if (memq outcome '(:not-found :shutdown))
               (funcall reply-err mcpkit-error-invalid-params
                        "Invalid params: task not found")
             (let ((dur (* (- (float-time) start-time) 1000.0)))
               (funcall done-callback 'success
                        (mcpkit--make-success-response
                         id (mcpkit--task-ack-result task))
                        "tasks/get" dur nil))))
         timeout)))
     (t
      (let ((task (mcpkit-tasks-get (mcpkit-tasks-default-store)
                                    session-id task-id)))
        (if (null task)
            (funcall reply-err mcpkit-error-invalid-params
                     "Invalid params: task not found")
          (let ((dur (* (- (float-time) start-time) 1000.0)))
            (funcall done-callback 'success
                     (mcpkit--make-success-response
                      id (mcpkit--task-ack-result task))
                     "tasks/get" dur nil))))))))

(defun mcpkit--handle-tasks-cancel (id params done-callback start-time)
  "Handle MCP `tasks/cancel' request for ID and PARAMS."
  (let* ((session-id (mcpkit--resolve-task-session-id))
         (task-id (and (listp params) (plist-get params :taskId)))
         (reply-err
          (lambda (code msg)
            (let ((dur (* (- (float-time) start-time) 1000.0)))
              (funcall done-callback 'error
                       (mcpkit--make-error-response id code msg)
                       "tasks/cancel" dur msg)))))
    (cond
     ((not mcpkit-enable-tasks)
      (funcall reply-err mcpkit-error-method-not-found
               "Method not found: tasks/cancel"))
     ((null session-id)
      (funcall reply-err mcpkit-error-invalid-params
               "Invalid params: task not found"))
     ((not (and (stringp task-id) (not (string-empty-p task-id))))
      (funcall reply-err mcpkit-error-invalid-params
               "Invalid params: missing or invalid taskId"))
     (t
      (let ((task (mcpkit-tasks-cancel (mcpkit-tasks-default-store)
                                       session-id task-id
                                       "Cancelled by client")))
        (if (null task)
            (funcall reply-err mcpkit-error-invalid-params
                     "Invalid params: task not found")
          (let ((dur (* (- (float-time) start-time) 1000.0)))
            (funcall done-callback 'success
                     (mcpkit--make-success-response
                      id (mcpkit--task-ack-result task))
                     "tasks/cancel" dur nil))))))))

(defun mcpkit--handle-request-payload (body-string active-services done-callback)
  "Parse BODY-STRING and dispatch JSON-RPC request for ACTIVE-SERVICES.
Invoke DONE-CALLBACK with status, resp, tool-name, dur, msg, req, resp-pl."
  (let ((start-time (float-time))
        (request nil))
    (condition-case err
        (let* ((_ (setq request (mcpkit--parse-request body-string)))
               (id (plist-get request :id))
               (method (plist-get request :method))
               (params (plist-get request :params))
               (mcpkit--current-request-params params)
               (notification-p (not (plist-member request :id)))
               (inner-done
                (lambda (status resp tool-name dur msg &optional req resp-pl)
                  (mcpkit--invoke-done-callback
                   done-callback
                   status resp
                   tool-name
                   dur msg
                   (or req body-string)
                   (or resp-pl resp)))))
          (cond
           (notification-p
            (let ((dur (* (- (float-time) start-time) 1000.0)))
              (funcall inner-done 'notification nil method dur nil)))
           ((equal method "initialize")
            (let* ((dur (* (- (float-time) start-time) 1000.0))
                   (resp (mcpkit--handle-initialize id params)))
              (funcall inner-done 'success resp "initialize" dur nil)))
           ((equal method "server/discover")
            (let* ((dur (* (- (float-time) start-time) 1000.0))
                   (resp (mcpkit--handle-server-discover id params)))
              (funcall inner-done 'success resp "server/discover" dur nil)))
           ((equal method "tools/list")
            (let* ((dur (* (- (float-time) start-time) 1000.0))
                   (resp (mcpkit--handle-tools-list id active-services)))
              (funcall inner-done 'success resp "tools/list" dur nil)))
           ((equal method "tools/call")
            (mcpkit--handle-tools-call id params active-services inner-done start-time))
           ((equal method "tasks/get")
            (mcpkit--handle-tasks-get id params inner-done start-time))
           ((equal method "tasks/cancel")
            (mcpkit--handle-tasks-cancel id params inner-done start-time))
           ((equal method "prompts/list")
            (let* ((dur (* (- (float-time) start-time) 1000.0))
                   (resp (mcpkit--handle-prompts-list id active-services)))
              (funcall inner-done 'success resp "prompts/list" dur nil)))
           ((equal method "prompts/get")
            (mcpkit--handle-prompts-get id params active-services inner-done start-time))
           ((equal method "resources/list")
            (let* ((dur (* (- (float-time) start-time) 1000.0))
                   (resp (mcpkit--handle-resources-list id active-services)))
              (funcall inner-done 'success resp "resources/list" dur nil)))
           ((equal method "resources/templates/list")
            (let* ((dur (* (- (float-time) start-time) 1000.0))
                   (resp (mcpkit--handle-resources-templates-list id active-services)))
              (funcall inner-done 'success resp "resources/templates/list" dur nil)))
           ((equal method "resources/read")
            (let* ((dur (* (- (float-time) start-time) 1000.0))
                   (resp (mcpkit--handle-resources-read id params active-services))
                   (err (plist-get resp :error)))
              (funcall inner-done (if err 'error 'success) resp "resources/read" dur
                       (and err (plist-get err :message)))))
           (t
            (let* ((dur (* (- (float-time) start-time) 1000.0))
                   (msg (format "Method not found: %s" method))
                   (resp (mcpkit--make-error-response id mcpkit-error-method-not-found msg)))
              (funcall inner-done 'error resp (or method "-") dur msg)))))
      (error
       (let* ((dur (* (- (float-time) start-time) 1000.0))
              (parse-failure-p (or (memq (car err) '(json-error json-parse-error json-end-of-file json-trailing-content))
                                   (null request)))
              (method (and (listp request) (plist-get request :method)))
              (msg (if parse-failure-p
                       (format "Parse error: %s" (error-message-string err))
                     (format "Internal error handling %s: %S" (or method "-") err)))
              (resp (mcpkit--make-error-response
                     (and (listp request) (plist-get request :id))
                     (if parse-failure-p mcpkit-error-parse-error mcpkit-error-internal-error)
                     msg)))
         (mcpkit--invoke-done-callback done-callback 'error resp method dur msg body-string resp))))))

;;; Transport & Server Lifecycle

(defgroup mcpkit nil
  "Model Context Protocol service framework."
  :group 'tools
  :prefix "mcpkit-")

(defvar mcpkit--active-services nil
  "List of active service cons cells (SERVICE . ON-COLLISION).")

(defvar mcpkit--active-server nil
  "The shared live `ws-server' instance.")

(defvar mcpkit--active-port nil
  "Port number on which the shared MCP server is listening, or nil.")

(defcustom mcpkit-log-verbose nil
  "When non-nil, log full decoded arguments and encoded results in `mcpkit--log`."
  :type 'boolean
  :group 'mcpkit)

(defcustom mcpkit-log-buffer-name "*mcpkit-logs*"
  "Name of the centralized log buffer for mcpkit services."
  :type 'string
  :group 'mcpkit)

(defcustom mcpkit-log-split-services nil
  "When non-nil, mirror tool logs to per-service buffers.
Also mirrors to `mcpkit-log-buffer-name'."
  :type 'boolean
  :group 'mcpkit)

(defun mcpkit--service-active-p (svc)
  "Return non-nil if SVC is currently active."
  (and (mcpkit-service-p svc)
       (seq-some (lambda (entry) (eq (car entry) svc)) mcpkit--active-services)))

(defun mcpkit--service-for-tool (tool-name &optional active-services)
  "Find the `mcpkit-service' in ACTIVE-SERVICES owning TOOL-NAME.
Matches both un-namespaced and namespaced tool names."
  (let ((services (or active-services mcpkit--active-services))
        (name-str (if (symbolp tool-name) (symbol-name tool-name) (format "%s" tool-name))))
    (cl-some
     (lambda (entry)
       (let* ((svc (car entry))
              (collision (cdr entry))
              (svc-name (symbol-name (mcpkit-service-name svc))))
         (when (or (map-elt (mcpkit-service-tools svc) name-str)
                   (and (eq collision 'namespace)
                        (string-prefix-p (concat svc-name "__") name-str)
                        (map-elt (mcpkit-service-tools svc)
                                 (substring name-str (+ (length svc-name) 2)))))
           svc)))
     services)))

(defun mcpkit--payload-bytes (payload)
  "Calculate PAYLOAD byte size safely."
  (cond
   ((null payload) 0)
   ((stringp payload) (string-bytes payload))
   (t (condition-case nil
          (string-bytes (mcpkit--format-payload payload))
        (error 0)))))

(defun mcpkit--resolve-source-coordinates (tool is-rpc op-name)
  "Resolve source file, line, and function symbol for TOOL or RPC OP-NAME."
  (cond
   ;; 1. Registered tool with explicit source file and line
   ((and tool (mcpkit-tool-source-file tool) (mcpkit-tool-source-line tool))
    (let ((sfile (mcpkit-tool-source-file tool)))
      (list :file (file-name-nondirectory sfile)
            :path sfile
            :line (mcpkit-tool-source-line tool)
            :fn (intern (format "%s" (or op-name (mcpkit-tool-name tool)))))))
   ;; 2. Registered tool with handler function symbol
   ((and tool (mcpkit-tool-handler tool) (symbolp (mcpkit-tool-handler tool)))
    (let* ((fn (mcpkit-tool-handler tool))
           (loc (ignore-errors (find-function-noselect fn t))))
      (if (and loc (car loc) (cdr loc))
          (let ((buf (car loc)) (pos (cdr loc)))
            (with-current-buffer buf
              (list :file (and (buffer-file-name buf) (file-name-nondirectory (buffer-file-name buf)))
                    :path (buffer-file-name buf)
                    :line (line-number-at-pos pos)
                    :fn fn)))
        (when-let* ((hfile (find-lisp-object-file-name fn 'defun)))
          (list :file (file-name-nondirectory hfile)
                :path hfile
                :line nil
                :fn fn)))))
   ;; 3. RPC methods
   (is-rpc
    (let* ((target-fn (cond
                       ((equal op-name "initialize") #'mcpkit--handle-initialize)
                       ((equal op-name "server/discover") #'mcpkit--handle-server-discover)
                       ((equal op-name "tools/list") #'mcpkit--handle-tools-list)
                       ((equal op-name "tools/call") #'mcpkit--handle-tools-call)
                       ((equal op-name "prompts/list") #'mcpkit--handle-prompts-list)
                       ((equal op-name "prompts/get") #'mcpkit--handle-prompts-get)
                       ((equal op-name "resources/list") #'mcpkit--handle-resources-list)
                       ((equal op-name "resources/templates/list") #'mcpkit--handle-resources-templates-list)
                       ((equal op-name "resources/read") #'mcpkit--handle-resources-read)
                       ((equal op-name "tasks/get") #'mcpkit--handle-tasks-get)
                       ((equal op-name "tasks/cancel") #'mcpkit--handle-tasks-cancel)
                       ((and op-name (string-prefix-p "notifications/" op-name))
                        #'mcpkit--handle-request-payload)
                       (t #'mcpkit--log)))
           (loc (ignore-errors (find-function-noselect target-fn t))))
      (if (and loc (car loc) (cdr loc))
          (let ((buf (car loc)) (pos (cdr loc)))
            (with-current-buffer buf
              (list :file (and (buffer-file-name buf) (file-name-nondirectory (buffer-file-name buf)))
                    :path (buffer-file-name buf)
                    :line (line-number-at-pos pos)
                    :fn target-fn)))
        (let ((sfile (find-lisp-object-file-name target-fn 'defun)))
          (list :file (and sfile (file-name-nondirectory sfile))
                :path sfile
                :line nil
                :fn target-fn)))))
   ;; 4. Fallback to mcpkit--log definition
   (t
    (let ((loc (ignore-errors (find-function-noselect #'mcpkit--log t))))
      (if (and loc (car loc) (cdr loc))
          (let ((buf (car loc)) (pos (cdr loc)))
            (with-current-buffer buf
              (list :file (and (buffer-file-name buf) (file-name-nondirectory (buffer-file-name buf)))
                    :path (buffer-file-name buf)
                    :line (line-number-at-pos pos)
                    :fn 'mcpkit--log)))
        nil)))))

(defun mcpkit--log (status tool-name duration-ms err-msg &optional req-payload resp-payload)
  "Log request outcome STATUS, TOOL-NAME, DURATION-MS, and ERR-MSG.
REQ-PAYLOAD and RESP-PAYLOAD are optional request and response payloads logged
when `mcpkit-log-verbose' is non-nil.
Emits structured `logx' events categorized by subsystem."
  (let* ((dur-val (or duration-ms 0.0))
         (is-notification (eq status 'notification))
         (is-ok (or is-notification (member status '(success ok "success" "OK" notification 'notification))))
         (tool (and tool-name (mcpkit--find-tool (format "%s" tool-name) mcpkit--active-services)))
         (has-name (and tool-name (not (string-empty-p (format "%s" tool-name))) (not (equal (format "%s" tool-name) "-"))))
         (is-rpc (or (not has-name)
                     (member tool-name '("initialize" "server/discover" "tools/list"
                                         "prompts/list" "prompts/get"
                                         "resources/list" "resources/templates/list"
                                         "resources/read" "tasks/get" "tasks/cancel"))
                     (string-prefix-p "notifications/" (format "%s" (or tool-name "")))))
         (is-tool (and has-name (not is-rpc)))
         (tname (if has-name (format "%s" tool-name) "-"))
         (err (and err-msg (not (string-empty-p (format "%s" err-msg))) (format "%s" err-msg)))
         (in-bytes (mcpkit--payload-bytes req-payload))
         (out-bytes (mcpkit--payload-bytes resp-payload))
         (timestamp (format-time-string "%Y-%m-%d %H:%M:%S.%3N"))
         (status-str (cond (is-notification "NOTE") (is-ok "OK") (t "ERROR")))
         (err-str (if err (format " [error: %s]" err) ""))
         (req-str (if (and mcpkit-log-verbose req-payload)
                      (format " [req: %s]" (mcpkit--format-payload req-payload))
                    ""))
         (resp-str (if (and mcpkit-log-verbose resp-payload)
                       (format " [resp: %s]" (mcpkit--format-payload resp-payload))
                     ""))
         (log-line (format "[%s] %s %s %.2fms (in: %dB, out: %dB)%s%s%s\n"
                           timestamp status-str tname dur-val in-bytes out-bytes err-str req-str resp-str))
         (main-buf (or mcpkit-log-buffer-name "*mcpkit-logs*"))
         (buf-names (list main-buf))
         (src (mcpkit--resolve-source-coordinates tool is-rpc (and has-name tname)))
         (cat (if is-tool 'mcpkit-tool 'mcpkit-rpc))
         (op-label (cond
                    (is-notification (format "Notification %s" tname))
                    (is-tool (format "Tool %s" tname))
                    ((not (equal tname "-")) (format "RPC %s" tname))
                    (t "Request")))
         (log-msg (cond
                   (is-notification
                    (format "%s received in %.2fms (in: %dB)" op-label dur-val in-bytes))
                   (is-ok
                    (format "%s completed in %.2fms (in: %dB, out: %dB)" op-label dur-val in-bytes out-bytes))
                   (t
                    (format "%s failed in %.2fms (in: %dB, out: %dB): %s"
                            op-label dur-val in-bytes out-bytes (or err "unknown error"))))))
    (when (and mcpkit-log-split-services tool-name)
      (when-let* ((svc (mcpkit--service-for-tool tool-name)))
        (when-let* ((svc-buf (mcpkit-service-log-buffer-name svc)))
          (push svc-buf buf-names))))
    (seq-do
     (lambda (buf-name)
       (with-current-buffer (get-buffer-create buf-name)
         (goto-char (point-max))
         (insert log-line)))
     (delete-dups buf-names))
    (condition-case nil
        (let* ((lvl (if is-ok 'info 'error))
               (data (if is-ok
                         (list :tool (and is-tool tname)
                               :status (if is-notification "note" "ok")
                               :duration_ms dur-val
                               :input_bytes in-bytes
                               :output_bytes out-bytes
                               :req req-payload
                               :resp resp-payload)
                       (list :tool (and is-tool tname)
                             :status "error"
                             :duration_ms dur-val
                             :error err
                             :input_bytes in-bytes
                             :output_bytes out-bytes
                             :req req-payload
                             :resp resp-payload))))
          (when (fboundp 'logx--emit-event)
            (when (logx--level-enabled-p lvl cat)
              (logx--emit-event lvl cat log-msg src data))))
      (error nil))))

(defun mcpkit--effective-search-mode (headers &optional base-mode)
  "Return the search mode for a request carrying web-server HEADERS.
The `catalog=full' query parameter upgrades BASE-MODE (default
`mcpkit-search-mode') to `never' for that request, so clients that
snapshot `tools/list' (agent shells, static MCP configs) can opt into
the complete catalog per endpoint URL.  Any other value is ignored."
  (if (equal (cdr (assoc "catalog" headers)) "full")
      'never
    (or base-mode mcpkit-search-mode)))

(defun mcpkit--finish-http-connection (proc)
  "Close PROC and remove its request from its owning `ws-server'."
  (when (processp proc)
    (when-let* ((ender (plist-get (process-plist proc) :ender))
                ((process-live-p proc)))
      (ignore-errors (process-send-string proc ender)))
    (when-let* ((server (plist-get (process-plist proc) :server))
                ((eieio-object-p server))
                ((object-of-class-p server 'ws-server)))
      (setf (ws-requests server)
            (seq-remove (lambda (req) (eql proc (ws-process req)))
                        (ws-requests server))))
    (ignore-errors (delete-process proc))))

(defun mcpkit--handle-delete-request (proc headers)
  "Handle HTTP DELETE /mcp request on PROC using HEADERS."
  (let ((sid (mcpkit--session-id-from-headers headers)))
    (when (and (processp proc) (process-live-p proc))
      (cond
       ((or (null sid) (string-empty-p sid))
        (ws-response-header proc 400
                            '("Connection" . "close")
                            (cons "Content-Length" "0")))
       ((map-elt mcpkit--sessions sid)
        (mcpkit--delete-session sid)
        (ws-response-header proc 200
                            '("Connection" . "close")
                            (cons "Content-Length" "0")))
       (t
        (ws-response-header proc 404
                            '("Connection" . "close")
                            (cons "Content-Length" "0")))))))

(defun mcpkit--handle-request (request)
  "HTTP request handler called by `web-server' for REQUEST."
  (let ((proc (oref request process))
        (body (oref request body))
        (headers (oref request headers)))
    (cond
     ((assq :DELETE headers)
      (mcpkit--handle-delete-request proc headers))
     ((seq-some (lambda (m) (assq m headers)) '(:GET :HEAD :PUT :OPTIONS))
      ;; Streamable HTTP clients probe with GET for an SSE stream and retry;
      ;; decline with 405 instead of reporting a bogus JSON parse error.
      (when (and (processp proc) (process-live-p proc))
        (ws-response-header proc 405
                            '("Allow" . "POST")
                            '("Connection" . "close")
                            (cons "Content-Length" "0"))))
     (t
      (let* ((req-sid (mcpkit--session-id-from-headers headers))
             (session (and req-sid (mcpkit--lookup-session req-sid)))
             (mcpkit--current-session session)
             (mcpkit--invalid-session-header-p
              (and (stringp req-sid) (not (string-empty-p req-sid)) (null session)))
             (mcpkit--request-role (mcpkit--request-role-from-headers headers))
             (mcpkit--request-token (mcpkit--request-token-from-headers headers))
             (role-err (mcpkit--role-auth-error mcpkit--request-role
                                                mcpkit--request-token))
             (issued-cell (list nil))
             (mcpkit--issued-session-cell issued-cell)
             (mcpkit-search-mode (mcpkit--effective-search-mode headers))
             (responded nil)
             (kept-alive nil))
        (if role-err
            (let ((json-str (mcpkit--serialize-response
                             (mcpkit--make-error-response nil -32003 role-err))))
              (when (and (processp proc) (process-live-p proc))
                (ws-response-header
                 proc 403
                 '("Content-Type" . "application/json; charset=utf-8")
                 '("Connection" . "close")
                 (cons "Content-Length" (number-to-string (string-bytes json-str))))
                (process-send-string proc json-str))
              (mcpkit--log 'error nil 0.0 role-err body json-str))
          (mcpkit--handle-request-payload
         body
         mcpkit--active-services
         (lambda (status response-payload tool-name duration-ms err-msg &optional req-payload resp-payload)
           (unwind-protect
               (condition-case send-err
                   (let ((json-str (unless (eq status 'notification)
                                     (if (stringp response-payload)
                                         response-payload
                                       (mcpkit--serialize-response response-payload))))
                         (issued-sid (car issued-cell)))
                     (when (and (processp proc) (process-live-p proc))
                       (if (eq status 'notification)
                           (apply #'ws-response-header proc 202
                                  (delq nil
                                        (list '("Connection" . "close")
                                              (when issued-sid
                                                (cons "Mcp-Session-Id" issued-sid))
                                              (cons "Content-Length" "0"))))
                         (apply #'ws-response-header proc 200
                                (delq nil
                                      (list '("Content-Type" . "application/json; charset=utf-8")
                                            '("Connection" . "close")
                                            (when issued-sid
                                              (cons "Mcp-Session-Id" issued-sid))
                                            (cons "Content-Length"
                                                  (number-to-string (string-bytes json-str))))))
                         (process-send-string proc json-str)))
                     (mcpkit--log status tool-name duration-ms err-msg
                                  (or req-payload body)
                                  (if (eq status 'notification) "" (or resp-payload json-str))))
                 (error
                  (ignore-errors
                    (mcpkit--log 'error tool-name duration-ms
                                 (format "Client send error: %s" (error-message-string send-err))
                                 (or req-payload body) nil))))
             (setq responded t)
             (when kept-alive
               (mcpkit--finish-http-connection proc)))))
        (when (and (not role-err) (not responded))
          (setq kept-alive t)
          :keep-alive)))))))

;;;###autoload
(cl-defun mcpkit-start-service (name-or-service &key (on-collision 'namespace) port)
  "Start or merge SERVICE in `mcpkit--active-services'.
ON-COLLISION specifies how tool name collisions are handled:
\\='namespace (default) prefixes tools with `<service-name>__'.
\\='error signals `user-error' if an un-namespaced tool name collides."
  (interactive
   (list (intern (completing-read "Start MCP service: "
                                  (seq-map (lambda (e) (symbol-name (car e)))
                                           mcpkit-registry)))))
  (let ((svc (mcpkit-get-service name-or-service)))
    (unless svc
      (user-error "No service found for '%s'" name-or-service))
    (unless (mcpkit--service-active-p svc)
      (when (eq on-collision 'error)
        (let ((existing-tools (seq-map #'mcpkit-tool-name (mcpkit--normalize-tools mcpkit--active-services))))
          (maphash
           (lambda (tname _tool)
             (when (member tname existing-tools)
               (user-error "Tool name collision for '%s' when starting service '%s'"
                           tname (mcpkit-service-name svc))))
           (mcpkit-service-tools svc))))
      (push (cons svc on-collision) mcpkit--active-services)
      (mcpkit--invalidate-snapshots))
    (unless mcpkit--active-server
      (let* ((requested-port (or port (mcpkit-service-port svc) (and (boundp 'mcpkit-default-port) mcpkit-default-port) 8765))
             (listen-port (if (or (memq requested-port '(t free)) (eql requested-port 0))
                              (mcpkit-allocate-free-port)
                            requested-port))
             (log-buf (or mcpkit-log-buffer-name "*mcpkit-logs*"))
             (srv (ws-start (list (cons (lambda (_req) t) #'mcpkit--handle-request))
                            listen-port
                            log-buf
                            :host 'local))
             (proc (ignore-errors (ws-process srv))))
        (setq mcpkit--active-server srv
              mcpkit--active-port
              (if (processp proc)
                  (plist-get (process-contact proc t) :service)
                (or (ignore-errors (ws-port srv)) listen-port)))))
    (setf (mcpkit-service-server svc) mcpkit--active-server)
    svc))

;;;###autoload
(defun mcpkit-stop-service (name-or-service)
  "Stop SERVICE by removing it from `mcpkit--active-services'.
If no active services remain, close the underlying `ws-server' socket."
  (interactive
   (list (intern (completing-read "Stop MCP service: "
                                  (seq-map (lambda (e) (symbol-name (mcpkit-service-name (car e))))
                                           mcpkit--active-services)))))
  (let ((svc (mcpkit-get-service name-or-service)))
    (when (and svc (mcpkit--service-active-p svc))
      (setq mcpkit--active-services
            (seq-remove (lambda (entry) (eq (car entry) svc)) mcpkit--active-services))
      (setf (mcpkit-service-server svc) nil)
      (mcpkit--invalidate-snapshots)
      (when (and (null mcpkit--active-services) mcpkit--active-server)
        (ignore-errors (ws-stop mcpkit--active-server))
        (setq mcpkit--active-server nil
              mcpkit--active-port nil)))
    svc))

;;;###autoload
(defun mcpkit-active-port ()
  "Return the port the shared MCP server is listening on, or nil if not running.

Callers never choose the port directly (see `mcpkit-start-service'); this is
the way to discover it after the fact, e.g. for external bootstrapping via
`emacsclient --eval \"(mcpkit-active-port)\"'."
  (interactive)
  (when mcpkit--active-server
    (or mcpkit--active-port
        (let ((proc (ignore-errors (ws-process mcpkit--active-server))))
          (if (processp proc)
              (plist-get (process-contact proc t) :service)
            (ignore-errors (ws-port mcpkit--active-server)))))))

;;; Autostart

(defvar mcpkit-autostart-alist nil
  "Alist of (NAME-OR-SERVICE PREDICATE PORT ON-COLLISION) registrations.
Populated by `mcpkit-register-autostart' and consulted once by
`mcpkit-run-autostart'.")

(defvar mcpkit--autostart-ran nil
  "Non-nil once `mcpkit-run-autostart' has already run this session.
Guards against running twice: once from `after-init-hook' and once from
loading mcpkit itself, in case mcpkit is loaded lazily after init has
already completed.")

;;;###autoload
(cl-defun mcpkit-register-autostart (name-or-service &key predicate port on-collision)
  "Register NAME-OR-SERVICE to start automatically at startup.

PREDICATE is a function of no arguments consulted once, when autostart runs;
the service starts iff PREDICATE is nil or returns non-nil. This lets callers
gate autostart on arbitrary local policy (daemon name, hostname, etc.)
without mcpkit needing to know about it.

PORT and ON-COLLISION are forwarded to `mcpkit-start-service'. PORT defaults
to `t' (a fresh, OS-assigned port) rather than any service's configured
default, so that autostarted services never collide with each other or with
a fixed well-known port.

Registering is safe to call from `:init' / top-level configuration before
mcpkit has loaded; it only records the registration for `mcpkit-run-autostart'
to consult later."
  (setf (alist-get name-or-service mcpkit-autostart-alist nil nil #'equal)
        (list predicate port on-collision)))

;;;###autoload
(defun mcpkit-run-autostart ()
  "Start every service registered via `mcpkit-register-autostart'.
A registered service starts only when its predicate is nil or returns
non-nil. Runs at most once per Emacs session; safe to call more than once."
  (interactive)
  (unless mcpkit--autostart-ran
    (setq mcpkit--autostart-ran t)
    (seq-do
     (lambda (entry)
       (seq-let (name predicate port on-collision) entry
         (when (or (null predicate) (funcall predicate))
           (mcpkit-start-service name :port (or port t) :on-collision (or on-collision 'namespace)))))
     mcpkit-autostart-alist)))

;;;###autoload
(define-minor-mode mcpkit-mode
  "Global minor mode for `mcpkit' automatic service lifecycle.
When enabled, services registered in `mcpkit-autostart-alist' are automatically
started on `after-init-hook' (or immediately if Emacs has already initialized)."
  :global t
  :group 'mcpkit
  (if mcpkit-mode
      (if after-init-time
          (mcpkit-run-autostart)
        (add-hook 'after-init-hook #'mcpkit-run-autostart))
    (remove-hook 'after-init-hook #'mcpkit-run-autostart)))

;;; Tabulated List Mode

(defun mcpkit--service-list-entries ()
  "Generate entries list for `mcpkit-service-list-mode'."
  (seq-map
   (lambda (entry)
     (let* ((name-sym (car entry))
            (svc (cdr entry))
            (active-p (mcpkit--service-active-p svc))
            (status-str (if active-p "active" "inactive"))
            (port-str (if active-p
                          (number-to-string (or (mcpkit-active-port) 0))
                        "-"))
            (tools-str (number-to-string (hash-table-count (mcpkit-service-tools svc))))
            (desc (or (mcpkit-service-description svc) "")))
       (list name-sym
             (vector (symbol-name name-sym)
                     status-str
                     port-str
                     tools-str
                     desc))))
   mcpkit-registry))

(defvar-keymap mcpkit-service-list-mode-map
  :doc "Keymap for `mcpkit-service-list-mode'."
  :parent tabulated-list-mode-map
  "g" #'mcpkit-service-list-refresh
  "s" #'mcpkit-service-list-start-at-point
  "k" #'mcpkit-service-list-stop-at-point)

;;;###autoload
(define-derived-mode mcpkit-service-list-mode tabulated-list-mode "MCP-Services"
  "Major mode for browsing and managing MCP services.

\\{mcpkit-service-list-mode-map}"
  (setq tabulated-list-format
        [("Service" 20 t)
         ("Status" 10 t)
         ("Port" 8 (lambda (a b) (< (string-to-number (aref (cadr a) 2))
                                    (string-to-number (aref (cadr b) 2)))))
         ("Tools" 8 (lambda (a b) (< (string-to-number (aref (cadr a) 3))
                                     (string-to-number (aref (cadr b) 3)))))
         ("Description" 30 t)])
  (setq tabulated-list-padding 2)
  (setq tabulated-list-sort-key '("Service" . nil))
  (tabulated-list-init-header))

;;;###autoload
(defun mcpkit-service-list-refresh ()
  "Refresh the MCP service list buffer."
  (interactive)
  (when (derived-mode-p 'mcpkit-service-list-mode)
    (setq tabulated-list-entries (mcpkit--service-list-entries))
    (tabulated-list-print t)))

;;;###autoload
(defun mcpkit-service-list-start-at-point ()
  "Start the MCP service at point."
  (interactive)
  (when-let* ((id (tabulated-list-get-id)))
    (mcpkit-start-service id)
    (mcpkit-service-list-refresh)))

;;;###autoload
(defun mcpkit-service-list-stop-at-point ()
  "Stop the MCP service at point."
  (interactive)
  (when-let* ((id (tabulated-list-get-id)))
    (mcpkit-stop-service id)
    (mcpkit-service-list-refresh)))

;;;###autoload
(defun mcpkit-list-services ()
  "Display a tabulated list of registered MCP services."
  (interactive)
  (let ((buf (get-buffer-create "*mcpkit-services*")))
    (with-current-buffer buf
      (mcpkit-service-list-mode)
      (setq tabulated-list-entries (mcpkit--service-list-entries))
      (tabulated-list-print t))
    (display-buffer buf)
    buf))


;;; Lifecycle & Multi-Service Management

(defcustom mcpkit-default-port 8765
  "Default port for mcpkit HTTP server.
Can be set to an integer port number, or `free'/`t'/`0' to dynamically
allocate an unused port from the operating system."
  :type '(choice (integer :tag "Port number")
                 (const :tag "Dynamically allocate free port" free))
  :group 'mcpkit)

(defcustom mcpkit-service-modules
  '(mcpkit-emacs mcpkit-editing mcpkit-org)
  "List of MCP service modules to require when loading all services.
External packages can contribute services via `mcpkit-provider-functions'.
Explicitly configured module lists remain supported."
  :type '(repeat symbol)
  :group 'mcpkit)

;;;###autoload
(defun mcpkit-allocate-free-port ()
  "Return a free local TCP port allocated by the operating system."
  (let ((proc (make-network-process :name " mcpkit-port-probe"
                                    :server t :host 'local
                                    :service t :noquery t
                                    :family 'ipv4)))
    (unwind-protect
        (process-contact proc :service)
      (delete-process proc))))

;;;###autoload
(cl-defun mcpkit-load-all-services (&optional (modules mcpkit-service-modules modules-p))
  "Load all MCP service MODULES and register their tools.
MODULES defaults to `mcpkit-service-modules'. Does NOT modify `load-path'."
  (interactive)
  (let ((mods (if modules-p modules mcpkit-service-modules)))
    (dolist (mod mods)
      (require mod nil t)))
  (when (and (fboundp 'mcpkit-editing-register-tools)
             (fboundp 'mcpkit-get-service)
             (mcpkit-get-service 'emacs))
    (mcpkit-editing-register-tools 'emacs))
  (mapcar #'car (and (boundp 'mcpkit-registry) mcpkit-registry)))

;;;###autoload
(cl-defun mcpkit-start-all-services (&optional port &key (on-collision 'namespace) (modules mcpkit-service-modules modules-p))
  "Start all registered MCP services on PORT under ON-COLLISION policy.
Loads MODULES (defaulting to `mcpkit-service-modules') first.
PORT defaults to `mcpkit-default-port'. If PORT is `\='free', `0', or `t',
a fresh free port is dynamically allocated. If the server is already active
on a different port, it is stopped first so it can restart cleanly on the
new port."
  (interactive
   (list (when current-prefix-arg
           (read-number "Start MCP server on port (0 for free OS port): " 0))))
  (if modules-p
      (mcpkit-load-all-services modules)
    (unless (and (boundp 'mcpkit-registry) mcpkit-registry)
      (mcpkit-load-all-services)))
  (let* ((target-port (cond
                       ((or (eq port 'free) (eq port t) (equal port 0))
                        (mcpkit-allocate-free-port))
                       ((and (null port) (memq mcpkit-default-port '(free t 0)))
                        (mcpkit-allocate-free-port))
                       ((numberp port) port)
                       (t (or mcpkit-default-port 8765))))
         (current-port (ignore-errors (mcpkit-active-port))))
    (when (and current-port (not (= current-port target-port)))
      (mcpkit-stop-all-services))
    (dolist (svc-entry (and (boundp 'mcpkit-registry) mcpkit-registry))
      (let* ((service (cdr svc-entry))
             (predicate (mcpkit-service-enabled-predicate service)))
        (condition-case err
            (when (or (null predicate) (funcall predicate))
              (mcpkit-start-service service :port target-port :on-collision on-collision))
          (error (logx-warn :cat 'mcpkit
                            :msg (format "Skipping service %s: %s"
                                         (car svc-entry) (error-message-string err)))))))
    (let ((active (mcpkit-active-port)))
      (logx-info :cat 'mcpkit
                 :msg (format "MCPKit active on port %s with %d services"
                              active
                              (length (and (boundp 'mcpkit--active-services) mcpkit--active-services)))
                 :port active
                 :services (length (and (boundp 'mcpkit--active-services) mcpkit--active-services)))
      (when (or debug-on-error init-file-debug)
        (message "[mcpkit]: active on port %s with %d services"
                 active (length (and (boundp 'mcpkit--active-services) mcpkit--active-services))))
      active)))

;;;###autoload
(defun mcpkit-stop-all-services ()
  "Conversely stop all active MCP services and shut down the HTTP server."
  (interactive)
  (when (fboundp 'mcpkit-tasks-shutdown)
    (mcpkit-tasks-shutdown (mcpkit-tasks-default-store)))
  (when (hash-table-p mcpkit--sessions)
    (clrhash mcpkit--sessions))
  (when (boundp 'mcpkit--active-services)
    (let ((active (copy-sequence mcpkit--active-services)))
      (dolist (entry active)
        (let ((svc (car entry)))
          (when svc
            (mcpkit-stop-service (mcpkit-service-name svc))))))
    (when (and (boundp 'mcpkit--active-server) mcpkit--active-server)
      (ignore-errors (ws-stop mcpkit--active-server))
      (setq mcpkit--active-server nil))
    (setq mcpkit--active-port nil
          mcpkit--active-services nil)
    t))

;;;###autoload
(cl-defun mcpkit-restart-all-services (&optional port &key (modules mcpkit-service-modules modules-p))
  "Restart all MCP services, optionally migrating to a new/free PORT."
  (interactive
   (list (when current-prefix-arg
           (read-number "Restart MCP server on port (0 for free OS port): " 0))))
  (mcpkit-stop-all-services)
  (if modules-p
      (mcpkit-start-all-services port :modules modules)
    (mcpkit-start-all-services port)))

;;;###autoload
(defun mcpkit-services-status ()
  "Display the status of all registered MCP services in a tabulated list.
Convenience command that loads all services and invokes `mcpkit-list-services'."
  (interactive)
  (mcpkit-load-all-services)
  (mcpkit-list-services))

(provide 'mcpkit)
;;; mcpkit.el ends here
