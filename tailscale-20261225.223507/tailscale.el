;;; tailscale.el --- Tailscale CLI integration and network control -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1") (logx "0.2.0"))
;; Keywords: comm, hardware, network, tools
;; URL: https://github.com/tychoish/tailscale.el

;;; Commentary:
;; Tailscale network status inspection, node IP copying, account switching,
;; file sending (Taildrop), and daemon connect/disconnect controls.
;;
;; Also provides reusable tailnet primitives for other packages: the
;; local node's Tailscale IPv4 address and MagicDNS name, a CGNAT
;; (100.64.0.0/10) address predicate, and `tailscale serve' controls.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'logx)
(require 'map)
(require 'seq)
(require 'subr-x)

(defgroup tailscale nil
  "Tailscale network management and inspection."
  :group 'network
  :group 'tools)

(defcustom tailscale-cli-executable "tailscale"
  "Path to the `tailscale' CLI executable."
  :type 'string
  :group 'tailscale)

(defun tailscale--exec (&rest args)
  "Execute `tailscale' CLI with ARGS synchronously and return output string."
  (unless (executable-find tailscale-cli-executable t)
    (user-error "Executable `%s' not found" tailscale-cli-executable))
  (with-output-to-string
    (with-current-buffer standard-output
      (apply #'call-process tailscale-cli-executable nil t nil args))))

(defun tailscale-status-json ()
  "Query `tailscale status --json' and return parsed alist."
  (let ((output (tailscale--exec "status" "--json")))
    (when (and output (not (string-empty-p output)))
      (ignore-errors (json-parse-string output :object-type 'alist :array-type 'list)))))

(defun tailscale-nodes ()
  "Return list of node alists for self and peers from `tailscale status --json'."
  (let* ((data (tailscale-status-json))
         (self (map-elt data 'Self))
         (peers (map-elt data 'Peer))
         (result nil))
    (when self
      (push self result))
    (cond
     ((hash-table-p peers)
      (maphash (lambda (_k peer) (push peer result)) peers))
     ((listp peers)
      (dolist (pair peers)
        (when (consp pair)
          (push (cdr pair) result)))))
    (nreverse result)))

;;;###autoload
(defun tailscale-status ()
  "Display interactive Tailscale network status buffer."
  (interactive)
  (let ((buf (get-buffer-create "*Tailscale Status*"))
        (data (tailscale-status-json)))
    (unless data
      (user-error "Failed to retrieve Tailscale status"))
    (with-current-buffer buf
      (read-only-mode -1)
      (erase-buffer)
      (let* ((self (map-elt data 'Self))
             (dns-suffix (map-elt data 'MagicDNSSuffix))
             (current-tailnet (map-elt (map-elt data 'CurrentTailnet) 'Name))
             (peers (map-elt data 'Peer)))
        (insert "= Tailscale Network Status =\n\n")
        (when current-tailnet
          (insert (format "Tailnet:      %s\n" current-tailnet)))
        (when dns-suffix
          (insert (format "MagicDNS:     %s\n" dns-suffix)))
        (when self
          (insert (format "Local Host:   %s (%s)\n"
                          (map-elt self 'HostName)
                          (string-join (map-elt self 'TailscaleIPs) ", "))))
        (insert "\n-- Peers --\n\n")
        (let ((peer-list (cond
                          ((hash-table-p peers)
                           (let (acc) (maphash (lambda (_k v) (push v acc)) peers) (nreverse acc)))
                          ((listp peers)
                           (mapcar #'cdr peers)))))
          (if peer-list
              (dolist (peer peer-list)
                (let ((name (map-elt peer 'HostName))
                      (ips (string-join (map-elt peer 'TailscaleIPs) ", "))
                      (online (map-elt peer 'Online))
                      (os (map-elt peer 'OS)))
                  (insert (format "%-20s  %-10s  %-8s  %s\n"
                                  name
                                  (if (eq online t) "online" "offline")
                                  (or os "")
                                  ips))))
            (insert "No peers found.\n"))))
      (tailscale-mode))
    (display-buffer buf)))
;;;###autoload
(defun tailscale-connect ()
  "Connect Tailscale daemon (`tailscale up')."
  (interactive)
  (logx-echo "tailscale: Connecting...")
  (let* ((output (string-trim (tailscale--exec "up")))
         (msg (if (string-empty-p output) "Connected" output)))
    (logx-info :cat 'tailscale :msg msg :echo t)))

;;;###autoload
(defun tailscale-disconnect ()
  "Disconnect Tailscale daemon (`tailscale down')."
  (interactive)
  (logx-echo "tailscale: Disconnecting...")
  (let* ((output (string-trim (tailscale--exec "down")))
         (msg (if (string-empty-p output) "Disconnected" output)))
    (logx-info :cat 'tailscale :msg msg :echo t)))

;;;###autoload
(defun tailscale-copy-ip ()
  "Select a Tailscale node interactively and copy its IP to the kill ring."
  (interactive)
  (let* ((nodes (tailscale-nodes))
         (choices (mapcar (lambda (n)
                            (cons (format "%s (%s)" (map-elt n 'HostName)
                                          (car (map-elt n 'TailscaleIPs)))
                                  (car (map-elt n 'TailscaleIPs))))
                          nodes))
         (selected (completing-read "Node IP to copy: " choices nil t))
         (ip (cdr (assoc selected choices))))
    (when ip
      (kill-new ip)
      (logx-info :cat 'tailscale
                 :msg (format "Copied IP %s to kill ring" ip)
                 :ip ip
                 :echo t))))

;;;###autoload
(defun tailscale-file-send (file target-node)
  "Send FILE to TARGET-NODE via Taildrop (`tailscale file cp')."
  (interactive
   (list (read-file-name "File to send via Taildrop: ")
         (completing-read "Target Tailnet Node: "
                          (mapcar (lambda (n) (symbol-name (map-elt n 'HostName)))
                                  (seq-filter (lambda (n) (eq (map-elt n 'Online) t))
                                              (tailscale-nodes))))))
  (unless (file-exists-p file)
    (user-error "File `%s' does not exist" file))
  (let ((name (file-name-nondirectory file)))
    (logx-echo "tailscale: Sending %s to %s..." name target-node)
    (make-process
     :name "tailscale-file-send"
     :buffer "*tailscale-file-send*"
     :command (list tailscale-cli-executable "file" "cp"
                    (expand-file-name file) (format "%s:" target-node))
     :sentinel (lambda (proc _event)
                 (when (memq (process-status proc) '(exit signal))
                   (let ((status (process-exit-status proc)))
                     (if (= status 0)
                         (logx-info :cat 'tailscale.taildrop
                                    :msg (format "Sent %s to %s via Taildrop"
                                                 name target-node)
                                    :file name
                                    :target target-node
                                    :echo t)
                       (logx-error :cat 'tailscale.taildrop
                                   :msg (format "Failed to send %s to %s via Taildrop"
                                                name target-node)
                                   :file name
                                   :target target-node
                                   :exit-status status
                                   :echo t))))))))

;;; Tailnet primitives

(defun tailscale--self ()
  "Return the Self node alist from `tailscale status --json'.
Return nil when the CLI is unavailable or reports no Self node."
  (ignore-error user-error
    (map-elt (tailscale-status-json) 'Self)))

(defun tailscale-self-ipv4 ()
  "Return the first IPv4 address of the local Tailscale node.
The address is a dotted-quad string taken from Self.TailscaleIPs.
Return nil when no IPv4 address is present or Tailscale is
unavailable."
  (when-let* ((self (tailscale--self))
              (ips (map-elt self 'TailscaleIPs)))
    (seq-find #'tailscale--ipv4-string-p ips)))

(defun tailscale-magicdns-name ()
  "Return the MagicDNS name of the local Tailscale node.
The trailing dot of Self.DNSName is removed.  Return nil when the
name is absent or Tailscale is unavailable."
  (when-let* ((self (tailscale--self))
              (name (map-elt self 'DNSName))
              ((stringp name))
              (stripped (string-remove-suffix "." name))
              ((not (string-empty-p stripped))))
    stripped))

(defun tailscale--octet-p (value)
  "Return non-nil when VALUE is an integer in the range 0-255."
  (and (natnump value) (<= value 255)))

(defun tailscale--parse-ipv4-string (addr)
  "Parse dotted-quad ADDR into a list of four octets, or nil."
  (when-let* (((stringp addr))
              (parts (split-string addr "\\."))
              ((= (length parts) 4))
              ((seq-every-p (lambda (part)
                              (string-match-p "\\`[0-9]\\{1,3\\}\\'" part))
                            parts))
              (octets (seq-map #'string-to-number parts))
              ((seq-every-p #'tailscale--octet-p octets)))
    octets))

(defun tailscale--ipv4-string-p (addr)
  "Return non-nil when ADDR is a well-formed dotted-quad IPv4 string."
  (and (tailscale--parse-ipv4-string addr) t))

(defun tailscale--address-octets (addr)
  "Return the four IPv4 octets of ADDR as a list, or nil.
ADDR is a dotted-quad string or a 4- or 5-element vector as
returned by `process-contact'; a trailing port element is ignored."
  (cond
   ((stringp addr) (tailscale--parse-ipv4-string addr))
   ((and (vectorp addr) (memq (length addr) '(4 5)))
    (when-let* ((octets (append (seq-take addr 4) nil))
                ((seq-every-p #'tailscale--octet-p octets)))
      octets))))

(defun tailscale-cgnat-address-p (addr)
  "Return non-nil when ADDR is in the CGNAT range 100.64.0.0/10.
ADDR is a dotted-quad IPv4 string, or a 4- or 5-element vector as
returned by `process-contact' with :remote (the port is ignored).
Malformed input yields nil.  This is a pure function; it does not
invoke the Tailscale CLI."
  (pcase (tailscale--address-octets addr)
    (`(100 ,second ,_ ,_) (<= 64 second 127))))

(defun tailscale--valid-port-p (port)
  "Return non-nil when PORT is an integer TCP port in 1-65535."
  (and (integerp port) (<= 1 port 65535)))

(defun tailscale--serve-start-args (port &optional path)
  "Return the CLI argument list to serve local PORT, optionally at PATH."
  (append '("serve" "--bg")
          (when (and path (not (string-empty-p path)))
            (list "--set-path" path))
          (list (format "http://127.0.0.1:%d" port))))

;;;###autoload
(defun tailscale-serve-start (port &optional path)
  "Expose local HTTP PORT on the tailnet via `tailscale serve --bg'.
When PATH is non-nil and non-empty, mount the proxy at PATH with
`--set-path'.  Return the CLI output string."
  (interactive
   (list (read-number "Local port to serve: ")
         (let ((path (read-string "Mount path (empty for /): ")))
           (unless (string-empty-p path) path))))
  (unless (tailscale--valid-port-p port)
    (user-error "Invalid port: %S" port))
  (let* ((output (apply #'tailscale--exec
                        (tailscale--serve-start-args port path)))
         (trimmed (string-trim output))
         (msg (if (string-empty-p trimmed)
                  (format "Serving http://127.0.0.1:%d" port)
                trimmed)))
    (logx-info :cat 'tailscale.serve
               :msg msg
               :port port
               :path path
               :echo t)
    output))

;;;###autoload
(defun tailscale-serve-reset ()
  "Remove all `tailscale serve' configuration (`tailscale serve reset').
Return the CLI output string."
  (interactive)
  (let* ((output (tailscale--exec "serve" "reset"))
         (trimmed (string-trim output))
         (msg (if (string-empty-p trimmed)
                  "Serve configuration reset"
                trimmed)))
    (logx-info :cat 'tailscale.serve :msg msg :echo t)
    output))

;;;###autoload
(defun tailscale-serve-status ()
  "Return `tailscale serve status --json' parsed as an alist.
Return nil when there is no serve configuration or the output
cannot be parsed.  Interactively, display a short summary."
  (interactive)
  (let* ((output (string-trim (tailscale--exec "serve" "status" "--json")))
         (data (unless (string-empty-p output)
                 (ignore-errors
                   (json-parse-string output
                                      :object-type 'alist
                                      :array-type 'list)))))
    (when (called-interactively-p 'interactive)
      (logx-echo "tailscale: %s" (tailscale--serve-status-summary data)))
    data))

(defun tailscale--serve-status-summary (data)
  "Return a one-line summary string of serve status DATA."
  (if-let* ((web (map-elt data 'Web)))
      (format "Serving: %s"
              (string-join (seq-map (lambda (entry) (format "%s" (car entry)))
                                    web)
                           ", "))
    "No serve configuration"))

(defvar-keymap tailscale-mode-map
  :doc "Keymap for `tailscale-mode'."
  "g" #'tailscale-status
  "c" #'tailscale-connect
  "d" #'tailscale-disconnect
  "y" #'tailscale-copy-ip
  "f" #'tailscale-file-send)
;;;###autoload
(define-derived-mode tailscale-mode special-mode "Tailscale"
  "Major mode for inspecting Tailscale network status."
  (setq buffer-read-only t))

(provide 'tailscale)
;;; tailscale.el ends here
