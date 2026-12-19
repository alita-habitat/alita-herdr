;;; herdr-transport.el --- Herdr Core process and framed transport -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; This layer owns the `hc connect' process, framed wire codec, Channel 0
;; JSON-RPC correlation and per-stream delivery.  It deliberately uses the
;; official stdio relay instead of opening the Core Unix socket directly.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)

(define-error 'herdr-transport-error "Herdr transport error")
(define-error 'herdr-transport-state-error
  "Invalid Herdr transport state"
  'herdr-transport-error)
(define-error 'herdr-transport-unconfigured
  "Herdr transport port is not configured"
  'herdr-transport-error)
(define-error 'herdr-transport-startup-error
  "Herdr transport could not establish an `hc connect' session"
  'herdr-transport-error)
(define-error 'herdr-transport-frame-error
  "Malformed Herdr frame"
  'herdr-transport-error)
(define-error 'herdr-transport-protocol-error
  "Herdr Core protocol error"
  'herdr-transport-error)
(define-error 'herdr-transport-incompatible
  "Herdr Core is incompatible with this frontend"
  'herdr-transport-error)
(define-error 'herdr-transport-too-old
  "Herdr Core is too old"
  'herdr-transport-incompatible)
(define-error 'herdr-transport-newer-generation
  "Herdr Core API generation is newer than this frontend"
  'herdr-transport-incompatible)
(define-error 'herdr-transport-missing-methods
  "Herdr Core lacks required methods"
  'herdr-transport-incompatible)
(define-error 'herdr-transport-rpc-error
  "Herdr Core returned a JSON-RPC error"
  'herdr-transport-error)
(define-error 'herdr-transport-request-timeout
  "Herdr Core request timed out"
  'herdr-transport-error)
(define-error 'herdr-transport-lost
  "Herdr Core connection was lost"
  'herdr-transport-error)

(defconst herdr-transport-frame-header-size 9
  "Size of the authoritative Herdr frame header.")

(defconst herdr-transport--startup-home
  (file-name-as-directory (expand-file-name "~"))
  "Home directory used when Emacs abbreviates a process working directory.")

(defconst herdr-transport-frame-max-payload (* 16 1024 1024)
  "Largest accepted framed payload in bytes.")

(defconst herdr-transport-frame-data 0 "Herdr DATA frame kind.")
(defconst herdr-transport-frame-credit 1 "Herdr CREDIT frame kind.")
(defconst herdr-transport-frame-close 2 "Herdr CLOSE frame kind.")
(defconst herdr-transport-frame-resize 3 "Herdr RESIZE frame kind.")
(defconst herdr-transport-frame-focus 4 "Herdr FOCUS frame kind.")
(defconst herdr-transport-frame-facts 5 "Herdr FACTS frame kind.")
(defconst herdr-transport-frame-automatic-input 6
  "Herdr AUTOMATIC_INPUT frame kind.")
(defconst herdr-transport-frame-size-control 7
  "Herdr SIZE_CONTROL frame kind.")

(defconst herdr-transport-api-generation 1
  "Herdr API generation implemented by Herdr App 0.1.21.")

(defconst herdr-transport-minimum-core-version "0.1.11"
  "Oldest Core version required by Herdr App 0.1.21.")

(defconst herdr-transport-required-methods
  '("terminal.run"
    "terminal.list"
    "terminal.kill"
    "terminal.label"
    "terminal.attach"
    "terminal.keep"
    "doc.get"
    "doc.set"
    "events.subscribe"
    "machine.list")
  "Core methods required by the Herdr Emacs frontend.")

(defconst herdr-transport-callback-kinds
  '(message closed error)
  "Control ingress callback ports exposed by the transport layer.")

(defconst herdr-transport-kind-names
  '((0 . data)
    (1 . credit)
    (2 . close)
    (3 . resize)
    (4 . focus)
    (5 . facts)
    (6 . automatic-input)
    (7 . size-control))
  "Numeric frame kinds and their stable names.")

(cl-defstruct (herdr-transport
               (:constructor herdr-transport--make))
  id
  state
  connection-generation
  request-port
  send-port
  callback-ports
  process
  receive-buffer
  (frames-consumed 0)
  phase
  pending-requests
  next-request-id
  channel-handlers
  early-frames
  channels
  last-error
  hello
  expected-core-id
  core-generation
  core-version
  stop-requested
  filter-error
  callback-error
  read-buffer
  error-buffer
  retry-failures
  hc-path
  start-timeout)

(cl-defstruct (herdr-transport-request
               (:constructor herdr-transport--request-make))
  id
  status
  result
  error)

(defvar herdr-transport--live-transports nil
  "Live transport records that must be terminated when Emacs exits.")

(defun herdr-transport--process-directory ()
  "Return an absolute existing working directory for `hc connect'.

Emacs can store `default-directory' as `~/...'.  Expanding that form
after a caller changes HOME resolves against the wrong directory, while
`make-process' rejects the unexpanded form."
  (let* ((directory
          (cond
           ((string= default-directory "~")
            herdr-transport--startup-home)
           ((string-prefix-p "~/" default-directory)
            (expand-file-name
             (substring default-directory 2)
             herdr-transport--startup-home))
           (t
            (expand-file-name default-directory))))
         (directory (file-name-as-directory directory)))
    (if (file-directory-p directory)
        directory
      temporary-file-directory)))

(defun herdr-transport-create (&optional id)
  "Create a disconnected transport record named ID.

Creation performs no network or subprocess work."
  (herdr-transport--make
   :id (or id (gensym "herdr-transport-"))
   :state 'disconnected
   :connection-generation 0
   :request-port nil
   :send-port nil
   :callback-ports nil
   :process nil
   :receive-buffer ""
   :phase 'disconnected
   :pending-requests (make-hash-table :test #'eql)
   :next-request-id 1
   :channel-handlers (make-hash-table :test #'eql)
   :early-frames (make-hash-table :test #'eql)
   :channels (make-hash-table :test #'eql)
   :retry-failures 0))

(defun herdr-transport--require-state (transport states operation)
  "Require TRANSPORT to be in one of STATES for OPERATION."
  (unless (memq (herdr-transport-state transport) states)
    (signal 'herdr-transport-state-error
            (list operation (herdr-transport-state transport) states))))

(defun herdr-transport-connected (transport)
  "Mark TRANSPORT connected after protocol handshake."
  (herdr-transport--require-state transport '(connecting) 'connected)
  (setf (herdr-transport-state transport) 'connected)
  transport)

(defun herdr-transport--u32le-decode (bytes offset)
  "Decode a little-endian u32 from BYTES at OFFSET."
  (logior (aref bytes offset)
          (ash (aref bytes (+ offset 1)) 8)
          (ash (aref bytes (+ offset 2)) 16)
          (ash (aref bytes (+ offset 3)) 24)))

(defun herdr-transport-u32le-bytes (value)
  "Encode non-negative u32 VALUE as four little-endian bytes."
  (unless (and (integerp value) (<= 0 value #xffffffff))
    (signal 'herdr-transport-frame-error
            (list "u32 value is out of range" value)))
  (unibyte-string (logand value #xff)
                  (logand (ash value -8) #xff)
                  (logand (ash value -16) #xff)
                  (logand (ash value -24) #xff)))

(defun herdr-transport-u16le-bytes (value)
  "Encode non-negative u16 VALUE as two little-endian bytes."
  (unless (and (integerp value) (<= 0 value #xffff))
    (signal 'herdr-transport-frame-error
            (list "u16 value is out of range" value)))
  (unibyte-string (logand value #xff)
                  (logand (ash value -8) #xff)))

(defun herdr-transport--binary (value)
  "Return VALUE as a unibyte string encoded from UTF-8 when needed."
  (unless (stringp value)
    (signal 'herdr-transport-frame-error
            (list "Frame payload must be a string" value)))
  (if (multibyte-string-p value)
      (encode-coding-string value 'utf-8)
    value))

(defun herdr-transport-frame-encode (channel kind payload)
  "Encode PAYLOAD as a Herdr frame for CHANNEL and KIND."
  (let ((bytes (herdr-transport--binary payload)))
    (unless (and (integerp channel) (<= 0 channel #xffffffff))
      (signal 'herdr-transport-frame-error
              (list "Invalid Herdr channel" channel)))
    (unless (and (integerp kind) (<= 0 kind 255))
      (signal 'herdr-transport-frame-error
              (list "Invalid Herdr frame kind" kind)))
    (when (> (length bytes) herdr-transport-frame-max-payload)
      (signal 'herdr-transport-frame-error
              (list "Herdr frame payload exceeds 16 MiB"
                    (length bytes))))
    (concat (herdr-transport-u32le-bytes channel)
            (unibyte-string kind)
            (herdr-transport-u32le-bytes (length bytes))
            bytes)))

(defun herdr-transport-frame-decode-header (header)
  "Decode a nine-byte Herdr HEADER.
Return a list of (CHANNEL KIND LENGTH)."
  (unless (and (stringp header)
               (= (length header) herdr-transport-frame-header-size))
    (signal 'herdr-transport-frame-error
            (list "Frame header must be 9 bytes" header)))
  (let ((length (herdr-transport--u32le-decode header 5)))
    (when (> length herdr-transport-frame-max-payload)
      (signal 'herdr-transport-frame-error
              (list "Herdr frame payload exceeds 16 MiB" length)))
    (list (herdr-transport--u32le-decode header 0)
          (aref header 4)
          length)))

(defun herdr-transport-kind-name (kind)
  "Return the stable symbol name for numeric frame KIND."
  (cdr (assq kind herdr-transport-kind-names)))

(defun herdr-transport-json-get (object key)
  "Read KEY from parsed JSON OBJECT.
Both string-keyed alists from `json-parse-string' and symbol-keyed Lisp
objects are accepted."
  (cond
   ((not (listp object)) nil)
   ((assoc-string key object) (cdr (assoc-string key object)))
   ((and (symbolp (car-safe object))
         (plist-member object (intern (concat ":" key))))
    (plist-get object (intern (concat ":" key))))
   (t nil)))

(defun herdr-transport--json-error-p (value)
  "Return non-nil when VALUE is a non-null JSON-RPC error."
  (and value (not (eq value :null))))

(defun herdr-transport--normalize-json (value)
  "Return VALUE with object keys accepted by `json-serialize'."
  (cond
   ((vectorp value)
    (vconcat (mapcar #'herdr-transport--normalize-json value)))
   ((and (listp value) value (consp (car value)))
    (mapcar
     (lambda (pair)
       (let ((key (car pair)))
         (cons (if (stringp key) (intern key) key)
               (herdr-transport--normalize-json (cdr pair)))))
     value))
   (t value)))

(defun herdr-transport-json-serialize (value)
  "Serialize VALUE as compact JSON accepted by Herdr Core."
  (json-serialize (herdr-transport--normalize-json value)
                  :null-object :null
                  :false-object :false))

(defun herdr-transport--parse-json (text)
  "Parse TEXT as one UTF-8 JSON value."
  (json-parse-string
   (if (multibyte-string-p text)
       text
     (decode-coding-string text 'utf-8))
   :object-type 'alist
   :array-type 'array
   :null-object :null
   :false-object :false))

(defun herdr-transport-json-result (reply)
  "Return REPLY's result, or signal its JSON-RPC error."
  (let ((error-object (herdr-transport-json-get reply "error")))
    (if (herdr-transport--json-error-p error-object)
        (signal 'herdr-transport-rpc-error (list error-object))
      (herdr-transport-json-get reply "result"))))

(defun herdr-transport--version-parts (version)
  "Return VERSION as a three-part numeric tuple."
  (let ((text (if (stringp version) version "")))
    (if (string-match
         "\\([0-9]+\\)\\.\\([0-9]+\\)\\.\\([0-9]+\\)" text)
        (mapcar (lambda (index)
                  (string-to-number (match-string index text)))
                '(1 2 3))
      '(0 0 0))))

(defun herdr-transport--version-less-p (left right)
  "Return non-nil when semantic version LEFT is older than RIGHT."
  (let ((a (herdr-transport--version-parts left))
        (b (herdr-transport--version-parts right)))
    (while (and a b (equal (car a) (car b)))
      (setq a (cdr a)
            b (cdr b)))
    (if (and a b)
        (< (car a) (car b))
      nil)))

(defun herdr-transport-validate-hello (hello)
  "Validate HELLO against the Herdr App 0.1.21 contract.
Check API generation, minimum Core version and required methods."
  (unless (listp hello)
    (signal 'herdr-transport-protocol-error
            (list "HELLO result is not a JSON object" hello)))
  (let ((generation (herdr-transport-json-get hello "generation"))
        (version (herdr-transport-json-get hello "version"))
        (methods (herdr-transport-json-get hello "methods")))
    (cond
     ((not (and (integerp generation)
                (= generation herdr-transport-api-generation)))
      (if (and (integerp generation)
               (> generation herdr-transport-api-generation))
          (signal 'herdr-transport-newer-generation
                  (list generation herdr-transport-api-generation))
        (signal 'herdr-transport-too-old
                (list "API generation" generation
                      herdr-transport-api-generation))))
     ((or (not (stringp version))
          (herdr-transport--version-less-p
           version herdr-transport-minimum-core-version))
      (signal 'herdr-transport-too-old
              (list "Core version" version
                    herdr-transport-minimum-core-version)))
     (t
      (let ((available (and (vectorp methods) (append methods nil))))
        (unless (vectorp methods)
          (signal 'herdr-transport-missing-methods
                  (list "HELLO has no methods array")))
        (let ((missing
               (cl-remove-if
                (lambda (method) (member method available))
                herdr-transport-required-methods)))
          (when missing
            (signal 'herdr-transport-missing-methods
                    (list missing))))))))
  hello)

(defun herdr-transport--set-callback-entry (transport kind callback)
  "Set KIND callback to CALLBACK in TRANSPORT."
  (let ((entry (assq kind (herdr-transport-callback-ports transport))))
    (if entry
        (setcdr entry callback)
      (push (cons kind callback)
            (herdr-transport-callback-ports transport))))
  callback)

(defun herdr-transport-set-callback (transport kind callback)
  "Install ingress CALLBACK of KIND on TRANSPORT.

KIND is one of `herdr-transport-callback-kinds'.  CALLBACK may be nil.
A callback is an ingress port only."
  (unless (memq kind herdr-transport-callback-kinds)
    (signal 'herdr-transport-error
            (list "Unknown transport callback kind" kind)))
  (unless (or (null callback) (functionp callback))
    (signal 'herdr-transport-error
            (list "Transport callback must be a function or nil" callback)))
  (herdr-transport--set-callback-entry transport kind callback))

(defun herdr-transport-deliver (transport kind value)
  "Deliver ingress KIND and VALUE to TRANSPORT's callback port.
Return nil when the port has not been installed."
  (unless (memq kind herdr-transport-callback-kinds)
    (signal 'herdr-transport-error
            (list "Unknown transport callback kind" kind)))
  (let ((callback
         (cdr (assq kind (herdr-transport-callback-ports transport)))))
    (when callback
      (condition-case err
          (funcall callback transport value)
        (error
         (setf (herdr-transport-callback-error transport) err)
         nil)))))

(defun herdr-transport-connect (transport request-port send-port)
  "Configure the local TRANSPORT seam and mark it connecting.

REQUEST-PORT and SEND-PORT are functions receiving
\(TRANSPORT ARGUMENT).  The real process path is
`herdr-transport-start'; this function preserves the frozen M1 port
contract for dependency-injected callers."
  (unless (and (functionp request-port) (functionp send-port))
    (signal 'herdr-transport-error
            (list "Transport ports must be functions"
                  request-port send-port)))
  (herdr-transport--require-state
   transport '(disconnected lost) 'connect)
  (setf (herdr-transport-request-port transport) request-port
        (herdr-transport-send-port transport) send-port
        (herdr-transport-state transport) 'connecting
        (herdr-transport-connection-generation transport)
        (1+ (herdr-transport-connection-generation transport))
        (herdr-transport-last-error transport) nil)
  (herdr-transport-connection-generation transport))

(defun herdr-transport--process-buffer-name (transport)
  "Return the wire buffer name for TRANSPORT."
  (format " *herdr-transport-%s-wire*" (herdr-transport-id transport)))

(defun herdr-transport--error-buffer-name (transport)
  "Return the stderr buffer name for TRANSPORT."
  (format " *herdr-transport-%s-stderr*" (herdr-transport-id transport)))

(defun herdr-transport--error-buffer-text (transport)
  "Return and trim TRANSPORT's stderr buffer text."
  (let ((buffer (herdr-transport-error-buffer transport)))
    (if (buffer-live-p buffer)
        (string-trim
         (with-current-buffer buffer
           (buffer-substring-no-properties
            (point-min) (point-max))))
      "")))

(defun herdr-transport--fail-pending (transport reason)
  "Fail every pending request on TRANSPORT with REASON."
  (maphash
   (lambda (_id request)
     (when (eq (herdr-transport-request-status request) 'pending)
       (setf (herdr-transport-request-status request) 'error
             (herdr-transport-request-error request) reason)))
   (herdr-transport-pending-requests transport)))

(defun herdr-transport--notify-stream-loss (transport reason)
  "Mark all known stream channels lost and notify their handlers."
  (let (channels)
    (maphash (lambda (channel _value) (push channel channels))
             (herdr-transport-channels transport))
    (maphash (lambda (channel _handler) (cl-pushnew channel channels))
             (herdr-transport-channel-handlers transport))
    (maphash (lambda (channel _frames) (cl-pushnew channel channels))
             (herdr-transport-early-frames transport))
    (dolist (channel channels)
      (puthash channel 'lost (herdr-transport-channels transport))
      (let ((handler
             (gethash channel
                      (herdr-transport-channel-handlers transport))))
        (when handler
          (herdr-transport--call-channel-handler
           transport channel handler
           (list :channel channel
                 :kind 'lost
                 :kind-name 'lost
                 :payload nil
                 :reason reason
                 :connection-generation
                 (herdr-transport-connection-generation transport))))))))

(defun herdr-transport-lost (transport reason)
  "Mark TRANSPORT lost with REASON.

Fail pending requests, mark the connection lost and notify every stream.
The operation is idempotent for an already-lost transport."
  (unless (memq (herdr-transport-state transport)
                '(disconnected lost))
    (setf (herdr-transport-state transport) 'lost
          (herdr-transport-last-error transport) reason
          (herdr-transport-phase transport) 'disconnected
          (herdr-transport-receive-buffer transport) "")
    (herdr-transport--fail-pending transport reason)
    (herdr-transport--notify-stream-loss transport reason)
    (herdr-transport-deliver
     transport 'closed
     (list :reason reason
           :generation
           (herdr-transport-connection-generation transport))))
  reason)

(defun herdr-transport--connect-failure (transport message)
  "Record and mark TRANSPORT failed with MESSAGE."
  (setf (herdr-transport-last-error transport) message)
  (when (memq (herdr-transport-state transport)
              '(connecting connected))
    (herdr-transport-lost transport message)))

(defun herdr-transport--process-sentinel (process event)
  "Handle process EVENT for the attached Herdr transport."
  (let ((transport (process-get process 'herdr-transport)))
    (when (and transport
               (eq process (herdr-transport-process transport))
               (not (herdr-transport-stop-requested transport))
               (string-match-p
                "\\(?:closed\\|finished\\|exited\\|signal\\|failed\\|deleted\\|connection\\)"
                event))
      (herdr-transport--connect-failure
       transport (string-trim event)))))

(defun herdr-transport--safe-channel-call (transport channel callback payload)
  "Call CALLBACK for CHANNEL and PAYLOAD without escaping."
  (condition-case err
      (funcall callback transport channel payload)
    (error
     (setf (herdr-transport-callback-error transport) err)
     nil)))

(defun herdr-transport--call-channel-handler
    (transport channel handler frame)
  "Call HANDLER for CHANNEL with FRAME."
  (cond
   ((functionp handler)
    (condition-case err
        (funcall handler transport frame)
      (error
       (setf (herdr-transport-callback-error transport) err)
       nil)))
   ((listp handler)
    (let* ((kind-name (plist-get frame :kind-name))
           (callback-key
            (pcase kind-name
              ('data :on-data)
              ('credit :on-credit)
              ('close :on-close)
              ('resize :on-resize)
              ('focus :on-focus)
              ('facts :on-facts)
              ('automatic-input :on-automatic-input)
              ('size-control :on-size-control)
              ('lost :on-lost)
              (_ :on-unknown)))
           (callback (plist-get handler callback-key)))
      (when callback
        (herdr-transport--safe-channel-call
         transport channel callback (plist-get frame :payload)))))
   (t
    (setf (herdr-transport-callback-error transport)
          (list 'invalid-channel-handler handler)))))

(defun herdr-transport--handle-channel-zero (transport payload)
  "Handle a framed Channel 0 JSON-RPC PAYLOAD."
  (let* ((message (herdr-transport--parse-json payload))
         (id (herdr-transport-json-get message "id")))
    (herdr-transport-deliver
     transport 'message
     (list :channel 0
           :reply message
           :generation
           (herdr-transport-connection-generation transport)))
    (when (integerp id)
      (let ((request
             (gethash id (herdr-transport-pending-requests transport))))
        (when request
          (let ((error-object
                 (herdr-transport-json-get message "error")))
            (if (herdr-transport--json-error-p error-object)
                (setf (herdr-transport-request-status request) 'error
                      (herdr-transport-request-error request) error-object)
              (setf (herdr-transport-request-status request) 'done
                    (herdr-transport-request-result request)
                    (herdr-transport-json-get message "result")))))))))

(defun herdr-transport--deliver-stream-frame
    (transport channel kind payload)
  "Deliver one nonzero CHANNEL frame from TRANSPORT."
  (puthash channel 'open (herdr-transport-channels transport))
  (let ((frame
         (list :channel channel
               :kind kind
               :kind-name (herdr-transport-kind-name kind)
               :payload payload
               :connection-generation
               (herdr-transport-connection-generation transport)))
        (handler
         (gethash channel
                  (herdr-transport-channel-handlers transport))))
    (when (= kind herdr-transport-frame-close)
      (puthash channel 'closed (herdr-transport-channels transport)))
    (if handler
        (herdr-transport--call-channel-handler
         transport channel handler frame)
      (let ((frames
             (nreverse
              (gethash channel
                       (herdr-transport-early-frames transport)))))
        (push frame frames)
        (puthash channel (nreverse frames)
                 (herdr-transport-early-frames transport)))))
  nil)

(defun herdr-transport--dispatch-frame
    (transport channel kind payload)
  "Dispatch one decoded CHANNEL, KIND and PAYLOAD frame."
  (if (= channel 0)
      (if (= kind herdr-transport-frame-data)
          (herdr-transport--handle-channel-zero transport payload)
        (signal 'herdr-transport-protocol-error
                (list "Non-DATA frame on JSON-RPC Channel 0"
                      kind payload)))
    (herdr-transport--deliver-stream-frame
     transport channel kind payload)))

(defun herdr-transport--consume-framed (transport)
  "Consume every complete frame in TRANSPORT's receive buffer."
  (let ((pending (herdr-transport-receive-buffer transport))
        (complete t))
    (while (and (>= (length pending)
                    herdr-transport-frame-header-size)
                (eq (herdr-transport-phase transport) 'framed)
                complete)
      (let* ((header
              (substring pending 0 herdr-transport-frame-header-size))
             (decoded (herdr-transport-frame-decode-header header))
             (channel (nth 0 decoded))
             (kind (nth 1 decoded))
             (length (nth 2 decoded))
             (total (+ herdr-transport-frame-header-size length)))
        (if (< (length pending) total)
            (setq complete nil)
          (let ((payload
                 (substring pending herdr-transport-frame-header-size total)))
            ;; A handler may pump process output.  Publish the unread
            ;; suffix first, then resume from whatever nested feeds left.
            (setf (herdr-transport-receive-buffer transport)
                  (substring pending total))
            (cl-incf (herdr-transport-frames-consumed transport))
            (herdr-transport--dispatch-frame transport channel kind payload)
            (setq pending (herdr-transport-receive-buffer transport))))))))

(defun herdr-transport--set-hello (transport reply)
  "Accept HELLO REPLY and switch TRANSPORT to framed mode."
  (let ((error-object (herdr-transport-json-get reply "error")))
    (when (herdr-transport--json-error-p error-object)
      (signal 'herdr-transport-protocol-error
              (list "Core refused hello" error-object))))
  (let ((hello (herdr-transport-json-get reply "result")))
    (unless (eq (herdr-transport-json-get hello "framed") t)
      (signal 'herdr-transport-protocol-error
              (list "Core did not confirm framed mode" hello)))
    (herdr-transport-validate-hello hello)
    ;; A filter can dispatch trailing frames or reenter callers before
    ;; start returns.  Never publish a foreign relay as framed or connected.
    (let ((expected (herdr-transport-expected-core-id transport))
          (actual (herdr-transport-json-get
                   (herdr-transport-json-get hello "core") "id")))
      (when (and expected (stringp actual) (not (string-empty-p actual))
                 (not (equal expected actual)))
        (signal 'herdr-transport-protocol-error
                (list "Core identity changed" expected actual))))
    (setf (herdr-transport-hello transport) hello
          (herdr-transport-core-generation transport)
          (herdr-transport-json-get hello "generation")
          (herdr-transport-core-version transport)
          (herdr-transport-json-get hello "version")
          (herdr-transport-phase transport) 'framed
          (herdr-transport-state transport) 'connected
          (herdr-transport-filter-error transport) nil)))

(defun herdr-transport--consume-plain (transport)
  "Consume JSON-lines HELLO output from TRANSPORT."
  (let ((pending (herdr-transport-receive-buffer transport)))
    (while (and (not (eq (herdr-transport-phase transport) 'framed))
                (string-match "\n" pending))
      (let* ((at (match-beginning 0))
             (line (substring pending 0 at))
             (reply (unless (string-empty-p (string-trim line))
                      (herdr-transport--parse-json line))))
        (setq pending (substring pending (1+ at)))
        (when reply
          (let ((id (herdr-transport-json-get reply "id")))
            (if (equal id 0)
                (progn
                  (herdr-transport--set-hello transport reply)
                  (setf (herdr-transport-receive-buffer transport) pending)
                  (herdr-transport--consume-framed transport)
                  (setq pending
                        (herdr-transport-receive-buffer transport)))
              (herdr-transport-deliver
               transport 'message
               (list :channel 0
                     :reply reply
                     :generation
                     (herdr-transport-connection-generation transport))))))))
    (setf (herdr-transport-receive-buffer transport) pending)))

(defun herdr-transport-feed (transport chunk)
  "Append CHUNK to TRANSPORT and consume all complete protocol units."
  (unless (stringp chunk)
    (signal 'herdr-transport-frame-error
            (list "Transport input must be a string" chunk)))
  (setf (herdr-transport-receive-buffer transport)
        (concat (herdr-transport-receive-buffer transport) chunk))
  (if (eq (herdr-transport-phase transport) 'plain)
      (herdr-transport--consume-plain transport)
    (herdr-transport--consume-framed transport))
  transport)

(defun herdr-transport--process-filter (process chunk)
  "Feed CHUNK from PROCESS without escaping the process filter."
  (when-let* ((transport (process-get process 'herdr-transport))
              ((eq process (herdr-transport-process transport)))
              ((memq (herdr-transport-state transport) '(connecting connected))))
    (condition-case err
        (herdr-transport-feed transport chunk)
      (error
       (setf (herdr-transport-filter-error transport) err
             (herdr-transport-last-error transport)
             (error-message-string err))
       (herdr-transport--connect-failure
        transport (error-message-string err))))))

(defun herdr-transport--add-live (transport)
  "Register TRANSPORT for Emacs exit cleanup."
  (cl-pushnew transport herdr-transport--live-transports :test #'eq)
  (add-hook 'kill-emacs-hook #'herdr-transport--cleanup-all)
  transport)

(defun herdr-transport--remove-live (transport)
  "Remove TRANSPORT from Emacs exit cleanup."
  (setq herdr-transport--live-transports
        (delq transport herdr-transport--live-transports))
  transport)

(defun herdr-transport--cleanup-all ()
  "Terminate every live `hc connect' process owned by this Emacs."
  (dolist (transport (copy-sequence herdr-transport--live-transports))
    (condition-case nil
        (herdr-transport-stop transport)
      (error nil))))

(defun herdr-transport--clear-stream-state (transport)
  "Clear stream routing and response state for TRANSPORT."
  (clrhash (herdr-transport-pending-requests transport))
  (clrhash (herdr-transport-channel-handlers transport))
  (clrhash (herdr-transport-early-frames transport))
  (clrhash (herdr-transport-channels transport)))

(cl-defun herdr-transport-start
    (transport &key hc-path (timeout 15) request-port send-port)
  "Start `hc connect' for TRANSPORT and negotiate framed mode.

HC-PATH defaults to the `HERDR_HC' environment variable, then `hc'.
TIMEOUT bounds the plain JSON-lines HELLO.  Optional REQUEST-PORT and
SEND-PORT preserve the dependency-injected transport seam.  Every
successful start increments the local connection generation."
  (herdr-transport--require-state
   transport '(disconnected lost) 'start)
  (when (and request-port (not (functionp request-port)))
    (signal 'herdr-transport-error
            (list "Request port must be a function" request-port)))
  (when (and send-port (not (functionp send-port)))
    (signal 'herdr-transport-error
            (list "Send port must be a function" send-port)))
  (let* ((path (or hc-path (getenv "HERDR_HC") "hc"))
         (resolved (or (executable-find path)
                       (and (file-executable-p path) path)
                       (signal 'herdr-transport-startup-error
                               (list "Cannot find hc executable" path))))
         (wire-buffer
          (get-buffer-create
           (herdr-transport--process-buffer-name transport)))
         (error-buffer
          (get-buffer-create
           (herdr-transport--error-buffer-name transport)))
         process
         deadline)
    (herdr-transport--clear-stream-state transport)
    (with-current-buffer wire-buffer
      (erase-buffer)
      (set-buffer-multibyte nil))
    (with-current-buffer error-buffer
      (erase-buffer))
    (setf (herdr-transport-state transport) 'connecting
          (herdr-transport-connection-generation transport)
          (1+ (herdr-transport-connection-generation transport))
          (herdr-transport-request-port transport)
          (or request-port (herdr-transport-request-port transport))
          (herdr-transport-send-port transport)
          (or send-port (herdr-transport-send-port transport))
          (herdr-transport-process transport) nil
          (herdr-transport-receive-buffer transport) ""
          (herdr-transport-phase transport) 'plain
          (herdr-transport-hello transport) nil
          (herdr-transport-core-generation transport) nil
          (herdr-transport-core-version transport) nil
          (herdr-transport-stop-requested transport) nil
          (herdr-transport-filter-error transport) nil
          (herdr-transport-callback-error transport) nil
          (herdr-transport-last-error transport) nil
          (herdr-transport-retry-failures transport) 0
          (herdr-transport-hc-path transport) resolved
          (herdr-transport-start-timeout transport) timeout
          (herdr-transport-read-buffer transport) wire-buffer
          (herdr-transport-error-buffer transport) error-buffer)
    (unwind-protect
        (progn
          (setq process
                (let ((default-directory
                       (herdr-transport--process-directory)))
                  (make-process
                   :name
                   (format "herdr-hc-%s" (herdr-transport-id transport))
                   :buffer wire-buffer
                   :command (list resolved "connect")
                   :connection-type 'pipe
                   :coding 'binary
                   :noquery t
                   :stderr error-buffer
                   :filter #'herdr-transport--process-filter
                   :sentinel
                   #'herdr-transport--process-sentinel)))
          (process-put process 'herdr-transport transport)
          (set-process-coding-system process 'binary 'binary)
          (setf (herdr-transport-process transport) process)
          (herdr-transport--add-live transport)
          (process-send-string
           process
           (concat
            "{\"jsonrpc\":\"2.0\",\"id\":0,\"method\":\"hello\","
            "\"params\":{\"framed\":true}}\n"))
          (setq deadline (+ (float-time) timeout))
          (while (and (eq (herdr-transport-phase transport) 'plain)
                      (memq (herdr-transport-state transport)
                            '(connecting connected))
                      (< (float-time) deadline))
            (accept-process-output
             process
             (min 0.05
                  (max 0.001 (- deadline (float-time))))))
          (cond
           ((herdr-transport-filter-error transport)
            (signal (car (herdr-transport-filter-error transport))
                    (cdr (herdr-transport-filter-error transport))))
           ((not (eq (herdr-transport-phase transport) 'framed))
            (signal 'herdr-transport-startup-error
                    (list
                     (if (< (float-time) deadline)
                         "hc connect exited before framed HELLO"
                       "Timed out waiting for framed HELLO")
                     (herdr-transport--error-buffer-text transport)))))
          transport)
      (unless (eq (herdr-transport-phase transport) 'framed)
        (when process
          (ignore-errors (delete-process process)))
        (herdr-transport--remove-live transport)
        (setf (herdr-transport-process transport) nil
              (herdr-transport-state transport) 'lost)))))

(defun herdr-transport-stop (transport)
  "Stop TRANSPORT's `hc connect' process and release its buffers.

Pending requests fail and all stream handlers receive a lost marker.
The operation is idempotent."
  (let ((process (herdr-transport-process transport))
        (reason "transport stopped"))
    (setf (herdr-transport-stop-requested transport) t)
    (when (memq (herdr-transport-state transport)
                '(connecting connected))
      (herdr-transport-lost transport reason))
    (when (and (processp process) (process-live-p process))
      (delete-process process))
    (when (processp process)
      (let ((deadline (+ (float-time) 0.5)))
        (while (and (processp process)
                    (process-live-p process)
                    (< (float-time) deadline))
          (accept-process-output process 0.02))))
    (let ((wire (herdr-transport-read-buffer transport))
          (error-buffer (herdr-transport-error-buffer transport)))
      (when (buffer-live-p wire)
        (kill-buffer wire))
      (when (buffer-live-p error-buffer)
        (kill-buffer error-buffer)))
    (herdr-transport--remove-live transport)
    (setf (herdr-transport-process transport) nil
          (herdr-transport-state transport) 'disconnected
          (herdr-transport-phase transport) 'disconnected
          (herdr-transport-receive-buffer transport) ""
          (herdr-transport-read-buffer transport) nil
          (herdr-transport-error-buffer transport) nil
          (herdr-transport-stop-requested transport) nil))
  nil)

(defun herdr-transport-shutdown (transport)
  "Alias for `herdr-transport-stop'."
  (herdr-transport-stop transport))

(defun herdr-transport--require-framed (transport operation)
  "Require TRANSPORT to have a live framed process for OPERATION."
  (unless (and (eq (herdr-transport-phase transport) 'framed)
               (process-live-p (herdr-transport-process transport)))
    (signal 'herdr-transport-lost
            (list operation
                  (or (herdr-transport-last-error transport)
                      "connection is not live")))))

(defun herdr-transport-send-frame (transport channel kind payload)
  "Send PAYLOAD as CHANNEL/KIND through TRANSPORT."
  (herdr-transport--require-framed transport 'send-frame)
  (process-send-string
   (herdr-transport-process transport)
   (herdr-transport-frame-encode channel kind payload))
  transport)

(defun herdr-transport--send-object (transport object)
  "Send JSON OBJECT as a Channel 0 DATA frame."
  (herdr-transport-send-frame
   transport 0 herdr-transport-frame-data
   (herdr-transport-json-serialize object)))

(defun herdr-transport-request-async
    (transport method params)
  "Begin JSON-RPC METHOD with PARAMS on TRANSPORT.
Return a `herdr-transport-request' record whose status is pending."
  (herdr-transport--require-framed transport 'request)
  (unless (and (stringp method) (not (string-empty-p method)))
    (signal 'herdr-transport-error
            (list "JSON-RPC method must be a non-empty string" method)))
  (let* ((id (herdr-transport-next-request-id transport))
         (request (herdr-transport--request-make
                   :id id :status 'pending))
         (message
          (append
           `(("jsonrpc" . "2.0")
             ("id" . ,id)
             ("method" . ,method))
           (when params
             `(("params" . ,params))))))
    (setf (herdr-transport-next-request-id transport) (1+ id))
    (puthash id request (herdr-transport-pending-requests transport))
    (condition-case err
        (herdr-transport--send-object transport message)
      (error
       (remhash id (herdr-transport-pending-requests transport))
       (setf (herdr-transport-request-status request) 'error
             (herdr-transport-request-error request) err)
       (signal (car err) (cdr err))))
    request))

(defun herdr-transport-await-request
    (transport request &optional timeout)
  "Wait for REQUEST on TRANSPORT for TIMEOUT seconds.
Return its JSON result, signal RPC error, timeout, or loss."
  (let* ((timeout (or timeout 10))
         (deadline (+ (float-time) timeout))
         (id (herdr-transport-request-id request)))
    (while (and (eq (herdr-transport-request-status request) 'pending)
                (memq (herdr-transport-state transport)
                      '(connecting connected))
                (< (float-time) deadline))
      (accept-process-output
       (herdr-transport-process transport)
       (min 0.05
            (max 0.001 (- deadline (float-time))))))
    (unwind-protect
        (pcase (herdr-transport-request-status request)
          ('done (herdr-transport-request-result request))
          ('error
           (let ((error-object
                  (herdr-transport-request-error request)))
             (if (and (listp error-object)
                      (herdr-transport-json-get error-object "message"))
                 (signal 'herdr-transport-rpc-error
                         (list error-object))
               (signal 'herdr-transport-lost
                       (list error-object)))))
          ('pending
           (setf (herdr-transport-request-status request) 'timeout)
           (signal 'herdr-transport-request-timeout
                   (list id timeout
                         (or (herdr-transport-last-error transport)
                             "no reply from Core"))))
          (_
           (signal 'herdr-transport-lost
                   (list "request is no longer live" id))))
      (remhash id (herdr-transport-pending-requests transport)))))

(defun herdr-transport-call
    (transport method params &optional timeout)
  "Call JSON-RPC METHOD with PARAMS on TRANSPORT and wait for its result."
  (herdr-transport-await-request
   transport
   (herdr-transport-request-async transport method params)
   timeout))

(defun herdr-transport-request (transport request)
  "Send REQUEST through TRANSPORT.

For the real framed path REQUEST is a plist of :method, optional
:params and optional :timeout.  For the frozen dependency-injected
seam it is passed unchanged to REQUEST-PORT."
  (herdr-transport--require-state transport '(connected) 'request)
  (if (and (herdr-transport-process transport)
           (eq (herdr-transport-phase transport) 'framed))
      (let ((method (plist-get request :method))
            (params (plist-get request :params))
            (timeout (plist-get request :timeout)))
        (herdr-transport-call transport method params timeout))
    (let ((port (herdr-transport-request-port transport)))
      (unless (functionp port)
        (signal 'herdr-transport-unconfigured '(request-port)))
      (funcall port transport request))))

(defun herdr-transport-send (transport message)
  "Pass control MESSAGE through TRANSPORT.

A plist with :channel, :kind and :payload is sent as a frame on the
real process path.  Other values use the injected SEND-PORT, or are
serialized as Channel 0 JSON on the process path."
  (herdr-transport--require-state transport '(connected) 'send)
  (cond
   ((and (herdr-transport-process transport)
         (eq (herdr-transport-phase transport) 'framed)
         (plist-member message :channel)
         (plist-member message :kind)
         (plist-member message :payload))
    (herdr-transport-send-frame
     transport
     (plist-get message :channel)
     (plist-get message :kind)
     (plist-get message :payload)))
   ((and (herdr-transport-process transport)
         (eq (herdr-transport-phase transport) 'framed))
    (herdr-transport--send-object transport message))
   (t
    (let ((port (herdr-transport-send-port transport)))
      (unless (functionp port)
        (signal 'herdr-transport-unconfigured '(send-port)))
      (funcall port transport message)))))

(defun herdr-transport-register-channel
    (transport channel handler &optional replay)
  "Register HANDLER for nonzero CHANNEL on TRANSPORT.

When REPLAY is non-nil, deliver frames that arrived before registration
in wire order.  The handler may be a function receiving
\(TRANSPORT FRAME), or a plist of :on-data, :on-close, :on-lost, etc."
  (unless (and (integerp channel) (> channel 0))
    (signal 'herdr-transport-error
            (list "Stream channel must be a positive integer" channel)))
  (puthash channel handler
           (herdr-transport-channel-handlers transport))
  (when replay
    (let ((frames
           (gethash channel (herdr-transport-early-frames transport))))
      (remhash channel (herdr-transport-early-frames transport))
      (dolist (frame frames)
        (herdr-transport--call-channel-handler
         transport channel handler frame))))
  handler)

(defun herdr-transport-unregister-channel (transport channel)
  "Forget CHANNEL's handler on TRANSPORT."
  (remhash channel (herdr-transport-channel-handlers transport))
  (remhash channel (herdr-transport-early-frames transport))
  nil)

(defun herdr-transport-channel-frames
    (transport channel)
  "Return early frames buffered for CHANNEL on TRANSPORT."
  (copy-sequence
   (gethash channel (herdr-transport-early-frames transport))))

(defun herdr-transport-early-frame-count
    (transport channel)
  "Return the number of early frames for CHANNEL on TRANSPORT."
  (length (herdr-transport-channel-frames transport channel)))

(defun herdr-transport-pending-count (transport)
  "Return the number of outstanding requests on TRANSPORT."
  (hash-table-count
   (herdr-transport-pending-requests transport)))

(defun herdr-transport-send-credit
    (transport channel consumed)
  "Credit CHANNEL with CONSUMED bytes."
  (herdr-transport-send-frame
   transport channel herdr-transport-frame-credit
   (herdr-transport-u32le-bytes consumed)))

(defun herdr-transport-send-resize
    (transport channel columns rows)
  "Send CHANNEL's COLUMNS by ROWS terminal resize."
  (herdr-transport-send-frame
   transport channel herdr-transport-frame-resize
   (concat (herdr-transport-u16le-bytes columns)
           (herdr-transport-u16le-bytes rows))))

(defun herdr-transport-send-focus
    (transport channel focused)
  "Send CHANNEL's FOCUSED state."
  (herdr-transport-send-frame
   transport channel herdr-transport-frame-focus
   (unibyte-string (if focused 1 0))))

(defun herdr-transport-send-facts
    (transport channel facts)
  "Send display FACTS as JSON on CHANNEL."
  (herdr-transport-send-frame
   transport channel herdr-transport-frame-facts
   (herdr-transport-json-serialize facts)))

(defun herdr-transport-send-automatic-input
    (transport channel bytes)
  "Send automatic terminal reply BYTES on CHANNEL."
  (herdr-transport-send-frame
   transport channel herdr-transport-frame-automatic-input bytes))

(defun herdr-transport-close-channel (transport channel)
  "Send CLOSE for CHANNEL and forget its handler."
  (prog1
      (herdr-transport-send-frame
       transport channel herdr-transport-frame-close "")
    (herdr-transport-unregister-channel transport channel)))

(defun herdr-transport-retry-delay (failures &optional wsl)
  "Return the Herdr App reconnect delay after FAILURES attempts.
Local connections wait one second; WSL waits 1..5 seconds."
  (if wsl
      (min 5 (1+ (max 0 failures)))
    1))

(defun herdr-transport-reconnect (transport &optional wsl)
  "Reconnect TRANSPORT, preserving callbacks and incrementing generation.

WSL selects Herdr App's capped retry cadence for a caller-managed
retry loop.  On failure, RETRY-FAILURES is incremented and the error is
re-signaled."
  (let ((path (herdr-transport-hc-path transport))
        (timeout (or (herdr-transport-start-timeout transport) 15)))
    (herdr-transport-stop transport)
    (condition-case err
        (prog1
            (herdr-transport-start transport
                                   :hc-path path
                                   :timeout timeout)
          (setf (herdr-transport-retry-failures transport) 0))
      (error
       (setf (herdr-transport-retry-failures transport)
             (1+ (herdr-transport-retry-failures transport)))
       (when wsl
         (message "Herdr WSL reconnect waits %ss after failure %d"
                  (herdr-transport-retry-delay
                   (1- (herdr-transport-retry-failures transport))
                   t)
                  (herdr-transport-retry-failures transport)))
       (signal (car err) (cdr err))))))

(provide 'herdr-transport)

;;; herdr-transport.el ends here
