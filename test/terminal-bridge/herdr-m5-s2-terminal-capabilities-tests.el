;;; herdr-m5-s2-terminal-capabilities-tests.el --- M5-S2 terminal capability tests -*- lexical-binding: t; -*-

;;; Commentary:

;; M5-11 reconnaissance evidence for kitty graphics, synchronized output
;; (DEC 2026) and remote SSH machines.
;;
;; Ghostel owns all three capabilities: the native module parses kitty
;; graphics and DEC 2026, `ghostel-kitty' chooses the per-terminal image
;; storage cap and image-loading mediums, and Ghostel's redraw path keeps a
;; synchronized-output frame pending until the program closes it.  The Herdr
;; layers add no second implementation, so what they must guarantee is that
;; these payloads cross the data plane unmodified and never leak into the
;; Core control plane.  The tests here lock exactly that:
;;
;; - a kitty graphics transmission split at arbitrary byte boundaries is
;;   delivered once, in order, credited byte-for-byte and produces no
;;   outbound Core traffic;
;; - the same holds for payloads larger than one feed;
;; - a DEC 2026 frame is opaque terminal output: splitting the frame across
;;   feeds changes neither the accounting nor the outbound traffic;
;; - a terminal belonging to a remote-machine session uses the identical
;;   data plane as a local one, because machine identity lives in Session,
;;   Layout and Commands rather than in the terminal engine or bridge.
;;
;; Evidence boundary: batch Emacs has no window, so Ghostel never renders
;; glyphs or images into the buffer and libghostty reports no image support
;; (the storage cap is 0 for a non-graphic frame).  Image decoding,
;; placement, HiDPI cell queries, visual frame coalescing and any
;; interactive remote-SSH behaviour are NOT verified here.  They need a
;; real GUI frame and, for REMOTE kitty graphics, a per-machine medium
;; policy that this line does not implement.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-terminal-engine)
(require 'herdr-terminal-bridge)
(require 'herdr-ghostel-test-env)

(defun herdr-test-m5-s2-capabilities--ghostel ()
  "Prepare the pinned Ghostel checkout and its native module."
  (let ((load-path
         (cl-remove-if
          (lambda (path)
            (equal (file-name-as-directory (expand-file-name path))
                   herdr-ghostel-test-test-directory))
          load-path)))
    (herdr-ghostel-test-prepare-environment)))

(defun herdr-test-m5-s2-capabilities--stack (&optional session-id)
  "Return a fresh (BRIDGE ENGINE BUFFER SENDS CREDITS) terminal stack.
SESSION-ID defaults to a local session; a string carrying a remote machine
prefix models the Core session of a remote machine."
  (herdr-test-m5-s2-capabilities--ghostel)
  (let* ((sends (list nil))
         (credits (list 0))
         (bridge
          (herdr-terminal-bridge-create
           'm5-s2-capabilities-terminal
           :session-id (or session-id 'm5-s2-capabilities-session)
           :send-port
           (lambda (_bridge bytes source)
             (setcar sends (cons (cons source bytes) (car sends))))
           :credit-port
           (lambda (_bridge consumed)
             (setcar credits (+ (car credits) consumed)))))
         (engine
          (herdr-terminal-engine-create
           :id 'm5-s2-capabilities-engine
           :columns 60
           :rows 12
           :input-callback
           (lambda (bytes source)
             (herdr-terminal-bridge-from-engine bridge bytes source)))))
    (herdr-terminal-bridge-attach bridge engine)
    (herdr-terminal-bridge-attached bridge)
    (list bridge engine
          (herdr-terminal-engine-owned-buffer engine)
          sends credits)))

(defmacro herdr-test-m5-s2-capabilities--with-stack (binding &rest body)
  "Run BODY with BINDING bound to a fresh local terminal stack."
  (declare (indent 1) (debug t))
  `(let ((,binding (herdr-test-m5-s2-capabilities--stack)))
     (unwind-protect (progn ,@body)
       (herdr-terminal-bridge-ended (car ,binding)))))

(defun herdr-test-m5-s2-capabilities--feed-chunks (bridge bytes size)
  "Feed BYTES to BRIDGE in chunks of SIZE bytes."
  (cl-loop for start from 0 below (length bytes) by size
           do (herdr-terminal-bridge-feed
               bridge (substring bytes start (min (length bytes)
                                                  (+ start size))))))

(defun herdr-test-m5-s2-capabilities--kitty-graphics (payload)
  "Return a kitty graphics transmission of PAYLOAD as raw PNG bytes."
  ;; `a=T' transmits and displays; `f=100' is PNG.  Herdr never inspects it.
  (concat "\e_Gi=7,a=T,f=100;" payload "\e\\"))

(defun herdr-test-m5-s2-capabilities--sync-frame (text)
  "Return TEXT wrapped in a DEC 2026 synchronized-output frame."
  (concat "\e[?2026h" text "\e[?2026l"))

(ert-deftest herdr-test-m5-s2-capabilities-kitty-graphics-split-passthrough ()
  "A kitty graphics payload fed in small chunks stays one exact delivery."
  (herdr-test-m5-s2-capabilities--with-stack stack
    (pcase-let ((`(,bridge ,engine ,_buffer ,sends ,credits) stack))
      (let* ((payload (make-string 9000 ?A))
             (sequence (herdr-test-m5-s2-capabilities--kitty-graphics payload)))
        ;; Chunk sizes chosen so the APC introducer, the base64 body and the
        ;; string terminator are all split across feed boundaries.
        (herdr-test-m5-s2-capabilities--feed-chunks bridge sequence 7)
        (should (= (length sequence)
                   (herdr-terminal-bridge-received-bytes bridge)))
        (should (= (length sequence) (car credits)))
        ;; The renderer owns graphics; nothing is echoed to Herdr Core.
        (should-not (reverse (car sends)))
        (should (buffer-live-p
                 (herdr-terminal-engine-owned-buffer engine)))))))

(ert-deftest herdr-test-m5-s2-capabilities-kitty-graphics-large-payload ()
  "A payload larger than one feed is still delivered once without loss."
  (herdr-test-m5-s2-capabilities--with-stack stack
    (pcase-let ((`(,bridge ,engine ,_buffer ,sends ,credits) stack))
      (let ((sequence
             (herdr-test-m5-s2-capabilities--kitty-graphics
              (make-string 70000 ?B))))
        (should (> (length sequence) 65536))
        (herdr-test-m5-s2-capabilities--feed-chunks bridge sequence 4093)
        (should (= (length sequence)
                   (herdr-terminal-bridge-received-bytes bridge)))
        (should (= (length sequence) (car credits)))
        (should-not (reverse (car sends)))
        (should (buffer-live-p
                 (herdr-terminal-engine-owned-buffer engine)))))))

(ert-deftest herdr-test-m5-s2-capabilities-synchronized-output-is-opaque ()
  "A DEC 2026 frame crosses the data plane as opaque terminal output."
  (herdr-test-m5-s2-capabilities--with-stack stack
    (pcase-let ((`(,bridge ,engine ,_buffer ,sends ,credits) stack))
      (let ((frame (herdr-test-m5-s2-capabilities--sync-frame
                    "first line\nsecond line\n")))
        ;; Split inside the mode setter and the mode resetter.
        (herdr-test-m5-s2-capabilities--feed-chunks bridge frame 3)
        (should (= (length frame)
                   (herdr-terminal-bridge-received-bytes bridge)))
        (should (= (length frame) (car credits)))
        (should-not (reverse (car sends)))
        (should (buffer-live-p
                 (herdr-terminal-engine-owned-buffer engine)))
        ;; A frame delivered in one feed is accounted identically.
        (let ((second (herdr-test-m5-s2-capabilities--sync-frame "x\n")))
          (herdr-terminal-bridge-feed bridge second)
          (should (= (+ (length frame) (length second))
                     (herdr-terminal-bridge-received-bytes bridge)))
          (should (= (+ (length frame) (length second)) (car credits)))
          (should-not (reverse (car sends))))))))

(ert-deftest herdr-test-m5-s2-capabilities-synchronized-output-then-input ()
  "User input is unaffected by an open synchronized-output frame."
  (herdr-test-m5-s2-capabilities--with-stack stack
    (pcase-let ((`(,bridge ,_engine ,_buffer ,sends ,credits) stack))
      (let ((open "\e[?2026h")
            (close "\e[?2026l"))
        (herdr-terminal-bridge-feed bridge open)
        ;; The program holds the frame open while the user types.
        (herdr-terminal-bridge-send-user bridge "ls\r")
        (herdr-terminal-bridge-feed bridge close)
        (should (equal (reverse (car sends)) '((user . "ls\r"))))
        ;; Output credit and input credit stay separate paths.
        (should (= (+ (length open) (length close)) (car credits)))
        (should (= (length "ls\r")
                   (herdr-terminal-bridge-sent-bytes bridge)))))))

(ert-deftest herdr-test-m5-s2-capabilities-remote-machine-data-plane ()
  "A remote-machine terminal uses the same data plane as a local one."
  (let* ((payload (concat (herdr-test-m5-s2-capabilities--kitty-graphics
                           (make-string 4000 ?C))
                          (herdr-test-m5-s2-capabilities--sync-frame "out\n")))
         (local (herdr-test-m5-s2-capabilities--stack 'machine-local/session-1))
         (remote (herdr-test-m5-s2-capabilities--stack
                  'machine-remote-ssh/session-9)))
    (unwind-protect
        (pcase-let ((`(,local-bridge ,_local-engine ,_lb ,local-sends
                      ,local-credits) local)
                    (`(,remote-bridge ,_remote-engine ,_rb ,remote-sends
                      ,remote-credits) remote))
          ;; The bridge carries terminal and session identity only; machine
          ;; locality is Session/Layout state, not a terminal-data-plane one.
          (should (eq 'machine-remote-ssh/session-9
                      (herdr-terminal-bridge-session-id remote-bridge)))
          (should (eq 'machine-local/session-1
                      (herdr-terminal-bridge-session-id local-bridge)))
          (herdr-test-m5-s2-capabilities--feed-chunks local-bridge payload 997)
          (herdr-test-m5-s2-capabilities--feed-chunks remote-bridge payload 997)
          (should (= (herdr-terminal-bridge-received-bytes local-bridge)
                     (herdr-terminal-bridge-received-bytes remote-bridge)
                     (length payload)))
          (should (= (car local-credits) (car remote-credits)
                     (length payload)))
          (should-not (reverse (car local-sends)))
          (should-not (reverse (car remote-sends)))
          ;; Interactive input behaves identically on both.
          (dolist (bridge (list local-bridge remote-bridge))
            (herdr-terminal-bridge-send-user bridge "echo hi\r"))
          (should (equal (reverse (car local-sends))
                         (reverse (car remote-sends))))
          (should (equal '(user . "echo hi\r") (car (car remote-sends)))))
      (herdr-terminal-bridge-ended (car local))
      (herdr-terminal-bridge-ended (car remote)))))

(provide 'herdr-m5-s2-terminal-capabilities-tests)

;;; herdr-m5-s2-terminal-capabilities-tests.el ends here
