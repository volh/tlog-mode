;;; tlog-mode-test.el --- Tests for tlog-mode -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'tlog-mode)
(require 'tlog-mavlink-test)

(defun tlog-mode-test--heartbeat (custom-mode base-mode)
  (tlog-mavlink-test--frame
   0 50 (concat (tlog-mavlink-test--le custom-mode 4) (unibyte-string 2 3 base-mode 4 3))))

(defun tlog-mode-test--statustext (text)
  (tlog-mavlink-test--frame 253 83 (concat (unibyte-string 6) text)))

(defun tlog-mode-test--log-bytes ()
  (let ((damaged (tlog-mode-test--heartbeat 1 0)))
    (aset damaged 11 (logxor (aref damaged 11) 1))
    (concat (tlog-mavlink-test--record 1000000 (tlog-mode-test--heartbeat 0 0))
            (tlog-mavlink-test--record 1500000 (tlog-mode-test--statustext "hello"))
            (tlog-mavlink-test--record 400000000000 (tlog-mode-test--heartbeat 5 128))
            (tlog-mavlink-test--record 400001000000 damaged))))

(defmacro tlog-mode-test--with-log (buffer &rest body)
  (declare (indent 1))
  `(let* ((xml (make-temp-file "tlog-mode-test" nil ".xml" tlog-mavlink-test--xml))
          (file (make-temp-file "tlog-mode-test" nil ".tlog"))
          (tlog-mode-dialect xml)
          (tlog-mode--dialect-cache nil)
          (,buffer nil))
     (unwind-protect
         (progn
           (let ((coding-system-for-write 'no-conversion))
             (write-region (tlog-mode-test--log-bytes) nil file))
           (setq ,buffer (find-file-noselect file))
           ,@body)
       (when (buffer-live-p ,buffer) (kill-buffer ,buffer))
       (delete-file file)
       (delete-file xml))))

(ert-deftest tlog-mode-elapsed-ignores-clock-adjustments ()
  (let ((frames (vconcat (mapcar (lambda (time-us) (tlog-mavlink-frame-create :time-us time-us))
                                 '(1000000 1100000 400000000 400100000 399000000 399200000)))))
    (should (equal (tlog-mode--elapsed frames) [0 100000 100000 200000 200000 400000]))))

(ert-deftest tlog-mode-summarizes-a-tlog-file ()
  (tlog-mode-test--with-log buffer
    (with-current-buffer buffer
      (should (eq major-mode 'tlog-mode))
      (should-not (buffer-modified-p))
      (let ((text (buffer-string)))
        (should (string-match-p "4 frames, 00:00:01.500 long" text))
        (should (string-match-p "1 bad CRC, 0 junk bytes" text))
        (should (string-match-p "^  1:1 +3 frames" text))
        (should (string-match-p "00:00:00.000  1:1 +DISARMED" text))
        (should (string-match-p "00:00:00.000  1:1 +MODE +custom_mode 0" text))
        (should (string-match-p "00:00:00.500  1:1 +INFO +hello" text))
        (should (string-match-p "00:00:00.500  logger +CLOCK +set \\+399998.5 s" text))
        (should (string-match-p "00:00:00.500  1:1 +ARMED" text))
        (should (string-match-p "00:00:00.500  1:1 +MODE +custom_mode 5" text))
        (should (string-match-p "^  HEARTBEAT +2 " text))))))

(ert-deftest tlog-mode-never-writes-the-log ()
  (tlog-mode-test--with-log buffer
    (with-current-buffer buffer
      (let ((bytes (tlog-mode--read buffer-file-name)))
        (set-buffer-modified-p t)
        (should-error (save-buffer) :type 'user-error)
        (should (equal bytes (tlog-mode--read buffer-file-name)))))))

(ert-deftest tlog-mode-table-and-stream-list-frames ()
  (tlog-mode-test--with-log buffer
    (let ((log (buffer-local-value 'tlog-mode--log buffer)))
      (save-window-excursion
        (tlog-mode-table log 0)
        (should (= 2 (count-lines (point-min) (point-max))))
        (should (string-match-p "\\`00:00:00.000  1:1 +2 +3 +0 +0 +4 +3"
                                (buffer-substring-no-properties (point-min) (point-max))))
        (kill-buffer)
        (tlog-mode-stream log 0)
        (should (equal (mapcar (lambda (line) (nth 2 (split-string line)))
                               (split-string (buffer-substring-no-properties (point-min) (point-max))
                                             "\n" t))
                       '("HEARTBEAT" "STATUSTEXT" "HEARTBEAT" "HEARTBEAT")))
        (kill-buffer)))))

(provide 'tlog-mode-test)
;;; tlog-mode-test.el ends here
