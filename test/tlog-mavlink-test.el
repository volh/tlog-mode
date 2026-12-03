;;; tlog-mavlink-test.el --- Tests for tlog-mavlink -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'tlog-mavlink)

(defconst tlog-mavlink-test--xml
  "<?xml version=\"1.0\"?>
<mavlink>
  <enums>
    <enum name=\"MAV_SEVERITY\">
      <entry value=\"0\" name=\"MAV_SEVERITY_EMERGENCY\"/>
      <entry value=\"6\" name=\"MAV_SEVERITY_INFO\"/>
    </enum>
    <enum name=\"MAV_MODE_FLAG\" bitmask=\"true\">
      <entry value=\"1\" name=\"MAV_MODE_FLAG_CUSTOM_MODE_ENABLED\"/>
      <entry value=\"128\" name=\"MAV_MODE_FLAG_SAFETY_ARMED\"/>
    </enum>
  </enums>
  <messages>
    <message id=\"0\" name=\"HEARTBEAT\">
      <field type=\"uint8_t\" name=\"type\">t</field>
      <field type=\"uint8_t\" name=\"autopilot\">a</field>
      <field type=\"uint8_t\" name=\"base_mode\" enum=\"MAV_MODE_FLAG\">b</field>
      <field type=\"uint32_t\" name=\"custom_mode\">c</field>
      <field type=\"uint8_t\" name=\"system_status\">s</field>
      <field type=\"uint8_t_mavlink_version\" name=\"mavlink_version\">v</field>
    </message>
    <message id=\"30\" name=\"ATTITUDE\">
      <field type=\"uint32_t\" name=\"time_boot_ms\">t</field>
      <field type=\"float\" name=\"roll\">r</field>
      <field type=\"float\" name=\"pitch\">p</field>
      <field type=\"float\" name=\"yaw\">y</field>
      <field type=\"float\" name=\"rollspeed\">r</field>
      <field type=\"float\" name=\"pitchspeed\">p</field>
      <field type=\"float\" name=\"yawspeed\">y</field>
    </message>
    <message id=\"253\" name=\"STATUSTEXT\">
      <field type=\"uint8_t\" name=\"severity\" enum=\"MAV_SEVERITY\">s</field>
      <field type=\"char[50]\" name=\"text\">t</field>
      <extensions/>
      <field type=\"uint16_t\" name=\"id\">i</field>
      <field type=\"uint8_t\" name=\"chunk_seq\">c</field>
    </message>
  </messages>
</mavlink>")

(defun tlog-mavlink-test--dialect ()
  (let ((file (make-temp-file "tlog-mavlink-test" nil ".xml" tlog-mavlink-test--xml)))
    (unwind-protect (tlog-mavlink-load-dialect file nil)
      (delete-file file))))

(defun tlog-mavlink-test--le (value size)
  (apply #'unibyte-string
         (mapcar (lambda (index) (logand (ash value (* -8 index)) #xff))
                 (number-sequence 0 (1- size)))))

(defun tlog-mavlink-test--frame (msgid crc-extra payload &optional seq)
  (let* ((body (concat (unibyte-string (length payload) 0 0 (or seq 0) 1 1)
                       (tlog-mavlink-test--le msgid 3)
                       payload))
         (crc (tlog-mavlink--crc-accumulate
               crc-extra (tlog-mavlink--crc-string body #xffff))))
    (concat (unibyte-string #xfd) body (tlog-mavlink-test--le crc 2))))

(defun tlog-mavlink-test--record (time-us frame)
  (concat (apply #'unibyte-string
                 (mapcar (lambda (index) (logand (ash time-us (* -8 (- 7 index))) #xff))
                         (number-sequence 0 7)))
          frame))

(defun tlog-mavlink-test--values (dialect data frame)
  (mapcar (lambda (cell) (cons (tlog-mavlink-field-name (car cell)) (cdr cell)))
          (tlog-mavlink-decode dialect data frame)))

(defconst tlog-mavlink-test--heartbeat-payload
  (concat (tlog-mavlink-test--le 5 4) (unibyte-string 2 3 129 4 3)))

(defconst tlog-mavlink-test--attitude-payload
  (concat (tlog-mavlink-test--le 1000 4)
          (tlog-mavlink-test--le #x3f800000 4)
          (tlog-mavlink-test--le #xc0200000 4)
          (tlog-mavlink-test--le 0 4)
          (tlog-mavlink-test--le #x7fc00000 4)
          (tlog-mavlink-test--le #xff800000 4)
          (tlog-mavlink-test--le 1 4)))

(ert-deftest tlog-mavlink-crc-extra-matches-published-values ()
  (let ((dialect (tlog-mavlink-test--dialect)))
    (should (= 50 (tlog-mavlink-message-crc-extra (tlog-mavlink-message dialect 0))))
    (should (= 39 (tlog-mavlink-message-crc-extra (tlog-mavlink-message dialect 30))))
    (should (= 83 (tlog-mavlink-message-crc-extra (tlog-mavlink-message dialect 253))))))

(ert-deftest tlog-mavlink-wire-order-puts-wide-fields-first ()
  (let* ((message (tlog-mavlink-message (tlog-mavlink-test--dialect) 0))
         (offsets (mapcar (lambda (field) (cons (tlog-mavlink-field-name field)
                                                (tlog-mavlink-field-offset field)))
                          (tlog-mavlink-message-fields message))))
    (should (equal offsets '(("type" . 4) ("autopilot" . 5) ("base_mode" . 6)
                             ("custom_mode" . 0) ("system_status" . 7)
                             ("mavlink_version" . 8))))
    (should (= 9 (tlog-mavlink-message-length message)))))

(ert-deftest tlog-mavlink-index-decodes-records ()
  (let* ((dialect (tlog-mavlink-test--dialect))
         (data (concat (tlog-mavlink-test--record
                        1000000 (tlog-mavlink-test--frame 0 50 tlog-mavlink-test--heartbeat-payload))
                       (tlog-mavlink-test--record
                        1020000 (tlog-mavlink-test--frame 30 39 tlog-mavlink-test--attitude-payload 1))))
         (index (tlog-mavlink-index data dialect))
         (frames (tlog-mavlink-index-frames index)))
    (should (= 2 (length frames)))
    (should (= 0 (tlog-mavlink-index-skipped-bytes index)))
    (should (eq t (tlog-mavlink-frame-crc-ok (aref frames 0))))
    (should (= 1020000 (tlog-mavlink-frame-time-us (aref frames 1))))
    (should (equal (tlog-mavlink-test--values dialect data (aref frames 0))
                   '(("type" . 2) ("autopilot" . 3) ("base_mode" . 129)
                     ("custom_mode" . 5) ("system_status" . 4) ("mavlink_version" . 3))))
    (let ((attitude (tlog-mavlink-test--values dialect data (aref frames 1))))
      (should (equal (alist-get "time_boot_ms" attitude nil nil #'equal) 1000))
      (should (equal (alist-get "roll" attitude nil nil #'equal) 1.0))
      (should (equal (alist-get "pitch" attitude nil nil #'equal) -2.5))
      (should (isnan (alist-get "rollspeed" attitude nil nil #'equal)))
      (should (equal (alist-get "pitchspeed" attitude nil nil #'equal) -1.0e+INF))
      (should (equal (alist-get "yawspeed" attitude nil nil #'equal) (ldexp 1.0 -149))))))

(ert-deftest tlog-mavlink-index-zero-extends-trimmed-payloads ()
  (let* ((dialect (tlog-mavlink-test--dialect))
         (data (tlog-mavlink-test--record
                5 (tlog-mavlink-test--frame 253 83 (unibyte-string 6 ?h ?i))))
         (frame (aref (tlog-mavlink-index-frames (tlog-mavlink-index data dialect)) 0)))
    (should (eq t (tlog-mavlink-frame-crc-ok frame)))
    (should (equal (tlog-mavlink-test--values dialect data frame)
                   '(("severity" . 6) ("text" . "hi") ("id" . 0) ("chunk_seq" . 0))))))

(ert-deftest tlog-mavlink-index-reports-bad-crc-and-skips-junk ()
  (let* ((dialect (tlog-mavlink-test--dialect))
         (good (tlog-mavlink-test--frame 0 50 tlog-mavlink-test--heartbeat-payload))
         (bad (copy-sequence good))
         (data (progn
                 (aset bad 12 (logxor (aref bad 12) 1))
                 (concat (tlog-mavlink-test--record 1 bad)
                         (unibyte-string 0 0 0)
                         (tlog-mavlink-test--record 2 good))))
         (index (tlog-mavlink-index data dialect))
         (frames (tlog-mavlink-index-frames index)))
    (should (= 2 (length frames)))
    (should (null (tlog-mavlink-frame-crc-ok (aref frames 0))))
    (should (eq t (tlog-mavlink-frame-crc-ok (aref frames 1))))
    (should (= 3 (tlog-mavlink-index-skipped-bytes index)))))

(ert-deftest tlog-mavlink-index-separates-zero-padding-from-junk ()
  (let* ((dialect (tlog-mavlink-test--dialect))
         (record (tlog-mavlink-test--record
                  1 (tlog-mavlink-test--frame 0 50 tlog-mavlink-test--heartbeat-payload)))
         (padded (tlog-mavlink-index (concat record (make-string 100 0)) dialect))
         (damaged (tlog-mavlink-index (concat record (unibyte-string 1 2) (make-string 5 0))
                                      dialect)))
    (should (= 1 (length (tlog-mavlink-index-frames padded))))
    (should (= 0 (tlog-mavlink-index-skipped-bytes padded)))
    (should (= 100 (tlog-mavlink-index-padding-bytes padded)))
    (should (= 2 (tlog-mavlink-index-skipped-bytes damaged)))
    (should (= 5 (tlog-mavlink-index-padding-bytes damaged)))))

(ert-deftest tlog-mavlink-format-value-names-enums-and-bits ()
  (let* ((dialect (tlog-mavlink-test--dialect))
         (fields (tlog-mavlink-message-fields (tlog-mavlink-message dialect 0)))
         (base-mode (seq-find (lambda (field) (equal (tlog-mavlink-field-name field) "base_mode"))
                              fields))
         (severity (car (tlog-mavlink-message-fields (tlog-mavlink-message dialect 253)))))
    (should (equal (tlog-mavlink-format-value dialect base-mode 129)
                   "MAV_MODE_FLAG_CUSTOM_MODE_ENABLED|MAV_MODE_FLAG_SAFETY_ARMED"))
    (should (equal (tlog-mavlink-format-value dialect severity 6) "MAV_SEVERITY_INFO"))
    (should (equal (tlog-mavlink-format-value dialect severity 9) "9"))))

(provide 'tlog-mavlink-test)
;;; tlog-mavlink-test.el ends here
