;;; tlog-mode.el --- Browse MAVLink telemetry logs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Roman Sever

;; Author: Roman Sever
;; URL: https://github.com/volh/tlog-mode
;; Version: 0.1.0
;; Package-Requires: ((emacs "31.1"))
;; Keywords: data, tools

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Visiting a MAVLink telemetry log (.tlog) shows a summary of the
;; flight: damage, sources, events and message rates.  From there,
;; open per-message tables, a time-window stream of every message, and
;; SVG plots of message fields.  The log file is never written.

;;; Code:

(require 'tlog-mavlink)
(require 'svg)

(defgroup tlog nil
  "Browse MAVLink telemetry logs."
  :group 'data)

(defcustom tlog-mode-dialect "ardupilotmega.xml"
  "MAVLink XML dialect file, absolute or found in `tlog-mode-definitions-path'."
  :type 'string)

(defcustom tlog-mode-definitions-path nil
  "Directories searched for the dialect file and the files it includes."
  :type '(repeat directory))

(defcustom tlog-mode-stream-seconds 10.0
  "Seconds of log shown at once by a stream buffer."
  :type 'number)

(defcustom tlog-mode-clock-jump-seconds 60.0
  "Gap between frames above which the logger clock counts as adjusted."
  :type 'number)

(defcustom tlog-mode-plot-panel-height 140
  "Height in pixels of one field panel in a plot."
  :type 'natnum)

(defface tlog-mode-heading '((t :inherit bold :height 1.1))
  "Section headings.")

(defface tlog-mode-time '((t :inherit shadow))
  "Elapsed log time.")

(defface tlog-mode-message '((t :inherit font-lock-function-name-face))
  "Message names.")

(defface tlog-mode-field '((t :inherit font-lock-variable-name-face))
  "Field names in stream lines.")

(defconst tlog-mode--heartbeat-id 0)
(defconst tlog-mode--statustext-id 253)
(defconst tlog-mode--armed-flag 128)

(cl-defstruct (tlog-log (:constructor tlog-log-create) (:copier nil))
  file data frames elapsed skipped-bytes padding-bytes dialect)

(defvar-local tlog-mode--log nil)
(defvar-local tlog-mode--render nil)

(defvar tlog-mode--dialect-cache nil)

(defun tlog-mode--dialect-file ()
  (if (file-name-absolute-p tlog-mode-dialect)
      tlog-mode-dialect
    (or (tlog-mavlink-find-file tlog-mode-dialect tlog-mode-definitions-path)
        (user-error "MAVLink dialect %s not found; clone https://github.com/mavlink/mavlink and add its message_definitions/v1.0 to `tlog-mode-definitions-path'"
                    tlog-mode-dialect))))

(defun tlog-mode--dialect ()
  (let ((key (list tlog-mode-dialect tlog-mode-definitions-path)))
    (unless (equal key (car tlog-mode--dialect-cache))
      (setq tlog-mode--dialect-cache
            (cons key (tlog-mavlink-load-dialect (tlog-mode--dialect-file)
                                                 tlog-mode-definitions-path))))
    (cdr tlog-mode--dialect-cache)))

(defun tlog-mode--read (file)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun tlog-mode--elapsed (frames)
  (let ((elapsed (make-vector (length frames) 0))
        (limit (* tlog-mode-clock-jump-seconds 1e6))
        (total 0))
    (dotimes (index (length frames))
      (when (> index 0)
        (let ((step (- (tlog-mavlink-frame-time-us (aref frames index))
                       (tlog-mavlink-frame-time-us (aref frames (1- index))))))
          (when (<= 0 step limit)
            (setq total (+ total step)))))
      (aset elapsed index total))
    elapsed))

(defun tlog-mode-load (file)
  "Read and index the tlog FILE."
  (let* ((dialect (tlog-mode--dialect))
         (data (tlog-mode--read file))
         (index (tlog-mavlink-index data dialect))
         (frames (tlog-mavlink-index-frames index)))
    (tlog-log-create :file file :data data :frames frames
                     :elapsed (tlog-mode--elapsed frames)
                     :skipped-bytes (tlog-mavlink-index-skipped-bytes index)
                     :padding-bytes (tlog-mavlink-index-padding-bytes index)
                     :dialect dialect)))

(defun tlog-mode--frame-count (log)
  (length (tlog-log-frames log)))

(defun tlog-mode--frame (log index)
  (aref (tlog-log-frames log) index))

(defun tlog-mode--elapsed-us (log index)
  (aref (tlog-log-elapsed log) index))

(defun tlog-mode--duration-us (log)
  (let ((count (tlog-mode--frame-count log)))
    (if (= count 0) 0 (tlog-mode--elapsed-us log (1- count)))))

(defun tlog-mode--clock (microseconds)
  (let ((ms (/ (round microseconds) 1000)))
    (format "%02d:%02d:%02d.%03d"
            (/ ms 3600000) (% (/ ms 60000) 60) (% (/ ms 1000) 60) (% ms 1000))))

(defun tlog-mode--wall-clock (time-us)
  (format-time-string "%F %T" (/ time-us 1e6)))

(defun tlog-mode--source (frame)
  (format "%d:%d" (tlog-mavlink-frame-sysid frame) (tlog-mavlink-frame-compid frame)))

(defun tlog-mode--message-name (log msgid)
  (if-let* ((message (tlog-mavlink-message (tlog-log-dialect log) msgid)))
      (tlog-mavlink-message-name message)
    (format "#%d" msgid)))

(defun tlog-mode--values (log index)
  (mapcar (lambda (cell) (cons (tlog-mavlink-field-name (car cell)) (cdr cell)))
          (tlog-mavlink-decode (tlog-log-dialect log) (tlog-log-data log)
                               (tlog-mode--frame log index))))

(defun tlog-mode--value (values name)
  (alist-get name values nil nil #'equal))

(defun tlog-mode--enum (log enum value)
  (or (tlog-mavlink-enum-name (tlog-log-dialect log) enum value)
      (number-to-string value)))

(defun tlog-mode--index-at (log elapsed-us)
  (let ((low 0)
        (high (tlog-mode--frame-count log)))
    (while (< low high)
      (let ((middle (/ (+ low high) 2)))
        (if (< (tlog-mode--elapsed-us log middle) elapsed-us)
            (setq low (1+ middle))
          (setq high middle))))
    low))

(defun tlog-mode--indices-of (log msgid)
  (let ((indices nil))
    (dotimes (index (tlog-mode--frame-count log))
      (let ((frame (tlog-mode--frame log index)))
        (when (and (= msgid (tlog-mavlink-frame-msgid frame))
                   (eq t (tlog-mavlink-frame-crc-ok frame)))
          (push index indices))))
    (nreverse indices)))

(cl-defstruct (tlog-stats (:constructor tlog-stats-create) (:copier nil))
  (counts (make-hash-table))
  (sources (make-hash-table))
  (source-counts (make-hash-table :test #'equal))
  (bad-crc 0)
  (unknown (make-hash-table)))

(defun tlog-mode--count-good-frame (stats frame)
  (let ((msgid (tlog-mavlink-frame-msgid frame))
        (source (tlog-mode--source frame)))
    (cl-incf (gethash msgid (tlog-stats-counts stats) 0))
    (cl-pushnew source (gethash msgid (tlog-stats-sources stats)) :test #'equal)
    (cl-incf (gethash source (tlog-stats-source-counts stats) 0))))

(defun tlog-mode--count-frame (stats frame)
  (pcase (tlog-mavlink-frame-crc-ok frame)
    ('t (tlog-mode--count-good-frame stats frame))
    ('nil (cl-incf (tlog-stats-bad-crc stats)))
    ('unknown (cl-incf (gethash (tlog-mavlink-frame-msgid frame) (tlog-stats-unknown stats) 0)))))

(defun tlog-mode--stats (log)
  (let ((stats (tlog-stats-create)))
    (seq-doseq (frame (tlog-log-frames log))
      (tlog-mode--count-frame stats frame))
    stats))

(defun tlog-mode--mode-enum (type-name)
  (cond ((string-match-p "FIXED_WING\\|VTOL" type-name) "PLANE_MODE")
        ((string-match-p "GROUND_ROVER\\|SURFACE_BOAT" type-name) "ROVER_MODE")
        ((string-match-p "SUBMARINE" type-name) "SUB_MODE")
        ((string-match-p "ANTENNA_TRACKER" type-name) "TRACKER_MODE")
        (t "COPTER_MODE")))

(defun tlog-mode--mode-name (log values)
  (let ((custom-mode (tlog-mode--value values "custom_mode"))
        (autopilot (tlog-mode--enum log "MAV_AUTOPILOT" (tlog-mode--value values "autopilot"))))
    (or (and (equal autopilot "MAV_AUTOPILOT_ARDUPILOTMEGA")
             (let ((enum (tlog-mode--mode-enum
                          (tlog-mode--enum log "MAV_TYPE" (tlog-mode--value values "type")))))
               (when-let* ((name (tlog-mavlink-enum-name (tlog-log-dialect log) enum custom-mode)))
                 (string-remove-prefix (concat enum "_") name))))
        (format "custom_mode %d" custom-mode))))

(defun tlog-mode--autopilot-p (log values)
  (not (equal (tlog-mode--enum log "MAV_AUTOPILOT" (tlog-mode--value values "autopilot"))
              "MAV_AUTOPILOT_INVALID")))

(defun tlog-mode--heartbeat-events (log index state)
  (let* ((values (tlog-mode--values log index))
         (source (tlog-mode--source (tlog-mode--frame log index)))
         (previous (gethash source state))
         (armed (/= 0 (logand tlog-mode--armed-flag (tlog-mode--value values "base_mode"))))
         (mode (tlog-mode--mode-name log values))
         (events nil))
    (when (tlog-mode--autopilot-p log values)
      (puthash source (cons armed mode) state)
      (unless (and previous (eq armed (car previous)))
        (push (list index source (if armed "ARMED" "DISARMED") "") events))
      (unless (and previous (equal mode (cdr previous)))
        (push (list index source "MODE" mode) events)))
    (nreverse events)))

(defun tlog-mode--statustext-event (log index)
  (let ((values (tlog-mode--values log index)))
    (list (list index (tlog-mode--source (tlog-mode--frame log index))
                (string-remove-prefix
                 "MAV_SEVERITY_"
                 (tlog-mode--enum log "MAV_SEVERITY" (tlog-mode--value values "severity")))
                (tlog-mode--value values "text")))))

(defun tlog-mode--clock-event (log index)
  (when (> index 0)
    (let ((step (- (tlog-mavlink-frame-time-us (tlog-mode--frame log index))
                   (tlog-mavlink-frame-time-us (tlog-mode--frame log (1- index))))))
      (unless (<= 0 step (* tlog-mode-clock-jump-seconds 1e6))
        (list (list index "logger" "CLOCK"
                    (format "set %+.1f s, now %s" (/ step 1e6)
                            (tlog-mode--wall-clock
                             (tlog-mavlink-frame-time-us (tlog-mode--frame log index))))))))))

(defun tlog-mode--frame-events (log index state)
  (let ((frame (tlog-mode--frame log index)))
    (append (tlog-mode--clock-event log index)
            (when (eq t (tlog-mavlink-frame-crc-ok frame))
              (pcase (tlog-mavlink-frame-msgid frame)
                ((pred (= tlog-mode--heartbeat-id)) (tlog-mode--heartbeat-events log index state))
                ((pred (= tlog-mode--statustext-id)) (tlog-mode--statustext-event log index)))))))

(defun tlog-mode-events (log)
  "Return LOG's events as (INDEX SOURCE KIND TEXT) lists in log order."
  (let ((state (make-hash-table :test #'equal))
        (events nil))
    (dotimes (index (tlog-mode--frame-count log))
      (setq events (nconc (nreverse (tlog-mode--frame-events log index state)) events)))
    (nreverse events)))

(defun tlog-mode--heading (text)
  (insert "\n" (propertize text 'face 'tlog-mode-heading) "\n"))

(defun tlog-mode--event-face (kind)
  (pcase kind
    ((or "EMERGENCY" "ALERT" "CRITICAL" "ERROR") 'error)
    ((or "WARNING" "CLOCK") 'warning)
    ((or "ARMED" "DISARMED" "MODE") 'success)))

(defun tlog-mode--insert-event (log event)
  (pcase-let ((`(,index ,source ,kind ,text) event))
    (insert (propertize
             (concat "  " (propertize (tlog-mode--clock (tlog-mode--elapsed-us log index))
                                      'face 'tlog-mode-time)
                     (format "  %-8s " source)
                     (propertize (format "%-9s" kind) 'face (tlog-mode--event-face kind))
                     " " text "\n")
             'tlog-index index))))

(defun tlog-mode--first-heartbeat (log source)
  (cl-loop for index below (tlog-mode--frame-count log)
           for frame = (tlog-mode--frame log index)
           when (and (= tlog-mode--heartbeat-id (tlog-mavlink-frame-msgid frame))
                     (eq t (tlog-mavlink-frame-crc-ok frame))
                     (equal source (tlog-mode--source frame)))
           return index))

(defun tlog-mode--source-description (log source)
  (if-let* ((index (tlog-mode--first-heartbeat log source)))
      (let ((values (tlog-mode--values log index)))
        (format "%s %s"
                (tlog-mode--enum log "MAV_TYPE" (tlog-mode--value values "type"))
                (tlog-mode--enum log "MAV_AUTOPILOT" (tlog-mode--value values "autopilot"))))
    "no HEARTBEAT"))

(defun tlog-mode--source-key (source)
  (mapcar #'string-to-number (split-string source ":")))

(defun tlog-mode--insert-sources (log stats)
  (tlog-mode--heading "Sources")
  (let ((counts (tlog-stats-source-counts stats)))
    (dolist (source (sort (hash-table-keys counts) :key #'tlog-mode--source-key))
      (insert (format "  %-8s %8d frames  %s\n" source (gethash source counts)
                      (tlog-mode--source-description log source))))))

(defun tlog-mode--rate (log count)
  (let ((seconds (/ (tlog-mode--duration-us log) 1e6)))
    (if (> seconds 0) (format "%7.1f Hz" (/ count seconds)) "")))

(defun tlog-mode--insert-messages (log stats)
  (tlog-mode--heading "Messages")
  (let* ((counts (tlog-stats-counts stats))
         (ids (sort (hash-table-keys counts)
                    (lambda (a b) (string< (tlog-mode--message-name log a)
                                           (tlog-mode--message-name log b))))))
    (dolist (msgid ids)
      (insert (propertize
               (format "  %-32s %8d %s  %s\n"
                       (propertize (tlog-mode--message-name log msgid) 'face 'tlog-mode-message)
                       (gethash msgid counts)
                       (tlog-mode--rate log (gethash msgid counts))
                       (string-join (sort (gethash msgid (tlog-stats-sources stats)) :key #'tlog-mode--source-key) " "))
               'tlog-msgid msgid)))))

(defun tlog-mode--insert-overview (log stats)
  (let* ((frames (tlog-log-frames log))
         (count (length frames)))
    (insert (propertize (file-name-nondirectory (tlog-log-file log)) 'face 'tlog-mode-heading) "\n"
            (format "  %s, %d frames, %s long\n"
                    (file-size-human-readable (length (tlog-log-data log)) 'iec)
                    count (tlog-mode--clock (tlog-mode--duration-us log))))
    (when (> count 0)
      (insert (format "  logger clock %s to %s\n"
                      (tlog-mode--wall-clock (tlog-mavlink-frame-time-us (aref frames 0)))
                      (tlog-mode--wall-clock (tlog-mavlink-frame-time-us (aref frames (1- count)))))))
    (insert (format "  %d bad CRC, %d junk bytes" (tlog-stats-bad-crc stats)
                    (tlog-log-skipped-bytes log))
            (if (= 0 (tlog-log-padding-bytes log))
                ""
              (format ", %d bytes of zero padding at the end" (tlog-log-padding-bytes log)))
            (if (= 0 (hash-table-count (tlog-stats-unknown stats)))
                ""
              (concat ", " (tlog-mode--unknown-summary stats)))
            "\n")))

(defun tlog-mode--unknown-summary (stats)
  (let* ((unknown (tlog-stats-unknown stats))
         (repeated (sort (seq-filter (lambda (msgid) (> (gethash msgid unknown) 1))
                                     (hash-table-keys unknown))
                         #'<))
         (single (- (hash-table-count unknown) (length repeated))))
    (string-join
     (delq nil (list (when repeated
                       (mapconcat (lambda (msgid) (format "id %d in %d frames" msgid (gethash msgid unknown)))
                                  repeated ", "))
                     (when (> single 0)
                       (format "%d single frames with unknown ids, likely damaged" single))))
     ", ")))

(defun tlog-mode--insert-summary (log)
  (let ((stats (tlog-mode--stats log)))
    (tlog-mode--insert-overview log stats)
    (tlog-mode--insert-sources log stats)
    (tlog-mode--heading "Events")
    (dolist (event (tlog-mode-events log))
      (tlog-mode--insert-event log event))
    (tlog-mode--insert-messages log stats)))

(defun tlog-mode--render-summary ()
  (let ((inhibit-read-only t))
    (erase-buffer)
    (set-buffer-multibyte t)
    (tlog-mode--insert-summary tlog-mode--log)
    (goto-char (point-min))
    (set-buffer-modified-p nil)))

(defun tlog-mode--reload (&rest _)
  (setq tlog-mode--log (tlog-mode-load buffer-file-name))
  (set-visited-file-modtime)
  (tlog-mode--render-summary))

(defun tlog-mode--refuse-save ()
  (user-error "This buffer is a decoded view; the log file is never written"))

(defun tlog-mode--current-log ()
  (or tlog-mode--log (user-error "Not in a tlog buffer")))

(defun tlog-mode--index-at-point ()
  (or (get-text-property (line-beginning-position) 'tlog-index)
      (user-error "No log frame on this line")))

(defun tlog-mode--read-fields (log msgid)
  (let* ((message (tlog-mavlink-message (tlog-log-dialect log) msgid))
         (names (mapcar #'tlog-mavlink-field-name
                        (seq-filter #'tlog-mode--plottable-p
                                    (tlog-mavlink-message-fields message)))))
    (or (completing-read-multiple
         (format "Plot %s fields: " (tlog-mavlink-message-name message)) names nil t)
        (user-error "No fields chosen"))))

(defun tlog-mode--plottable-p (field)
  (and (null (tlog-mavlink-field-count field))
       (not (equal (tlog-mavlink-field-type field) "char"))))

(defun tlog-mode--msgid-at-point ()
  (or (get-text-property (line-beginning-position) 'tlog-msgid)
      (when-let* ((index (get-text-property (line-beginning-position) 'tlog-index)))
        (tlog-mavlink-frame-msgid (tlog-mode--frame (tlog-mode--current-log) index)))
      (user-error "No message on this line")))

(defun tlog-mode-visit ()
  "Open the table of the message at point, or the stream at the event at point."
  (interactive)
  (let ((log (tlog-mode--current-log)))
    (if-let* ((msgid (get-text-property (line-beginning-position) 'tlog-msgid)))
        (tlog-mode-table log msgid)
      (tlog-mode-stream log (tlog-mode--elapsed-us log (tlog-mode--index-at-point))))))

(defun tlog-mode-plot-at-point ()
  "Plot fields of the message at point."
  (interactive)
  (let* ((log (tlog-mode--current-log))
         (msgid (tlog-mode--msgid-at-point)))
    (tlog-mode-plot log msgid (tlog-mode--read-fields log msgid))))

(defun tlog-mode-stream-at-point ()
  "Show every message around the frame at point."
  (interactive)
  (let ((log (tlog-mode--current-log)))
    (tlog-mode-stream log (if-let* ((index (get-text-property (line-beginning-position)
                                                               'tlog-index)))
                              (tlog-mode--elapsed-us log index)
                            0))))

(defvar-keymap tlog-mode-map
  :parent special-mode-map
  "RET" #'tlog-mode-visit
  "p" #'tlog-mode-plot-at-point
  "s" #'tlog-mode-stream-at-point)

;;;###autoload
(define-derived-mode tlog-mode special-mode "Tlog"
  "Major mode for MAVLink telemetry logs (.tlog).
The buffer shows a summary; the file itself is never modified.

\\{tlog-mode-map}"
  (setq-local revert-buffer-function #'tlog-mode--reload)
  (setq-local buffer-undo-list t)
  (setq-local truncate-lines t)
  (add-hook 'write-contents-functions #'tlog-mode--refuse-save nil t)
  (tlog-mode--reload))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.tlog\\'" . tlog-mode))

;;;###autoload
(add-to-list 'auto-coding-alist '("\\.tlog\\'" . no-conversion))

(defun tlog-mode--buffer (log kind)
  (get-buffer-create (format "*tlog %s: %s*" kind (file-name-nondirectory (tlog-log-file log)))))

(defun tlog-mode--show (buffer mode log render)
  (with-current-buffer buffer
    (funcall mode)
    (setq tlog-mode--log log
          tlog-mode--render render)
    (funcall render))
  (pop-to-buffer buffer))

(defun tlog-mode--rerender (&rest _)
  (funcall tlog-mode--render))

(defun tlog-mode--table-row (log index)
  (let ((dialect (tlog-log-dialect log))
        (frame (tlog-mode--frame log index)))
    (append (list (tlog-mode--clock (tlog-mode--elapsed-us log index))
                  (tlog-mode--source frame))
            (mapcar (lambda (cell) (tlog-mavlink-format-value dialect (car cell) (cdr cell)))
                    (tlog-mavlink-decode dialect (tlog-log-data log) frame)))))

(defun tlog-mode--column-widths (rows)
  (let ((widths (mapcar #'string-width (car rows))))
    (dolist (row (cdr rows) widths)
      (setq widths (cl-mapcar (lambda (width cell) (max width (string-width cell))) widths row)))))

(defun tlog-mode--format-row (row widths)
  (string-join (cl-mapcar (lambda (cell width column)
                            (string-pad cell width nil
                                        (and (> column 1) (string-match-p "\\`[-0-9]" cell))))
                          row widths (number-sequence 0 (1- (length row))))
               "  "))

(defun tlog-mode--table-header (message)
  (append '("time" "source") (mapcar #'tlog-mavlink-field-name (tlog-mavlink-message-fields message))))

(defun tlog-mode--insert-table (log msgid indices)
  (let* ((message (tlog-mavlink-message (tlog-log-dialect log) msgid))
         (header (tlog-mode--table-header message))
         (rows (mapcar (lambda (index) (tlog-mode--table-row log index)) indices))
         (widths (tlog-mode--column-widths (cons header rows))))
    (setq header-line-format
          (list (propertize " " 'display '(space :align-to 0))
                (propertize (tlog-mode--format-row header widths) 'face 'tlog-mode-heading)))
    (cl-mapc (lambda (row index)
               (insert (propertize (tlog-mode--format-row row widths) 'tlog-index index) "\n"))
             rows indices)))

(defun tlog-mode--table-render (log msgid)
  (lambda ()
    (let ((inhibit-read-only t))
      (erase-buffer)
      (tlog-mode--insert-table log msgid (tlog-mode--indices-of log msgid))
      (goto-char (point-min)))))

(defun tlog-mode--goto-elapsed (elapsed-us)
  (goto-char (point-min))
  (while (and (not (eobp))
              (< (tlog-mode--elapsed-us tlog-mode--log (tlog-mode--index-at-point)) elapsed-us))
    (forward-line 1)))

(defun tlog-mode-table (log msgid &optional elapsed-us)
  "Show every MSGID frame of LOG as a table, at ELAPSED-US when given."
  (unless (tlog-mavlink-message (tlog-log-dialect log) msgid)
    (user-error "The dialect does not define message %d" msgid))
  (let ((buffer (tlog-mode--buffer log (tlog-mode--message-name log msgid))))
    (tlog-mode--show buffer #'tlog-table-mode log (tlog-mode--table-render log msgid))
    (when elapsed-us
      (with-current-buffer buffer (tlog-mode--goto-elapsed elapsed-us)))))

(defun tlog-mode-table-stream ()
  "Show every message around the row at point."
  (interactive)
  (tlog-mode-stream tlog-mode--log
                    (tlog-mode--elapsed-us tlog-mode--log (tlog-mode--index-at-point))))

(defvar-keymap tlog-table-mode-map
  :parent special-mode-map
  "RET" #'tlog-mode-table-stream
  "p" #'tlog-mode-plot-at-point)

(define-derived-mode tlog-table-mode special-mode "Tlog-Table"
  "One MAVLink message type of a tlog, one frame per line.

\\{tlog-table-mode-map}"
  (setq-local truncate-lines t)
  (setq-local revert-buffer-function #'tlog-mode--rerender))

(defvar-local tlog-mode--stream-start 0)
(defvar-local tlog-mode--stream-hidden nil)

(defun tlog-mode--stream-line (log index)
  (let ((dialect (tlog-log-dialect log))
        (frame (tlog-mode--frame log index)))
    (concat (propertize (tlog-mode--clock (tlog-mode--elapsed-us log index)) 'face 'tlog-mode-time)
            (format "  %-8s " (tlog-mode--source frame))
            (propertize (format "%-28s" (tlog-mode--message-name log (tlog-mavlink-frame-msgid frame)))
                        'face 'tlog-mode-message)
            (if (tlog-mavlink-frame-crc-ok frame) "" (propertize "BAD-CRC " 'face 'error))
            (mapconcat (lambda (cell)
                         (concat (propertize (tlog-mavlink-field-name (car cell)) 'face 'tlog-mode-field)
                                 "=" (tlog-mavlink-format-value dialect (car cell) (cdr cell))))
                       (tlog-mavlink-decode dialect (tlog-log-data log) frame)
                       " "))))

(defun tlog-mode--stream-indices (log start-us end-us hidden)
  (let ((indices nil)
        (index (tlog-mode--index-at log start-us)))
    (while (and (< index (tlog-mode--frame-count log))
                (< (tlog-mode--elapsed-us log index) end-us))
      (unless (member (tlog-mode--message-name
                       log (tlog-mavlink-frame-msgid (tlog-mode--frame log index)))
                      hidden)
        (push index indices))
      (setq index (1+ index)))
    (nreverse indices)))

(defun tlog-mode--stream-render ()
  (let* ((log tlog-mode--log)
         (start tlog-mode--stream-start)
         (end (+ start (* tlog-mode-stream-seconds 1e6)))
         (inhibit-read-only t))
    (erase-buffer)
    (setq header-line-format
          (format "  %s to %s   f/b move   h hide types   RET table"
                  (tlog-mode--clock start) (tlog-mode--clock end)))
    (dolist (index (tlog-mode--stream-indices log start end tlog-mode--stream-hidden))
      (insert (propertize (tlog-mode--stream-line log index) 'tlog-index index) "\n"))
    (goto-char (point-min))))

(defun tlog-mode-stream (log elapsed-us)
  "Show every frame of LOG from shortly before ELAPSED-US."
  (let ((buffer (tlog-mode--buffer log "stream"))
        (start (max 0 (- elapsed-us (* 0.5 tlog-mode-stream-seconds 1e6)))))
    (with-current-buffer buffer
      (let ((hidden tlog-mode--stream-hidden))
        (tlog-stream-mode)
        (setq tlog-mode--stream-start start
              tlog-mode--stream-hidden hidden)))
    (tlog-mode--show buffer #'ignore log #'tlog-mode--stream-render)
    (with-current-buffer buffer (tlog-mode--goto-elapsed elapsed-us))))

(defun tlog-mode-stream-forward (count)
  "Move the stream COUNT windows later."
  (interactive "p")
  (setq tlog-mode--stream-start
        (max 0 (+ tlog-mode--stream-start (* count tlog-mode-stream-seconds 1e6))))
  (tlog-mode--stream-render))

(defun tlog-mode-stream-backward (count)
  "Move the stream COUNT windows earlier."
  (interactive "p")
  (tlog-mode-stream-forward (- count)))

(defun tlog-mode-stream-hide ()
  "Choose the message types the stream hides."
  (interactive)
  (let ((names (mapcar (lambda (msgid) (tlog-mode--message-name tlog-mode--log msgid))
                       (hash-table-keys (tlog-stats-counts (tlog-mode--stats tlog-mode--log))))))
    (setq tlog-mode--stream-hidden
          (completing-read-multiple "Hide message types: " names nil t
                                    (string-join tlog-mode--stream-hidden ",")))
    (tlog-mode--stream-render)))

(defun tlog-mode-stream-table ()
  "Show the table of the message at point, at this frame."
  (interactive)
  (let ((index (tlog-mode--index-at-point)))
    (tlog-mode-table tlog-mode--log
                     (tlog-mavlink-frame-msgid (tlog-mode--frame tlog-mode--log index))
                     (tlog-mode--elapsed-us tlog-mode--log index))))

(defvar-keymap tlog-stream-mode-map
  :parent special-mode-map
  "RET" #'tlog-mode-stream-table
  "f" #'tlog-mode-stream-forward
  "b" #'tlog-mode-stream-backward
  "h" #'tlog-mode-stream-hide
  "p" #'tlog-mode-plot-at-point)

(define-derived-mode tlog-stream-mode special-mode "Tlog-Stream"
  "Every message of a tlog within a time window.

\\{tlog-stream-mode-map}"
  (setq-local truncate-lines t)
  (setq-local revert-buffer-function #'tlog-mode--rerender))

(defun tlog-mode--finite-p (value)
  (and (numberp value) (not (isnan (float value))) (< (abs value) 1.0e+INF)))

(defun tlog-mode--series (log indices names)
  (let ((series (mapcar #'list names)))
    (dolist (index indices)
      (let ((values (tlog-mode--values log index))
            (elapsed (tlog-mode--elapsed-us log index)))
        (dolist (cell series)
          (let ((value (tlog-mode--value values (car cell))))
            (when (tlog-mode--finite-p value)
              (push (cons elapsed (float value)) (cdr cell)))))))
    (dolist (cell series series)
      (setcdr cell (nreverse (cdr cell))))))

(defun tlog-mode--buckets (points start-us span-us width)
  (let ((low (make-vector width nil))
        (high (make-vector width nil)))
    (pcase-dolist (`(,time . ,value) points)
      (let ((column (min (1- width) (floor (* width (/ (float (- time start-us)) span-us))))))
        (aset low column (min value (or (aref low column) value)))
        (aset high column (max value (or (aref high column) value)))))
    (cons low high)))

(defun tlog-mode--polyline (buckets x0 y0 height minimum maximum)
  (let ((scale (/ height (max (- maximum minimum) 1e-12)))
        (points nil))
    (dotimes (column (length (car buckets)))
      (when-let* ((low (aref (car buckets) column)))
        (let ((x (+ x0 column)))
          (push (cons x (- (+ y0 height) (* scale (- low minimum)))) points)
          (push (cons x (- (+ y0 height) (* scale (- (aref (cdr buckets) column) minimum))))
                points))))
    (nreverse points)))

(defun tlog-mode--color (face)
  (face-foreground face nil 'default))

(defconst tlog-mode--plot-faces
  '(font-lock-keyword-face font-lock-string-face font-lock-function-name-face
    font-lock-type-face font-lock-constant-face font-lock-builtin-face))

(defun tlog-mode--plot-panel (svg panel name points geometry)
  (pcase-let* ((`(,left ,top ,width ,height ,start ,span) geometry)
               (values (mapcar #'cdr points))
               (minimum (apply #'min values))
               (maximum (apply #'max values))
               (text (tlog-mode--color 'default))
               (family (face-attribute 'default :family)))
    (svg-rectangle svg left top width height :fill "none"
                   :stroke (tlog-mode--color 'shadow) :stroke-width 1)
    (svg-polyline svg (tlog-mode--polyline (tlog-mode--buckets points start span width)
                                           left top height minimum maximum)
                  :fill "none" :stroke-width 1.5
                  :stroke (tlog-mode--color (nth (% panel (length tlog-mode--plot-faces))
                                                 tlog-mode--plot-faces)))
    (svg-text svg name :x (+ left 6) :y (+ top 16) :fill text :font-family family :font-size 13)
    (svg-text svg (format "%.6g" maximum) :x (- left 6) :y (+ top 12) :fill text
              :font-family family :font-size 11 :text-anchor "end")
    (svg-text svg (format "%.6g" minimum) :x (- left 6) :y (+ top height) :fill text
              :font-family family :font-size 11 :text-anchor "end")))

(defun tlog-mode--plot-axis (svg left top width start span)
  (let ((text (tlog-mode--color 'default))
        (family (face-attribute 'default :family)))
    (dolist (fraction '(0.0 0.25 0.5 0.75 1.0))
      (svg-text svg (tlog-mode--clock (+ start (* fraction span)))
                :x (+ left (* fraction width)) :y (+ top 16) :fill text
                :font-family family :font-size 11
                :text-anchor (cond ((= fraction 0) "start")
                                   ((= fraction 1) "end")
                                   (t "middle"))))))

(defun tlog-mode--plot-svg (series-list pixel-width)
  (let* ((left 90) (gap 12)
         (width (max 200 (- pixel-width left 20)))
         (height tlog-mode-plot-panel-height)
         (times (mapcan (lambda (series) (mapcar #'car (cdr series))) series-list))
         (start (apply #'min times))
         (span (max 1 (- (apply #'max times) start)))
         (svg (svg-create (+ left width 20)
                          (+ gap (* (length series-list) (+ height gap)) 24)
                          :stroke-width 0)))
    (svg-rectangle svg 0 0 "100%" "100%" :fill (face-background 'default nil t))
    (cl-loop for (name . points) in series-list
             for panel from 0
             do (tlog-mode--plot-panel svg panel name points
                                       (list left (+ gap (* panel (+ height gap)))
                                             width height start span)))
    (tlog-mode--plot-axis svg left (+ gap (* (length series-list) (+ height gap))) width start span)
    svg))

(defun tlog-mode--field-label (log msgid name)
  (let* ((message (tlog-mavlink-message (tlog-log-dialect log) msgid))
         (field (seq-find (lambda (field) (equal (tlog-mavlink-field-name field) name))
                          (tlog-mavlink-message-fields message)))
         (units (and field (tlog-mavlink-field-units field))))
    (if units (format "%s [%s]" name units) name)))

(defun tlog-mode-plot (log msgid field-names)
  "Plot FIELD-NAMES of every MSGID frame in LOG against log time."
  (let* ((indices (tlog-mode--indices-of log msgid))
         (series (mapcar (lambda (cell)
                           (cons (tlog-mode--field-label log msgid (car cell)) (cdr cell)))
                         (seq-filter #'cdr (tlog-mode--series log indices field-names))))
         (buffer (tlog-mode--buffer log (concat "plot " (tlog-mode--message-name log msgid)))))
    (unless series
      (user-error "No finite values to plot"))
    (with-current-buffer buffer
      (special-mode))
    (pop-to-buffer buffer)
    (let ((pixel-width (- (window-body-width nil t) (* 2 (frame-char-width))))
          (inhibit-read-only t))
      (erase-buffer)
      (insert-image (svg-image (tlog-mode--plot-svg series pixel-width) :scale 1))
      (insert "\n"))))

(provide 'tlog-mode)
;;; tlog-mode.el ends here
