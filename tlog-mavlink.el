;;; tlog-mavlink.el --- MAVLink definitions and frame decoding -*- lexical-binding: t; -*-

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

;; Load MAVLink XML message definitions and decode the frames of a
;; telemetry log.  Used by `tlog-mode'.

;;; Code:

(require 'cl-lib)
(require 'dom)
(require 'seq)
(require 'subr-x)

(defconst tlog-mavlink--type-sizes
  '(("char" . 1) ("int8_t" . 1) ("uint8_t" . 1) ("uint8_t_mavlink_version" . 1)
    ("int16_t" . 2) ("uint16_t" . 2)
    ("int32_t" . 4) ("uint32_t" . 4) ("float" . 4)
    ("int64_t" . 8) ("uint64_t" . 8) ("double" . 8)))

(defconst tlog-mavlink--timestamp-bytes 8)
(defconst tlog-mavlink--v2-header-bytes 10)
(defconst tlog-mavlink--v1-header-bytes 6)
(defconst tlog-mavlink--signature-bytes 13)

(cl-defstruct (tlog-mavlink-field (:constructor tlog-mavlink-field-create)
                                  (:copier nil))
  name type size count enum units extension offset)

(cl-defstruct (tlog-mavlink-message (:constructor tlog-mavlink-message-create)
                                    (:copier nil))
  id name fields crc-extra length)

(cl-defstruct (tlog-mavlink-dialect (:constructor tlog-mavlink-dialect-create)
                                    (:copier nil))
  messages enums bitmasks)

(cl-defstruct (tlog-mavlink-frame (:constructor tlog-mavlink-frame-create)
                                  (:copier nil))
  time-us sysid compid msgid seq payload-start payload-length crc-ok)

(defsubst tlog-mavlink--crc-accumulate (byte crc)
  (let* ((tmp (logand (logxor byte crc) #xff))
         (tmp (logand (logxor tmp (ash tmp 4)) #xff)))
    (logand (logxor (ash crc -8) (ash tmp 8) (ash tmp 3) (ash tmp -4))
            #xffff)))

(defun tlog-mavlink--crc-region (data start end crc)
  (let ((index start))
    (while (< index end)
      (setq crc (tlog-mavlink--crc-accumulate (aref data index) crc)
            index (1+ index)))
    crc))

(defun tlog-mavlink--crc-string (string crc)
  (tlog-mavlink--crc-region string 0 (length string) crc))

(defun tlog-mavlink--crc-type (field)
  (let ((type (tlog-mavlink-field-type field)))
    (if (equal type "uint8_t_mavlink_version") "uint8_t" type)))

(defun tlog-mavlink--crc-extra (name base-fields)
  (let ((crc (tlog-mavlink--crc-string (concat name " ") #xffff)))
    (dolist (field base-fields)
      (setq crc (tlog-mavlink--crc-string
                 (format "%s %s " (tlog-mavlink--crc-type field)
                         (tlog-mavlink-field-name field))
                 crc))
      (when-let* ((count (tlog-mavlink-field-count field)))
        (setq crc (tlog-mavlink--crc-accumulate count crc))))
    (logxor (logand crc #xff) (ash crc -8))))

(defun tlog-mavlink--parse-type (spec)
  (if (string-match "\\`\\([a-z0-9_]+\\)\\[\\([0-9]+\\)\\]\\'" spec)
      (cons (match-string 1 spec) (string-to-number (match-string 2 spec)))
    (cons spec nil)))

(defun tlog-mavlink--field (node extension)
  (pcase-let ((`(,type . ,count) (tlog-mavlink--parse-type (dom-attr node 'type))))
    (tlog-mavlink-field-create
     :name (dom-attr node 'name)
     :type type
     :size (or (alist-get type tlog-mavlink--type-sizes nil nil #'equal)
               (error "Unknown MAVLink field type %s" type))
     :count count
     :enum (dom-attr node 'enum)
     :units (dom-attr node 'units)
     :extension extension)))

(defun tlog-mavlink-field-bytes (field)
  (* (tlog-mavlink-field-size field) (or (tlog-mavlink-field-count field) 1)))

(defun tlog-mavlink--declared-fields (node)
  (let ((extension nil)
        (fields nil))
    (dolist (child (dom-children node))
      (pcase (and (consp child) (dom-tag child))
        ('extensions (setq extension t))
        ('field (push (tlog-mavlink--field child extension) fields))))
    (nreverse fields)))

(defun tlog-mavlink--assign-offsets (wire-fields)
  (let ((offset 0))
    (dolist (field wire-fields offset)
      (setf (tlog-mavlink-field-offset field) offset)
      (setq offset (+ offset (tlog-mavlink-field-bytes field))))))

(defun tlog-mavlink--message (node)
  (let* ((name (dom-attr node 'name))
         (fields (tlog-mavlink--declared-fields node))
         (base (sort (seq-remove #'tlog-mavlink-field-extension fields)
                     (lambda (a b) (> (tlog-mavlink-field-size a)
                                      (tlog-mavlink-field-size b)))))
         (wire (append base (seq-filter #'tlog-mavlink-field-extension fields))))
    (tlog-mavlink-message-create
     :id (string-to-number (dom-attr node 'id))
     :name name
     :fields fields
     :crc-extra (tlog-mavlink--crc-extra name base)
     :length (tlog-mavlink--assign-offsets wire))))

(defun tlog-mavlink--parse-number (text)
  (if (string-prefix-p "0x" text)
      (string-to-number (substring text 2) 16)
    (string-to-number text)))

(defun tlog-mavlink--add-enum (node dialect)
  (let* ((name (dom-attr node 'name))
         (enums (tlog-mavlink-dialect-enums dialect))
         (table (or (gethash name enums)
                    (puthash name (make-hash-table) enums)))
         (next 0))
    (dolist (entry (dom-by-tag node 'entry))
      (let ((value (if-let* ((text (dom-attr entry 'value)))
                       (tlog-mavlink--parse-number text)
                     next)))
        (puthash value (dom-attr entry 'name) table)
        (setq next (1+ value))))
    (when (equal (dom-attr node 'bitmask) "true")
      (puthash name t (tlog-mavlink-dialect-bitmasks dialect)))))

(defun tlog-mavlink--parse-xml (file)
  (with-temp-buffer
    (insert-file-contents file)
    (libxml-parse-xml-region (point-min) (point-max))))

(defun tlog-mavlink-find-file (name directories)
  (seq-find #'file-readable-p
            (mapcar (lambda (directory) (expand-file-name name directory))
                    directories)))

(defun tlog-mavlink--load-includes (dom file path dialect seen)
  (dolist (include (dom-by-tag dom 'include))
    (let* ((name (string-trim (dom-inner-text include)))
           (found (tlog-mavlink-find-file
                   name (cons (file-name-directory file) path))))
      (unless found
        (user-error "MAVLink include %s from %s not found" name file))
      (tlog-mavlink--load-file found path dialect seen))))

(defun tlog-mavlink--load-file (file path dialect seen)
  (let ((file (expand-file-name file)))
    (unless (gethash file seen)
      (puthash file t seen)
      (let ((dom (tlog-mavlink--parse-xml file)))
        (tlog-mavlink--load-includes dom file path dialect seen)
        (dolist (node (dom-by-tag dom 'enum))
          (tlog-mavlink--add-enum node dialect))
        (dolist (node (dom-by-tag dom 'message))
          (let ((message (tlog-mavlink--message node)))
            (puthash (tlog-mavlink-message-id message) message
                     (tlog-mavlink-dialect-messages dialect))))))))

(defun tlog-mavlink-load-dialect (file path)
  "Load MAVLink XML FILE and its includes, searching PATH for includes."
  (let ((dialect (tlog-mavlink-dialect-create
                  :messages (make-hash-table)
                  :enums (make-hash-table :test #'equal)
                  :bitmasks (make-hash-table :test #'equal))))
    (tlog-mavlink--load-file file path dialect (make-hash-table :test #'equal))
    dialect))

(defun tlog-mavlink-message (dialect msgid)
  (gethash msgid (tlog-mavlink-dialect-messages dialect)))

(defun tlog-mavlink-message-by-name (dialect name)
  (seq-find (lambda (message) (equal (tlog-mavlink-message-name message) name))
            (hash-table-values (tlog-mavlink-dialect-messages dialect))))

(defun tlog-mavlink--u64-be (data pos)
  (let ((value 0))
    (dotimes (index tlog-mavlink--timestamp-bytes)
      (setq value (logior (ash value 8) (aref data (+ pos index)))))
    value))

(defun tlog-mavlink--uint (data pos size)
  (let ((value 0))
    (dotimes (index size)
      (setq value (logior value (ash (aref data (+ pos index)) (* 8 index)))))
    value))

(defun tlog-mavlink--frame-layout (data pos)
  (pcase (aref data pos)
    (#xfd (let ((signed (= 1 (logand (aref data (+ pos 2)) 1))))
            (list :header tlog-mavlink--v2-header-bytes
                  :seq (aref data (+ pos 4))
                  :sysid (aref data (+ pos 5))
                  :compid (aref data (+ pos 6))
                  :msgid (tlog-mavlink--uint data (+ pos 7) 3)
                  :trailer (+ 2 (if signed tlog-mavlink--signature-bytes 0)))))
    (#xfe (list :header tlog-mavlink--v1-header-bytes
                :seq (aref data (+ pos 2))
                :sysid (aref data (+ pos 3))
                :compid (aref data (+ pos 4))
                :msgid (aref data (+ pos 5))
                :trailer 2))))

(defun tlog-mavlink--crc-ok (data pos payload-end message)
  (if (null message)
      'unknown
    (let ((crc (tlog-mavlink--crc-accumulate
                (tlog-mavlink-message-crc-extra message)
                (tlog-mavlink--crc-region data (1+ pos) payload-end #xffff))))
      (= crc (tlog-mavlink--uint data payload-end 2)))))

(defun tlog-mavlink--parse-frame (data pos time-us dialect)
  "Parse the frame whose magic byte is at POS in DATA.
Return (FRAME . END), or nil when no complete frame starts at POS."
  (let ((size (length data)))
    (when-let* (((< (+ pos tlog-mavlink--v2-header-bytes) size))
                (layout (tlog-mavlink--frame-layout data pos)))
      (let* ((payload-start (+ pos (plist-get layout :header)))
             (payload-length (aref data (1+ pos)))
             (payload-end (+ payload-start payload-length))
             (end (+ payload-end (plist-get layout :trailer)))
             (msgid (plist-get layout :msgid)))
        (when (<= end size)
          (cons (tlog-mavlink-frame-create
                 :time-us time-us
                 :sysid (plist-get layout :sysid)
                 :compid (plist-get layout :compid)
                 :msgid msgid
                 :seq (plist-get layout :seq)
                 :payload-start payload-start
                 :payload-length payload-length
                 :crc-ok (tlog-mavlink--crc-ok data pos payload-end
                                               (tlog-mavlink-message dialect msgid)))
                end))))))

(cl-defstruct (tlog-mavlink-index (:constructor tlog-mavlink-index-create)
                                  (:copier nil))
  frames skipped-bytes padding-bytes)

(defun tlog-mavlink-index (data dialect)
  "Split tlog DATA, a unibyte string, into frames decoded with DIALECT."
  (let ((pos 0)
        (size (length data))
        (frames nil)
        (frames-end 0)
        (skipped 0))
    (while (< (+ pos tlog-mavlink--timestamp-bytes) size)
      (if-let* ((parsed (tlog-mavlink--parse-frame
                         data (+ pos tlog-mavlink--timestamp-bytes)
                         (tlog-mavlink--u64-be data pos) dialect)))
          (setq frames (cons (car parsed) frames)
                pos (cdr parsed)
                frames-end pos)
        (setq skipped (1+ skipped)
              pos (1+ pos))))
    (let ((padding (tlog-mavlink--trailing-zeros data frames-end)))
      (tlog-mavlink-index-create
       :frames (vconcat (nreverse frames))
       :skipped-bytes (- (+ skipped (max 0 (- size pos))) padding)
       :padding-bytes padding))))

(defun tlog-mavlink--trailing-zeros (data start)
  (let ((end (length data)))
    (while (and (> end start) (= 0 (aref data (1- end))))
      (setq end (1- end)))
    (- (length data) end)))

(defun tlog-mavlink--float (bits exponent-bits mantissa-bits)
  (let* ((exponent-max (1- (ash 1 exponent-bits)))
         (bias (ash exponent-max -1))
         (negative (= 1 (ash bits (- (+ exponent-bits mantissa-bits)))))
         (exponent (logand (ash bits (- mantissa-bits)) exponent-max))
         (mantissa (logand bits (1- (ash 1 mantissa-bits))))
         (magnitude
          (cond ((and (= exponent exponent-max) (= mantissa 0)) 1.0e+INF)
                ((= exponent exponent-max) 0.0e+NaN)
                ((= exponent 0) (ldexp (float mantissa) (- 1 bias mantissa-bits)))
                (t (ldexp (float (logior mantissa (ash 1 mantissa-bits)))
                          (- exponent bias mantissa-bits))))))
    (if negative (- magnitude) magnitude)))

(defun tlog-mavlink--signed (value size)
  (let ((bits (* 8 size)))
    (if (>= value (ash 1 (1- bits))) (- value (ash 1 bits)) value)))

(defun tlog-mavlink--scalar (payload pos field)
  (let* ((size (tlog-mavlink-field-size field))
         (raw (tlog-mavlink--uint payload pos size)))
    (pcase (tlog-mavlink-field-type field)
      ("float" (tlog-mavlink--float raw 8 23))
      ("double" (tlog-mavlink--float raw 11 52))
      ((or "int8_t" "int16_t" "int32_t" "int64_t") (tlog-mavlink--signed raw size))
      (_ raw))))

(defun tlog-mavlink--text (payload pos count)
  (let* ((bytes (substring payload pos (+ pos count)))
         (end (or (string-search "\0" bytes) count)))
    (decode-coding-string (substring bytes 0 end) 'utf-8)))

(defun tlog-mavlink--field-value (payload field)
  (let ((offset (tlog-mavlink-field-offset field))
        (count (tlog-mavlink-field-count field)))
    (cond ((null count) (tlog-mavlink--scalar payload offset field))
          ((equal (tlog-mavlink-field-type field) "char")
           (tlog-mavlink--text payload offset count))
          (t (let ((size (tlog-mavlink-field-size field)))
               (vconcat (mapcar (lambda (index)
                                  (tlog-mavlink--scalar payload (+ offset (* index size)) field))
                                (number-sequence 0 (1- count)))))))))

(defun tlog-mavlink-payload (data frame message)
  "Return FRAME's payload from DATA, zero-extended to MESSAGE's length."
  (let* ((start (tlog-mavlink-frame-payload-start frame))
         (length (tlog-mavlink-frame-payload-length frame))
         (missing (max 0 (- (tlog-mavlink-message-length message) length))))
    (concat (substring data start (+ start length))
            (make-string missing 0))))

(defun tlog-mavlink-decode (dialect data frame)
  "Decode FRAME from DATA with DIALECT into an alist of (FIELD . VALUE).
Return nil when DIALECT does not define the frame's message."
  (when-let* ((message (tlog-mavlink-message dialect (tlog-mavlink-frame-msgid frame))))
    (let ((payload (tlog-mavlink-payload data frame message)))
      (mapcar (lambda (field) (cons field (tlog-mavlink--field-value payload field)))
              (tlog-mavlink-message-fields message)))))

(defun tlog-mavlink-enum-name (dialect enum value)
  (when-let* ((table (gethash enum (tlog-mavlink-dialect-enums dialect))))
    (gethash value table)))

(defun tlog-mavlink--bitmask-names (dialect enum value)
  (let ((names nil)
        (bit 1))
    (while (<= bit value)
      (when (/= 0 (logand value bit))
        (push (or (tlog-mavlink-enum-name dialect enum bit) (format "0x%x" bit)) names))
      (setq bit (ash bit 1)))
    (if names (string-join (nreverse names) "|") "0")))

(defun tlog-mavlink--format-number (value)
  (if (floatp value) (format "%.6g" value) (number-to-string value)))

(defun tlog-mavlink-format-value (dialect field value)
  "Format VALUE of FIELD for display, naming enum values from DIALECT."
  (let ((enum (tlog-mavlink-field-enum field)))
    (cond ((stringp value) (prin1-to-string value))
          ((vectorp value) (format "[%s]" (mapconcat #'tlog-mavlink--format-number value " ")))
          ((and enum (gethash enum (tlog-mavlink-dialect-bitmasks dialect)))
           (tlog-mavlink--bitmask-names dialect enum value))
          ((and enum (tlog-mavlink-enum-name dialect enum value)))
          (t (tlog-mavlink--format-number value)))))

(provide 'tlog-mavlink)
;;; tlog-mavlink.el ends here
