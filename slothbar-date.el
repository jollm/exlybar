;;; slothbar-date.el --- An slothbar date/time module  -*- lexical-binding: t -*-

;; Copyright (C) 2021 Jo Gay <jo.gay@mailfence.com>

;; Author: Jo Gay <jo.gay@mailfence.com>
;; Version: 0.34.0
;; Homepage: https://codeberg.org/agnes-li/slothbar
;; Keywords: frames, hardware

;; This program is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the Free
;; Software Foundation, either version 3 of the License, or (at your option)
;; any later version.

;; This program is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License for
;; more details.

;; You should have received a copy of the GNU General Public License along with
;; this program. If not, see <https://www.gnu.org/licenses/>.

;; This file is NOT part of GNU Emacs.

;; GNU Emacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; GNU Emacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; This is an implementation of `slothbar-module' for date/time status
;; information.

;; To use this module, add it to `slothbar-modules' with any desired layout
;; insructions.

;;; Code:

(require 'cl-lib)
(require 'format-spec)
(require 'pcase)
(require 'time-date)
(require 'solar)

(require 'slothbar-color)
(require 'slothbar-menu)
(require 'slothbar-module-)

(declare-function slothbar-enabled-p "slothbar" ())
(declare-function slothbar-refresh-modules "slothbar" (&optional modules bar))
(declare-function slothbar--background-color "slothbar" ())
(declare-function slothbar--foreground-color "slothbar" ())

(defgroup slothbar-date nil
  "An Slothbar date module."
  :group 'slothbar)

(defsubst slothbar-date--equinox-solstice-day (k)
  "Day of the kth equinox/solstice for the current year.

K=0, spring equinox; K=1, summer solstice; K=2, fall equinox;
K=3, winter solstice.  RESULT is a Gregorian local day.
Accurate to within a minute between 1951 and 2050.

See `solar-equinoxes/solstices'"
  (pcase-let* ((year (string-to-number (format-time-string "%Y")))
               (`(,m ,d ,_) (solar-equinoxes/solstices k year)))
    (+ d (cl-loop for m from (1- m) downto 1
                  sum (date-days-in-month year m)))))

(defcustom slothbar-date-color-zones
  `(,(slothbar-date--equinox-solstice-day 0)
    ,(slothbar-date--equinox-solstice-day 1)
    ,(slothbar-date--equinox-solstice-day 2) nil nil)
  "Days of the year indicating seasonal color changes.
See `slothbar-color-zone'"
  :type '(list (float :tag "Med") (float :tag "Hi") (float :tag "Crit")
               (boolean :tag "Reverse?") (boolean :tag "Local?"))
  :group 'slothbar-date)

(defcustom slothbar-date-color-spring "^7"
  "Color for spring dates."
  :type 'string
  :group 'slothbar-date)
(defcustom slothbar-date-color-summer "^5"
  "Color for summer dates."
  :type 'string
  :group 'slothbar-date)
(defcustom slothbar-date-color-fall "^8"
  "Color for fall dates."
  :type 'string
  :group 'slothbar-date)
(defcustom slothbar-date-color-winter "^9"
  "Color for winter dates."
  :type 'string
  :group 'slothbar-date)

(defcustom slothbar-date-preferred-calendar 'gregorian
  "A lookup symbol in `slothbar-calendar-registry' for :format-fn and :view-fn.
The default is gregorian.  To register a custom calendar, use
`slothbar-register-calendar'.  A nil value implies gregorian."
  :type '(radio
          (const bahai)
          (const chinese)
          (const coptic)
          (const ethiopic)
          (const french)
          (const gregorian)
          (const hebrew)
          (const islamic)
          (const iso)
          (const julian)
          (const mayan)
          (const persian)
          (symbol :tag "Custom calendar"))
  :group 'slothbar-date)

(defsubst slothbar-date-construct-format (y-m-d h-m-s)
  "Construct a slothbar-date format string from Y-M-D and H-M-S.
Y-M-D is the year, month, day portion (not necessarily including all of
those parts) and is modified by the seasonal zone color.  H-M-S is the
hours, minutes, seconds portion (not necessarily including all of those
parts).  Nil for either value means not to include it."
  (concat "^2^[^f1%i^] ^["
          slothbar-date-color-winter
          "%ζ^;" (or y-m-d "") "^] " (or h-m-s "")))

(defconst slothbar-date--default-format
  (slothbar-date-construct-format "%a, %h %e." "%l:%M %#p %Z")
  "Default date module display format.")

(defcustom slothbar-date-formats
  `((default . ,slothbar-date--default-format)
    (short . ,(slothbar-date-construct-format "%a %e %b." "%H:%M"))
    (long . ,(slothbar-date-construct-format "%A, %e %B %·" "· %H:%M"))
    (iso . (,(slothbar-date-construct-format "%F" "%H:%M") iso))
    (time . ,(slothbar-date-construct-format nil "%H:%M")))
  "Ordered format presets cycled by date-module scroll actions.
Each entry is a (NAME . [FORMAT-STRING (FORMAT-STRING CALENDAR)]) pair."
  :type '(alist :key-type symbol :value-type (choice string (list string symbol)))
  :group 'slothbar-date)

(cl-defstruct (slothbar-date
               (:include slothbar-module (name "date") (icon ?)
                         (format slothbar-date--default-format)
                         (format-fn #'slothbar-date-format-format))
               (:constructor slothbar-date-create)
               (:copier nil))
  "A date/time module."
  (format-index 0 :type 'integer)
  (calendar nil :type 'symbol)
  (preferred-calendar nil :type 'symbol)
  (calendar-popup nil)
  (calendar-year nil :type 'integer)
  (calendar-month nil :type 'integer)
  (calendar-context nil :type 'symbol)
  (calendar-current nil)
  (hover nil :type 'boolean))

(defun slothbar-date--zone-color ()
  "Decide the seasonal zone color using solar equinox/solstice calculations."
  (let* ((winter-solstice (slothbar-date--equinox-solstice-day 3))
         (day (string-to-number (format-time-string "%j")))
         (hour (string-to-number (format-time-string "%H")))
         (day (+ day (/ hour 24.0)))
         (day (if (< winter-solstice day) (- winter-solstice day) day)))
    (let ((slothbar-color-zone-med slothbar-date-color-spring)
          (slothbar-color-zone-hi slothbar-date-color-summer)
          (slothbar-color-zone-crit slothbar-date-color-fall))
      (apply #'slothbar-color-zone day slothbar-date-color-zones))))

(defun slothbar-date--format-fn-spec (zone-color)
  "Build the `format-spec' spec used by the format-fn.

ZONE-COLOR the color code as determined by `slothbar-color-zone'"
  `((?i . ,(format (concat slothbar-date-color-winter "%s%%i") zone-color))
    (?ζ . ,(slothbar-date--zone-color))))

(defvar slothbar-calendar-registry (make-hash-table :test 'eq)
  "Hash table mapping calendar symbols to `slothbar-calendar-spec' structs.")

(defsubst slothbar-date--calendar-string-fn (calendar)
  "Return a format-time-string-fn for CALENDAR or nil if none is found."
  (when calendar
    (when-let* ((spec (gethash calendar slothbar-calendar-registry)))
      (or (slothbar-calendar-spec-format-fn spec)
          #'(lambda (format-string &optional time zone)
              (slothbar-format-calendar-time-string
               calendar format-string time zone))))))

(defun slothbar-date--calendar-string-fn-or-default (m calendar)
  "Return a format time fn for M and CALENDAR or the default if none is found."
  (if-let* ((time-fn (slothbar-date--calendar-string-fn calendar)))
      time-fn
    (slothbar-date--calendar-string-fn
     (or (slothbar-date-preferred-calendar m)
         slothbar-date-preferred-calendar
         'gregorian))))

(defun slothbar-date--first-weekday (year month)
  "Return the weekday number for the first day of YEAR and MONTH.
Weekday numbers use 0=Sunday through 6=Saturday."
  (decoded-time-weekday
   (decode-time
    (encode-time (list 0 0 12 1 month year nil nil 0)) 0)))

(defun slothbar-date--month-grid (year month &optional week-start)
  "Return a 7-column day grid for YEAR and MONTH.
Each row is a list of day numbers, with nil for leading/trailing
padding.  WEEK-START is 0 for Sunday (the default) through 6."
  (let* ((start (or week-start 0))
         (days (date-days-in-month year month))
         (offset (mod (- (slothbar-date--first-weekday year month) start) 7))
         (cells (append (make-list offset nil)
                        (cl-loop for day from 1 to days collect day)))
         (padding (mod (- 7 (mod (length cells) 7)) 7)))
    (setq cells (append cells (make-list padding nil)))
    (cl-loop for index from 0 below (length cells) by 7
             collect (cl-subseq cells index (+ index 7)))))

(defun slothbar-date--month-shift (year month delta)
  "Return (YEAR MONTH) shifted by DELTA months."
  (let* ((index (+ (* year 12) (1- month) delta))
         (new-year (floor index 12))
         (new-month (1+ (mod index 12))))
    (list new-year new-month)))

(defun slothbar-date-format-format (m)
  "This is the default format-fn that is applied to module M's format."
  (let ((text
         (apply (slothbar-date--calendar-string-fn-or-default
                 m (slothbar-date-calendar m))
                (format-spec
                 (slothbar-module-format m)
                 (slothbar-date--format-fn-spec
                  (slothbar-date--zone-color)) t)
                nil)))
    (if (slothbar-date-hover m)
        (concat "^B" text "^b")
      text)))

(defun slothbar-date--cycle-format (m step)
  "Cycle M's format preset by STEP and refresh it."
  (let* ((formats slothbar-date-formats)
         (count (length formats)))
    (when (> count 0)
      (let* ((index (mod (+ (or (slothbar-date-format-index m) 0) step)
                         count))
             (entry (nth index formats))
             (fmt (if (consp (cdr entry)) (cadr entry) (cdr entry)))
             (calendar (when (consp (cdr entry)) (caddr entry)))
             (previous-calendar (slothbar-date-calendar m)))
        (unless (or (null calendar)
                    (slothbar-date--calendar-string-fn calendar))
          (display-warning
           'slothbar-date (format "No preset found for calendar %s" calendar)))
        (setf (slothbar-date-format-index m) index
              (slothbar-module-format m) fmt
              (slothbar-date-calendar m) calendar
              (slothbar-module-needs-refresh? m) t)
        (unless (eq previous-calendar calendar)
          (setf (slothbar-date-calendar-year m) nil
                (slothbar-date-calendar-month m) nil
                (slothbar-date-calendar-context m) nil))
        (when (and (slothbar-module--backend m)
                   (slothbar-enabled-p))
          (slothbar-refresh-modules nil (slothbar-module--bar m)))
        t))))

(defun slothbar-date-cycle-current-format (arg)
  "Cycle `slothbar-date-format' on a visible date module by ARG positions.
Interactively, cycle by numeric prefix arg positions (default 1)."
  (interactive "p")
  (when-let* ((m (slothbar-module--find-visible-by-name "date")))
    (slothbar-date--cycle-format m arg)))

(defun slothbar-date-set-current-calendar (calendar)
  "Set the preferred calendar on a visible date module to CALENDAR.
This sets the module's preferred calendar.  An explicitly set
`slothbar-date-calendar' still takes precedence.  Interactively,
complete from the set of calendars in `slothbar-calendar-registry'."
  (interactive
   (list (intern (completing-read
                  "Calendar: "
                  (mapcar #'symbol-name
                          (hash-table-keys slothbar-calendar-registry))
                  nil t))))
  (let ((calendar (if (symbolp calendar) calendar (intern calendar))))
    (unless (gethash calendar slothbar-calendar-registry)
      (user-error "Unknown calendar: %s" calendar))
    (when-let* ((m (slothbar-module--find-visible-by-name "date")))
      (setf (slothbar-date-preferred-calendar m) calendar
            (slothbar-module-needs-refresh? m) t))))

(cl-defmethod slothbar-module-action ((m slothbar-date) action _x _y)
  "Cycle date format presets for ACTION on M."
  (pcase action
    ((or :scroll-up :scroll-down)
     (slothbar-date--cycle-format m (if (eq action :scroll-up) -1 1)))
    (_ (cl-call-next-method))))

(defun slothbar-date--calendar-cell-width (view)
  "Return the logical width needed by VIEW's calendar cells.
Use the widest weekday heading and a two-digit day label so geometry and
rendering share one cell width."
  (let* ((weekdays (or (slothbar-calendar-view-weekdays view) []))
         (rows (or (slothbar-calendar-view-rows view) nil))
         (day-labels (delq nil (apply #'append rows)))
         (labels (append '("00") (append weekdays nil)
                         (mapcar (lambda (day)
                                   (if (numberp day)
                                       (number-to-string day)
                                     day))
                                 day-labels))))
    (max 18
         (cl-loop for label in labels
                  maximize (or (slothbar-menu--text-width label) 0)))))

(defun slothbar-date--calendar-arrow-width ()
  "Return the width reserved for a calendar navigation arrow."
  (max (or (slothbar-menu--text-width "◀") 0)
       (or (slothbar-menu--text-width "▶") 0)))

(defun slothbar-date--calendar-gutter ()
  "Return the padding and arrow gutter on each side of a title."
  (let ((padding slothbar-menu-padding))
    (+ padding (slothbar-date--calendar-arrow-width) padding)))

(defun slothbar-date--calendar-truncate (text width)
  "Truncate TEXT to WIDTH, appending an ellipsis when needed."
  (if (<= (or (slothbar-menu--text-width text) 0) width)
      text
    (let* ((ellipsis "…")
           (ellipsis-width (or (slothbar-menu--text-width ellipsis) 0))
           (limit (max 0 (- width ellipsis-width)))
           (result ""))
      (cl-loop for index from 0 below (length text)
               for candidate = (concat result (substring text index (1+ index)))
               while (<= (or (slothbar-menu--text-width candidate) 0) limit)
               do (setq result candidate))
      (if (string-empty-p result)
          ellipsis
        (concat result ellipsis)))))

(defun slothbar-date--calendar-title-lines (title width)
  "Return TITLE split into at most two lines fitting WIDTH."
  (let ((width (max 1 width)))
    (if (<= (or (slothbar-menu--text-width title) 0) width)
        (list title)
      (let* ((parts (split-string title " · " t))
             (best nil))
        (when (> (length parts) 1)
          (dotimes (index (1- (length parts)))
            (let* ((left (mapconcat #'identity
                                    (cl-subseq parts 0 (1+ index)) " · "))
                   (right (mapconcat #'identity
                                     (cl-subseq parts (1+ index)) " · "))
                   (score (max (or (slothbar-menu--text-width left) 0)
                               (or (slothbar-menu--text-width right) 0))))
              (when (or (null best) (< score (car best)))
                (setq best (list score left right))))))
        (if best
            (list (slothbar-date--calendar-truncate (cadr best) width)
                  (slothbar-date--calendar-truncate (caddr best) width))
          (list (slothbar-date--calendar-truncate title width)))))))

(defcustom slothbar-date-calendar-column-gap 2
  "Pixels between calendar columns."
  :type 'natnum
  :group 'slothbar-date)

(defun slothbar-date--calendar-grid-width (cell columns)
  "Return the grid width for CELL and COLUMNS, including column gaps."
  (+ (* columns cell)
     (* (max 0 (1- columns)) slothbar-date-calendar-column-gap)))

(defun slothbar-mayan--geometry (view)
  "Return (WIDTH HEIGHT CELL ROW-HEIGHT) for Mayan VIEW."
  (let* ((data (slothbar-calendar-view-mayan view))
         (row-height (max 18 (or slothbar-height 20)))
         (padding slothbar-menu-padding)
         (gap slothbar-date-calendar-column-gap)
         (tzolkin (plist-get data :tzolkin))
         (haab (plist-get data :haab))
         (long-count (plist-get data :long-count))
         (title (or (slothbar-calendar-view-title view) ""))
         (gutter (slothbar-date--calendar-gutter))
         (left-width (max (or (slothbar-menu--text-width "Tzolk'in") 0)
                          (cl-loop for label in tzolkin
                                   maximize (or (slothbar-menu--text-width label) 0))))
         (right-cell (max 18
                          (or (slothbar-menu--text-width "Haab'") 0)
                          (cl-loop for label in haab
                                   maximize (or (slothbar-menu--text-width label) 0))))
         (right-width (+ (* 5 right-cell) (* 4 gap)))
         (footer (format "Long Count %s" long-count))
         (bar-width (or (and (boundp 'slothbar--bar) slothbar--bar
                             (slothbar-pixel-width slothbar--bar))
                        (and (boundp 'slothbar-width) slothbar-width)
                        0))
         (max-width (if (> bar-width 0)
                        (- bar-width (* 2 padding))
                      most-positive-fixnum))
         (desired-width (max (+ padding left-width padding right-width padding)
                             (+ (or (slothbar-menu--text-width title) 0)
                                (* 2 gutter))
                             (+ (or (slothbar-menu--text-width footer) 0)
                                (* 2 padding))))
         (width (min desired-width max-width))
         (available (- width (* 2 gutter)))
         (title-lines (slothbar-date--calendar-title-lines title available)))
    (list width (* row-height (+ (length title-lines) 1 13 1))
          right-cell row-height)))

(defun slothbar-mayan--render (view width height cell row-height)
  "Render Mayan VIEW into a WIDTH x HEIGHT frame using CELL/ROW-HEIGHT."
  (let* ((data (slothbar-calendar-view-mayan view))
         (frame (make-string (* width height 4) 0))
         (background (or (slothbar--background-color)
                         (slothbar-color-from-name "#000000")))
         (foreground (or (slothbar--foreground-color)
                         (slothbar-color-from-name "#ffffff")))
         (background-alpha (slothbar-popup--background-alpha))
         (muted (slothbar-menu--mix-color foreground background 0.45))
         (padding slothbar-menu-padding)
         (gap slothbar-date-calendar-column-gap)
         (gutter (slothbar-date--calendar-gutter))
         (available (- width (* 2 gutter)))
         (title-lines (slothbar-date--calendar-title-lines
                       (or (slothbar-calendar-view-title view) "")
                       available))
         (tzolkin (plist-get data :tzolkin))
         (tz-current (plist-get data :tzolkin-current))
         (haab (plist-get data :haab))
         (haab-current (plist-get data :haab-current))
         (left-width (max (or (slothbar-menu--text-width "Tzolk'in") 0)
                          (cl-loop for label in tzolkin
                                   maximize (or (slothbar-menu--text-width label) 0))))
         (right-x (+ padding left-width padding))
         (heading-y (* row-height (length title-lines)))
         (body-y (+ heading-y row-height))
         (footer-y (+ body-y (* row-height 13))))
    (slothbar-menu--fill frame width height background background-alpha)
    (slothbar-menu--render-label frame width height padding 0 "◀" foreground)
    (slothbar-menu--render-label
     frame width height
     (- width padding (or (slothbar-menu--text-width "▶") 0))
     0 "▶" foreground)
    (cl-loop for line in title-lines
             for line-index from 0 do
             (slothbar-menu--render-label
              frame width height
              (+ gutter
                 (max 0 (/ (- available (or (slothbar-menu--text-width line) 0))
                           2)))
              (* row-height line-index)
              line foreground))
    (slothbar-menu--render-label frame width height padding heading-y
                                 "Tzolk'in" foreground)
    (slothbar-menu--render-label frame width height right-x heading-y
                                 "Haab'" foreground)
    (cl-loop for label in tzolkin
             for index from 0 do
             (slothbar-menu--render-label
              frame width height padding (+ body-y (* row-height index))
              label (if (= index tz-current) foreground muted)))
    (cl-loop for label in haab
             for index from 0 do
             (let ((row (/ index 5))
                   (col (mod index 5)))
               (slothbar-menu--render-label
                frame width height
                (+ right-x (* col (+ cell gap))
                   (max 0 (/ (- cell
                                (or (slothbar-menu--text-width label) 0))
                             2)))
                (+ body-y (* row row-height))
                label (if (= index haab-current) foreground muted))))
    (let ((footer (format "Long Count %s" (plist-get data :long-count))))
      (slothbar-menu--render-label
       frame width height
       (max padding (/ (- width (or (slothbar-menu--text-width footer) 0)) 2))
       footer-y footer muted))
    frame))

 (defun slothbar-date--calendar-geometry (view)
  "Return (WIDTH HEIGHT CELL ROW-HEIGHT) for VIEW."
  (if (slothbar-calendar-view-mayan view)
      (slothbar-mayan--geometry view)
  (let* ((cell (slothbar-date--calendar-cell-width view))
         (row-height (max 18 (or slothbar-height 20)))
         (padding slothbar-menu-padding)
         (columns (or (slothbar-calendar-view-week-length view) 7))
         (rows (length (or (slothbar-calendar-view-rows view) nil)))
         (title (or (slothbar-calendar-view-title view) ""))
         (gutter (slothbar-date--calendar-gutter))
         (grid-width (+ (slothbar-date--calendar-grid-width cell columns)
                        (* 2 padding)))
         (bar-width (or (and (boundp 'slothbar--bar) slothbar--bar
                             (slothbar-pixel-width slothbar--bar))
                        (and (boundp 'slothbar-width) slothbar-width)
                        0))
         (max-width (if (> bar-width 0)
                        (max grid-width (- bar-width (* 2 padding)))
                      most-positive-fixnum))
         (desired-width (max grid-width
                             (+ (or (slothbar-menu--text-width title) 0)
                                (* 2 gutter))))
         (width (min desired-width max-width))
         (available (- width (* 2 gutter)))
         (title-lines (slothbar-date--calendar-title-lines title available)))
    (list width (* row-height (+ (length title-lines) 1 rows))
          cell row-height))))

(defun slothbar-date--calendar-majority-month (cell-months)
  "Return the most frequent month in CELL-MONTHS; first wins ties."
  (let ((counts nil)
        (best nil)
        (best-count 0))
    (dolist (row cell-months)
      (dolist (month row)
        (when month
          (let ((entry (assoc month counts)))
            (if entry
                (cl-incf (cdr entry))
              (push (cons month 1) counts)))
          (let ((count (cdr (assoc month counts))))
            (when (> count best-count)
              (setq best month
                    best-count count))))))
    best))

(defun slothbar-date--calendar-render (view width height cell row-height)
  "Render normalized VIEW into a WIDTH x HEIGHT RGBA frame.
CELL is the day-cell width and ROW-HEIGHT is the row height."
  (if (slothbar-calendar-view-mayan view)
      (slothbar-mayan--render view width height cell row-height)
  (let* ((frame (make-string (* width height 4) 0))
         (background (or (slothbar--background-color)
                         (slothbar-color-from-name "#000000")))
         (foreground (or (slothbar--foreground-color)
                         (slothbar-color-from-name "#ffffff")))
         (background-alpha (slothbar-popup--background-alpha))
         (padding slothbar-menu-padding)
         (gutter (slothbar-date--calendar-gutter))
         (available (- width (* 2 gutter)))
         (title-lines (slothbar-date--calendar-title-lines
                       (or (slothbar-calendar-view-title view) "")
                       available))
         (weekdays (vconcat (or (slothbar-calendar-view-weekdays view) [])))
         (week-start (or (slothbar-calendar-view-week-start view) 0))
         (columns (or (slothbar-calendar-view-week-length view) 7))
         (rows (or (slothbar-calendar-view-rows view) nil))
         (rtl (slothbar-calendar-view-rtl view))
         (gap slothbar-date-calendar-column-gap)
         (grid-width (slothbar-date--calendar-grid-width cell columns))
         (grid-x (max padding (floor (- width grid-width) 2)))
         (weekday-y (* row-height (length title-lines)))
         (cell-months (slothbar-calendar-view-cell-months view))
         (primary-month (and cell-months
                             (slothbar-date--calendar-majority-month
                              cell-months)))
         (tint-color (slothbar-menu--mix-color foreground background 0.10))
         (separator-color (slothbar-menu--mix-color foreground background 0.35))
         (current-day (slothbar-calendar-view-current-day view))
         (current-cell (slothbar-calendar-view-current-cell view))
         (current-color (slothbar-menu--mix-color foreground background 0.18))
         (seen 0))
    (slothbar-menu--fill frame width height background background-alpha)
    (slothbar-menu--render-label frame width height padding 0 "◀" foreground)
    (slothbar-menu--render-label
     frame width height
     (- width padding (or (slothbar-menu--text-width "▶") 0))
     0 "▶" foreground)
    (cl-loop for line in title-lines
             for line-index from 0 do
             (slothbar-menu--render-label
              frame width height
              (+ gutter
                 (max 0 (/ (- available (or (slothbar-menu--text-width line) 0))
                           2)))
              (* row-height line-index)
              line foreground))
    (cl-loop for month-row in cell-months
             for row-index from 0 do
             (dotimes (col columns)
               (let ((month (and (> col 0) (nth col month-row))))
                 (when (and month primary-month (/= month primary-month))
                   (slothbar-menu--fill-row
                    frame width
                    (+ grid-x (* col (+ cell gap)))
                    (+ weekday-y (* row-height (1+ row-index)))
                    cell row-height tint-color background-alpha)))))
    (cl-loop for month-row in cell-months
             for row-index from 0 do
             (dotimes (col (1- columns))
               (let ((left (and (> col 0) (nth col month-row)))
                     (right (nth (1+ col) month-row)))
                 (when (and left right (/= left right))
                   (slothbar-menu--fill-row
                    frame width
                    (+ grid-x (* (1+ col) (+ cell gap)) (- (/ gap 2)))
                    (+ weekday-y (* row-height (1+ row-index)))
                    1 row-height separator-color)))))
    (dotimes (col columns)
      (let* ((visual-col (if rtl (- columns 1 col) col))
             (label (if (> (length weekdays) 0)
                        (aref weekdays (mod (+ week-start col)
                                            (length weekdays)))
                      "")))
        (slothbar-menu--render-label
         frame width height
         (+ grid-x (* visual-col (+ cell gap))
            (max 0 (/ (- cell (or (slothbar-menu--text-width label) 0)) 2)))
         weekday-y label foreground)))
    (cl-loop for row in rows
             for row-index from 0 do
             (dotimes (col columns)
               (let* ((day (nth col row))
                      (visual-col (if rtl (- columns 1 col) col))
                      (cell-x (+ grid-x (* visual-col (+ cell gap))))
                      (cell-y (+ weekday-y (* row-height (1+ row-index)))))
                 (when (or (numberp day) (stringp day))
                   (cl-incf seen)
                   (when (or (and current-day (= seen current-day))
                             (and current-cell
                                  (= row-index (car current-cell))
                                  (= col (cdr current-cell))))
                     (slothbar-menu--fill-row
                      frame width cell-x cell-y cell row-height
                      current-color background-alpha))
                   (let ((label (if (numberp day)
                                    (number-to-string day)
                                  day)))
                     (slothbar-menu--render-label
                      frame width height
                      (+ cell-x
                         (max 0 (/ (- cell
                                      (or (slothbar-menu--text-width label) 0))
                                   2)))
                      cell-y
                      label foreground))))))
    frame)))

(defun slothbar-date--calendar-module-x (m)
  "Return M's left edge in its bar."
  (let* ((bar (slothbar-module--bar m))
         (placement (and bar
                         (cl-find-if
                          (lambda (entry) (eq m (cadr entry)))
                          (slothbar-placements bar)))))
    (if placement (caar placement) 0)))

(defun slothbar-date--calendar-anchor-x
    (bar module-x module-width popup-width)
  "Return popup X for BAR using MODULE-X, MODULE-WIDTH, and POPUP-WIDTH.
The xdg positioner places the popup's left edge at the anchor x.  Align
left-side modules by their left edge and right-side modules by their
right edge."
  (let ((bar-width (or (slothbar-pixel-width bar) slothbar-width 0)))
    (if (and (> bar-width 0)
             (< module-x (/ bar-width 2)))
        module-x
      (- (+ module-x module-width) popup-width))))

(defsubst slothbar-date--select-calendar (m)
  "Select a calendar for M with fallback semantics.
In order of preference:
- `slothbar-date-calendar' slot
- `slothbar-date-preferred-calendar' slot
- `slothbar-date-preferred-calendar'
- gregorian"
  (or (slothbar-date-calendar m)
      (slothbar-date-preferred-calendar m)
      slothbar-date-preferred-calendar
      'gregorian))

(defun slothbar-date--calendar-sync (m)
  "Synchronize M's calendar year/month with its selected calendar.
Clear stale state when the calendar changes.  If M was showing the
previous current period, advance it when the current day/month changes;
preserve an explicitly navigated month."
  (let* ((calendar (slothbar-date--select-calendar m))
         (context (slothbar-date-calendar-context m))
         (current (slothbar-calendar-current-year-month calendar))
         (old-current (slothbar-date-calendar-current m))
         (viewing (list (slothbar-date-calendar-year m)
                        (slothbar-date-calendar-month m))))
    (cond
     ((not (eq context calendar))
      (if current
          (setf (slothbar-date-calendar-year m) (nth 0 current)
                (slothbar-date-calendar-month m) (nth 1 current)
                (slothbar-date-calendar-context m) calendar
                (slothbar-date-calendar-current m) current)
        (setf (slothbar-date-calendar-year m) nil
              (slothbar-date-calendar-month m) nil
              (slothbar-date-calendar-context m) nil
              (slothbar-date-calendar-current m) nil)))
     (current
      (when (and old-current
                 (not (equal current old-current))
                 (equal viewing old-current))
        (setf (slothbar-date-calendar-year m) (nth 0 current)
              (slothbar-date-calendar-month m) (nth 1 current)))
      (setf (slothbar-date-calendar-current m) current)))))

(defvar slothbar-date--week-start-subscribers 0
  "Number of date modules watching `calendar-week-start-day'.")

(defvar slothbar-date--open-modules nil
  "Date modules with open calendar popups.")

(defun slothbar-date--week-start-changed (_symbol _new operation where)
  "Refresh open calendars when `calendar-week-start-day' changes.
OPERATION and WHERE limit this to direct set operations."
  (when (and (eq operation 'set) (null where))
    (dolist (module (copy-sequence slothbar-date--open-modules))
      (run-at-time 0 nil
                   #'(lambda ()
                       (slothbar-date--calendar-refresh module))))))

(defun slothbar-date--subscribe-week-start ()
  "Start watching `calendar-week-start-day' for date popups."
  (when (zerop slothbar-date--week-start-subscribers)
    (add-variable-watcher 'calendar-week-start-day
                          #'slothbar-date--week-start-changed))
  (cl-incf slothbar-date--week-start-subscribers))

(defun slothbar-date--unsubscribe-week-start ()
  "Stop watching `calendar-week-start-day' when no date module remains."
  (setq slothbar-date--week-start-subscribers
        (max 0 (1- slothbar-date--week-start-subscribers)))
  (when (zerop slothbar-date--week-start-subscribers)
    (remove-variable-watcher 'calendar-week-start-day
                             #'slothbar-date--week-start-changed)))

(defun slothbar-date--calendar-close (m)
  "Close M's calendar popup."
  (setq slothbar-date--open-modules
        (delq m slothbar-date--open-modules))
  (when-let* ((popup (slothbar-date-calendar-popup m)))
    (setf (slothbar-popup-done-function popup) nil
          (slothbar-popup-motion-function popup) nil
          (slothbar-popup-button-function popup) nil)
    (slothbar-popup-destroy popup))
  (setf (slothbar-date-calendar-popup m) nil))

(defun slothbar-date--calendar-refresh (m)
  "Redraw M's calendar popup for its current month."
  (when-let* ((popup (slothbar-date-calendar-popup m))
              (view (slothbar-date--calendar-view m)))
    (pcase-let* ((`(,width ,height ,cell ,row-height)
                  (slothbar-date--calendar-geometry view))
                 (popup-width (slothbar-popup-width popup))
                 (popup-height (slothbar-popup-height popup)))
      (if (or (> width popup-width)
              (> height popup-height))
          ;; A larger month needs a new surface/positioner.  Defer so the
          ;; popup click event can finish before creating a new xdg popup.
          (progn
            (slothbar-date--calendar-close m)
            (run-at-time 0 nil
                         (lambda () (slothbar-date--calendar-open m 0))))
        ;; Render into the existing surface size so a shorter month clears
        ;; the previous month's trailing rows.
        (slothbar-popup-present
         popup (slothbar-date--calendar-render
                view popup-width popup-height cell row-height))))))

(defun slothbar-date--calendar-cycle (m delta)
  "Move M's calendar popup by DELTA months."
  (when-let* ((view (slothbar-date--calendar-view m))
              (target (if (> delta 0)
                          (slothbar-calendar-view-next view)
                        (slothbar-calendar-view-previous view))))
    (setf (slothbar-date-calendar-year m) (nth 0 target)
          (slothbar-date-calendar-month m) (nth 1 target)
          (slothbar-date-calendar-context m) (slothbar-date--select-calendar m))
    (slothbar-date--calendar-refresh m)
    t))

(defun slothbar-date--calendar-click (m x y button)
  "Handle calendar popup BUTTON at X,Y on M."
  (pcase button
    ((or :scroll-up :scroll-down)
     (slothbar-date--calendar-cycle m (if (eq button :scroll-up) -1 1)))
    ((or :left :right)
     (when-let* ((view (slothbar-date--calendar-view m)))
       (pcase-let* ((`(,width _height ,cell ,row-height)
                     (slothbar-date--calendar-geometry view)))
         (cond
          ((< y row-height)
           (cond
            ((< x (+ slothbar-menu-padding cell))
             (slothbar-date--calendar-cycle m -1))
            ((>= x (- width slothbar-menu-padding cell))
             (slothbar-date--calendar-cycle m 1))
            ((eq button :right)
             (slothbar-date--calendar-close m))))
          ((eq button :right)
           (slothbar-date--calendar-close m))))))))

(defun slothbar-date--calendar-open (m _x)
  "Open M's calendar popup at module-local X."
  (let ((bar (slothbar-module--bar m)))
    (slothbar-date--calendar-sync m)
    (let ((view (slothbar-date--calendar-view m)))
      (unless view
        (message "Calendar view unavailable for %s"
                 (slothbar-date--select-calendar m)))
      (when (and bar view)
        (pcase-let* ((`(,width ,height ,cell ,row-height)
                      (slothbar-date--calendar-geometry view))
                     (popup (slothbar-popup-create
                             bar
                             (slothbar-date--calendar-anchor-x
                              bar
                              (slothbar-date--calendar-module-x m)
                              (max 1 (or (slothbar-module-width m) 0))
                              width)
                             (if (slothbar-bottom bar) 0
                               (slothbar-pixel-height bar))
                             width height)))
          (if (not popup)
              (message "Calendar popups are not supported by this backend")
            (setf (slothbar-date-calendar-popup m) popup)
            (unless (memq m slothbar-date--open-modules)
              (push m slothbar-date--open-modules))
            (setf (slothbar-popup-button-function popup)
                  (lambda (px py button)
                    (slothbar-date--calendar-click m px py button))
                  (slothbar-popup-done-function popup)
                  (lambda ()
                    (setq slothbar-date--open-modules
                          (delq m slothbar-date--open-modules))
                    (setf (slothbar-date-calendar-popup m) nil))
                  (slothbar-popup-redraw-function popup)
                  (lambda ()
                    (when-let* ((current (slothbar-date-calendar-popup m))
                                (view (slothbar-date--calendar-view m)))
                      (slothbar-popup-present
                       current
                       (slothbar-date--calendar-render
                        view width height cell row-height)))))
            (slothbar-popup-present
                               popup (slothbar-date--calendar-render
                                      view width height cell row-height))
            popup))))))

(cl-defmethod slothbar-module-hover ((m slothbar-date) x _y)
  "Highlight M when X is non-nil; Y is ignored."
  (let ((hover (and x t)))
    (unless (eq hover (slothbar-date-hover m))
      (setf (slothbar-date-hover m) hover
            (slothbar-module-needs-refresh? m) t)
      (when (and (slothbar-enabled-p)
                 (slothbar-module--backend m))
        (slothbar-refresh-modules nil (slothbar-module--bar m))))))

(cl-defmethod slothbar-module-click ((m slothbar-date) x _y button)
  "Open or close M's calendar popup for a left/right BUTTON at X."
  (when (memq button '(:left :right))
    (if (slothbar-date-calendar-popup m)
        (slothbar-date--calendar-close m)
      ;; Do not create an xdg popup from inside the pointer dispatch that
      ;; delivered this click.  Wait until the current event has unwound so
      ;; the compositor can send the popup configure event.
      (run-at-time
       0 nil
       (lambda ()
         (condition-case err
             (slothbar-date--calendar-open m x)
           (error
            (slothbar--log-debug* "calendar popup open failed: %S" err))))))))

(cl-defmethod slothbar-module-exit :before ((m slothbar-date))
  "Close M's calendar popup when the module exits."
  (slothbar-date--calendar-close m)
  (slothbar-date--unsubscribe-week-start))

(defsubst slothbar-date--format-spec (icon)
  "Build the `format-spec' spec used to generate module text given ICON."
  `((?i . ,(string icon))))

(cl-defmethod slothbar-module-update-status ((m slothbar-date))
  "Poll the wifi status and check whether to update the M's text."
  (let* ((date (apply (slothbar-date--calendar-string-fn-or-default
                       m (slothbar-date-calendar m))
                      (slothbar-module-format m) nil)))
    (unless (equal date (slothbar-module-text m))
      (setf
       (slothbar-module-format-spec m)
       (slothbar-date--format-spec (slothbar-module-icon m))
       (slothbar-module-text m) date
       (slothbar-module-needs-refresh? m) t))))

(cl-defmethod slothbar-module-init :before ((m slothbar-date))
  "Set the M's icon and update the text."
  (slothbar-date--subscribe-week-start)
  (slothbar-module-update-status m))

;;; 1. Calendar registry & modifier engine

(cl-defstruct slothbar-calendar-spec
  "Definition for a custom calendar backend."
  name          ; Symbol (e.g., 'french, 'julian, 'bahai)
  rollover-fn   ; Optional (lambda (time zone) -> adjusted-time)
  resolve-fn    ; (lambda (abs-date decoded time zone) -> alist of (CHAR . VAL))
  format-fn     ; same signature as format-time-string
  view-fn       ; (lambda (year month) -> calendar view plist)
  current-fn)   ; (lambda (time zone) -> (YEAR MONTH))

(defun slothbar-register-calendar (name &rest args)
  "Register calendar NAME with keyword ARGS.
ARGS are :rollover-fn, :resolve-fn, :format-fn, :view-fn, and
:current-fn."
  (puthash name (apply #'make-slothbar-calendar-spec :name name args) slothbar-calendar-registry))

(cl-defstruct (slothbar-calendar-view
               (:constructor slothbar-calendar-view--make)
               (:copier nil))
  "Normalized month view used by calendar popups."
  title
  week-length
  week-start
  weekdays
  previous
  next
  rows
  first-week
  week-count
  week-label-column
  cell-months
  mayan
  rtl
  current-day
  current-cell)

(defun slothbar-calendar--normalize-view (view)
  "Normalize VIEW plist into a `slothbar-calendar-view', or return nil."
  (when (and (listp view)
             (or (plist-get view :rows)
                 (plist-get view :mayan)))
    (slothbar-calendar-view--make
     :title (plist-get view :title)
     :week-length (or (plist-get view :week-length) 7)
     :week-start (or (plist-get view :week-start) 0)
     :weekdays (or (plist-get view :weekdays) [] )
     :previous (plist-get view :previous)
     :next (plist-get view :next)
     :rows (plist-get view :rows)
     :first-week (plist-get view :first-week)
     :week-count (plist-get view :week-count)
     :week-label-column (plist-get view :week-label-column)
     :cell-months (plist-get view :cell-months)
     :mayan (plist-get view :mayan)
     :rtl (plist-get view :rtl)
     :current-day (plist-get view :current-day)
     :current-cell (plist-get view :current-cell))))

(defun slothbar-calendar--grid-from-absolute (first-absolute days week-start)
  "Return a week grid for DAYS days starting at FIRST-ABSOLUTE.
WEEK-START is 0 for Sunday through 6 for Saturday."
  (let* ((offset (mod (- (mod first-absolute 7) week-start) 7))
         (cells (append (make-list offset nil)
                        (cl-loop for day from 1 to days collect day)))
         (padding (mod (- 7 (mod (length cells) 7)) 7)))
    (setq cells (append cells (make-list padding nil)))
    (cl-loop for index from 0 below (length cells) by 7
             collect (cl-subseq cells index (+ index 7)))))

(defun slothbar-calendar--grid-from-days (days week-length)
  "Return a week grid of DAYS day numbers using WEEK-LENGTH columns."
  (let* ((cells (append (number-sequence 1 days) nil))
         (padding (mod (- week-length (mod (length cells) week-length))
                       week-length)))
    (setq cells (append cells (make-list padding nil)))
    (cl-loop for index from 0 below (length cells) by week-length
             collect (cl-subseq cells index (+ index week-length)))))

(defun slothbar-calendar--preferred-week-start ()
  "Return `calendar-week-start-day' clamped to 0..6, or Sunday."
  (let ((start (if (boundp 'calendar-week-start-day)
                   calendar-week-start-day
                 0)))
    (if (and (integerp start) (<= 0 start) (< start 7)) start 0)))

(defun slothbar-calendar--view-gregorian (year month)
  "Return a Gregorian month view plist for YEAR and MONTH."
  (let ((week-start (slothbar-calendar--preferred-week-start)))
    (list :title (format-time-string
                  "%B %Y"
                  (encode-time (list 0 0 12 1 month year nil nil 0))
                  "UTC")
          :week-length 7
          :week-start week-start
          :weekdays (if (boundp 'calendar-day-abbrev-array)
                        calendar-day-abbrev-array
                      ["Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"])
          :previous (slothbar-date--month-shift year month -1)
          :next (slothbar-date--month-shift year month 1)
          :rows (slothbar-date--month-grid year month week-start))))

(defun slothbar-calendar-current-year-month (calendar &optional time zone)
  "Return (YEAR MONTH) for CALENDAR at TIME and ZONE.
Use the calendar spec's `current-fn' when present; Gregorian uses
`decode-time'.  Return nil when the calendar cannot supply a current
year and month."
  (let ((time (or time (current-time))))
    (if (or (null calendar) (eq calendar 'gregorian))
        (let ((decoded (decode-time time zone)))
          (list (decoded-time-year decoded) (decoded-time-month decoded)))
      (let ((spec (gethash calendar slothbar-calendar-registry)))
        (when (and spec (slothbar-calendar-spec-current-fn spec))
          (funcall (slothbar-calendar-spec-current-fn spec) time zone))))))

(defun slothbar-calendar-view (calendar year month)
  "Return normalized month view for CALENDAR at YEAR and MONTH.
Return nil when the calendar has no view implementation."
  (let ((spec (and calendar
                   (gethash calendar slothbar-calendar-registry))))
    (slothbar-calendar--normalize-view
     (when (and spec (slothbar-calendar-spec-view-fn spec))
       (funcall (slothbar-calendar-spec-view-fn spec) year month)))))

(defun slothbar-date--calendar-view (m)
  "Return M's normalized calendar view for its current year/month."
  (slothbar-date--calendar-sync m)
  (let ((calendar (slothbar-date--select-calendar m))
        (year (slothbar-date-calendar-year m))
        (month (slothbar-date-calendar-month m)))
    (when (and year month)
      (let ((view (slothbar-calendar-view calendar year month)))
        (when (and view
                   (not (memq calendar '(iso mayan)))
                   (equal (slothbar-calendar-current-year-month calendar)
                          (list year month)))
          (let ((day (string-to-number
                      (slothbar-format-calendar-time-string calendar "%d"))))
            (when (> day 0)
              (setf (slothbar-calendar-view-current-day view) day))))
        view))))

(defun slothbar-calendar-apply-modifiers (val flag width &optional default-pad numeric-p)
  "Apply strftime-style FLAG (-, _, 0, ^, #) and WIDTH to VAL.
For negative numbers when NUMERIC-P is non-nil, zero-padding (`0') pads
the digits to WIDTH inside the minus sign (e.g., -43 with width 4 -> \"-0043\"),
while space-padding (`_') pads the final signed string to WIDTH."
  (let* ((neg-p (and numeric-p (numberp val) (< val 0)))
         (str (if (numberp val) (number-to-string (abs val)) val))
         (pad-char (cond ((eq flag ?-) nil)
                         ((eq flag ?_) ?\s)
                         ((eq flag ?0) ?0)
                         (t default-pad))))
    ;; 1. Zero-padding pads digits to WIDTH inside the sign: -0043
    (when (and (eq pad-char ?0) width (> width (length str)))
      (setq str (concat (make-string (- width (length str)) ?0) str)))
    ;; 2. Reattach sign
    (when neg-p
      (setq str (concat "-" str)))
    ;; 3. Space-padding pads the complete string outside the sign
    (when (and (eq pad-char ?\s) width (> width (length str)))
      (setq str (concat (make-string (- width (length str)) ?\s) str)))
    ;; 4. Apply case modifiers
    (cond ((eq flag ?^) (upcase str))
          ((eq flag ?#) (if numeric-p str (downcase str)))
          (t str))))

(defun slothbar-calendar-roman-numeral (n)
  "Convert positive integer N to a Roman numeral string."
  (let ((numerals '((1000 . "M") (900 . "CM") (500 . "D") (400 . "CD")
                    (100 . "C") (90 . "XC") (50 . "L") (40 . "XL")
                    (10 . "X") (9 . "IX") (5 . "V") (4 . "IV") (1 . "I")))
        (res ""))
    (dolist (pair numerals res)
      (while (>= n (car pair))
        (setq res (concat res (cdr pair))
              n (- n (car pair)))))))

;;; 2. Reusable Rollover Helpers (Midnight vs. Sunset)

(defun slothbar-calendar-sunset-rollover (time zone)
  "Advance TIME by 1 calendar day if time in ZONE is at or after sunset.
Requires variable `calendar-latitude' and variable `calendar-longitude'
to be configured."
  (if (not (and (bound-and-true-p calendar-latitude)
                (bound-and-true-p calendar-longitude)))
      time
    (let* ((decoded (decode-time time zone))
           (greg-date (list (decoded-time-month decoded)
                            (decoded-time-day decoded)
                            (decoded-time-year decoded)))
           ;; `solar-sunrise-sunset' dynamically binds `date' and `calendar-time-zone'
           (tz-secs (or (decoded-time-zone decoded) 0))
           (calendar-time-zone (/ tz-secs 60))
           (calendar-standard-time-zone-name (or (format-time-string "%Z" time zone) "UTC"))
           (calendar-daylight-savings-starts nil)
           (calendar-daylight-savings-ends nil)
           (solar-info (let ((date greg-date))
                         (solar-sunrise-sunset date)))
           (sunset-hours (car (nth 1 solar-info))) ; Local solar time in fractional hours
           (cur-hours (+ (decoded-time-hour decoded)
                         (/ (decoded-time-minute decoded) 60.0)
                         (/ (decoded-time-second decoded) 3600.0))))
      (if (and sunset-hours (>= cur-hours sunset-hours))
          (time-add time (seconds-to-time 86400))
        time))))

;;; 3. Unified calendar formatter

(defun slothbar-format-calendar-time-string (calendar format-string &optional time zone)
  "Format TIME according to FORMAT-STRING using CALENDAR.
CALENDAR is a symbol registered via `slothbar-register-calendar' (e.g.,
\='french, \='julian, \='bahai, or \='gregorian).  Unrecognized
directives fall back to `format-time-string'."
  (let* ((time (or time (current-time)))
         (spec (gethash calendar slothbar-calendar-registry)))
    (cond
     ((not spec)
      (error "Unknown calendar: %s" calendar))
     (t
      (let* ((eff-time (if-let* ((fn (slothbar-calendar-spec-rollover-fn spec)))
                           (funcall fn time zone)
                         time))
             (decoded (decode-time eff-time zone))
             (raw-y (decoded-time-year decoded))
             ;; `decode-time' uses astronomical year 0 for 1 BCE, whereas
             ;; `calendar-absolute-from-gregorian' has no year 0 (-1 = 1 BCE).
             (cal-y (if (<= raw-y 0) (1- raw-y) raw-y))
             (greg-date (list (decoded-time-month decoded)
                              (decoded-time-day decoded)
                              cal-y))
             ;; (greg-date (list (decoded-time-month decoded)
             ;;                  (decoded-time-day decoded)
             ;;                  (decoded-time-year decoded)))
             (abs-date (calendar-absolute-from-gregorian greg-date))
             ;; Resolver returns an alist of (CHAR . (VAL DEFAULT-PAD NUMERIC-P))
             (tokens (funcall (slothbar-calendar-spec-resolve-fn spec)
                              abs-date decoded time zone))
             (case-fold-search nil)
             (pre-formatted
              (replace-regexp-in-string
               "%\\([-_0^#]?\\)\\([0-9]*\\)\\([^[:blank:][:cntrl:][:digit:]#^-_]\\)"
               (lambda (match)
                 (let* ((flag-str (match-string 1 match))
                        (flag (unless (string-empty-p flag-str) (string-to-char flag-str)))
                        (width-str (match-string 2 match))
                        (width (unless (string-empty-p width-str) (string-to-number width-str)))
                        (dir (string-to-char (match-string 3 match)))
                        (entry (assq dir tokens)))
                   (cond
                    ((eq dir ?%) "%%")
                    (entry
                     (let ((val (nth 1 entry))
                           (def-pad (nth 2 entry))
                           (num-p (nth 3 entry))
                           (def-width (nth 4 entry)))
                       (if (functionp val)
                           (funcall val flag width)
                         (slothbar-calendar-apply-modifiers
                          val flag (or width def-width) def-pad num-p))))
                    ;; Leave unhandled directives (e.g., %Z, %z) for format-time-string
                    (t match))))
               format-string t t)))
        ;; Note: pass original `time' so %Z, %z, and %s reflect true instant
        (format-time-string pre-formatted time zone))))))

;;; Bahá’í Calendar (with optional sunset rollover)

(require 'cal-bahai)

(defconst slothbar-bahai-weekdays
  ["Jamál" "Kamál" "Fiḍál" "’Idál" "Istijlál" "Istiqlál" "Jalál"])

(defcustom slothbar-bahai-day-style 'arabic
  "How Bahá’í calendar popups label days and years.
`arabic' uses ASCII digits; `arabic-indic' uses Arabic-Indic digits."
  :type '(choice (const arabic) (const arabic-indic))
  :group 'slothbar-date)

(defun slothbar-bahai--arabic-indic (number)
  "Return NUMBER using Arabic-Indic digits."
  (cl-loop for character across (number-to-string number)
           concat (char-to-string (+ #x0660 (- character ?0)))))

(defun slothbar-bahai--number-label (number)
  "Return NUMBER according to `slothbar-bahai-day-style'."
  (if (eq slothbar-bahai-day-style 'arabic-indic)
      (slothbar-bahai--arabic-indic number)
    (number-to-string number)))

(defun slothbar-bahai--day-rows (rows)
  "Translate numeric ROWS into the configured Bahá’í day style."
  (if (eq slothbar-bahai-day-style 'arabic-indic)
      (mapcar
       (lambda (row)
         (mapcar (lambda (day)
                   (if (numberp day)
                       (slothbar-bahai--number-label day)
                     day))
                 row))
       rows)
    rows))

(defun slothbar-calendar--resolve-bahai (abs-date decoded _time _zone)
  "Build `format-time-string'-like spec for the Bahá’í calendar at ABS-DATE.
ABS-DATE is absolute from gregorian and DECODED is the `decode-time' timestamp."
  (let* ((b-date (calendar-bahai-from-absolute abs-date))
         (m (nth 0 b-date)) (d (nth 1 b-date)) (y (nth 2 b-date))
         (doy (1+ (- abs-date (calendar-bahai-to-absolute (list 1 1 y)))))
         (mon-full (cond ((= m 19) "Ayyám-i-Há")
                         ((= m 20) (aref calendar-bahai-month-name-array 18))
                         (t (aref calendar-bahai-month-name-array (1- m)))))
         (mon-abbr (if (= m 19) "Ayy" (substring mon-full 0 (min 3 (length mon-full)))))
         (day-name (if (= m 19) (format "Ayyám-i-Há %d" d)
                     (aref calendar-bahai-month-name-array (1- d))))
         (dow (decoded-time-weekday decoded))
         (wday-full (aref slothbar-bahai-weekdays dow))
         (wday-num (1+ (mod (1+ dow) 7)))
         (kull (1+ (/ (1- y) 361)))
         (vahid (1+ (/ (mod (1- y) 361) 19))))
    `((?a ,(substring wday-full 0 3) nil nil)
      (?A ,wday-full nil nil)
      (?u ,wday-num nil t)
      (?w ,(1- wday-num) nil t)
      (?d ,d ?0 t 2)
      (?e ,d ?\s t 2)
      (?E ,day-name nil nil)
      (?j ,doy ?0 t 3)
      (?b ,mon-abbr nil nil)
      (?h ,mon-abbr nil nil)
      (?B ,mon-full nil nil)
      (?m ,m ?0 t 2)
      (?Y ,y ?0 t 3)
      (?y ,(mod (abs y) 100) ?0 t 2)
      (?· ,(slothbar-bahai--arabic-indic y) nil nil)
      (?V ,vahid ?0 t 2)
      (?K ,kull nil t)
      (?F ,(lambda (f w)
             (format "%s-%02d-%02d"
                     (slothbar-calendar-apply-modifiers
                      y f (or w 3) ?0 t)
                     m d))))))

(defun slothbar-format-bahai-time-string (format-string &optional time zone)
  "Format TIME according to FORMAT-STRING using the Bahá’í (Badí’) calendar.

This is a convenience wrapper around
`slothbar-format-calendar-time-string' for the `bahai' calendar backend.
Uses `my-calendar-sunset-rollover' to advance the date and weekday at
local sunset when variable `calendar-latitude' and variable
`calendar-longitude' are set.  TIME and ZONE have the same meanings as
in `format-time-string'.

Supports standard `format-time-string' flags (`-', `_', `0', `^', `#') and
field widths, as well as the following Bahá’í-specific directives:

  %A   Full Bahá’í weekday name (Jalál, Jamál, Kamál, Fiḍál, ’Idál, Istijlál,
       Istiqlál)
  %a   Abbreviated 3-letter Bahá’í weekday name (Jal, Jam, Kam, Fiḍ, ’Id, Ist)
  %u   Bahá’í weekday number (1=Jalál/Saturday .. 7=Istiqlál/Friday)
  %w   Zero-based Bahá’í weekday number (0=Jalál .. 6=Istiqlál)
  %B   Full Bahá\='í month name (Bahá..\='Alá\=', or Ayyám-i-Há for intercalary
       days)
  %b   Abbreviated 3-letter month name (e.g., \"Bah\", \"Ayy\", \"’Al\")
  %h   Same as %b
  %m   Bahá’í month number (01..18=Bahá..Mulk, 19=Ayyám-i-Há, 20=\='Alá\=')
  %d   Zero-padded day of Bahá’í month (01..19, or 01..05 in Ayyám-i-Há)
  %e   Space-padded day of Bahá’í month ( 1..19)
  %E   Bahá’í attribute name for the day of month (or \"Ayyám-i-Há N\")
  %j   Day of the Bahá’í year counting from Naw-Rúz (001..366)
  %Y   Year of the Bahá’í Era (B.E., 1 = 1844 CE)
  %y   Two-digit year within century (00..99)
  %·   Year in Arabic-Indic digits
  %V   Váḥid 19-year cycle number (01..19)
  %K   Kull-i-Shay’ 361-year cycle number (e.g., \"1\")
  %F   ISO-style numeric Bahá’í date (YYY-MM-DD)

Any unrecognized directives (such as %H, %M, %S, %T, %Z, or %z) fall back
to `format-time-string' using the unshifted civil timestamp."
  (slothbar-format-calendar-time-string 'bahai format-string time zone))

(defun slothbar-calendar--bahai-month-name (month)
  "Return the Bahá’í month name for pseudo-month MONTH.
Months 1..18 are ordinary months, 19 is Ayyám-i-Há, and 20 is ‘Alá’."
  (cond
   ((= month 19) "Ayyám-i-Há")
   ((= month 20) (aref calendar-bahai-month-name-array 18))
   (t (aref calendar-bahai-month-name-array (1- month)))))

(defun slothbar-calendar--bahai-month-start (year month)
  "Return the absolute start date of Bahá’í YEAR and MONTH."
  (let ((nawruz (calendar-bahai-nawruz year))
        (ayyam (if (calendar-bahai-leap-year-p year) 5 4)))
    (cond
     ((= month 19) (+ nawruz (* 18 19)))
     ((= month 20) (+ nawruz (* 18 19) ayyam))
     (t (+ nawruz (* 19 (1- month)))))))

(defun slothbar-calendar--bahai-month-days (year month)
  "Return the number of days in Bahá’í YEAR and MONTH."
  (cond ((= month 19) (if (calendar-bahai-leap-year-p year) 5 4))
        ((= month 20) 19)
        (t 19)))

(defun slothbar-calendar--bahai-shift (year month delta)
  "Return Bahá’í (YEAR MONTH) shifted by DELTA pseudo-months."
  (let ((month (+ month delta)))
    (cond ((< month 1) (list (1- year) 20))
          ((> month 20) (list (1+ year) 1))
          (t (list year month)))))

(defun slothbar-calendar--view-bahai (year month)
  "Return a Bahá’í month view for YEAR and MONTH."
  (let ((weekdays
         (vconcat
          (mapcar (lambda (name)
                    (substring name 0 (min 3 (length name))))
                  (append slothbar-bahai-weekdays nil)))))
    (list :title (format "%s %s"
                         (slothbar-calendar--bahai-month-name month)
                         (slothbar-bahai--number-label year))
          :week-length 7
          :week-start 6
          :weekdays weekdays
          :previous (slothbar-calendar--bahai-shift year month -1)
          :next (slothbar-calendar--bahai-shift year month 1)
          :rows (slothbar-bahai--day-rows
                 (slothbar-calendar--grid-from-absolute
                  (slothbar-calendar--bahai-month-start year month)
                  (slothbar-calendar--bahai-month-days year month)
                  6)))))

(defun slothbar-calendar--current-bahai (time zone)
  "Return the current Bahá’í (YEAR MONTH) for TIME and ZONE."
  (let* ((rolled (slothbar-calendar-sunset-rollover time zone))
         (decoded (decode-time rolled zone))
         (raw-year (decoded-time-year decoded))
         (cal-year (if (<= raw-year 0) (1- raw-year) raw-year))
         (abs-date (calendar-absolute-from-gregorian
                    (list (decoded-time-month decoded)
                          (decoded-time-day decoded)
                          cal-year)))
         (bahai (calendar-bahai-from-absolute abs-date))
         (month (nth 0 bahai))
         (day (nth 1 bahai))
         (year (nth 2 bahai)))
    (list year (cond ((= month 19) (if (<= day 0) 19 20))
                     (t month)))))

(slothbar-register-calendar
 'bahai
 :rollover-fn #'slothbar-calendar-sunset-rollover
 :resolve-fn #'slothbar-calendar--resolve-bahai
 :format-fn #'slothbar-format-bahai-time-string
 :view-fn #'slothbar-calendar--view-bahai
 :current-fn #'slothbar-calendar--current-bahai)

;;; Chinese calendar

(require 'cal-china)

(defconst slothbar-chinese-zodiac-animals
  ["Rat" "Ox" "Tiger" "Rabbit" "Dragon" "Snake"
   "Horse" "Goat" "Monkey" "Rooster" "Dog" "Pig"]
  "The 12 Earthly Branch zodiac animals, indexed 0..11.")

(defconst slothbar-chinese-elements
  ["Wood" "Fire" "Earth" "Metal" "Water"]
  "The 5 Heavenly Stem elements (paired every 2 years), indexed 0..4.")

(defconst slothbar-chinese-day-names
  ["初一" "初二" "初三" "初四" "初五" "初六" "初七" "初八" "初九" "初十"
   "十一" "十二" "十三" "十四" "十五" "十六" "十七" "十八" "十九" "二十"
   "廿一" "廿二" "廿三" "廿四" "廿五" "廿六" "廿七" "廿八" "廿九" "三十"]
  "Traditional Chinese lunar day names (1..30).")

(defconst slothbar-chinese-month-names
  ["正月" "二月" "三月" "四月" "五月" "六月"
   "七月" "八月" "九月" "十月" "冬月" "臘月"]
  "Traditional Chinese lunar month names (1..12).")

(defconst slothbar-chinese-heavenly-stems
  ["甲" "乙" "丙" "丁" "戊" "己" "庚" "辛" "壬" "癸"]
  "The ten Heavenly Stems (Tiāngān) as CJK ideographs.")

(defconst slothbar-chinese-earthly-branches
  ["子" "丑" "寅" "卯" "辰" "巳" "午" "未" "申" "酉" "戌" "亥"]
  "The twelve Earthly Branches (Dìzhī) as CJK ideographs.")

(defcustom slothbar-chinese-day-style 'arabic
  "How calendar popups label Chinese lunar days.
`arabic' uses 1..30; `hanzi' uses traditional 初一..三十 names."
  :type '(choice (const arabic) (const hanzi))
  :group 'slothbar-date)

(defun slothbar-chinese--cjk-sexagesimal (cycle-year)
  "Return the CJK sexagesimal name for CYCLE-YEAR."
  (concat
   (aref slothbar-chinese-heavenly-stems (mod (1- cycle-year) 10))
   (aref slothbar-chinese-earthly-branches (mod (1- cycle-year) 12))))

(defun slothbar-chinese--huangdi-year (cycle cycle-year)
  "Return the continuous Huangdi year for CYCLE and CYCLE-YEAR."
  (+ (* cycle 60) cycle-year))

(defun slothbar-chinese--cycle-year (year)
  "Return (CYCLE CYCLE-YEAR) for Huangdi YEAR."
  (list (/ year 60) (mod year 60)))

(defun slothbar-calendar--resolve-chinese (abs-date _decoded _time _zone)
  "Build `format-time-string'-like spec for the Chinese calendar at ABS-DATE.
ABS-DATE is absolute from gregorian."
  (let* ((c-date (calendar-chinese-from-absolute abs-date))
         (cycle (nth 0 c-date))     ; 60-year cycle number (e.g., 78)
         (c-year (nth 1 c-date))    ; Year within cycle (1..60)
         (raw-month (nth 2 c-date)) ; Integer 1..12, or float (e.g., 6.5) for leap month
         (c-day (nth 3 c-date))     ; Lunar day (1..30)
         ;; Leap month detection
         (leap-p (floatp raw-month))
         (m-num (floor raw-month))
         ;; Day of Chinese lunar year (%j)
         (c-year-start (calendar-chinese-to-absolute (list cycle c-year 1 1)))
         (c-doy (1+ (- abs-date c-year-start)))
         ;; Sexagesimal Stem-Branch name (e.g., "Bing-Wu")
         (stem-branch (calendar-chinese-sexagesimal-name c-year))
         (cjk-sexagesimal (slothbar-chinese--cjk-sexagesimal c-year))
         ;; Zodiac Animal & Element (derived from 1..60 cycle year)
         (animal (aref slothbar-chinese-zodiac-animals (mod (1- c-year) 12)))
         (element (aref slothbar-chinese-elements (/ (mod (1- c-year) 10) 2)))
         ;; Chinese traditional month & day strings
         (hanzi-month (concat (if leap-p "閏" "")
                              (aref slothbar-chinese-month-names (1- m-num))))
         (hanzi-day (aref slothbar-chinese-day-names (1- c-day)))
         ;; English-style month string (e.g., "Month 10" or "Leap Month 6")
         (eng-month (format "%sMonth %d" (if leap-p "Leap " "") m-num))
         (eng-month-abbr (format "%sM%d" (if leap-p "L" "") m-num))
         ;; Continuous Huangdi (Yellow Emperor) year number (1 = 2697 BCE)
         (huangdi-year (+ (* (1- cycle) 60) c-year 60)))
    `((?C ,cycle ?0 t 2)
      (?y ,c-year ?0 t 2)
      (?Y ,huangdi-year ?0 t 4)
      (?N ,stem-branch nil nil)
      (?· ,cjk-sexagesimal nil nil)
      (?Z ,animal nil nil)
      (?E ,element nil nil)
      (?m ,m-num ?0 t 2)
      (?L ,(if leap-p "Leap" "") nil nil)
      (?b ,eng-month-abbr nil nil)
      (?h ,hanzi-month nil nil)
      (?B ,eng-month nil nil)
      (?d ,c-day ?0 t 2)
      (?e ,c-day ?\s t 2)
      (?D ,hanzi-day nil nil)
      (?j ,c-doy ?0 t 3)
      (?F ,(lambda (f w)
             (format "%s-%02d%s-%02d"
                     (slothbar-calendar-apply-modifiers huangdi-year f (or w 4) ?0 t)
                     m-num
                     (if leap-p "L" "")
                     c-day))))))

(defun slothbar-format-chinese-time-string (format-string &optional time zone)
  "Format TIME according to FORMAT-STRING using the Chinese lunisolar calendar.

This is a convenience wrapper around
`slothbar-format-calendar-time-string' for the `chinese' calendar
backend.  TIME and ZONE have the same meanings as in
`format-time-string'.

Supports standard `format-time-string' flags (`-', `_', `0', `^', `#') and
field widths, as well as the following Chinese-specific directives:

  %C   60-year sexagesimal cycle number (counting from 2637 BCE)
  %y   Year within the current 60-year cycle (01..60)
  %Y   Continuous Yellow Emperor (Huángdì) epoch year (1 = 2697 BCE)
  %N   Heavenly Stem–Earthly Branch name (e.g., \"Bing-Wu\")
  %·   Heavenly Stem–Earthly Branch CJK ideographs (e.g., \"丙午\")
  %E   Five Elements (Wǔxíng) name (Wood, Fire, Earth, Metal, Water)
  %Z   Zodiac animal name (Rat, Ox, Tiger, ..., Pig)
  %m   Lunar month number (01..12)
  %L   Leap month indicator (\"Leap\" during intercalary months, else \"\")
  %B   English lunar month label (e.g., \"Month 10\", \"Leap Month 6\")
  %b   Abbreviated English lunar month label (e.g., \"M10\", \"LM6\")
  %h   Traditional Chinese month name (e.g., \"正月\", \"閏六月\")
  %d   Zero-padded lunar day of month (01..30)
  %e   Space-padded lunar day of month ( 1..30)
  %D   Traditional Chinese lunar day name (e.g., \"初一\", \"廿八\")
  %j   Day of the Chinese lunar year (001..385)
  %F   ISO-style numeric date (YYYY-MM-DD, or YYYY-MML-DD on leap months)

Any unrecognized directives (such as %A, %H, %M, %S, %T, or %z) fall back
to `format-time-string'."
  (slothbar-format-calendar-time-string 'chinese format-string time zone))

(defun slothbar-chinese--months (year)
  "Return the lunar month numbers in Huangdi YEAR."
  (pcase-let* ((`(,cycle ,cycle-year) (slothbar-chinese--cycle-year year)))
    (delq nil (calendar-chinese-months cycle cycle-year))))

(defun slothbar-chinese--month-start (year month)
  "Return the absolute start of lunar MONTH in Huangdi YEAR."
  (pcase-let* ((`(,cycle ,cycle-year) (slothbar-chinese--cycle-year year)))
    (calendar-chinese-to-absolute (list cycle cycle-year month 1))))

(defun slothbar-chinese--shift (year month delta)
  "Return Chinese (YEAR MONTH) shifted by DELTA lunar months."
  (let* ((months (slothbar-chinese--months year))
         (index (cl-position month months :test #'=))
         (target (+ (or index 0) delta)))
    (cond
     ((< target 0)
      (let* ((previous-year (1- year))
             (previous-months (slothbar-chinese--months previous-year)))
        (list previous-year (car (last previous-months)))))
     ((>= target (length months))
      (list (1+ year) (car (slothbar-chinese--months (1+ year)))))
     (t (list year (nth target months))))))

(defun slothbar-chinese--month-days (year month)
  "Return the number of lunar days in MONTH of Huangdi YEAR."
  (let* ((next (slothbar-chinese--shift year month 1)))
    (- (slothbar-chinese--month-start (nth 0 next) (nth 1 next))
       (slothbar-chinese--month-start year month))))

(defun slothbar-chinese--month-label (month)
  "Return (HANZI ENGLISH) labels for lunar MONTH."
  (let* ((leap-p (floatp month))
         (number (floor month))
         (hanzi (concat (if leap-p "閏" "")
                        (aref slothbar-chinese-month-names (1- number))))
         (english (format "%sM%d" (if leap-p "Leap " "") number)))
    (list hanzi english)))

(defun slothbar-chinese--header (year month)
  "Build an informational Chinese calendar header for YEAR and MONTH."
  (pcase-let* ((`(,cycle ,cycle-year) (slothbar-chinese--cycle-year year))
               (cjk (slothbar-chinese--cjk-sexagesimal cycle-year))
               (`(,hanzi ,english)
                (slothbar-chinese--month-label month)))
    (format "%d %s · %d/%d · %s · %s"
            year cjk cycle cycle-year hanzi english)))

(defun slothbar-chinese--day-rows (rows)
  "Translate numeric ROWS into configured Chinese day labels."
  (if (eq slothbar-chinese-day-style 'hanzi)
      (mapcar
       (lambda (row)
         (mapcar
          (lambda (day)
            (if (numberp day)
                (aref slothbar-chinese-day-names (1- day))
              day))
          row))
       rows)
    rows))

(defun slothbar-chinese--view (year month)
  "Return a Chinese lunar month view for Huangdi YEAR and MONTH."
  (let* ((start (slothbar-chinese--month-start year month))
         (days (slothbar-chinese--month-days year month))
         (rows (slothbar-chinese--day-rows
                (slothbar-calendar--grid-from-absolute start days 1)))
         (previous (slothbar-chinese--shift year month -1))
         (next (slothbar-chinese--shift year month 1)))
    (list :title (slothbar-chinese--header year month)
          :week-length 7
          :week-start 1
          :weekdays (if (boundp 'calendar-day-abbrev-array)
                        calendar-day-abbrev-array
                      ["Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"])
          :previous previous
          :next next
          :rows rows)))

(defun slothbar-chinese--current (time zone)
  "Return the current Chinese (HUANGDI-MONTH) for TIME and ZONE."
  (let* ((decoded (decode-time time zone))
         (raw-year (decoded-time-year decoded))
         (cal-year (if (<= raw-year 0) (1- raw-year) raw-year))
         (abs-date (calendar-absolute-from-gregorian
                    (list (decoded-time-month decoded)
                          (decoded-time-day decoded)
                          cal-year)))
         (chinese (calendar-chinese-from-absolute abs-date)))
    (list (slothbar-chinese--huangdi-year
           (nth 0 chinese) (nth 1 chinese))
          (nth 2 chinese))))

(slothbar-register-calendar
 'chinese
 :resolve-fn #'slothbar-calendar--resolve-chinese
 :format-fn #'slothbar-format-chinese-time-string
 :view-fn #'slothbar-chinese--view
 :current-fn #'slothbar-chinese--current)

;;; Coptic calendar

(require 'cal-coptic)

(defconst slothbar-coptic-weekdays
  ["Tkyriaka" "Pesnau" "Pshoment" "Peftoou" "Ptiou" "Psoou" "Psabbaton"]
  "Coptic names for the 7 days of the week, indexed 0=Sunday .. 6=Saturday.")

(defcustom slothbar-coptic-day-style 'arabic
  "How Coptic calendar popups label days.
`arabic' uses 1..30; `epact' uses Coptic Epact numerals."
  :type '(choice (const arabic) (const epact))
  :group 'slothbar-date)

(defun slothbar-coptic--epact-unit (value)
  "Return the Coptic Epact character for a units VALUE 1..9."
  (char-to-string (+ #x102E1 (1- value))))

(defun slothbar-coptic--epact-ten (value)
  "Return the Coptic Epact character for a tens VALUE 10..90."
  (char-to-string (+ #x102EA (1- (/ value 10)))))

(defun slothbar-coptic--epact-hundred (value)
  "Return the Coptic Epact character for a hundreds VALUE 100..900."
  (char-to-string (+ #x102F3 (1- (/ value 100)))))

(defun slothbar-coptic-epact-numeral (number)
  "Return NUMBER as Coptic Epact numerals."
  (let* ((thousands (/ number 1000))
         (remainder (mod number 1000))
         (hundreds (* 100 (/ remainder 100)))
         (rest (mod remainder 100))
         (tens (* 10 (/ rest 10)))
         (units (mod rest 10)))
    (concat
     (when (> thousands 0)
       (concat (char-to-string (+ #x102E1 (1- thousands)))
               (char-to-string #x102E0)))
     (when (> hundreds 0) (slothbar-coptic--epact-hundred hundreds))
     (when (> tens 0) (slothbar-coptic--epact-ten tens))
     (when (> units 0) (slothbar-coptic--epact-unit units)))))

(defun slothbar-calendar--resolve-coptic (abs-date decoded _time _zone)
  "Build `format-time-string'-like spec for the Coptic calendar at ABS-DATE.
ABS-DATE is absolute from gregorian and DECODED is the `decode-time' timestamp."
  (let* ((cop-date (calendar-coptic-from-absolute abs-date))
         (m (nth 0 cop-date)) ; 1..13 (13 = Pi Kogi Enavot / Epagomenal days)
         (d (nth 1 cop-date)) ; 1..30 (or 1..6 for month 13)
         (y (nth 2 cop-date)) ; Era of Martyrs (A.M., 1 = 284 CE)
         ;; Day of Coptic year (%j): 12 * 30 + epagomenal days
         (doy (+ (* (1- m) 30) d))
         ;; Month names from `calendar-coptic-month-name-array' (13 entries)
         (mon-full (aref calendar-coptic-month-name-array (1- m)))
         (mon-abbr (if (= m 13)
                       "Epag"
                     (substring mon-full 0 (min 4 (length mon-full)))))
         ;; Coptic weekday names (0=Sunday .. 6=Saturday)
         (dow (decoded-time-weekday decoded))
         (wday-full (aref slothbar-coptic-weekdays dow))
         (wday-abbr (substring wday-full 0 3)))
    `((?a ,wday-abbr nil nil)
      (?A ,wday-full nil nil)
      (?d ,d ?0 t 2)
      (?e ,d ?\s t 2)
      (?j ,doy ?0 t 3)
      (?b ,mon-abbr nil nil)
      (?h ,mon-abbr nil nil)
      (?B ,mon-full nil nil)
      (?m ,m ?0 t 2)
      (?Y ,y ?0 t 4)
      (?y ,(mod (abs y) 100) ?0 t 2)
      (?C ,(floor y 100) ?0 t 2)
      (?· ,(slothbar-coptic-epact-numeral y) nil nil)
      (?F ,(lambda (f w)
             (format "%s-%02d-%02d"
                     (slothbar-calendar-apply-modifiers y f (or w 4) ?0 t)
                     m d)))
      (?D ,(format "%02d/%02d/%02d" m d (mod (abs y) 100)) nil nil)
      (?x ,(format "%02d/%02d/%04d" m d y) nil nil))))

(defun slothbar-format-coptic-time-string (format-string &optional time zone)
  "Format TIME according to FORMAT-STRING using the Coptic calendar.

This is a convenience wrapper around
`slothbar-format-calendar-time-string' for the `coptic' calendar
backend.  TIME and ZONE have the same meanings as in
`format-time-string'.

Supports standard `format-time-string' flags (`-', `_', `0', `^', `#') and
field widths, as well as the following Coptic-specific directives:

  %A   Full Coptic weekday name (Tkyriaka, Pesnau, ..., Psabbaton)
  %a   Abbreviated 3-letter Coptic weekday name (Tky, Pes, ..., Psa)
  %B   Full Coptic month name (Tut through Pi Kogi Enavot)
  %b   Abbreviated Coptic month name (4 letters, or \"Epag\" for month 13)
  %h   Same as %b
  %m   Coptic month number (01..13; 13 is Pi Kogi Enavot)
  %d   Zero-padded day of Coptic month (01..30, or 01..06 in month 13)
  %e   Space-padded day of Coptic month ( 1..30)
  %j   Day of the Coptic year (001..366)
  %Y   Year in the Era of Martyrs (Anno Martyrum, 1 = 284 CE)
  %y   Two-digit year within century (00..99)
  %C   Century number (year / 100)
  %·   Year in Coptic Epact numerals
  %F   ISO-style numeric Coptic date (YYYY-MM-DD)
  %D   Slash-delimited Coptic date (MM/DD/YY)
  %x   Slash-delimited Coptic date with 4-digit year (MM/DD/YYYY)

Any unrecognized directives (such as %u, %w, %H, %M, %S, %T, %Z, or %z)
fall back to `format-time-string'."
  (slothbar-format-calendar-time-string 'coptic format-string time zone))

(defun slothbar-coptic--month-start (year month)
  "Return the absolute start of Coptic MONTH in YEAR."
  (calendar-coptic-to-absolute (list month 1 year)))

(defun slothbar-coptic--month-days (year month)
  "Return the number of days in Coptic MONTH of YEAR."
  (calendar-coptic-last-day-of-month month year))

(defun slothbar-coptic--shift (year month delta)
  "Return Coptic (YEAR MONTH) shifted by DELTA months."
  (let ((month (+ month delta)))
    (cond ((< month 1) (list (1- year) 13))
          ((> month 13) (list (1+ year) 1))
          (t (list year month)))))

(defun slothbar-coptic--day-rows (rows)
  "Translate numeric ROWS into the configured Coptic day style."
  (if (eq slothbar-coptic-day-style 'epact)
      (mapcar
       (lambda (row)
         (mapcar (lambda (day)
                   (if (numberp day)
                       (slothbar-coptic-epact-numeral day)
                     day))
                 row))
       rows)
    rows))

(defun slothbar-coptic--view (year month)
  "Return a Coptic month view for YEAR and MONTH."
  (let* ((weekdays
          (vconcat (mapcar (lambda (name)
                             (substring name 0 (min 3 (length name))))
                           (append slothbar-coptic-weekdays nil))))
         (rows (slothbar-coptic--day-rows
                (slothbar-calendar--grid-from-absolute
                 (slothbar-coptic--month-start year month)
                 (slothbar-coptic--month-days year month)
                 0))))
    (list :title (format "%s %d"
                         (aref calendar-coptic-month-name-array (1- month))
                         year)
          :week-length 7
          :week-start 0
          :weekdays weekdays
          :previous (slothbar-coptic--shift year month -1)
          :next (slothbar-coptic--shift year month 1)
          :rows rows)))

(defun slothbar-coptic--current (time zone)
  "Return the current Coptic (YEAR MONTH) for TIME and ZONE."
  (let* ((decoded (decode-time time zone))
         (raw-year (decoded-time-year decoded))
         (cal-year (if (<= raw-year 0) (1- raw-year) raw-year))
         (abs-date (calendar-absolute-from-gregorian
                    (list (decoded-time-month decoded)
                          (decoded-time-day decoded)
                          cal-year)))
         (coptic (calendar-coptic-from-absolute abs-date)))
    (list (nth 2 coptic) (nth 0 coptic))))

(slothbar-register-calendar
 'coptic
 :resolve-fn #'slothbar-calendar--resolve-coptic
 :format-fn #'slothbar-format-coptic-time-string
 :view-fn #'slothbar-coptic--view
 :current-fn #'slothbar-coptic--current)

;;; Ethiopic Calendar

(defconst slothbar-ethiopic-weekdays
  ["Ehud" "Segno" "Maksegno" "Rob" "Hamus" "Arb" "Kidame"]
  "Amharic/Ethiopic names for the 7 days of the week.
Indexed 0=Sunday .. 6=Saturday.")

(defcustom slothbar-ethiopic-day-style 'arabic
  "How Ethiopic calendar popups label days.
`arabic' uses 1..30; `geez' uses Geʿez numerals."
  :type '(choice (const arabic) (const geez))
  :group 'slothbar-date)

(defun slothbar-ethiopic--geez-under-100 (number)
  "Return NUMBER below 100 as Geʿez numerals."
  (concat
   (when (>= number 10)
     (char-to-string (+ #x1372 (1- (/ number 10)))))
   (when (> (mod number 10) 0)
     (char-to-string (+ #x1369 (1- (mod number 10)))))))

(defun slothbar-ethiopic--geez-under-10000 (number)
  "Return NUMBER below 10000 as Geʿez numerals."
  (if (< number 100)
      (slothbar-ethiopic--geez-under-100 number)
    (let ((hundreds (/ number 100))
          (remainder (mod number 100)))
      (concat
       (unless (= hundreds 1)
         (slothbar-ethiopic--geez-under-100 hundreds))
       (char-to-string #x137B)
       (slothbar-ethiopic--geez-under-100 remainder)))))

(defun slothbar-ethiopic-geez-numeral (number)
  "Return NUMBER as Geʿez numerals."
  (cond
   ((zerop number) "0")
   ((>= number 10000)
    (let ((myriads (/ number 10000))
          (remainder (mod number 10000)))
      (concat
       (unless (= myriads 1)
         (slothbar-ethiopic--geez-under-10000 myriads))
       (char-to-string #x137C)
       (when (> remainder 0)
         (slothbar-ethiopic--geez-under-10000 remainder)))))
   (t (slothbar-ethiopic--geez-under-10000 number))))

(defun slothbar-calendar--resolve-ethiopic (abs-date decoded _time _zone)
  "Build `format-time-string'-like spec for the Ethiopic calendar at ABS-DATE.
ABS-DATE is absolute from gregorian and DECODED is the `decode-time' timestamp."
  (let* ((eth-date (calendar-ethiopic-from-absolute abs-date))
         (m (nth 0 eth-date)) ; 1..13 (13 = Pagumen)
         (d (nth 1 eth-date)) ; 1..30 (or 1..6 for month 13)
         (y (nth 2 eth-date)) ; Ethiopian Era year (1 = 8 CE)
         ;; Day of Ethiopic year (%j): 12 * 30 + Pagumen days
         (doy (+ (* (1- m) 30) d))
         ;; Month names from `calendar-ethiopic-month-name-array' (13 entries)
         (mon-full (aref calendar-ethiopic-month-name-array (1- m)))
         (mon-abbr (substring mon-full 0 (min 4 (length mon-full))))
         ;; Ethiopic weekday names (0=Sunday .. 6=Saturday)
         (dow (decoded-time-weekday decoded))
         (wday-full (aref slothbar-ethiopic-weekdays dow))
         (wday-abbr (substring wday-full 0 3)))
    `((?a ,wday-abbr nil nil)
      (?A ,wday-full nil nil)
      (?d ,d ?0 t 2)
      (?e ,d ?\s t 2)
      (?j ,doy ?0 t 3)
      (?b ,mon-abbr nil nil)
      (?h ,mon-abbr nil nil)
      (?B ,mon-full nil nil)
      (?m ,m ?0 t 2)
      (?Y ,y ?0 t 4)
      (?y ,(mod (abs y) 100) ?0 t 2)
      (?C ,(floor y 100) ?0 t 2)
      (?· ,(slothbar-ethiopic-geez-numeral y) nil nil)
      (?F ,(lambda (f w)
             (format "%s-%02d-%02d"
                     (slothbar-calendar-apply-modifiers y f (or w 4) ?0 t)
                     m d)))
      (?D ,(format "%02d/%02d/%02d" m d (mod (abs y) 100)) nil nil)
      (?x ,(format "%02d/%02d/%04d" m d y) nil nil))))

(defun slothbar-format-ethiopic-time-string (format-string &optional time zone)
  "Format TIME according to FORMAT-STRING using the Ethiopic calendar.

This is a convenience wrapper around
`slothbar-format-calendar-time-string' for the `ethiopic' calendar
backend.  TIME and ZONE have the same meanings as in
`format-time-string'.

Supports standard `format-time-string' flags (`-', `_', `0', `^', `#') and
field widths, as well as the following Ethiopic-specific directives:

  %A   Full Ethiopic weekday name (Ehud, Segno, ..., Kidame)
  %a   Abbreviated 3-letter Ethiopic weekday name (Ehu, Seg, ..., Kid)
  %B   Full Ethiopic month name (Maskaram through Pagumen)
  %b   Abbreviated Ethiopic month name (4 letters, e.g., \"Mask\", \"Pagu\")
  %h   Same as %b
  %m   Ethiopic month number (01..13; 13 is Pagumen)
  %d   Zero-padded day of Ethiopic month (01..30, or 01..06 in month 13)
  %e   Space-padded day of Ethiopic month ( 1..30)
  %j   Day of the Ethiopic year (001..366)
  %Y   Ethiopian Era year (Amete Mihret, 1 = 8 CE)
  %y   Two-digit year within century (00..99)
  %C   Century number (year / 100)
  %·   Year in Geʿez numerals
  %F   ISO-style numeric Ethiopic date (YYYY-MM-DD)
  %D   Slash-delimited Ethiopic date (MM/DD/YY)
  %x   Slash-delimited Ethiopic date with 4-digit year (MM/DD/YYYY)

Any unrecognized directives (such as %u, %w, %H, %M, %S, %T, %Z, or %z)
fall back to `format-time-string'."
  (slothbar-format-calendar-time-string 'ethiopic format-string time zone))

(defun slothbar-ethiopic--month-start (year month)
  "Return the absolute start of Ethiopic MONTH in YEAR."
  (calendar-ethiopic-to-absolute (list month 1 year)))

(defun slothbar-ethiopic--month-days (year month)
  "Return the number of days in Ethiopic MONTH of YEAR."
  (calendar-coptic-last-day-of-month month year))

(defun slothbar-ethiopic--shift (year month delta)
  "Return Ethiopic (YEAR MONTH) shifted by DELTA months."
  (let ((month (+ month delta)))
    (cond ((< month 1) (list (1- year) 13))
          ((> month 13) (list (1+ year) 1))
          (t (list year month)))))

(defun slothbar-ethiopic--day-rows (rows)
  "Translate numeric ROWS into the configured Ethiopic day style."
  (if (eq slothbar-ethiopic-day-style 'geez)
      (mapcar
       (lambda (row)
         (mapcar (lambda (day)
                   (if (numberp day)
                       (slothbar-ethiopic-geez-numeral day)
                     day))
                 row))
       rows)
    rows))

(defun slothbar-ethiopic--view (year month)
  "Return an Ethiopic month view for YEAR and MONTH."
  (let* ((weekdays
          (vconcat (mapcar (lambda (name)
                             (substring name 0 (min 3 (length name))))
                           (append slothbar-ethiopic-weekdays nil))))
         (rows (slothbar-ethiopic--day-rows
                (slothbar-calendar--grid-from-absolute
                 (slothbar-ethiopic--month-start year month)
                 (slothbar-ethiopic--month-days year month)
                 0))))
    (list :title (format "%s %d"
                         (aref calendar-ethiopic-month-name-array (1- month))
                         year)
          :week-length 7
          :week-start 0
          :weekdays weekdays
          :previous (slothbar-ethiopic--shift year month -1)
          :next (slothbar-ethiopic--shift year month 1)
          :rows rows)))

(defun slothbar-ethiopic--current (time zone)
  "Return the current Ethiopic (YEAR MONTH) for TIME and ZONE."
  (let* ((decoded (decode-time time zone))
         (raw-year (decoded-time-year decoded))
         (cal-year (if (<= raw-year 0) (1- raw-year) raw-year))
         (abs-date (calendar-absolute-from-gregorian
                    (list (decoded-time-month decoded)
                          (decoded-time-day decoded)
                          cal-year)))
         (ethiopic (calendar-ethiopic-from-absolute abs-date)))
    (list (nth 2 ethiopic) (nth 0 ethiopic))))

(slothbar-register-calendar
 'ethiopic
 :resolve-fn #'slothbar-calendar--resolve-ethiopic
 :format-fn #'slothbar-format-ethiopic-time-string
 :view-fn #'slothbar-ethiopic--view
 :current-fn #'slothbar-ethiopic--current)

;;; French Republican Calendar

(require 'cal-french)

(defconst slothbar-french-decade-days
  ["Primidi" "Duodi" "Tridi" "Quartidi" "Quintidi"
   "Sextidi" "Septidi" "Octidi" "Nonidi" "Décadi"]
  "Names of the 10 days in a French Republican décade.")

(defconst slothbar-french-sansculottides
  ["La Fête de la Vertu" "La Fête du Génie" "La Fête du Travail"
   "La Fête de l'Opinion" "La Fête des Récompenses" "La Fête de la Révolution"]
  "Names of the 5 or 6 complementary days at the end of the Republican year.")

(defun slothbar-french--rural-name (month day)
  "Return the rural day name for French MONTH and DAY."
  (concat "Jour "
          (aref calendar-french-feasts-array
                (+ (* 30 (1- month)) (1- day)))))

(defun slothbar-calendar--resolve-french (abs-date decoded _time _zone)
  "Build `format-time-string'-like spec for the French calendar at ABS-DATE.
ABS-DATE is absolute from gregorian and DECODED is the `decode-time' timestamp."
  (let* ((fr-date (calendar-french-from-absolute abs-date))
         (m (nth 0 fr-date)) (d (nth 1 fr-date)) (y (nth 2 fr-date))
         (doy (+ (* (1- m) 30) d))
         (dec-idx (mod (1- d) 10))
         (day-full (if (= m 13) (aref slothbar-french-sansculottides (1- d))
                     (aref slothbar-french-decade-days dec-idx)))
         (day-abbr (if (= m 13) (format "SC%d" d) (substring day-full 0 3)))
         (mon-full (if (= m 13) "Sansculottides"
                     (aref calendar-french-month-name-array (1- m))))
         (mon-abbr (if (= m 13) "San" (substring mon-full 0 4)))
         (rural (slothbar-french--rural-name m d))
         (std-secs (+ (* (decoded-time-hour decoded) 3600)
                      (* (decoded-time-minute decoded) 60)
                      (decoded-time-second decoded)))
         (tot-dec (floor (/ (* std-secs 100000.0) 86400.0)))
         (dh (/ tot-dec 10000))
         (dec-h5 (if (zerop (mod dh 5)) 5 (mod dh 5)))
         (dec-ampm (if (< dh 5) "AM" "PM"))
         (dm (/ (mod tot-dec 10000) 100))
         (ds (mod tot-dec 100)))
    `((?a ,day-abbr nil nil)
      (?A ,day-full nil nil)
      (?r ,rural nil nil)
      (?u ,(1+ dec-idx) nil t)
      (?w ,(mod (1+ dec-idx) 10) nil t)
      (?d ,d ?0 t 2)
      (?e ,d ?\s t 2)
      (?j ,doy ?0 t 3)
      (?b ,mon-abbr nil nil)
      (?h ,mon-abbr nil nil)
      (?B ,mon-full nil nil)
      (?m ,m ?0 t 2)
      (?Y ,y ?0 t 3)
      (?y ,(mod (abs y) 100) ?0 t 2)
      (?R ,(slothbar-calendar-roman-numeral y) nil nil)
      (?· ,(slothbar-calendar-roman-numeral y) nil nil)
      (?H ,dh ?0 t 2)
      (?k ,dh ?\s t 2)
      (?M ,dm ?0 t 2)
      (?S ,ds ?0 t 2)
      (?F ,(lambda (f w)
             (format "%s-%02d-%02d"
                     (slothbar-calendar-apply-modifiers y f (or w 4) ?0 t)
                     m d)))
      (?I ,dec-h5 ?0 t 2)
      (?l ,dec-h5 ?\s t 2)
      (?p ,dec-ampm nil nil)
      (?P ,(downcase dec-ampm) nil nil)
      (?T ,(format "%02d:%02d:%02d" dh dm ds) nil nil))))

(defun slothbar-format-french-time-string (format-string &optional time zone)
  "Format TIME according to FORMAT-STRING using the French Republican calendar.

This is a convenience wrapper around `slothbar-format-calendar-time-string' for
the `french' calendar backend.  TIME and ZONE have the same meanings as in
`format-time-string'.

Supports standard `format-time-string' flags (`-', `_', `0', `^', `#') and
field widths, as well as the following French Republican directives:

  Date & Décade:
    %A   Full décade day name (Primidi..Décadi, or Sansculottide festival)
    %a   Abbreviated décade day name (Pri..Déc, or SC1..SC6)
    %r   Rural day name (e.g., Jour du Cyprès)
    %u   Day of décade (1..10, or 1..6 during Sansculottides)
    %w   Zero-based day of décade (1..9 for Primidi..Nonidi, 0 for Décadi)
    %B   Full Republican month name (Vendémiaire..Fructidor, or Sansculottides)
    %b   Abbreviated 4-letter month name (Vend..Fruc, or San)
    %h   Same as %b
    %m   Republican month number (01..12, or 13 for Sansculottides)
    %d   Zero-padded day of month (01..30, or 01..06 in month 13)
    %e   Space-padded day of month ( 1..30)
    %j   Day of the Republican year (001..366)
    %Y   Republican Era year (1 = 1792 CE)
    %y   Two-digit Republican year within century (00..99)
    %R   Republican year in Roman numerals (e.g., \"CCXXXV\")
    %·   Republican year in Roman numerals (e.g., \"CCXXXV\")
    %F   ISO-style numeric Republican date (YYYY-MM-DD)

  Decimal Time (10-hour day / 100-minute hour / 100-second minute):
    %H   Zero-padded decimal hour (00..09)
    %k   Space-padded decimal hour ( 0.. 9)
    %I   Zero-padded half-day decimal hour (01..05)
    %l   Space-padded half-day decimal hour ( 1.. 5)
    %p   Uppercase half-day indicator (\"AM\" for 00..04, \"PM\" for 05..09)
    %P   Lowercase half-day indicator (\"am\" for 00..04, \"pm\" for 05..09)
    %M   Zero-padded decimal minute (00..99)
    %S   Zero-padded decimal second (00..99)
    %T   Composite decimal time (HH:MM:SS)

Any unrecognized directives (such as %Z, %z, %s, %n, or %t) fall back
to `format-time-string'."
  (slothbar-format-calendar-time-string 'french format-string time zone))

(defun slothbar-french--month-start (year month)
  "Return the absolute start of French MONTH in YEAR."
  (calendar-french-to-absolute (list month 1 year)))

(defun slothbar-french--month-days (year month)
  "Return the number of days in French MONTH of YEAR."
  (calendar-french-last-day-of-month month year))

(defun slothbar-french--shift (year month delta)
  "Return French (YEAR MONTH) shifted by DELTA months."
  (let ((month (+ month delta)))
    (cond ((< month 1) (list (1- year) 13))
          ((> month 13) (list (1+ year) 1))
          (t (list year month)))))

(defun slothbar-french--current (time zone)
  "Return the current French (YEAR MONTH) for TIME and ZONE."
  (let* ((decoded (decode-time time zone))
         (raw-year (decoded-time-year decoded))
         (cal-year (if (<= raw-year 0) (1- raw-year) raw-year))
         (abs-date (calendar-absolute-from-gregorian
                    (list (decoded-time-month decoded)
                          (decoded-time-day decoded)
                          cal-year)))
         (french (calendar-french-from-absolute abs-date)))
    (list (nth 2 french) (nth 0 french))))

(defun slothbar-french--view-title (year month)
  "Return a Roman-year and rural-day title for French YEAR and MONTH."
  (let* ((today (calendar-french-from-absolute
                 (calendar-absolute-from-gregorian
                  (calendar-current-date))))
         (day (if (and (= year (nth 2 today))
                       (= month (nth 0 today)))
                  (nth 1 today)
                1)))
    (format "%s %s · %s"
            (if (= month 13)
                "Sansculottides"
              (aref calendar-french-month-name-array (1- month)))
            (slothbar-calendar-roman-numeral year)
            (slothbar-french--rural-name month day))))

(defun slothbar-french--view (year month)
  "Return a French Republican month view for YEAR and MONTH."
  (let* ((weekdays
          (vconcat (mapcar (lambda (name)
                             (substring name 0 (min 3 (length name))))
                           (append slothbar-french-decade-days nil))))
         (rows (slothbar-calendar--grid-from-days
                (slothbar-french--month-days year month) 10)))
    (list :title (slothbar-french--view-title year month)
          :week-length 10
          :week-start 0
          :weekdays weekdays
          :previous (slothbar-french--shift year month -1)
          :next (slothbar-french--shift year month 1)
          :rows rows)))

(slothbar-register-calendar
 'french
 :resolve-fn #'slothbar-calendar--resolve-french
 :format-fn #'slothbar-format-french-time-string
 :view-fn #'slothbar-french--view
 :current-fn #'slothbar-french--current)

;;; Gregorian Calendar

(defun slothbar-calendar--resolve-gregorian (abs-date _decoded _time _zone)
  "Build Gregorian format tokens for ABS-DATE."
  (let* ((date (calendar-gregorian-from-absolute abs-date))
         (year (nth 2 date)))
    `((?· ,(if (> year 0)
               (slothbar-calendar-roman-numeral year)
             (number-to-string year))
         nil nil))))

(defun slothbar-format-gregorian-time-string (format-string &optional time zone)
  "Format FORMAT-STRING with Gregorian %· as Roman numerals.
TIME and ZONE have the same meanings as in `format-time-string'."
  (slothbar-format-calendar-time-string 'gregorian format-string time zone))

(defun slothbar-calendar--current-gregorian (time zone)
  "Return Gregorian (YEAR MONTH) for TIME and ZONE."
  (let ((decoded (decode-time time zone)))
    (list (decoded-time-year decoded)
          (decoded-time-month decoded))))

(slothbar-register-calendar
 'gregorian
 :resolve-fn #'slothbar-calendar--resolve-gregorian
 :format-fn #'slothbar-format-gregorian-time-string
 :view-fn #'slothbar-calendar--view-gregorian
 :current-fn #'slothbar-calendar--current-gregorian)

;;; Hebrew Calendar

(require 'cal-hebrew)

(defconst slothbar-hebrew-weekdays
  ["Yom Rishon" "Yom Sheni" "Yom Shlishi" "Yom Revi'i"
   "Yom Chamishi" "Yom Shishi" "Shabbat"]
  "Hebrew names for the 7 days of the week, indexed 0=Sunday .. 6=Saturday.")

(defconst slothbar-hebrew-weekdays-abbr
  ["Ris" "She" "Shl" "Rev" "Ham" "Shi" "Sha"]
  "Short weekday labels for the Hebrew week (or 3-letter Yom/Sha codes).")

(defcustom slothbar-hebrew-day-style 'arabic
  "How Hebrew calendar popups label days.
`arabic' uses 1..30; `gematria' uses Hebrew numerals."
  :type '(choice (const arabic) (const gematria))
  :group 'slothbar-date)

(defconst slothbar-hebrew-gematria-units
  ["א" "ב" "ג" "ד" "ה" "ו" "ז" "ח" "ט"])
(defconst slothbar-hebrew-gematria-tens
  ["י" "כ" "ל" "מ" "נ" "ס" "ע" "פ" "צ"])
(defconst slothbar-hebrew-gematria-hundreds
  ["ק" "ר" "ש"])

(defun slothbar-hebrew--gematria-letters (number)
  "Return NUMBER as unpunctuated Hebrew Gematria letters."
  (let ((result ""))
    (while (>= number 400)
      (setq result (concat result "ת")
            number (- number 400)))
    (when (>= number 100)
      (setq result (concat result
                           (aref slothbar-hebrew-gematria-hundreds
                                 (1- (/ number 100))))
            number (mod number 100)))
    (let ((last-two number))
      (cond
       ((= last-two 15) (setq result (concat result "טו") number 0))
       ((= last-two 16) (setq result (concat result "טז") number 0))))
    (when (>= number 10)
      (setq result (concat result
                           (aref slothbar-hebrew-gematria-tens
                                 (1- (/ number 10))))
            number (mod number 10)))
    (when (> number 0)
      (setq result (concat result
                           (aref slothbar-hebrew-gematria-units (1- number)))))
    result))

(defun slothbar-hebrew-gematria (number)
  "Return NUMBER as punctuated Hebrew Gematria numerals."
  (let ((letters (slothbar-hebrew--gematria-letters number)))
    (cond
     ((string-empty-p letters) "")
     ((= (length letters) 1) (concat letters "׳"))
     (t (concat (substring letters 0 (1- (length letters)))
                "״"
                (substring letters (1- (length letters))))))))

(defun slothbar-hebrew-gematria-year (year)
  "Return YEAR as Gematria, omitting the thousands place."
  (slothbar-hebrew-gematria (mod year 1000)))

(defun slothbar-calendar--resolve-hebrew (abs-date decoded _time _zone)
  "Build `format-time-string'-like spec for the Hebrew calendar at ABS-DATE.
ABS-DATE is absolute from gregorian and DECODED is the `decode-time' timestamp."
  (let* ((heb-date (calendar-hebrew-from-absolute abs-date))
         ;; Note: In cal-hebrew.el, 1=Nisan .. 6=Elul, 7=Tishri .. 12=Adar (13=Adar II)
         (m (nth 0 heb-date))
         (d (nth 1 heb-date))
         (y (nth 2 heb-date)) ; Anno Mundi (A.M., 1 = 3761 BCE)
         (leap-p (calendar-hebrew-leap-year-p y))
         ;; Civil year starts on 1 Tishri (month 7)
         (h-year-start (calendar-hebrew-to-absolute (list 7 1 y)))
         (h-doy (1+ (- abs-date h-year-start)))
         ;; Civil month order (1=Tishri .. 12/13=Elul) for sequential sorting
         (civil-m (if (>= m 7) (- m 6) (+ m (if leap-p 7 6))))
         ;; Month names from Emacs's built-in common/leap arrays
         (mon-array (if leap-p
                        calendar-hebrew-month-name-array-leap-year
                      calendar-hebrew-month-name-array-common-year))
         (mon-full (aref mon-array (1- m)))
         (mon-abbr (cond ((string= mon-full "Adar I") "Adr1")
                         ((string= mon-full "Adar II") "Adr2")
                         ((string= mon-full "Marheshvan") "Hesh")
                         (t (substring mon-full 0 (min 4 (length mon-full))))))
         ;; Hebrew weekday names (0=Sunday .. 6=Saturday)
         (dow (decoded-time-weekday decoded))
         (wday-full (aref slothbar-hebrew-weekdays dow))
         (wday-abbr (if (= dow 6) "Sha"
                      (concat "Y." (substring (nth 1 (split-string wday-full)) 0 2)))))
    `((?a ,wday-abbr nil nil)
      (?A ,wday-full nil nil)
      (?d ,d ?0 t 2)
      (?e ,d ?\s t 2)
      (?j ,h-doy ?0 t 3)
      (?b ,mon-abbr nil nil)
      (?h ,mon-abbr nil nil)
      (?B ,mon-full nil nil)
      (?m ,m ?0 t 2)
      (?O ,civil-m ?0 t 2)
      (?L ,(if leap-p "Leap" "") nil nil)
      (?Y ,y ?0 t 4)
      (?y ,(mod (abs y) 100) ?0 t 2)
      (?C ,(floor y 100) ?0 t 2)
      (?· ,(slothbar-hebrew-gematria-year y) nil nil)
      (?F ,(lambda (f w)
             (format "%s-%02d-%02d"
                     (slothbar-calendar-apply-modifiers y f (or w 4) ?0 t)
                     civil-m d)))
      (?D ,(format "%02d/%02d/%02d" m d (mod (abs y) 100)) nil nil)
      (?x ,(format "%02d/%02d/%04d" m d y) nil nil))))

(defun slothbar-format-hebrew-time-string (format-string &optional time zone)
  "Format TIME according to FORMAT-STRING using the Hebrew lunisolar calendar.

This is a convenience wrapper around
`slothbar-format-calendar-time-string' for the `hebrew' calendar
backend.  Uses `slothbar-calendar-sunset-rollover' when variable
`calendar-latitude' and variable `calendar-longitude' are set.  TIME and
ZONE have the same meanings as in `format-time-string'.

Supports standard `format-time-string' flags (`-', `_', `0', `^', `#') and
field widths, as well as the following Hebrew-specific directives:

  %A   Full Hebrew weekday name (Yom Rishon, ..., Shabbat)
  %a   Abbreviated Hebrew weekday name (Y.Ri, Y.Sh, ..., Sha)
  %B   Full Hebrew month name (Nisan..Adar, or Adar I / Adar II in leap years)
  %b   Abbreviated Hebrew month name (4 letters, e.g., \"Tish\", \"Adr1\", \"Adr2\")
  %h   Same as %b
  %m   Ecclesiastical month number (01=Nisan .. 07=Tishri .. 12/13=Adar/Adar II)
  %O   Civil month number from Tishri (01=Tishri .. 12/13=Elul)
  %L   Leap year indicator (\"Leap\" during 13-month leap years, else \"\")
  %d   Zero-padded day of Hebrew month (01..30)
  %e   Space-padded day of Hebrew month ( 1..30)
  %j   Day of the Hebrew civil year counting from 1 Tishri (001..385)
  %Y   Anno Mundi (A.M.) year (1 = 3761 BCE)
  %y   Two-digit year within century (00..99)
  %C   Century number (year / 100)
  %·   Gematria year, omitting the thousands place
  %F   ISO-style numeric Hebrew date using civil month order (YYYY-MM-DD)
  %D   Slash-delimited Hebrew date using ecclesiastical month (MM/DD/YY)
  %x   Slash-delimited Hebrew date with 4-digit year (MM/DD/YYYY)

Any unrecognized directives (such as %u, %w, %H, %S, %T, %Z, or %z)
fall back to `format-time-string'."
  (slothbar-format-calendar-time-string 'hebrew format-string time zone))

(defun slothbar-hebrew--month-array (year)
  "Return the Hebrew month-name array for YEAR."
  (if (calendar-hebrew-leap-year-p year)
      calendar-hebrew-month-name-array-leap-year
    calendar-hebrew-month-name-array-common-year))

(defun slothbar-hebrew--civil-months (year)
  "Return the ecclesiastical month numbers in civil order for YEAR."
  (if (calendar-hebrew-leap-year-p year)
      '(7 8 9 10 11 12 13 1 2 3 4 5 6)
    '(7 8 9 10 11 12 1 2 3 4 5 6)))

(defun slothbar-hebrew--ecclesiastical-month (year civil)
  "Return the ecclesiastical month for civil CIVIL in YEAR."
  (nth (1- civil) (slothbar-hebrew--civil-months year)))

(defun slothbar-hebrew--civil-month (year ecclesiastical)
  "Return the civil month for ECCLESIASTICAL month in YEAR."
  (1+ (cl-position ecclesiastical (slothbar-hebrew--civil-months year))))

(defun slothbar-hebrew--month-start (year civil)
  "Return the absolute start of Hebrew CIVIL month in YEAR."
  (calendar-hebrew-to-absolute
   (list (slothbar-hebrew--ecclesiastical-month year civil) 1 year)))

(defun slothbar-hebrew--month-days (year civil)
  "Return the number of days in Hebrew CIVIL month of YEAR."
  (calendar-hebrew-last-day-of-month
   (slothbar-hebrew--ecclesiastical-month year civil) year))

(defun slothbar-hebrew--shift (year civil delta)
  "Return Hebrew (YEAR CIVIL) shifted by DELTA months."
  (let* ((months (slothbar-hebrew--civil-months year))
         (target (+ civil delta)))
    (cond ((< target 1)
           (list (1- year) (length (slothbar-hebrew--civil-months (1- year)))))
          ((> target (length months)) (list (1+ year) 1))
          (t (list year target)))))

(defun slothbar-hebrew--day-rows (rows)
  "Translate numeric ROWS into the configured Hebrew day style."
  (if (eq slothbar-hebrew-day-style 'gematria)
      (mapcar
       (lambda (row)
         (mapcar (lambda (day)
                   (if (numberp day)
                       (slothbar-hebrew-gematria day)
                     day))
                 row))
       rows)
    rows))

(defun slothbar-hebrew--year-label (year)
  "Return YEAR using the representation selected for Hebrew day cells."
  (if (eq slothbar-hebrew-day-style 'gematria)
      (slothbar-hebrew-gematria-year year)
    (number-to-string year)))

(defun slothbar-hebrew--view (year civil)
  "Return a right-to-left Hebrew month view for YEAR and CIVIL month."
  (let* ((weekdays
          (vconcat (reverse (append slothbar-hebrew-weekdays-abbr nil))))
         (rows (slothbar-hebrew--day-rows
                (mapcar #'reverse
                        (slothbar-calendar--grid-from-absolute
                         (slothbar-hebrew--month-start year civil)
                         (slothbar-hebrew--month-days year civil)
                         0))))
         (month-name
          (aref (slothbar-hebrew--month-array year)
                (1- (slothbar-hebrew--ecclesiastical-month year civil)))))
    (list :title (format "%s %s" month-name
                         (slothbar-hebrew--year-label year))
          :week-length 7
          :week-start 0
          :weekdays weekdays
          :previous (slothbar-hebrew--shift year civil -1)
          :next (slothbar-hebrew--shift year civil 1)
          :rows rows)))

(defun slothbar-hebrew--current (time zone)
  "Return the current Hebrew (YEAR CIVIL-MONTH) for TIME and ZONE."
  (let* ((rolled (slothbar-calendar-sunset-rollover time zone))
         (decoded (decode-time rolled zone))
         (raw-year (decoded-time-year decoded))
         (cal-year (if (<= raw-year 0) (1- raw-year) raw-year))
         (abs-date (calendar-absolute-from-gregorian
                    (list (decoded-time-month decoded)
                          (decoded-time-day decoded)
                          cal-year)))
         (hebrew (calendar-hebrew-from-absolute abs-date))
         (year (nth 2 hebrew))
         (ecclesiastical (nth 0 hebrew)))
    (list year (slothbar-hebrew--civil-month year ecclesiastical))))

(slothbar-register-calendar
 'hebrew
 :rollover-fn #'slothbar-calendar-sunset-rollover
 :resolve-fn #'slothbar-calendar--resolve-hebrew
 :format-fn #'slothbar-format-hebrew-time-string
 :view-fn #'slothbar-hebrew--view
 :current-fn #'slothbar-hebrew--current)

;;; Islamic Calendar

(require 'cal-islam)

(defconst slothbar-islamic-weekdays
  ["Al-Ahad" "Al-Ithnayn" "Al-Thulatha" "Al-Arba'a"
   "Al-Khamis" "Al-Jumu'ah" "Al-Sabt"]
  "Arabic/Islamic names for the 7 days of the week, indexed 0=Sunday .. 6=Saturday.")

(defconst slothbar-islamic-month-abbrevs
  ["Muh" "Saf" "Rb1" "Rb2" "Jm1" "Jm2"
   "Raj" "Sha" "Ram" "Shw" "DhQ" "DhH"]
  "Unambiguous 3-letter abbreviations for the 12 Islamic months.")

(defcustom slothbar-islamic-day-style 'arabic
  "How Islamic calendar popups label days and years.
`arabic' uses ASCII digits; `arabic-indic' uses Arabic-Indic digits."
  :type '(choice (const arabic) (const arabic-indic))
  :group 'slothbar-date)

(defun slothbar-islamic--arabic-indic (number)
  "Return NUMBER using Arabic-Indic digits."
  (cl-loop for character across (number-to-string number)
           concat (char-to-string (+ #x0660 (- character ?0)))))

(defun slothbar-calendar--resolve-islamic (abs-date decoded _time _zone)
  "Build `format-time-string'-like spec for the Islamic calendar at ABS-DATE.
ABS-DATE is absolute from gregorian and DECODED is the `decode-time' timestamp."
  (let* ((isl-date (calendar-islamic-from-absolute abs-date))
         (m (nth 0 isl-date)) ; 1..12 (Muharram .. Dhu al-Hijjah)
         (d (nth 1 isl-date)) ; 1..29 or 30
         (y (nth 2 isl-date)) ; Anno Hegirae (A.H., 1 = 622 CE)
         ;; Day of Hijri year (%j): 1..354 or 355
         (i-year-start (calendar-islamic-to-absolute (list 1 1 y)))
         (i-doy (1+ (- abs-date i-year-start)))
         ;; Month names from `calendar-islamic-month-name-array' (12 entries)
         (mon-full (aref calendar-islamic-month-name-array (1- m)))
         (mon-abbr (aref slothbar-islamic-month-abbrevs (1- m)))
         ;; Arabic weekday names (0=Sunday .. 6=Saturday)
         (dow (decoded-time-weekday decoded))
         (wday-full (aref slothbar-islamic-weekdays dow))
         ;; Strip "Al-" prefix for compact 3-letter abbreviation (Aha, Ith, Thu, ...)
         (wday-abbr (substring (replace-regexp-in-string "\\`Al-" "" wday-full) 0 3)))
    `((?a ,wday-abbr nil nil)
      (?A ,wday-full nil nil)
      (?d ,d ?0 t 2)
      (?e ,d ?\s t 2)
      (?j ,i-doy ?0 t 3)
      (?b ,mon-abbr nil nil)
      (?h ,mon-abbr nil nil)
      (?B ,mon-full nil nil)
      (?m ,m ?0 t 2)
      (?Y ,y ?0 t 4)
      (?y ,(mod (abs y) 100) ?0 t 2)
      (?C ,(floor y 100) ?0 t 2)
      (?· ,(slothbar-islamic--arabic-indic y) nil nil)
      (?F ,(lambda (f w)
             (format "%s-%02d-%02d"
                     (slothbar-calendar-apply-modifiers y f (or w 4) ?0 t)
                     m d)))
      (?D ,(format "%02d/%02d/%02d" m d (mod (abs y) 100)) nil nil)
      (?x ,(format "%02d/%02d/%04d" m d y) nil nil))))

(defun slothbar-format-islamic-time-string (format-string &optional time zone)
  "Format TIME according to FORMAT-STRING using the Islamic (Hijri) calendar.

This is a convenience wrapper around
`slothbar-format-calendar-time-string' for the `islamic' calendar
backend.  Uses `slothbar-calendar-sunset-rollover' when variable
`calendar-latitude' and variable `calendar-longitude' are set.  TIME and
ZONE have the same meanings as in `format-time-string'.

Supports standard `format-time-string' flags (`-', `_', `0', `^', `#') and
field widths, as well as the following Islamic-specific directives:

  %A   Full Arabic weekday name (Al-Ahad, Al-Ithnayn, ..., Al-Sabt)
  %a   Abbreviated 3-letter weekday name (Aha, Ith, Thu, Arb, Kha, Jum, Sab)
  %B   Full Islamic month name (Muharram through Dhu al-Hijjah)
  %b   Abbreviated 3-letter Islamic month name (Muh, Saf, Rb1, Rb2, ..., DhH)
  %h   Same as %b
  %m   Islamic month number (01..12)
  %d   Zero-padded day of Islamic month (01..30)
  %e   Space-padded day of Islamic month ( 1..30)
  %j   Day of the Hijri year (001..355)
  %Y   Anno Hegirae (A.H.) year (1 = 622 CE)
  %y   Two-digit year within century (00..99)
  %C   Century number (year / 100)
  %·   Year in Arabic-Indic digits
  %F   ISO-style numeric Hijri date (YYYY-MM-DD)
  %D   Slash-delimited Hijri date (MM/DD/YY)
  %x   Slash-delimited Hijri date with 4-digit year (MM/DD/YYYY)

Any unrecognized directives (such as %u, %w, %H, %M, %S, %T, %Z, or %z)
fall back to `format-time-string'."
  (slothbar-format-calendar-time-string 'islamic format-string time zone))

(defun slothbar-islamic--year-label (year)
  "Return YEAR according to `slothbar-islamic-day-style'."
  (if (eq slothbar-islamic-day-style 'arabic-indic)
      (slothbar-islamic--arabic-indic year)
    (number-to-string year)))

(defun slothbar-islamic--month-start (year month)
  "Return the absolute start of Islamic MONTH in YEAR."
  (calendar-islamic-to-absolute (list month 1 year)))

(defun slothbar-islamic--month-days (year month)
  "Return the number of days in Islamic MONTH of YEAR."
  (calendar-islamic-last-day-of-month month year))

(defun slothbar-islamic--shift (year month delta)
  "Return Islamic (YEAR MONTH) shifted by DELTA months."
  (let ((month (+ month delta)))
    (cond ((< month 1) (list (1- year) 12))
          ((> month 12) (list (1+ year) 1))
          (t (list year month)))))

(defun slothbar-islamic--day-rows (rows)
  "Translate numeric ROWS into the configured Islamic day style."
  (if (eq slothbar-islamic-day-style 'arabic-indic)
      (mapcar
       (lambda (row)
         (mapcar (lambda (day)
                   (if (numberp day)
                       (slothbar-islamic--arabic-indic day)
                     day))
                 row))
       rows)
    rows))

(defun slothbar-islamic--view (year month)
  "Return a right-to-left Islamic month view for YEAR and MONTH."
  (let* ((week-start (slothbar-calendar--preferred-week-start))
         (weekdays
          (vconcat
           (mapcar (lambda (name)
                     (substring (replace-regexp-in-string
                                 "\\`Al-" "" name)
                                0 (min 3 (length name))))
                   (append slothbar-islamic-weekdays nil))))
         (rows (slothbar-islamic--day-rows
                (slothbar-calendar--grid-from-absolute
                 (slothbar-islamic--month-start year month)
                 (slothbar-islamic--month-days year month)
                 week-start))))
    (list :title (format "%s %s"
                         (aref calendar-islamic-month-name-array (1- month))
                         (slothbar-islamic--year-label year))
          :week-length 7
          :week-start week-start
          :weekdays weekdays
          :rtl t
          :previous (slothbar-islamic--shift year month -1)
          :next (slothbar-islamic--shift year month 1)
          :rows rows)))

(defun slothbar-islamic--current (time zone)
  "Return the current Islamic (YEAR MONTH) for TIME and ZONE."
  (let* ((rolled (slothbar-calendar-sunset-rollover time zone))
         (decoded (decode-time rolled zone))
         (raw-year (decoded-time-year decoded))
         (cal-year (if (<= raw-year 0) (1- raw-year) raw-year))
         (abs-date (calendar-absolute-from-gregorian
                    (list (decoded-time-month decoded)
                          (decoded-time-day decoded)
                          cal-year)))
         (islamic (calendar-islamic-from-absolute abs-date)))
    (list (nth 2 islamic) (nth 0 islamic))))

(slothbar-register-calendar
 'islamic
 :rollover-fn #'slothbar-calendar-sunset-rollover
 :resolve-fn #'slothbar-calendar--resolve-islamic
 :format-fn #'slothbar-format-islamic-time-string
 :view-fn #'slothbar-islamic--view
 :current-fn #'slothbar-islamic--current)

;;; ISO Calendar

(require 'cal-iso)

(defun slothbar-calendar--resolve-iso (abs-date _decoded _time _zone)
  "Build `format-time-string'-like spec for the ISO calendar at ABS-DATE.
ABS-DATE is absolute from gregorian."
  (let* ((iso-date (calendar-iso-from-absolute abs-date))
         ;; Note: In cal-iso.el, the tuple order is (WEEK DAY YEAR)
         (w (nth 0 iso-date)) ; 1..53
         (d (nth 1 iso-date)) ; 1..7 (1=Monday .. 7=Sunday)
         (y (nth 2 iso-date)) ; ISO week-numbering year
         ;; Day of ISO week-year (%j): 1..364 or 371
         (iso-year-start (calendar-iso-to-absolute (list 1 1 y)))
         (iso-doy (1+ (- abs-date iso-year-start)))
         ;; Standard ISO 8601 week-date string (YYYY-Www-D)
         (iso-full (format "%04d-W%02d-%d" y w d)))
    `((?V ,w ?0 t 2)
      (?W ,w ?0 t 2)
      (?u ,d nil t)
      (?d ,d nil t)
      (?G ,y ?0 t 4)
      (?Y ,y ?0 t 4)
      (?· ,y ?0 t 4)
      (?g ,(mod (abs y) 100) ?0 t 2)
      (?y ,(mod (abs y) 100) ?0 t 2)
      (?C ,(floor y 100) ?0 t 2)
      (?j ,iso-doy ?0 t 3)
      (?F ,iso-full nil nil)
      (?x ,iso-full nil nil))))

(defun slothbar-format-iso-time-string (format-string &optional time zone)
  "Format TIME according to FORMAT-STRING using the ISO 8601 week-date calendar.

This is a convenience wrapper around `slothbar-format-calendar-time-string' for
the `iso' calendar backend.  TIME and ZONE have the same meanings as in
`format-time-string'.

Supports standard `format-time-string' flags (`-', `_', `0', `^', `#') and
field widths, as well as the following ISO week-date directives:

  %G   4-digit ISO week-numbering year (e.g., \"2026\")
  %Y   Same as %G
  %·   Same as %G
  %g   2-digit ISO week-numbering year (00..99)
  %y   Same as %g
  %C   Century number (ISO year / 100)
  %V   ISO week number (01..53)
  %W   Same as %V
  %u   ISO weekday number (1=Monday .. 7=Sunday)
  %d   Same as %u
  %j   Day of the ISO week-numbering year (001..371)
  %F   Full ISO 8601 week-date string (YYYY-Www-D, e.g., \"2026-W49-7\")
  %x   Same as %F

Any unrecognized directives (such as %A, %a, %H, %M, %S, %T, %Z, or %z)
fall back to `format-time-string'."
  (slothbar-format-calendar-time-string 'iso format-string time zone))

(defun slothbar-calendar--iso-week-start (year week)
  "Return the absolute Monday starting ISO WEEK in YEAR."
  (calendar-iso-to-absolute (list week 1 year)))

(defun slothbar-calendar--iso-shift (year week delta)
  "Return (YEAR WEEK) shifted by DELTA ISO weeks."
  (let* ((start (slothbar-calendar--iso-week-start year week))
         (iso (calendar-iso-from-absolute (+ start (* 7 delta)))))
    (list (nth 2 iso) (nth 0 iso))))

(defun slothbar-calendar--current-iso (time zone)
  "Return the current ISO (YEAR WEEK) for TIME and ZONE."
  (let* ((decoded (decode-time time zone))
         (raw-year (decoded-time-year decoded))
         (cal-year (if (<= raw-year 0) (1- raw-year) raw-year))
         (abs-date (calendar-absolute-from-gregorian
                    (list (decoded-time-month decoded)
                          (decoded-time-day decoded)
                          cal-year)))
         (iso (calendar-iso-from-absolute abs-date)))
    (list (nth 2 iso) (nth 0 iso))))

(defun slothbar-calendar--view-iso (year week)
  "Return a five-week ISO 8601 panel starting at YEAR and WEEK."
  (let* ((start (slothbar-calendar--iso-week-start year week))
         (week-count 5)
         (rows nil)
         (months nil)
         (first-iso (calendar-iso-from-absolute start))
         (last-iso (calendar-iso-from-absolute
                    (+ start (* 7 (1- week-count)))))
         (first-year (nth 2 first-iso))
         (first-week (nth 0 first-iso))
         (last-year (nth 2 last-iso))
         (last-week (nth 0 last-iso))
         (today (calendar-absolute-from-gregorian (calendar-current-date)))
         (panel-end (+ start (* 7 week-count) -1))
         (current-cell
          (when (<= start today panel-end)
            (let ((offset (- today start)))
              (cons (/ offset 7) (1+ (mod offset 7)))))))
    (dotimes (row week-count)
      (let* ((row-start (+ start (* row 7)))
             (iso (calendar-iso-from-absolute row-start))
             (week-no (nth 0 iso))
             (days nil)
             (month-row (list nil)))
        (dotimes (day 7)
          (let* ((date (calendar-gregorian-from-absolute (+ row-start day))))
            (push (nth 1 date) days)
            (push (nth 0 date) month-row)))
        (push (cons (format "W%02d" week-no) (nreverse days)) rows)
        (push (nreverse month-row) months)))
    (list :title
          (if (= first-year last-year)
              (format "%d · W%02d–W%02d"
                      first-year first-week last-week)
            (format "%d-W%02d ‥ %d-W%02d"
                    first-year first-week last-year last-week))
          :week-length 8
          :week-start 0
          :weekdays ["Wk" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"]
          :previous (slothbar-calendar--iso-shift year week -5)
          :next (slothbar-calendar--iso-shift year week 5)
          :rows (nreverse rows)
          :first-week first-week
          :week-count week-count
          :week-label-column t
          :cell-months (nreverse months)
          :current-cell current-cell)))

(slothbar-register-calendar
 'iso
 :resolve-fn #'slothbar-calendar--resolve-iso
 :format-fn #'slothbar-format-iso-time-string
 :view-fn #'slothbar-calendar--view-iso
 :current-fn #'slothbar-calendar--current-iso)

;;; Julian Calendar

(require 'cal-julian)

(defcustom slothbar-julian-day-style 'arabic
  "How Julian calendar popups label days and years.
`arabic' uses ASCII digits; `roman' uses Roman numerals.  Non-positive
years always use signed Arabic numbers."
  :type '(choice (const arabic) (const roman))
  :group 'slothbar-date)

(defcustom slothbar-julian-bissextile-display nil
  "Whether Julian views use historical bissextile February numbering."
  :type 'boolean
  :group 'slothbar-date)

(defun slothbar-julian--bissextile-day (year month day)
  "Return DAY using Julian bissextile numbering for YEAR and MONTH."
  (if (and (= month 2) (zerop (% year 4)) (> day 24))
      (if (= day 25) 24 (1- day))
    day))

(defun slothbar-julian--number-label (number)
  "Return NUMBER using the configured Julian numeral style."
  (if (and (eq slothbar-julian-day-style 'roman) (> number 0))
      (slothbar-calendar-roman-numeral number)
    (number-to-string number)))

(defun slothbar-julian--month-days (year month)
  "Return the number of days in Julian MONTH of YEAR."
  (if (and (= month 2) (zerop (% year 4)))
      29
    (aref [31 28 31 30 31 30 31
           31 30 31 30 31]
          (1- month))))

(defun slothbar-calendar--resolve-julian (abs-date _decoded _time _zone)
  "Build `format-time-string'-like spec for the Julian calendar at ABS-DATE.
ABS-DATE is absolute from gregorian."
  (let* ((jul-date (calendar-julian-from-absolute abs-date))
         (m (nth 0 jul-date)) ; 1..12
         (d (nth 1 jul-date)) ; 1..31
         ;; cal-julian.el uses astronomical year numbering (0 = 1 BCE, -43 = 44 BCE)
         (y (nth 2 jul-date))
         (doy (1+ (- abs-date (calendar-julian-to-absolute (list 1 1 y)))))
         (mon-full (aref calendar-month-name-array (1- m)))
         (mon-abbr (aref calendar-month-abbrev-array (1- m)))
         (era (if (> y 0) "CE" "BCE"))
         (hist-y (if (> y 0) y (- 1 y)))
         (bissextile (slothbar-julian--bissextile-day y m d)))
    `((?d ,d ?0 t 2)
      (?e ,d ?\s t 2)
      (?f ,bissextile ?0 t 2)
      (?j ,doy ?0 t 3)
      (?b ,mon-abbr nil nil)
      (?h ,mon-abbr nil nil)
      (?B ,mon-full nil nil)
      (?m ,m ?0 t 2)
      (?Y ,y ?0 t 4)
      (?O ,hist-y nil t)
      (?E ,era nil nil)
      (?y ,(mod hist-y 100) ?0 t 2)
      (?· ,(slothbar-calendar-roman-numeral hist-y) nil nil)
      (?C ,(floor y 100) ?0 t 2)
      (?F ,(lambda (f w)
             (format "%s-%02d-%02d"
                     (slothbar-calendar-apply-modifiers y f (or w 4) ?0 t)
                     m d)))
      (?D ,(format "%02d/%02d/%02d" m d (mod hist-y 100)) nil nil)
      (?x ,(lambda (f w)
             (format "%02d/%02d/%s"
                     m d
                     (slothbar-calendar-apply-modifiers y f (or w 4) ?0 t)))))))

(defun slothbar-format-julian-time-string (format-string &optional time zone)
  "Format TIME according to FORMAT-STRING using the Julian calendar.

This is a convenience wrapper around `slothbar-format-calendar-time-string' for
the `julian' calendar backend.  TIME and ZONE have the same meanings as in
`format-time-string'.

Supports standard `format-time-string' flags (`-', `_', `0', `^', `#') and
field widths, as well as the following Julian-specific directives:

  %B   Full month name (January through December)
  %b   Abbreviated 3-letter month name (Jan through Dec)
  %h   Same as %b
  %m   Month number (01..12)
  %d   Zero-padded day of month (01..31)
  %e   Space-padded day of month ( 1..31)
  %f   Bissextile-numbered day (leap February repeats 24)
  %j   Day of the Julian year (001..366)
  %Y   Astronomical Julian year (includes year 0; e.g., -0043 for 44 BCE)
  %O   Historical unsigned year without year zero (e.g., 44 for 44 BCE)
  %E   Historical era label (\"CE\" for year >= 1, \"BCE\" for year <= 0)
  %y   Two-digit astronomical year within century (00..99)
  %·   Roman numeral representation of the astronomical Julian year
  %C   Century number (astronomical year / 100)
  %F   ISO-style numeric Julian date (YYYY-MM-DD, e.g., \"-0043-03-15\")
  %D   Slash-delimited Julian date (MM/DD/YY)
  %x   Slash-delimited Julian date with 4-digit year (MM/DD/YYYY)

Any unrecognized directives (such as %A, %a, %u, %w, %H, %M, %S, %T, %Z,
or %z) fall back to `format-time-string'."
  (slothbar-format-calendar-time-string 'julian format-string time zone))

(defun slothbar-julian--month-start (year month)
  "Return the absolute start of Julian MONTH in YEAR."
  (calendar-julian-to-absolute (list month 1 year)))

(defun slothbar-julian--shift (year month delta)
  "Return Julian (YEAR MONTH) shifted by DELTA months."
  (let ((month (+ month delta)))
    (cond ((< month 1) (list (1- year) 12))
          ((> month 12) (list (1+ year) 1))
          (t (list year month)))))

(defun slothbar-julian--day-rows (year month rows)
  "Translate ROWS for YEAR and MONTH into the configured Julian style."
  (let ((rows
         (if (and slothbar-julian-bissextile-display
                  (= month 2)
                  (zerop (% year 4)))
             (mapcar
              (lambda (row)
                (mapcar (lambda (day)
                          (if (numberp day)
                              (slothbar-julian--bissextile-day
                               year month day)
                            day))
                        row))
              rows)
           rows)))
    (if (eq slothbar-julian-day-style 'roman)
        (mapcar
         (lambda (row)
           (mapcar (lambda (day)
                     (if (numberp day)
                         (slothbar-julian--number-label day)
                       day))
                   row))
         rows)
      rows)))

(defun slothbar-julian--view (year month)
  "Return a Julian month view for YEAR and MONTH."
  (let* ((week-start (slothbar-calendar--preferred-week-start))
         (weekdays (if (boundp 'calendar-day-abbrev-array)
                       calendar-day-abbrev-array
                     ["Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"]))
         (rows (slothbar-julian--day-rows
                year month
                (slothbar-calendar--grid-from-absolute
                 (slothbar-julian--month-start year month)
                 (slothbar-julian--month-days year month)
                 week-start))))
    (list :title (format "%s %s"
                         (aref calendar-month-name-array (1- month))
                         (slothbar-julian--number-label year))
          :week-length 7
          :week-start week-start
          :weekdays weekdays
          :previous (slothbar-julian--shift year month -1)
          :next (slothbar-julian--shift year month 1)
          :rows rows)))

(defun slothbar-julian--current (time zone)
  "Return the current Julian (YEAR MONTH) for TIME and ZONE."
  (let* ((decoded (decode-time time zone))
         (raw-year (decoded-time-year decoded))
         (cal-year (if (<= raw-year 0) (1- raw-year) raw-year))
         (abs-date (calendar-absolute-from-gregorian
                    (list (decoded-time-month decoded)
                          (decoded-time-day decoded)
                          cal-year)))
         (julian (calendar-julian-from-absolute abs-date)))
    (list (nth 2 julian) (nth 0 julian))))

(slothbar-register-calendar
 'julian
 :resolve-fn #'slothbar-calendar--resolve-julian
 :format-fn #'slothbar-format-julian-time-string
 :view-fn #'slothbar-julian--view
 :current-fn #'slothbar-julian--current)

;;; Mayan Calendar

(require 'cal-mayan)

(defcustom slothbar-mayan-day-style 'arabic
  "How Mayan calendar popups label numbers.
`arabic' uses decimal digits; `mayan' uses Mayan bar-and-dot numerals."
  :type '(choice (const arabic) (const mayan))
  :group 'slothbar-date)

(defun slothbar-mayan--numeral (number)
  "Return NUMBER 0..19 as a Mayan numeral glyph."
  (char-to-string (+ #x1D2E0 number)))

(defun slothbar-mayan--number-label (number)
  "Return NUMBER using the configured Mayan numeral style."
  (if (eq slothbar-mayan-day-style 'mayan)
      (slothbar-mayan--numeral number)
    (number-to-string number)))

(defun slothbar-mayan--long-count-label (long-count)
  "Return the first three LONG-COUNT places in Mayan numerals."
  (mapconcat #'slothbar-mayan--numeral
             (list (nth 0 long-count)
                   (nth 1 long-count)
                   (nth 2 long-count))
             "."))

(defun slothbar-calendar--resolve-mayan (abs-date _decoded _time _zone)
  "Build `format-time-string'-like spec for the Mayan calendar at ABS-DATE.
ABS-DATE is absolute from gregorian."
  (let* (;; 1. Long Count: (BAKTUN KATUN TUN UINAL KIN)
         (lc (calendar-mayan-long-count-from-absolute abs-date))
         (baktun (nth 0 lc)) ; 144,000 days
         (katun  (nth 1 lc)) ;   7,200 days
         (tun    (nth 2 lc)) ;     360 days
         (uinal  (nth 3 lc)) ;      20 days
         (kin    (nth 4 lc)) ;       1 day
         (lc-str (format "%d.%d.%d.%d.%d" baktun katun tun uinal kin))
         ;; 2. Haab' (365-day solar calendar): (HAAB-DAY . HAAB-MONTH)
         (haab (calendar-mayan-haab-from-absolute abs-date))
         (h-day (car haab))   ; 0..19 (or 0..4 in Uayeb)
         (h-mon (cdr haab))   ; 1..19 (19 = Uayeb)
         (h-mon-full (aref calendar-mayan-haab-month-name-array (1- h-mon)))
         (h-mon-abbr (substring h-mon-full 0 (min 3 (length h-mon-full))))
         (h-doy (+ (* (1- h-mon) 20) h-day 1)) ; 1..365
         ;; 3. Tzolk'in (260-day sacred calendar): (TZOLKIN-NUM . TZOLKIN-NAME-IDX)
         (tzolkin (calendar-mayan-tzolkin-from-absolute abs-date))
         (t-num (car tzolkin))  ; 1..13
         (t-idx (cdr tzolkin))  ; 1..20
         (t-name (aref calendar-mayan-tzolkin-names-array (1- t-idx)))
         (t-abbr (substring t-name 0 (min 3 (length t-name)))))
    `(;; Long Count components & composite
      (?L ,lc-str nil nil)
      (?F ,lc-str nil nil)
      (?· ,(slothbar-mayan--long-count-label lc) nil nil)
      (?C ,baktun ?0 t 2)
      (?K ,katun ?0 t 2)
      (?Y ,tun ?0 t 2)
      (?U ,uinal ?0 t 2)
      (?k ,kin ?0 t 2)
      ;; Haab' (Solar Year)
      (?d ,h-day ?0 t 2)
      (?e ,h-day ?\s t 2)
      (?j ,h-doy ?0 t 3)
      (?m ,h-mon ?0 t 2)
      (?B ,h-mon-full nil nil)
      (?b ,h-mon-abbr nil nil)
      (?h ,h-mon-abbr nil nil)
      ;; Tzolk'in (Sacred 260-day cycle)
      (?N ,t-num nil t)
      (?A ,t-name nil nil)
      (?a ,t-abbr nil nil)
      (?E ,(format "%d %s" t-num t-name) nil nil))))

(defun slothbar-format-mayan-time-string (format-string &optional time zone)
  "Format TIME according to FORMAT-STRING using the Mayan calendar system.

This is a convenience wrapper around
`slothbar-format-calendar-time-string' for the `mayan' calendar backend.
TIME and ZONE have the same meanings as in `format-time-string'.

Supports standard `format-time-string' flags (`-', `_', `0', `^', `#') and
field widths, as well as the following Mayan-specific directives:

  Long Count:
    %L   Full dot-separated Long Count (e.g., \"13.0.14.2.15\")
    %F   Same as %L
    %·   Three-place Long Count in Mayan numerals
    %C   Baktun (144,000-day cycle, e.g., \"13\")
    %K   Katun (7,200-day cycle, 00..19)
    %Y   Tun (360-day cycle, 00..19)
    %U   Uinal (20-day cycle, 00..17)
    %k   Kin (single day, 0..19)

  Haab' (365-day vague solar calendar):
    %B   Full Haab' month name (Pop through Cumku, or Uayeb)
    %b   Abbreviated 3-letter Haab' month name (Pop, Uo, Zip, ..., Uay)
    %h   Same as %b
    %m   Haab' month number (01..19; 19 is Uayeb)
    %d   Zero-padded Haab' day of month (00..19, or 00..04 in Uayeb)
    %e   Space-padded Haab' day of month ( 0..19)
    %j   Day of the 365-day Haab' year (001..365)

  Tzolk'in (260-day sacred calendar):
    %E   Full Tzolk'in date (e.g., \"12 Men\")
    %N   Tzolk'in trecena number (1..13)
    %A   Full Tzolk'in day name (Imix through Ahau)
    %a   Abbreviated 3-letter Tzolk'in day name (Imi, Ik, Akb, ..., Aha)

Any unrecognized directives (such as %H, %M, %S, %T, %Z, or %z) fall back
to `format-time-string'."
  (slothbar-format-calendar-time-string 'mayan format-string time zone))

(defun slothbar-mayan--view (abs-date _month)
  "Return the Mayan cycle view at ABS-DATE."
  (let* ((long-count (calendar-mayan-long-count-from-absolute abs-date))
         (lc-str (format "%d.%d.%d.%d.%d"
                         (nth 0 long-count) (nth 1 long-count)
                         (nth 2 long-count) (nth 3 long-count)
                         (nth 4 long-count)))
         (haab (calendar-mayan-haab-from-absolute abs-date))
         (h-day (car haab))
         (h-mon (cdr haab))
         (h-mon-full (if (= h-mon 19)
                         "Wayeb'"
                       (aref calendar-mayan-haab-month-name-array (1- h-mon))))
         (tzolkin (calendar-mayan-tzolkin-from-absolute abs-date))
         (t-num (car tzolkin))
         (t-idx (cdr tzolkin))
         (t-name (aref calendar-mayan-tzolkin-names-array (1- t-idx)))
         (trecena-start (- abs-date (1- t-num)))
         (trecena nil)
         (haab-count (if (= h-mon 19) 5 20))
         (haab-days (cl-loop for day below haab-count
                             collect (slothbar-mayan--number-label day))))
    (dotimes (offset 13)
      (let* ((date (+ trecena-start offset))
             (tz (calendar-mayan-tzolkin-from-absolute date)))
        (push (format "%s %s"
                      (slothbar-mayan--number-label (car tz))
                      (aref calendar-mayan-tzolkin-names-array
                            (1- (cdr tz))))
              trecena)))
    (list :title (format "%s %s %s %s"
                         (slothbar-mayan--number-label t-num)
                         t-name
                         (slothbar-mayan--number-label h-day)
                         h-mon-full)
          :week-length 1
          :week-start 0
          :weekdays []
          :rows (list nil)
          :previous (list (1- abs-date) 0)
          :next (list (1+ abs-date) 0)
          :mayan (list :tzolkin (nreverse trecena)
                       :tzolkin-current (1- t-num)
                       :haab haab-days
                       :haab-current h-day
                       :long-count lc-str))))

(defun slothbar-mayan--current (time zone)
  "Return the absolute Mayan day for TIME and ZONE."
  (let* ((decoded (decode-time time zone))
         (raw-year (decoded-time-year decoded))
         (cal-year (if (<= raw-year 0) (1- raw-year) raw-year)))
    (list (calendar-absolute-from-gregorian
           (list (decoded-time-month decoded)
                 (decoded-time-day decoded)
                 cal-year))
          0)))

(slothbar-register-calendar
 'mayan
 :resolve-fn #'slothbar-calendar--resolve-mayan
 :format-fn #'slothbar-format-mayan-time-string
 :view-fn #'slothbar-mayan--view
 :current-fn #'slothbar-mayan--current)

;;; Persian Calendar

(require 'cal-persia)

(defconst slothbar-persian-weekdays
  ["Yekshanbeh" "Doshanbeh" "Seshanbeh" "Chaharshanbeh"
   "Panjshanbeh" "Jom'eh" "Shanbeh"]
  "Persian names for the 7 days of the week, indexed 0=Sunday .. 6=Saturday.")

(defconst slothbar-persian-weekdays-abbr
  ["Yek" "Dos" "Ses" "Cha" "Pan" "Jom" "Sha"]
  "Abbreviated 3-letter Persian weekday names, indexed 0=Sunday .. 6=Saturday.")

(defcustom slothbar-persian-day-style 'arabic
  "How Persian calendar popups label days and years.
`arabic' uses ASCII digits; `ext-arabic-indic' uses Persian digits."
  :type '(choice (const arabic) (const ext-arabic-indic))
  :group 'slothbar-date)

(defun slothbar-persian--ext-arabic-indic (number)
  "Return NUMBER using Extended Arabic-Indic digits."
  (cl-loop for character across (number-to-string number)
           concat (if (<= ?0 character ?9)
                      (char-to-string (+ #x06F0 (- character ?0)))
                    (char-to-string character))))

(defun slothbar-persian--number-label (number)
  "Return NUMBER according to `slothbar-persian-day-style'."
  (if (eq slothbar-persian-day-style 'ext-arabic-indic)
      (slothbar-persian--ext-arabic-indic number)
    (number-to-string number)))

(defun slothbar-calendar--resolve-persian (abs-date decoded _time _zone)
  "Build `format-time-string'-like spec for the Persian calendar at ABS-DATE.
ABS-DATE is absolute from gregorian and DECODED is the `decode-time' timestamp."
  (let* ((per-date (calendar-persian-from-absolute abs-date))
         (m (nth 0 per-date)) ; 1..12 (Farvardin .. Esfand)
         (d (nth 1 per-date)) ; 1..31
         (y (nth 2 per-date)) ; Solar Hijri year (A.P., 1 = 622 CE)
         ;; Day of Persian year (%j): 1..365 or 366
         (p-year-start (calendar-persian-to-absolute (list 1 1 y)))
         (p-doy (1+ (- abs-date p-year-start)))
         ;; Month names from `calendar-persian-month-name-array' (12 entries)
         (mon-full (aref calendar-persian-month-name-array (1- m)))
         (mon-abbr (substring mon-full 0 (min 3 (length mon-full))))
         ;; Persian weekday names (Saturday = 1st day Shanbeh .. Friday = 7th day Jom'eh)
         (dow (decoded-time-weekday decoded))
         (wday-full (aref slothbar-persian-weekdays dow))
         (wday-abbr (aref slothbar-persian-weekdays-abbr dow))
         (p-wday-num (1+ (mod (1+ dow) 7)))) ; Sat=1 .. Fri=7
    `((?a ,wday-abbr nil nil)
      (?A ,wday-full nil nil)
      (?u ,p-wday-num nil t)
      (?w ,(1- p-wday-num) nil t)
      (?d ,d ?0 t 2)
      (?e ,d ?\s t 2)
      (?j ,p-doy ?0 t 3)
      (?b ,mon-abbr nil nil)
      (?h ,mon-abbr nil nil)
      (?B ,mon-full nil nil)
      (?m ,m ?0 t 2)
      (?Y ,y ?0 t 4)
      (?y ,(mod (abs y) 100) ?0 t 2)
      (?C ,(floor y 100) ?0 t 2)
      (?· ,(slothbar-persian--ext-arabic-indic y) nil nil)
      (?F ,(lambda (f w)
             (format "%s-%02d-%02d"
                     (slothbar-calendar-apply-modifiers y f (or w 4) ?0 t)
                     m d)))
      (?D ,(format "%02d/%02d/%02d" m d (mod (abs y) 100)) nil nil)
      (?x ,(format "%02d/%02d/%04d" m d y) nil nil))))

(defun slothbar-format-persian-time-string (format-string &optional time zone)
  "Format TIME according to FORMAT-STRING using the Persian calendar.

This is a convenience wrapper around
`slothbar-format-calendar-time-string' for the `persian' calendar
backend.  TIME and ZONE have the same meanings as in
`format-time-string'.

Supports standard `format-time-string' flags (`-', `_', `0', `^', `#')
and field widths, as well as the following Persian-specific directives:

  %A   Full Persian weekday name (Yekshanbeh, Doshanbeh, ..., Shanbeh)
  %a   Abbreviated 3-letter Persian weekday name
       (Yek, Dos, Ses, Cha, Pan, Jom, Sha)
  %u   Persian weekday number (1=Shanbeh/Saturday .. 7=Jom'eh/Friday)
  %w   Zero-based Persian weekday number (0=Shanbeh .. 6=Jom'eh)
  %B   Full Persian month name (Farvardin through Esfand)
  %b   Abbreviated 3-letter Persian month name (Far, Ord, Kho, ..., Esf)
  %h   Same as %b
  %m   Persian month number (01..12)
  %d   Zero-padded day of Persian month (01..31)
  %e   Space-padded day of Persian month ( 1..31)
  %j   Day of the Persian year (001..366)
  %Y   Solar Hijri (A.P.) year (1 = 622 CE)
  %y   Two-digit year within century (00..99)
  %C   Century number (year / 100)
  %·   Extended Arabic-Indic year (e.g. ۱۴۰۵)
  %F   ISO-style numeric Persian date (YYYY-MM-DD)
  %D   Slash-delimited Persian date (MM/DD/YY)
  %x   Slash-delimited Persian date with 4-digit year (MM/DD/YYYY)

Any unrecognized directives (such as %H, %M, %S, %T, %Z, or %z) fall back
to `format-time-string'."
  (slothbar-format-calendar-time-string 'persian format-string time zone))

(defun slothbar-persian--month-start (year month)
  "Return the absolute start of Persian MONTH in YEAR."
  (calendar-persian-to-absolute (list month 1 year)))

(defun slothbar-persian--month-days (year month)
  "Return the number of days in Persian MONTH of YEAR."
  (calendar-persian-last-day-of-month month year))

(defun slothbar-persian--shift (year month delta)
  "Return Persian (YEAR MONTH) shifted by DELTA months."
  (let ((month (+ month delta)))
    (cond ((< month 1) (list (1- year) 12))
          ((> month 12) (list (1+ year) 1))
          (t (list year month)))))

(defun slothbar-persian--day-rows (rows)
  "Translate numeric ROWS into the configured Persian day style."
  (if (eq slothbar-persian-day-style 'ext-arabic-indic)
      (mapcar
       (lambda (row)
         (mapcar (lambda (day)
                   (if (numberp day)
                       (slothbar-persian--number-label day)
                     day))
                 row))
       rows)
    rows))

(defun slothbar-persian--view (year month)
  "Return a right-to-left Persian month view for YEAR and MONTH."
  (let ((rows (slothbar-persian--day-rows
               (slothbar-calendar--grid-from-absolute
                (slothbar-persian--month-start year month)
                (slothbar-persian--month-days year month)
                6))))
    (list :title (format "%s %s"
                         (aref calendar-persian-month-name-array (1- month))
                         (slothbar-persian--number-label year))
          :week-length 7
          :week-start 6
          :weekdays (vconcat slothbar-persian-weekdays-abbr)
          :rtl t
          :previous (slothbar-persian--shift year month -1)
          :next (slothbar-persian--shift year month 1)
          :rows rows)))

(defun slothbar-persian--current (time zone)
  "Return the current Persian (YEAR MONTH) for TIME and ZONE."
  (let* ((decoded (decode-time time zone))
         (raw-year (decoded-time-year decoded))
         (cal-year (if (<= raw-year 0) (1- raw-year) raw-year))
         (abs-date (calendar-absolute-from-gregorian
                    (list (decoded-time-month decoded)
                          (decoded-time-day decoded)
                          cal-year)))
         (persian (calendar-persian-from-absolute abs-date)))
    (list (nth 2 persian) (nth 0 persian))))

(slothbar-register-calendar
 'persian
 :resolve-fn #'slothbar-calendar--resolve-persian
 :format-fn #'slothbar-format-persian-time-string
 :view-fn #'slothbar-persian--view
 :current-fn #'slothbar-persian--current)

(provide 'slothbar-date)
;;; slothbar-date.el ends here
