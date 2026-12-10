;;; slothbar-volume.el --- An slothbar volume module  -*- lexical-binding: t -*-

;; Copyright (C) 2025 Jo Gay <jo.gay@mailfence.com>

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

;; This is an implementation of `slothbar-module' for volume status
;; information.

;; To use this module, add it to `slothbar-modules' with any desired layout
;; insructions.

;;; Code:

(require 'volume)
(require 'cl-lib)
(require 'f)

(require 'slothbar-color)
(require 'slothbar-module-)

(defgroup slothbar-volume nil
  "An Slothbar volume module."
  :group 'slothbar)

(defcustom slothbar-volume-progress-increment 10
  "The percent step increment for the volume module progress bar."
  :type 'integer
  :group 'slothbar-volume)

(defcustom slothbar-volume-scroll-step 5
  "Percentage step used when scrolling the volume module."
  :type 'integer
  :group 'slothbar-volume)

(defcustom slothbar-volume-muted-p-function nil
  "Function called with a channel name to query mute state.
When nil, amixer is detected automatically and other backends use the
module's last toggled state."
  :type '(choice (const :tag "Automatic" nil) function)
  :group 'slothbar-volume)

(defcustom slothbar-volume-color-zones '(20 50 80 nil nil)
  "Volume percentages indicating progress color changes.
See `slothbar-color-zone'"
  :type '(list (integer :tag "Med") (integer :tag "Hi") (integer :tag "Crit")
               (boolean :tag "Reverse?") (boolean :tag "Local?"))
  :group 'slothbar-volume)

(cl-defstruct (slothbar-volume
               (:include slothbar-module
                         (name "volume")
                         (icon '((-1 . ?) (33 . ?)
                                 (67 . ?) (110 . ?)))
                         (format "^8^f2^[^f1%i^]%p")
                         (format-fn #'slothbar-volume-format-format))
               (:constructor slothbar-volume-create)
               (:copier nil))
  (channel nil :type 'string
           :documentation "Channel name corresponding to `volume-channels'. When nil, it will be
`volume-default-channel'.")
  (last-status 0 :type 'number
               :documentation "Last successfully read volume percentage.")
  (last-nonzero 50 :type 'number
                :documentation "Last non-zero volume percentage.")
  (muted nil :type 'boolean
         :documentation "Non-nil when the module last muted the channel.")
  (hover-region nil
                :documentation "Interactive region under the pointer: icon or progress."))

(defun slothbar-volume-current-progress (pct)
  "Build a progress bar corresponding to the current PCT."
  (slothbar-color-progress-bar
   (max 0 (min 100 pct))
   slothbar-volume-progress-increment slothbar-volume-color-zones))

(defun slothbar-volume--format-fn-spec (m status)
  "Build the `format-spec' spec for M given STATUS."
  (let* ((hovered (eq (slothbar-volume-hover-region m) 'progress))
         (bar (slothbar-volume-current-progress
               (or (plist-get status :percent) 0))))
    `((?p . ,(concat
              "^Mv"
              (if hovered "^B" "")
              bar
              (if hovered "^b" "")
              "^M;")))))

(defun slothbar-volume-format-format (m)
  "This is the default format-fn that is applied to module M's format."
  (let ((default-directory (f-full "~")))
    (let ((status (slothbar-volume--get-status m)))
      (format-spec (slothbar-module-format m)
                   (append (slothbar-volume--format-fn-spec m status)
                           (slothbar-volume--format-spec m status))
                   t))))

(defun slothbar-volume--amixer-muted-p (channel)
  "Return non-nil when CHANNEL is muted according to amixer."
  (string-match-p "\\[off\\]"
                  (or (volume-amixer-call "get" channel) "")))

(defun slothbar-volume--muted-p (m channel)
  "Return non-nil when M's CHANNEL is muted."
  (cond
   ((slothbar-volume--amixer-backend-p)
    (slothbar-volume--amixer-muted-p channel))
   (slothbar-volume-muted-p-function
    (funcall slothbar-volume-muted-p-function channel))
   (t (slothbar-volume-muted m))))

(defun slothbar-volume--get-status (m)
  "Return M's volume status plist.
The result has :percent and :muted entries.  On backend failure, retain
M's last successful percentage and mute state."
  (condition-case err
      (let* ((channel (or (slothbar-volume-channel m)
                          (volume-default-channel)))
             (volume-amixer-current-channel channel)
             (status (volume-get))
             (percent (or status 0))
             (muted (slothbar-volume--muted-p m channel)))
        (setf (slothbar-volume-last-status m) percent
              (slothbar-volume-muted m) muted)
        (list :percent percent :muted muted))
    (error
     (slothbar--log-debug* "volume backend error: %S" err)
     (list :percent (slothbar-volume-last-status m)
           :muted (slothbar-volume-muted m)))))

(defun slothbar-volume--format-spec (m status)
  "Build M's `format-spec' spec from STATUS."
  (let* ((pct (or (plist-get status :percent) 0))
         (muted (plist-get status :muted))
         (icons (slothbar-module-icon m))
         (icon (string
                (or (and muted (cdr (assoc -1 icons)))
                    (slothbar-color-choose-icon pct icons))))
         (hovered (eq (slothbar-volume-hover-region m) 'icon)))
    `((?i . ,(if hovered (concat "^B" icon "^b") icon)))))

(defun slothbar-volume--amixer-backend-p ()
  "Return non-nil when the configured volume backend is amixer."
  (eq (and (boundp 'volume-backend) (symbol-value 'volume-backend))
      'volume-amixer-backend))

(defun slothbar-volume--icon-region (m)
  "Return the horizontal extent of M's leading icon as (LEFT . RIGHT)."
  (when-let* ((layout (slothbar-module-text-layout m))
              (pos (cl-find-if #'fontsloth-layout-glyph-position-p layout)))
    (let ((left (round (fontsloth-layout-glyph-position-x pos)))
          (width (round (fontsloth-layout-glyph-position-width pos))))
      (when (> width 0)
        (cons left (+ left width))))))

(defun slothbar-volume--progress-region (m)
  "Return the clickable progress-bar interior of M as (LEFT . RIGHT)."
  (let* ((regions (slothbar-module--extent-regions
                   (slothbar-module-text-layout m)))
         (region (cl-find ?v regions :key #'car)))
    (when region
      (let* ((start (nth 1 region))
             (end (nth 2 region))
             (steps (+ 2 (max 1
                              (/ 100 slothbar-volume-progress-increment))))
             (cell (max 1 (/ (- end start) steps)))
             (left (+ start cell))
             (right (- end cell)))
        (when (> right left)
          (cons left right))))))

(defun slothbar-volume--percent-at-x (m x)
  "Return the percentage represented by X in M's progress bar, or nil."
  (when-let* ((region (slothbar-volume--progress-region m)))
    (let ((left (car region))
          (right (cdr region)))
      (when (and (>= x left) (< x right))
        (round (* 100 (/ (- x left) (float (- right left)))))))))

(defun slothbar-volume--set-volume (m percent)
  "Set M's volume to PERCENT and refresh volume modules."
  (condition-case err
      (progn
        (let* ((channel (or (slothbar-volume-channel m)
                            (volume-default-channel)))
               (volume-amixer-current-channel channel))
          (volume-set (max 0 (min 100 percent))))
        (slothbar-module-update-status m)
        (slothbar-module--refresh-all-by-name "volume")
        t)
    (error
     (slothbar--log-debug* "volume set failed: %S" err)
     nil)))

(defun slothbar-volume--nudge (m delta)
  "Adjust M's volume by DELTA percentage points."
  (let* ((channel (or (slothbar-volume-channel m)
                      (volume-default-channel)))
         (volume-amixer-current-channel channel)
         (amixer (slothbar-volume--amixer-backend-p)))
    (condition-case err
        (progn
          (when (slothbar-volume--muted-p m channel)
            (if amixer
                (volume-amixer-call "set" channel "unmute")
              (setf (slothbar-volume-muted m) nil)))
          (volume-nudge delta)
          (slothbar-module-update-status m)
          (slothbar-module--refresh-all-by-name "volume")
          t)
      (error
       (slothbar--log-debug* "volume nudge failed: %S" err)
       nil))))

(defun slothbar-volume--toggle-mute (m)
  "Toggle mute for M's current volume channel."
  (let* ((channel (or (slothbar-volume-channel m)
                      (volume-default-channel)))
         (volume-amixer-current-channel channel)
         (amixer (slothbar-volume--amixer-backend-p)))
    (condition-case err
        (progn
          (if amixer
              (progn
                (volume-amixer-call "set" channel "toggle")
                (setf (slothbar-volume-muted m)
                      (slothbar-volume--amixer-muted-p channel)))
            (if (slothbar-volume-muted m)
                (progn
                  (volume-set (or (slothbar-volume-last-nonzero m) 50))
                  (setf (slothbar-volume-muted m) nil))
              (setf (slothbar-volume-last-nonzero m)
                    (or (plist-get (slothbar-volume--get-status m) :percent)
                        50)
                    (slothbar-volume-muted m) t)
              (volume-set 0)))
          (slothbar-module-update-status m)
          (slothbar-module--refresh-all-by-name "volume")
          t)
      (error
       (slothbar--log-debug* "volume mute toggle failed: %S" err)
       nil))))

(cl-defmethod slothbar-module-update-status ((m slothbar-volume))
  "Query the volume backend and check whether to update M's text."
  (let* ((default-directory (f-full "~"))
         (result (slothbar-volume--get-status m))
         (pct (or (plist-get result :percent) 0))
         (status (slothbar-volume--format-spec m result))
         (txt (number-to-string pct)))
    (unless (and (equal txt (slothbar-module-text m))
                 (equal status (slothbar-module-format-spec m)))
      (setf (slothbar-module-format-spec m) status
            (slothbar-module-text m) txt
            (slothbar-module-needs-refresh? m) t))))

(defun slothbar-volume--refresh-advice (&rest _)
  "Refresh any module instances if the volume is adjusted in Emacs."
  (slothbar-module--refresh-all-by-name "volume"))

(cl-defmethod slothbar-module-init :before ((m slothbar-volume))
  "Set the M's icon and update the text."
  (advice-add 'volume-update :after #'slothbar-volume--refresh-advice)
  (advice-add 'volume-set :after #'slothbar-volume--refresh-advice)
  (slothbar-module-update-status m))

(cl-defmethod slothbar-module-click ((m slothbar-volume) x _y button)
  "Handle a left BUTTON at X on M's icon or progress bar."
  (when (eq button :left)
    (cond
     ((when-let* ((region (slothbar-volume--icon-region m)))
        (and (>= x (car region)) (< x (cdr region))))
      (slothbar-volume--toggle-mute m))
     ((when-let* ((percent (slothbar-volume--percent-at-x m x)))
        (when percent
          (slothbar-volume--set-volume m percent)))))))

(cl-defmethod slothbar-module-hover ((m slothbar-volume) x y)
  "Highlight M's icon or progress bar under X, Y."
  (let* ((region
          (when (and x y)
            (cond
             ((when-let* ((icon (slothbar-volume--icon-region m)))
                (and (>= x (car icon)) (< x (cdr icon))))
              'icon)
             ((and (slothbar-volume--percent-at-x m x) 'progress)))))
         (changed (not (eq region (slothbar-volume-hover-region m)))))
    (when changed
      (setf (slothbar-volume-hover-region m) region
            (slothbar-module-needs-refresh? m) t)
      (when (and (slothbar-enabled-p)
                 (slothbar-module--backend m))
        (slothbar-refresh-modules nil (slothbar-module--bar m))))))

(cl-defmethod slothbar-module-action
  ((m slothbar-volume) action _x _y)
  "Adjust M's volume on scroll ACTION."
  (pcase action
    ((or :scroll-up :scroll-down)
     (slothbar-volume--nudge
      m (if (eq action :scroll-up)
            slothbar-volume-scroll-step
          (- slothbar-volume-scroll-step))))
    (_ (cl-call-next-method))))

(cl-defmethod slothbar-module-exit :after ((_ slothbar-volume))
  "Tear down module M."
  (advice-remove 'volume-update #'slothbar-volume--refresh-advice)
  (advice-remove 'volume-set #'slothbar-volume--refresh-advice))

(provide 'slothbar-volume)
;;; slothbar-volume.el ends here
