;;; slothbar-bar-layout.el --- Pure multi-bar layout helpers -*- lexical-binding: t -*-

;; Copyright (C) 2025 Jo Gay <jo.gay@mailfence.com>

;; Author: Jo Gay <jo.gay@mailfence.com>
;; Version: 0.34.0
;; Homepage: https://codeberg.org/agnes-li/slothbar
;; Keywords: frames, hardware

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by the Free
;; Software Foundation, either version 3 of the License, or (at your option)
;; any later version.

;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
;; or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License for
;; more details.

;; You should have received a copy of the GNU General Public License along
;; with this program. If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Pure normalization and geometry for slothbar bar groups.
;;
;; A group entry is a plist with `:start', `:center', and `:end' directives
;; (with `:left' and `:right' aliases).  Each directive holds a list of items:
;; bar plists or gaps.  Gaps are written `(:gap-px PIXELS)' or
;; `(:gap-weight NUMBER)'.
;;
;; Bars use `:width' for a fixed width or `:weight' for a share of the
;; remaining space.  A bar with neither fills the remaining space as if its
;; weight were 1.  Weighted bars and weighted gaps share the remaining space
;; using the same proportional allocation.  Flat bar plists normalize to
;; independent single-bar groups so they retain their previous identity.

;;; Code:

(require 'cl-lib)

(cl-defstruct (slothbar-bar-layout-group
               (:constructor slothbar-bar-layout-group-create)
               (:copier nil))
  "A normalized group of bars laid out along one output edge."
  output
  items)

(cl-defstruct (slothbar-bar-layout-item
               (:constructor slothbar-bar-layout-item-create)
               (:copier nil))
  "A normalized bar or gap entry inside a layout group."
  kind
  config
  directive
  weight
  width
  align)

(cl-defstruct (slothbar-bar-layout-placement
               (:constructor slothbar-bar-layout-placement-create)
               (:copier nil))
  "Computed placement for one bar layout item."
  item
  x
  width
  slot-width)

(defun slothbar-bar-layout--normalize-directive (key)
  "Return the normalized directive for KEY."
  (pcase key
    (:start :start)
    (:left :start)
    (:center :center)
    (:end :end)
    (:right :end)
    (_ (error "Unknown bar layout directive: %S" key))))

(defun slothbar-bar-layout--normalize-weight (value what)
  "Validate and return VALUE as a positive weight for WHAT."
  (unless (and (numberp value) (> value 0))
    (error "%s must be a positive number: %S" what value))
  (float value))

(defun slothbar-bar-layout--normalize-align (value)
  "Validate and return a bar's :align VALUE."
  (unless (memq value '(:start :center :end))
    (error "Bar :align must be :start, :center, or :end: %S" value))
  value)

(defun slothbar-bar-layout--explicit-width (config)
  "Return CONFIG's explicit :width, or nil."
  (when (plist-member config :width)
    (let ((width (plist-get config :width)))
      (unless (and (integerp width) (>= width 0))
        (error "Bar width must be a non-negative integer: %S" width))
      width)))

(defun slothbar-bar-layout--gap-item-p (item)
  "Return non-nil when ITEM is a gap plist."
  (and (listp item)
       (or (plist-member item :gap-px)
           (plist-member item :gap-weight))))

(defun slothbar-bar-layout--gap-item (item directive)
  "Normalize gap ITEM with DIRECTIVE."
  (let ((fixed (plist-member item :gap-px))
        (weight (plist-member item :gap-weight)))
    (when (and fixed weight)
      (error "Gap cannot set both :gap-px and :gap-weight: %S" item))
    (cond
     (fixed
      (let ((width (plist-get item :gap-px)))
        (unless (and (integerp width) (>= width 0))
          (error "Gap :gap-px must be a non-negative integer: %S" width))
        (slothbar-bar-layout-item-create
         :kind :gap :directive directive :width width :align :start)))
     (t
      (slothbar-bar-layout-item-create
       :kind :gap :directive directive
       :weight (slothbar-bar-layout--normalize-weight
                (plist-get item :gap-weight) "Gap :gap-weight")
       :align :start)))))

(defun slothbar-bar-layout--bar-item (config directive)
  "Normalize bar CONFIG with DIRECTIVE."
  (when (plist-member config :stretch)
    (error "Bar :stretch is no longer supported; use :weight: %S" config))
  (let* ((explicit (slothbar-bar-layout--explicit-width config))
         (specified (when (plist-member config :weight)
                      (slothbar-bar-layout--normalize-weight
                       (plist-get config :weight) "Bar :weight")))
         (weight (cond
                  (explicit nil)
                  (specified specified)
                  (t 1.0))))
    (slothbar-bar-layout-item-create
     :kind :bar
     :config config
     :directive directive
     :weight weight
     :width explicit
     :align (slothbar-bar-layout--normalize-align
             (if (plist-member config :align)
                 (plist-get config :align)
               :center)))))

(defun slothbar-bar-layout--item (item directive)
  "Normalize ITEM with DIRECTIVE."
  (unless (and (listp item) (keywordp (car item)))
    (error "Bar layout item must be a plist: %S" item))
  (if (slothbar-bar-layout--gap-item-p item)
      (slothbar-bar-layout--gap-item item directive)
    (slothbar-bar-layout--bar-item item directive)))

(defun slothbar-bar-layout--item-list (value)
  "Normalize a group directive VALUE to a list of items."
  (cond
   ((null value) nil)
   ((and (listp value) (keywordp (car value))) (list value))
   ((listp value) value)
   (t (error "Group directive must contain item plists: %S" value))))

(defun slothbar-bar-layout--group-directive-p (key)
  "Return non-nil when KEY is a bar group directive."
  (memq key '(:start :center :end :left :right)))

(defun slothbar-bar-layout--group-items (spec)
  "Normalize group plist SPEC into layout items."
  (unless (listp spec)
    (error "Bar group must be a plist: %S" spec))
  (let (items)
    (cl-loop for (key value) on spec by #'cddr
             do (cond
                 ((memq key '(:output :group-output)) nil)
                 ((slothbar-bar-layout--group-directive-p key)
                  (let ((directive
                         (slothbar-bar-layout--normalize-directive key)))
                    (dolist (item (slothbar-bar-layout--item-list value))
                      (push (slothbar-bar-layout--item item directive)
                            items))))
                 (t (error "Unknown bar group key: %S" key))))
    (nreverse items)))

(defun slothbar-bar-layout--finish-group (output output-specified items)
  "Return a validated group for OUTPUT and ITEMS.
OUTPUT-SPECIFIED is non-nil when OUTPUT came from an explicit group
option.  Every bar in the group must resolve to the same output selector."
  (let* ((group (slothbar-bar-layout-group-create
                 :output output :items items))
         (bars (cl-remove-if-not
                (lambda (item)
                  (eq :bar (slothbar-bar-layout-item-kind item)))
                items)))
    (unless bars
      (error "Bar group must contain at least one bar"))
    (let (selectors)
      (dolist (item bars)
        (let* ((config (slothbar-bar-layout-item-config item))
               (bar-output (plist-get config :output))
               (bar-output-p (plist-member config :output)))
          (when (and output-specified bar-output-p
                     (not (equal bar-output output)))
            (error "Bar :output %S conflicts with group output %S"
                   bar-output output))
          (push (if bar-output-p bar-output output) selectors)
          (unless (cl-every (lambda (selector)
                              (equal selector (car selectors)))
                            selectors)
            (error "Bars in a group must share one output selector: %S"
                   (nreverse (copy-sequence selectors))))))
      (setf (slothbar-bar-layout-group-output group) (car selectors)))
    group))

(defun slothbar-bar-layout--group-entry-p (entry)
  "Return non-nil when ENTRY is a bar group plist."
  (and (listp entry)
       (cl-loop for key in entry by #'cddr
                when (slothbar-bar-layout--group-directive-p key)
                return t)))

(defun slothbar-bar-layout-normalize-entry (entry)
  "Normalize one `slothbar-bars' ENTRY into a layout group."
  (cond
   ((plist-member entry :group)
    (when (plist-member entry :modules)
      (error "A bar entry cannot contain both :group and :modules"))
    (let* ((spec (plist-get entry :group))
           (group-output-p
            (or (and (listp spec) (plist-member spec :group-output))
                (plist-member entry :group-output)))
           (output-p (or group-output-p
                         (and (listp spec) (plist-member spec :output))
                         (plist-member entry :output)))
           (output (cond
                    (group-output-p
                     (or (and (listp spec) (plist-get spec :group-output))
                         (plist-get entry :group-output)))
                    ((and (listp spec) (plist-member spec :output))
                     (plist-get spec :output))
                    (t (plist-get entry :output)))))
      (slothbar-bar-layout--finish-group
       output output-p (slothbar-bar-layout--group-items spec))))
   ((slothbar-bar-layout--group-entry-p entry)
    (when (plist-member entry :modules)
      (error "A bar group entry cannot also contain :modules"))
    (let* ((group-output-p (plist-member entry :group-output))
           (output-p (or group-output-p (plist-member entry :output)))
           (output (if group-output-p
                       (plist-get entry :group-output)
                     (plist-get entry :output))))
      (slothbar-bar-layout--finish-group
       output output-p (slothbar-bar-layout--group-items entry))))
   ((slothbar-bar-layout--gap-item-p entry)
    (error "Gap items must appear inside a group directive: %S" entry))
   (t
    (slothbar-bar-layout--finish-group
     (plist-get entry :output)
     (plist-member entry :output)
     (list (slothbar-bar-layout--bar-item entry nil))))))

(defun slothbar-bar-layout-normalize (entries)
  "Normalize `slothbar-bars'-style ENTRIES into layout groups.
Each flat bar entry becomes its own independent single-bar group."
  (mapcar #'slothbar-bar-layout-normalize-entry entries))

(defun slothbar-bar-layout--distribute (total weights)
  "Distribute TOTAL integer pixels across positive WEIGHTS."
  (let* ((total (max 0 total))
         (sum (float (cl-reduce #'+ weights :initial-value 0.0)))
         (shares (cl-loop for weight in weights
                          collect (if (> sum 0)
                                      (floor (* total (/ weight sum)))
                                    0)))
         (remainder (- total
                       (cl-reduce #'+ shares :initial-value 0))))
    (cl-loop for share in shares
             for index from 0
             collect (if (< index remainder) (1+ share) share))))

(defun slothbar-bar-layout--align-offset (slot-width width align)
  "Return the offset for WIDTH within SLOT-WIDTH using ALIGN."
  (cl-case align
    (:start 0)
    (:center (floor (- slot-width width) 2))
    (:end (- slot-width width))))

(defun slothbar-bar-layout--placements
    (items slots actual-widths available)
  "Place ITEMS using SLOTS and ACTUAL-WIDTHS within AVAILABLE."
  (let ((by-directive (make-hash-table :test 'eq))
        (positions (make-hash-table :test 'eq)))
    (cl-loop for item in items
             for slot in slots
             for width in actual-widths
             do (let ((directive (or (slothbar-bar-layout-item-directive item)
                                     :start)))
                  (puthash directive
                           (append (gethash directive by-directive)
                                   (list (list item slot width)))
                           by-directive)))
    (cl-loop for directive in '(:start :center :end)
             do (let* ((entries (gethash directive by-directive))
                       (total (cl-loop for (_item slot _width) in entries
                                       sum slot))
                       (origin (pcase directive
                                 (:start 0)
                                 (:center (floor (- available total) 2))
                                 (:end (- available total)))))
                  (let ((slot-x origin))
                    (dolist (entry entries)
                      (pcase-let ((`(,item ,slot ,width) entry))
                        (puthash item
                                 (list slot-x slot width)
                                 positions)
                        (setq slot-x (+ slot-x slot)))))))
    (mapcar
     (lambda (item)
       (pcase-let* ((`(,slot-x ,slot-width ,width)
                     (gethash item positions))
                    (align (slothbar-bar-layout-item-align item))
                    (offset (slothbar-bar-layout--align-offset
                             slot-width width align)))
         (slothbar-bar-layout-placement-create
          :item item
          :x (+ slot-x offset)
          :width width
          :slot-width slot-width)))
     items)))

(defun slothbar-bar-layout--check (placements available)
  "Validate PLACEMENTS against AVAILABLE length."
  (dolist (placement placements)
    (let ((x (slothbar-bar-layout-placement-x placement))
          (width (slothbar-bar-layout-placement-width placement)))
      (when (or (< x 0) (> (+ x width) available))
        (error "Bar layout exceeds available length %S: %S"
               available placement))))
  (let ((sorted (sort (copy-sequence placements)
                      (lambda (a b)
                        (< (slothbar-bar-layout-placement-x a)
                           (slothbar-bar-layout-placement-x b))))))
    (cl-loop for previous in sorted
             for current in (cdr sorted)
             when (let ((prev-end (+ (slothbar-bar-layout-placement-x previous)
                                     (slothbar-bar-layout-placement-width
                                      previous))))
                    (and (> (slothbar-bar-layout-placement-width previous) 0)
                         (> (slothbar-bar-layout-placement-width current) 0)
                         (< (slothbar-bar-layout-placement-x current)
                            prev-end)))
             do (error "Bar layout overlaps: %S and %S"
                       previous current)))
  placements)

(defun slothbar-bar-layout (group available-length)
  "Lay out GROUP along AVAILABLE-LENGTH pixels.
Return a list of `slothbar-bar-layout-placement' in item order,
including placements for gap items."
  (let ((items (slothbar-bar-layout-group-items group)))
    (cond
     ((null items) nil)
     ((and (= 1 (length items))
           (eq :bar (slothbar-bar-layout-item-kind (car items)))
           (null (slothbar-bar-layout-item-directive (car items))))
      ;; A flat bar is an independent group: its slot is the whole edge.
      (let* ((item (car items))
             (width (or (slothbar-bar-layout-item-width item)
                        available-length))
             (placement
              (slothbar-bar-layout-placement-create
               :item item
               :x (slothbar-bar-layout--align-offset
                   available-length width
                   (slothbar-bar-layout-item-align item))
               :width width
               :slot-width available-length)))
        (slothbar-bar-layout--check (list placement) available-length)))
     (t
      (when (cl-some (lambda (item)
                       (null (slothbar-bar-layout-item-directive item)))
                     items)
        (error "Items without a directive must be the only bar in their group"))
      (let* ((fixed-width
              (cl-loop for item in items
                       when (null (slothbar-bar-layout-item-weight item))
                       sum (or (slothbar-bar-layout-item-width item) 0)))
             (leftover (max 0 (- available-length fixed-width)))
             (flex-items (cl-remove-if-not
                          (lambda (item)
                            (slothbar-bar-layout-item-weight item))
                          items))
             (flex-shares
              (slothbar-bar-layout--distribute
               leftover
               (mapcar #'slothbar-bar-layout-item-weight flex-items)))
             (flex-index 0)
             (slots nil)
             (widths nil))
        (dolist (item items)
          (if (slothbar-bar-layout-item-weight item)
              (let ((share (nth flex-index flex-shares)))
                (push share slots)
                (push share widths)
                (setq flex-index (1+ flex-index)))
            (let ((width (or (slothbar-bar-layout-item-width item) 0)))
              (push width slots)
              (push width widths))))
        (slothbar-bar-layout--check
         (slothbar-bar-layout--placements
          items (nreverse slots) (nreverse widths) available-length)
         available-length))))))

(provide 'slothbar-bar-layout)
;;; slothbar-bar-layout.el ends here
