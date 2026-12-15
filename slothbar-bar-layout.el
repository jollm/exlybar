;;; slothbar-bar-layout.el --- Pure multi-bar layout helpers -*- lexical-binding: t -*-

;; Copyright (C) 2025 Jo Gay <jo.gay@mailfence.com>

;; Author: Jo Gay <jo.gay@mailfence.com>
;; Version: 0.34.0
;; Homepage: https://codeberg.org/agnes-li/slothbar
;; Keywords: frames, hardware

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by the
;; Free Software Foundation, either version 3 of the License, or (at your
;; option) any later version.

;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
;; or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License for
;; more details.

;; You should have received a copy of the GNU General Public License along
;; with this program. If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Pure normalization and geometry for slothbar bar groups.
;;
;; A group contains bars under `:start', `:center', and `:end' directives.
;; Each bar may set `:stretch' to nil, t, or a positive numeric weight, and
;; `:align' to `:start', `:center', or `:end'.  Flat bar plists normalize to
;; independent single-bar groups so they retain their previous identity.
;;
;; Layout allocates a slot to every bar.  Fixed bars use their natural width.
;; Stretched bars split remaining space by weight.  A bar whose actual width
;; is smaller than its slot (an explicitly capped stretch bar, or an
;; independent fixed bar) is aligned within that slot.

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
  "A normalized bar entry inside a layout group."
  config
  directive
  stretch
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

(defun slothbar-bar-layout--normalize-stretch (value)
  "Validate and return a bar's :stretch VALUE."
  (unless (or (null value)
              (eq value t)
              (and (numberp value) (> value 0)))
    (error "Bar :stretch must be nil, t, or a positive number: %S" value))
  value)

(defun slothbar-bar-layout--normalize-align (value)
  "Validate and return a bar's :align VALUE."
  (unless (memq value '(:start :center :end))
    (error "Bar :align must be :start, :center, or :end: %S" value))
  value)

(defun slothbar-bar-layout--item (config directive)
  "Normalize bar CONFIG with DIRECTIVE."
  (slothbar-bar-layout-item-create
   :config config
   :directive directive
   :stretch (slothbar-bar-layout--normalize-stretch
             (if (plist-member config :stretch)
                 (plist-get config :stretch)
               t))
   :align (slothbar-bar-layout--normalize-align
           (if (plist-member config :align)
               (plist-get config :align)
             :center))))

(defun slothbar-bar-layout--bar-list (value)
  "Normalize a group directive VALUE to a list of bar configurations."
  (cond
   ((null value) nil)
   ((and (listp value) (keywordp (car value))) (list value))
   ((listp value) value)
   (t (error "Group directive must contain bar plists: %S" value))))

(defun slothbar-bar-layout--group-items (spec)
  "Normalize group plist SPEC into layout items."
  (unless (listp spec)
    (error "Bar :group must be a plist: %S" spec))
  (let (items)
    (cl-loop for (key value) on spec by #'cddr
             do (let ((directive
                       (slothbar-bar-layout--normalize-directive key)))
                  (dolist (bar (slothbar-bar-layout--bar-list value))
                    (push (slothbar-bar-layout--item bar directive)
                          items))))
    (nreverse items)))

(defun slothbar-bar-layout-normalize-entry (entry)
  "Normalize one `slothbar-bars' ENTRY into a layout group."
  (let ((output (plist-get entry :output)))
    (if (plist-member entry :group)
        (progn
          (when (plist-member entry :modules)
            (error "A bar entry cannot contain both :group and :modules"))
          (slothbar-bar-layout-group-create
           :output output
           :items (slothbar-bar-layout--group-items
                   (plist-get entry :group))))
      (slothbar-bar-layout-group-create
       :output output
       :items (list (slothbar-bar-layout--item entry nil))))))

(defun slothbar-bar-layout-normalize (entries)
  "Normalize `slothbar-bars'-style ENTRIES into layout groups.
Each flat bar entry becomes its own independent single-bar group."
  (mapcar #'slothbar-bar-layout-normalize-entry entries))

(defun slothbar-bar-layout--weight (stretch)
  "Return STRETCH as a positive numeric weight, or nil when fixed."
  (cond
   ((null stretch) nil)
   ((eq stretch t) 1.0)
   ((numberp stretch) (float stretch))
   (t (error "Invalid bar :stretch value: %S" stretch))))

(defun slothbar-bar-layout--width (config width-fn)
  "Return CONFIG's natural width using WIDTH-FN when :width is absent."
  (let ((width (if (plist-member config :width)
                   (plist-get config :width)
                 (if width-fn (funcall width-fn config) 0))))
    (unless (and (integerp width) (>= width 0))
      (error "Bar width must be a non-negative integer: %S" width))
    width))

(defun slothbar-bar-layout--explicit-width (config)
  "Return CONFIG's explicit :width, or nil."
  (when (plist-member config :width)
    (let ((width (plist-get config :width)))
      (unless (and (integerp width) (>= width 0))
        (error "Bar width must be a non-negative integer: %S" width))
      width)))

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

(defun slothbar-bar-layout (group available-length &optional width-fn)
  "Lay out GROUP along AVAILABLE-LENGTH pixels.
WIDTH-FN, when non-nil, is called with each bar configuration and should
return its natural width.  Explicit `:width' values override WIDTH-FN.
Return a list of `slothbar-bar-layout-placement' in item order."
  (let ((items (slothbar-bar-layout-group-items group)))
    (cond
     ((null items) nil)
     ((and (= 1 (length items))
           (null (slothbar-bar-layout-item-directive (car items))))
      ;; A flat bar is an independent group: its slot is the whole edge.
      (let* ((item (car items))
             (config (slothbar-bar-layout-item-config item))
             (explicit (slothbar-bar-layout--explicit-width config))
             (base (slothbar-bar-layout--width config width-fn))
             (weight (slothbar-bar-layout--weight
                      (slothbar-bar-layout-item-stretch item)))
             (width (if weight
                        (if explicit (min explicit available-length)
                          available-length)
                      base))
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
        (error "Bars without a directive must be the only bar in their group"))
      (let* ((weights (mapcar
                       (lambda (item)
                         (slothbar-bar-layout--weight
                          (slothbar-bar-layout-item-stretch item)))
                       items))
             (explicit-widths (mapcar
                               (lambda (item)
                                 (slothbar-bar-layout--explicit-width
                                  (slothbar-bar-layout-item-config item)))
                               items))
             (base-widths (mapcar
                           (lambda (item)
                             (slothbar-bar-layout--width
                              (slothbar-bar-layout-item-config item)
                              width-fn))
                           items))
             (fixed-width
              (cl-loop for weight in weights
                       for width in base-widths
                       when (null weight) sum width))
             (leftover (max 0 (- available-length fixed-width)))
             (flex-indices (cl-loop for weight in weights
                                    for index from 0
                                    when weight collect index))
             (flex-shares (slothbar-bar-layout--distribute
                           leftover
                           (cl-loop for index in flex-indices
                                    collect (nth index weights))))
             (slots nil)
             (widths nil))
        (cl-loop for weight in weights
                 for explicit in explicit-widths
                 for base in base-widths
                 for index from 0
                 do (let ((flex-index (cl-position index flex-indices)))
                      (if weight
                          (let* ((slot (nth flex-index flex-shares))
                                 (width (if explicit
                                            (min explicit slot)
                                          slot)))
                            (push slot slots)
                            (push width widths))
                        (push base slots)
                        (push base widths))))
        (slothbar-bar-layout--check
         (slothbar-bar-layout--placements
          items (nreverse slots) (nreverse widths) available-length)
         available-length))))))

(provide 'slothbar-bar-layout)
;;; slothbar-bar-layout.el ends here
