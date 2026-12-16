;;; slothbar-unit-test.el --- Pure unit tests for slothbar  -*- lexical-binding: t -*-

;; Copyright (C) 2025 Jo Gay <jo.gay@mailfence.com>

;; Author: Jo Gay <jo.gay@mailfence.com>
;; Version: 0.33.0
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

;;; Commentary:

;; Unit tests for the pure parts of slothbar: layout, damage, and text draw
;; operations.  These need no X server or Wayland compositor.

;;; Code:

(add-to-list 'load-path
             (file-name-directory
              (directory-file-name
               (file-name-directory load-file-name))))

(require 'ert)
(require 'fontsloth-layout)

(require 'slothbar)
(require 'slothbar-backend)
(require 'slothbar-format)
(require 'slothbar-sysinfo)
(require 'slothbar-layout)
(require 'slothbar-bar-layout)
(require 'slothbar-module)
(require 'slothbar-date)
(require 'slothbar-draw-op)
(require 'slothbar-focus)
(require 'slothbar-volume)
(require 'slothbar-backlight)
(require 'slothbar-menu)
(require 'slothbar-dbusmenu)
(require 'slothbar-tray-sni)

(require 'slothbar-test-utils)

;; `slothbar-layout' only declares this variable; `slothbar.el' gives it a
;; defcustom value.  Define it here so tests can bind it dynamically.
(defvar slothbar-width 0)

(defun slothbar-unit--module (name width)
  "Create a module called NAME with WIDTH."
  (slothbar-module-create :name name :width width))

(defun slothbar-unit--group-names (layout)
  "Return LAYOUT's module names grouped by alignment."
  (mapcar (lambda (group)
            (mapcar #'slothbar-module-name group))
          layout))

(defun slothbar-unit--bar-placement (placements id)
  "Find the bar placement with configuration :id ID."
  (cl-find id placements
           :key (lambda (placement)
                  (plist-get
                   (slothbar-bar-layout-item-config
                    (slothbar-bar-layout-placement-item placement))
                   :id))
           :test #'equal))

(ert-deftest slothbar-unit-bar-layout-normalize-flat ()
  "Each flat bar plist normalizes to an independent group."
  (let* ((entry (list :output "OUT" :id "flat" :modules '((m))))
         (groups (slothbar-bar-layout-normalize (list entry)))
         (group (car groups))
         (item (car (slothbar-bar-layout-group-items group))))
    (should (= 1 (length groups)))
    (should (equal "OUT" (slothbar-bar-layout-group-output group)))
    (should (= 1 (length (slothbar-bar-layout-group-items group))))
    (should (equal entry (slothbar-bar-layout-item-config item)))
    (should (eq :bar (slothbar-bar-layout-item-kind item)))
    (should (null (slothbar-bar-layout-item-directive item)))
    (should (= 1.0 (slothbar-bar-layout-item-weight item)))
    (should (eq :center (slothbar-bar-layout-item-align item)))))

(ert-deftest slothbar-unit-bar-layout-normalize-group ()
  "Bar groups preserve directive order and content."
  (let* ((entry
          (list
           :output :each
           :left (list (list :id "a") (list :id "b"))
           :center (list :id "c")
           :right (list (list :id "d"))))
         (group (car (slothbar-bar-layout-normalize (list entry))))
         (items (slothbar-bar-layout-group-items group)))
    (should (eq :each (slothbar-bar-layout-group-output group)))
    (should (equal
             (mapcar (lambda (item)
                       (cons (plist-get
                              (slothbar-bar-layout-item-config item)
                              :id)
                             (slothbar-bar-layout-item-directive item)))
                     items)
             '(("a" . :start) ("b" . :start)
               ("c" . :center) ("d" . :end))))
    (should-error
     (slothbar-bar-layout-normalize
      (list (list :start (list (list :id "a")) :modules '((m))))))
    (should-error
     (slothbar-bar-layout-normalize
      (list (list :start (list (list :id "a" :stretch nil))))))))

(ert-deftest slothbar-unit-bar-layout-output-policy ()
  "Layouts require one shared output selector."
  (let ((group
         (car (slothbar-bar-layout-normalize
               (list (list :group-output "A"
                           :start (list (list :id "a" :width 10)
                                        (list :id "b" :width 10))))))))
    (should (equal "A" (slothbar-bar-layout-group-output group))))
  (let ((group
         (car (slothbar-bar-layout-normalize
               (list (list :group-output "A"
                           :start (list (list :id "a" :output "A" :width 10)
                                        (list :id "b" :width 10))))))))
    (should (equal "A" (slothbar-bar-layout-group-output group))))
  (should-error
   (slothbar-bar-layout-normalize
    (list (list :start (list (list :id "a" :output "A")
                             (list :id "b" :output "B"))))))
  (should-error
   (slothbar-bar-layout-normalize
    (list (list :group-output "A"
                :start (list (list :id "a" :output "B"))))))
  (should-error
   (slothbar-bar-layout-normalize
    (list (list :start (list (list :id "a" :output :each)
                             (list :id "b" :output "A"))))))
  (should-error
   (slothbar-bar-layout-normalize
    (list (list :start (list (list :gap-px 4)))))))

(ert-deftest slothbar-unit-bar-layout-weights ()
  "Weighted bars split available space by weight."
  (let* ((group
          (car (slothbar-bar-layout-normalize
                (list (list :start
                            (list (list :id "a" :weight 1)
                                  (list :id "b" :weight 3)))))))
         (placements (slothbar-bar-layout group 500))
         (a (slothbar-unit--bar-placement placements "a"))
         (b (slothbar-unit--bar-placement placements "b")))
    (should (= 0 (slothbar-bar-layout-placement-x a)))
    (should (= 125 (slothbar-bar-layout-placement-width a)))
    (should (= 125 (slothbar-bar-layout-placement-x b)))
    (should (= 375 (slothbar-bar-layout-placement-width b)))))

(ert-deftest slothbar-unit-bar-layout-fixed-and-flex ()
  "Fixed bars keep width while weighted bars share the remainder."
  (let* ((group
          (car (slothbar-bar-layout-normalize
                (list (list :start
                            (list (list :id "fixed" :width 100)
                                  (list :id "flex")))))))
         (placements (slothbar-bar-layout group 500))
         (fixed (slothbar-unit--bar-placement placements "fixed"))
         (flex (slothbar-unit--bar-placement placements "flex")))
    (should (= 0 (slothbar-bar-layout-placement-x fixed)))
    (should (= 100 (slothbar-bar-layout-placement-width fixed)))
    (should (= 100 (slothbar-bar-layout-placement-x flex)))
    (should (= 400 (slothbar-bar-layout-placement-width flex)))))

(ert-deftest slothbar-unit-bar-layout-directives ()
  "Start, center, and end blocks align to their edges."
  (let* ((group
          (car (slothbar-bar-layout-normalize
                (list (list :start (list (list :id "s" :width 50))
                            :center (list (list :id "c" :width 100))
                            :end (list (list :id "e" :width 60)))))))
         (placements (slothbar-bar-layout group 500))
         (s (slothbar-unit--bar-placement placements "s"))
         (c (slothbar-unit--bar-placement placements "c"))
         (e (slothbar-unit--bar-placement placements "e")))
    (should (= 0 (slothbar-bar-layout-placement-x s)))
    (should (= 200 (slothbar-bar-layout-placement-x c)))
    (should (= 440 (slothbar-bar-layout-placement-x e)))))

(ert-deftest slothbar-unit-bar-layout-align ()
  "Fixed-width independent bars align within their available space."
  (dolist (case '((:start 0) (:center 200) (:end 400)))
    (let* ((group
            (car (slothbar-bar-layout-normalize
                  (list (list :id "flat" :width 100
                              :align (car case))))))
           (placement (car (slothbar-bar-layout group 500))))
      (should (= (cadr case)
                 (slothbar-bar-layout-placement-x placement)))
      (should (= 100 (slothbar-bar-layout-placement-width placement))))))

(ert-deftest slothbar-unit-bar-layout-weighted-gaps ()
  "Fixed and weighted gaps share layout space with weighted bars."
  (let* ((group
          (car (slothbar-bar-layout-normalize
                (list (list :start
                            (list (list :gap-px 4)
                                  (list :id "a" :weight 0.8)
                                  (list :gap-weight 0.2)
                                  (list :id "b" :weight 1.0)))))))
         (placements (slothbar-bar-layout group 1004))
         (a (slothbar-unit--bar-placement placements "a"))
         (b (slothbar-unit--bar-placement placements "b")))
    (should (= 4 (slothbar-bar-layout-placement-x a)))
    (should (= 400 (slothbar-bar-layout-placement-width a)))
    (should (= 504 (slothbar-bar-layout-placement-x b)))
    (should (= 500 (slothbar-bar-layout-placement-width b)))))

(ert-deftest slothbar-unit-bar-layout-overlap-and-overflow ()
  "Overlapping and overlong layouts signal errors."
  (let ((overlap
         (car (slothbar-bar-layout-normalize
               (list (list :start (list (list :id "a" :width 300))
                           :end (list (list :id "b" :width 300))))))))
    (should-error (slothbar-bar-layout overlap 500)))
  (let ((overrun
         (car (slothbar-bar-layout-normalize
               (list (list :id "wide" :width 600))))))
    (should-error (slothbar-bar-layout overrun 500))))

(ert-deftest slothbar-unit-layout-alignment ()
  "Modules are grouped by :left, :center, :right."
  (let* ((left (slothbar-unit--module "left" 10))
         (center (slothbar-unit--module "center" 10))
         (right (slothbar-unit--module "right" 10))
         (grouped (slothbar-layout
                   (list :left left :center center :right right))))
    (should (equal (slothbar-unit--group-names grouped)
                   '(("left") ("center") ("right")))))
  (let* ((first (slothbar-unit--module "first" 10))
         (second (slothbar-unit--module "second" 10)))
    ;; Without an instruction modules go to the right.
    (should (equal (slothbar-unit--group-names
                    (slothbar-layout (list first second)))
                   '(nil nil ("first" "second"))))))

(ert-deftest slothbar-unit-layout-coordinate ()
  "Coordinates respect left, centered, and right alignment."
  (let* ((m1 (slothbar-unit--module "a" 10))
         (m2 (slothbar-unit--module "b" 10))
         (m3 (slothbar-unit--module "c" 10))
         (layout (list (list m1) (list m2) (list m3)))
         (coords (slothbar-layout-coordinate layout 0 0 100)))
    (should (equal (mapcar #'car coords)
                   '((0 0) (45 0) (90 0)))))
  ;; The width argument is required for correctness; the defcustom is only a
  ;; compatibility default.
  (let* ((m1 (slothbar-unit--module "a" 10))
         (layout (list (list m1) nil nil))
         (slothbar-width 200))
    (should (equal (mapcar #'car
                           (slothbar-layout-coordinate layout 0 0))
                   '((0 0))))
    (should (equal (mapcar #'car
                           (slothbar-layout-coordinate layout 0 0 50))
                   '((0 0))))))

(ert-deftest slothbar-unit-layout-extents ()
  "Contiguous modules merge into one extent."
  (let* ((m1 (slothbar-unit--module "a" 30))
         (m2 (slothbar-unit--module "b" 25))
         (m3 (slothbar-unit--module "c" 100))
         (layout (list (list '(795 0) m1)
                       (list '(825 0) m2)
                       (list '(1400 0) m3))))
    (should (equal (slothbar-layout-extents layout)
                   '((795 850) (1400 1500))))))

(ert-deftest slothbar-unit-layout-subtract-extents ()
  "Damage is the part of the old extents not covered by the new ones."
  (should (equal (slothbar-layout-subtract-extents
                  '((0 180) (500 600))
                  '((0 168) (168 816)))
                 '((180 500) (600 816)))))

(defun slothbar-unit--glyph (char x)
  "Create a glyph position for CHAR at X."
  (fontsloth-layout-glyph-position-create
   :parent char :x x :y 0 :width 5 :height 10))

(ert-deftest slothbar-unit-text-draw-ops ()
  "Color commands split glyph runs and switch their colors."
  (let* ((a (slothbar-unit--glyph ?a 0))
         (b (slothbar-unit--glyph ?b 6))
         (c (slothbar-unit--glyph ?c 12))
         (d (slothbar-unit--glyph ?d 18))
         (ops (slothbar-text-draw-ops
               (list a '(:push) '(:fg 1) b '(:pop) c))))
    (should (= (length ops) 3))
    (should (equal (mapcar #'fontsloth-layout-glyph-position-parent
                           (slothbar-draw-op-glyph-positions (nth 0 ops)))
                   '(?a)))
    (should (eq (slothbar-draw-op-color (nth 0 ops))
                (slothbar-color-find 0 t)))
    (should (equal (mapcar #'fontsloth-layout-glyph-position-parent
                           (slothbar-draw-op-glyph-positions (nth 1 ops)))
                   '(?b)))
    (should (eq (slothbar-draw-op-color (nth 1 ops))
                (slothbar-color-find 1 t)))
    (should (equal (mapcar #'fontsloth-layout-glyph-position-parent
                           (slothbar-draw-op-glyph-positions (nth 2 ops)))
                   '(?c)))
    (should (eq (slothbar-draw-op-color (nth 2 ops))
                (slothbar-color-find 0 t)))))

(ert-deftest slothbar-unit-text-draw-ops-empty-runs ()
  "A color change before any glyph does not produce an empty run."
  (let* ((a (slothbar-unit--glyph ?a 0))
         (ops (slothbar-text-draw-ops (list '(:fg 2) a))))
    (should (= (length ops) 1))
    (should (eq (slothbar-draw-op-color (car ops))
                (slothbar-color-find 2 t)))))

(cl-defstruct (slothbar-unit-backend (:include slothbar-backend))
  "A test backend."
  features)

(cl-defmethod slothbar-backend-add-module
  ((_backend slothbar-unit-backend) (_module slothbar-module))
  "Accept module resources for the test backend."
  nil)

(cl-defmethod slothbar-backend-remove-module
  ((_backend slothbar-unit-backend) (_module slothbar-module))
  "Release module resources for the test backend."
  nil)

(cl-defmethod slothbar-backend-draw-module
  ((_backend slothbar-unit-backend) (_module slothbar-module))
  "Draw nothing for the test backend."
  nil)

(cl-defstruct (slothbar-unit-unsupported
               (:include slothbar-module)
               (:constructor slothbar-unit-unsupported-create))
  "A module that is unsupported on the test backend.")

(cl-defstruct (slothbar-unit-clickable
               (:include slothbar-module)
               (:constructor slothbar-unit-clickable-create))
  "A module that records pointer events."
  clicks
  hovers)

(cl-defmethod slothbar-module-click
  ((m slothbar-unit-clickable) x y button)
  "Record a click on M."
  (push (list x y button) (slothbar-unit-clickable-clicks m))
  t)

(cl-defmethod slothbar-module-hover
  ((m slothbar-unit-clickable) x y)
  "Record pointer motion over M."
  (push (list x y) (slothbar-unit-clickable-hovers m))
  t)

(cl-defmethod slothbar-module-supported-p
  ((_m slothbar-unit-unsupported) (_backend slothbar-unit-backend))
  "Pretend this module needs X-only facilities."
  nil)

(defvar slothbar-unit-action-capture nil
  "Capture data from the module action test command.")

(defun slothbar-unit-action-command ()
  "Record the current module action context for tests."
  (interactive)
  (setq slothbar-unit-action-capture
        (list slothbar-current-module
              slothbar-current-action
              slothbar-current-action-x
              slothbar-current-action-y))
  t)

(ert-deftest slothbar-unit-module-actions ()
  "Module keymaps and :actions sugar dispatch pointer actions."
  (let ((slothbar-unit-action-capture nil)
        (m (slothbar-module-create
            :name "actions"
            :actions
            '(:left slothbar-unit-action-command
              :scroll-up slothbar-unit-action-command))))
    (should (keymapp (slothbar-module--ensure-keymap m)))
    (should (slothbar-module-action m :left 7 8))
    (should (eq (nth 0 slothbar-unit-action-capture) m))
    (should (eq (nth 1 slothbar-unit-action-capture) :left))
    (should (= (nth 2 slothbar-unit-action-capture) 7))
    (should (= (nth 3 slothbar-unit-action-capture) 8))
    (should (slothbar-module-action m :scroll-up 0 0))
    (should (eq (nth 1 slothbar-unit-action-capture) :scroll-up))
    (should-not (slothbar-module-action m :scroll-down 0 0)))
  (let ((m (slothbar-unit-clickable-create :name "fallback" :width 10)))
    (should (slothbar-module-action m :left 2 3))
    (should (equal (slothbar-unit-clickable-clicks m)
                   '((2 3 :left))))
    (should-not (slothbar-module-action m :scroll-up 0 0)))
  (let* ((map (make-sparse-keymap))
         (m (slothbar-module-create :name "keymap" :keymap map)))
    (define-key map [mouse-1] (lambda () (interactive) t))
    (should (eq (slothbar-module--ensure-keymap m) map))))

(ert-deftest slothbar-unit-desired-group-specs ()
  "Explicit bar groups expand into placed bar specs."
  (let* ((backend (make-slothbar-unit-output-backend
                   :kind 'test :outputs '("A")))
         (slothbar-bars
          (list
           (list
            :start (list (list :id "a" :output "A" :width 100)
                         (list :id "b" :output "A" :width 200))
            :end (list (list :id "c" :output "A" :width 50))))))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display)
                 '((x-offset . 10) (y-offset . 20)
                   (width . 1000) (height . 700)))))
      (let ((specs (slothbar--desired-bar-specs backend)))
        (should (= 3 (length specs)))
        (should (equal
                 (mapcar (lambda (spec)
                           (list (plist-get (plist-get spec :config) :id)
                                 (plist-get spec :output)
                                 (plist-get spec :x)
                                 (plist-get spec :width)
                                 (plist-get spec :layout)))
                         specs)
                 '(("a" "A" 0 100 t)
                   ("b" "A" 100 200 t)
                   ("c" "A" 950 50 t))))))))

(ert-deftest slothbar-unit-desired-gap-weight-specs ()
  "Weighted gaps affect bar geometry but do not create bar specs."
  (let* ((backend (make-slothbar-unit-output-backend
                   :kind 'test :outputs '("A")))
         (slothbar-bars
          (list
           (list
            :start (list (list :gap-px 4)
                         (list :id "a" :output "A" :weight 0.8)
                         (list :gap-weight 0.2)
                         (list :id "b" :output "A" :weight 1.0))))))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display)
                 '((x-offset . 0) (y-offset . 0)
                   (width . 1004) (height . 700)))))
      (let ((specs (slothbar--desired-bar-specs backend)))
        (should (= 2 (length specs)))
        (should (equal
                 (mapcar (lambda (spec)
                           (list (plist-get (plist-get spec :config) :id)
                                 (plist-get spec :output)
                                 (plist-get spec :x)
                                 (plist-get spec :width)
                                 (plist-get spec :layout)))
                         specs)
                 '(("a" "A" 4 400 t)
                   ("b" "A" 504 500 t))))))))

(ert-deftest slothbar-unit-desired-group-each-output ()
  "Group output :each expands per output with gaps."
  (let* ((backend (make-slothbar-unit-output-backend
                   :kind 'test :outputs '("A" "B")))
         (slothbar-bars
          (list
           (list
            :group-output :each
            :start (list (list :gap-px 10)
                         (list :id "a" :weight 1)
                         (list :id "b" :weight 1))))))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (display)
                 (pcase display
                   ("A" '((x-offset . 0) (y-offset . 0)
                          (width . 410) (height . 700)))
                   (_ '((x-offset . 0) (y-offset . 0)
                        (width . 210) (height . 700)))))))
      (let ((specs (slothbar--desired-bar-specs backend)))
        (should (= 4 (length specs)))
        (should (equal
                 (mapcar (lambda (spec)
                           (list (plist-get (plist-get spec :config) :id)
                                 (plist-get spec :output)
                                 (plist-get spec :x)
                                 (plist-get spec :width)))
                         specs)
                 '(("a" "A" 10 200) ("b" "A" 210 200)
                   ("a" "B" 10 100) ("b" "B" 110 100))))))))

(ert-deftest slothbar-unit-reconcile-group-geometry ()
  "Reconciliation creates grouped bars with output-local and root geometry."
  (let* ((backend (make-slothbar-unit-output-backend
                   :kind 'test :outputs '("A")))
         (slothbar--backend backend)
         (slothbar--bars nil)
         (slothbar--enabled nil)
         (slothbar-modules nil)
         (slothbar-bars
          (list
           (list
            :output "A"
            :start (list (list :id "a" :width 100)
                         (list :id "b" :width 200))
            :end (list (list :id "c" :width 50))))))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display)
                 '((x-offset . 10) (y-offset . 20)
                   (width . 1000) (height . 700)))))
      (slothbar--reconcile-bars)
      (should (= 3 (length slothbar--bars)))
      (should
       (equal
        (mapcar (lambda (bar)
                  (list (slothbar-id bar)
                        (slothbar-local-x-offset bar)
                        (slothbar-x-offset bar)
                        (slothbar-pixel-width bar)))
                slothbar--bars)
        '((("a" "A") 0 10 100)
          (("b" "A") 100 110 200)
          (("c" "A") 950 960 50)))))))

(ert-deftest slothbar-unit-make-bar-geometry ()
  "Bar construction honors per-bar geometry overrides and fallbacks."
  (let* ((slothbar-height 20)
         (geometry '((x-offset . 10) (y-offset . 20)
                     (width . 800) (height . 600)))
         (bar (slothbar--make-bar
               nil '(:id "main" :width 400 :height 30
                     :offset-x 5 :offset-y 60 :bottom t)
               0 geometry "HDMI-1"))
         (fallback (slothbar--make-bar
                    nil '(:id "other") 1 geometry "HDMI-2")))
    (should (equal (slothbar-id bar) '("main" "HDMI-1")))
    (should (equal (slothbar-output bar) "HDMI-1"))
    (should (= 400 (slothbar-pixel-width bar)))
    (should (= 30 (slothbar-pixel-height bar)))
    (should (= 5 (slothbar-x-offset bar)))
    (should (= 60 (slothbar-y-offset bar)))
    (should (slothbar-bottom bar))
    (should (equal (slothbar-id fallback) '("other" "HDMI-2")))
    (should (= 800 (slothbar-pixel-width fallback)))
    (should (= 20 (slothbar-pixel-height fallback)))
    (should (= 10 (slothbar-x-offset fallback)))
    (should (= 20 (slothbar-y-offset fallback)))
    (should-not (slothbar-bottom fallback))))

(ert-deftest slothbar-unit-reconcile-updates-id-bar ()
  "Reconciliation keeps an :id bar and updates its output and geometry."
  (let* ((backend (make-slothbar-unit-output-backend
                  :kind 'test :outputs '("A" "B")))
         (slothbar--backend backend)
         (slothbar--bars nil)
         (slothbar--enabled nil)
         (slothbar-modules nil)
         (slothbar-bars
          (list (list :id "main" :output "A" :modules nil :width 100))))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display)
                 '((x-offset . 0) (y-offset . 0)
                   (width . 1000) (height . 700)))))
      (slothbar--reconcile-bars)
      (should (= 1 (length slothbar--bars)))
      (let ((bar (car slothbar--bars)))
        (setq slothbar-bars
              (list (list :id "main" :output "B"
                          :modules nil :width 400)))
        (slothbar--reconcile-bars)
        (should (= 1 (length slothbar--bars)))
        (should (eq bar (car slothbar--bars)))
        (should (equal (slothbar-output bar) "B"))
        (should (= 400 (slothbar-pixel-width bar)))
        (should (equal (slothbar-id bar) '("main" "B")))))))

(ert-deftest slothbar-unit-update-bar-by-id ()
  "An :id-tagged bar is updated in place, even when its output changes."
  (let* ((slothbar-modules nil)
         (backend (make-slothbar-unit-backend :kind 'test))
         (bar (slothbar-create
               :id '("main" "A")
               :config '(:id "main" :width 100 :height 20)
               :output "A" :pixel-width 100 :pixel-height 20
               :x-offset 1 :y-offset 2 :bottom nil))
         (spec (list
                :config '(:id "main" :width 400 :height 30
                          :offset-x 5 :offset-y 6)
                :index 0 :output "B")))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display)
                 '((x-offset . 10) (y-offset . 20)
                   (width . 1000) (height . 700)))))
      (should (slothbar--update-bar backend bar spec)))
    (should (equal (slothbar-id bar) '("main" "B")))
    (should (equal (slothbar-output bar) "B"))
    (should (= 400 (slothbar-pixel-width bar)))
    (should (= 30 (slothbar-pixel-height bar)))
    (should (= 5 (slothbar-x-offset bar)))
    (should (= 6 (slothbar-y-offset bar)))
    (should (equal (slothbar--bar-key bar) '("main")))
    (should (equal (slothbar--spec-key spec) '("main")))))

(ert-deftest slothbar-unit-refresh-bottom-offset ()
  "Refresh computes the bottom offset from the bar height."
  (let* ((bar (slothbar-create
               :config '(:output :each :bottom t)
               :bottom t
               :output "A" :pixel-height 20 :pixel-width 100))
         (slothbar--bars (list bar))
         (slothbar--geometry-changed? nil))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display)
                 '((x-offset . 0) (y-offset . 100)
                   (width . 800) (height . 200))))
              ((symbol-function 'run-at-time)
               (lambda (&rest _) nil)))
      (slothbar-refresh))
    (should (= 280 (slothbar-y-offset bar)))))

(ert-deftest slothbar-unit-refresh-uses-bar-output ()
  "Refresh uses each bar's resolved output and honors :width."
  (let* ((bar-a (slothbar-create
                 :id 'a :config '(:output :each :width 300 :height 25
                                  :offset-x 10 :offset-y 5)
                 :output "A" :pixel-height 20))
         (bar-b (slothbar-create
                 :id 'b :config '(:output :each
                                  :offset-x 20 :offset-y 30)
                 :output "B" :pixel-height 20))
         (slothbar--bars (list bar-a bar-b))
         (slothbar--geometry-changed? nil)
         (seen nil))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (display)
                 (push display seen)
                 (pcase display
                   ("A" '((x-offset . 0) (y-offset . 0)
                          (width . 1000) (height . 100)))
                   ("B" '((x-offset . 1000) (y-offset . 0)
                          (width . 1000) (height . 100)))
                   (_ (error "Unexpected output %S" display)))))
              ((symbol-function 'run-at-time)
               (lambda (&rest _) nil)))
      (slothbar-refresh))
    (should (equal (nreverse seen) '("A" "B")))
    (should (= 300 (slothbar-pixel-width bar-a)))
    (should (= 25 (slothbar-pixel-height bar-a)))
    (should (= 20 (slothbar-pixel-height bar-b)))
    (should (= 1000 (slothbar-pixel-width bar-b)))
    (should (= 10 (slothbar-x-offset bar-a)))
    (should (= 5 (slothbar-y-offset bar-a)))
    (should (= 20 (slothbar-x-offset bar-b)))
    (should (= 30 (slothbar-y-offset bar-b)))))

(ert-deftest slothbar-unit-per-bar-font-px-sizes ()
  "Each bar binds its own precomputed font pixel sizes."
  (let* ((bar-a (slothbar-create :font-px-sizes [20]))
         (bar-b (slothbar-create :font-px-sizes [30]))
         (seen nil))
    (slothbar--with-bar bar-a
      (push slothbar-font-px-size seen))
    (slothbar--with-bar bar-b
      (push slothbar-font-px-size seen))
    (should (equal seen '([30] [20])))))

(ert-deftest slothbar-unit-volume-icon-click-mute ()
  "Volume clicks on the leading icon toggle mute."
  (let ((m (slothbar-volume-create)))
    (setf (slothbar-module-text-layout m)
          (list (fontsloth-layout-glyph-position-create :x 2 :width 8)))
    (should (equal (slothbar-volume--icon-region m) '(2 . 10)))
    (let (toggles)
      (cl-letf (((symbol-function 'slothbar-volume--toggle-mute)
                 (lambda (_m) (push t toggles))))
        (should-not (slothbar-module-click m 1 0 :left))
        (should-not toggles)
        (should (slothbar-module-click m 3 0 :left))
        (should (equal toggles '(t)))))))

(ert-deftest slothbar-unit-volume-mute-toggle ()
  "The amixer path sends a toggle command and refreshes the module."
  (let ((m (slothbar-volume-create))
        (volume-backend 'volume-amixer-backend)
        (calls nil)
        (refreshed nil))
    (cl-letf (((symbol-function 'volume-default-channel)
               (lambda () "Master"))
              ((symbol-function 'volume-amixer-call)
               (lambda (&rest args) (push args calls) "[0%] [off]"))
              ((symbol-function 'slothbar-module-update-status)
               (lambda (_m) nil))
              ((symbol-function 'slothbar-module--refresh-all-by-name)
               (lambda (name) (setq refreshed name))))
      (should (slothbar-volume--toggle-mute m))
      (should (cl-some (lambda (call) (member "toggle" call)) calls))
      (should (equal refreshed "volume")))))

(ert-deftest slothbar-unit-volume-channel-binding ()
  "Volume mutations bind the module channel for amixer."
  (let ((m (slothbar-volume-create :channel "Capture"))
        (volume-backend nil)
        (volume-amixer-current-channel "Master")
        (seen nil))
    (cl-letf (((symbol-function 'volume-set)
               (lambda (n) (push (list 'set n volume-amixer-current-channel)
                                 seen)))
              ((symbol-function 'volume-nudge)
               (lambda (n) (push (list 'nudge n volume-amixer-current-channel)
                                 seen)))
              ((symbol-function 'volume-default-channel)
               (lambda () "Master"))
              ((symbol-function 'slothbar-module-update-status)
               (lambda (_m) nil))
              ((symbol-function 'slothbar-module--refresh-all-by-name)
               (lambda (_name) nil)))
      (slothbar-volume--set-volume m 40)
      (slothbar-volume--nudge m 5)
      (should (equal (nreverse seen)
                     '((set 40 "Capture") (nudge 5 "Capture")))))))

(ert-deftest slothbar-unit-volume-hover-format ()
  "Volume hover state brightens only the hovered region."
  (let ((m (slothbar-volume-create))
        (status '(:percent 50 :muted nil)))
    (setf (slothbar-volume-hover-region m) 'progress)
    (should (string-match-p (regexp-quote "^B")
                            (alist-get ?p
                                       (slothbar-volume--format-fn-spec m status))))
    (setf (slothbar-volume-hover-region m) 'icon)
    (should (string-match-p (regexp-quote "^B")
                            (alist-get ?i
                                       (slothbar-volume--format-spec m status))))
    (setf (slothbar-volume-hover-region m) nil)
    (should-not (string-match-p
                 (regexp-quote "^B") (alist-get ?p (slothbar-volume--format-fn-spec m status))))))

(ert-deftest slothbar-unit-volume-hover-format-expands-icon ()
  "Hover color codes are part of the pre-layout format string."
  (let ((m (slothbar-volume-create)))
    (setf (slothbar-volume-hover-region m) 'icon)
    (cl-letf (((symbol-function 'slothbar-volume--get-status)
               (lambda (_m) '(:percent 50 :muted nil))))
      (should (string-match-p
               (regexp-quote "^B")
               (slothbar-volume-format-format m))))))

(ert-deftest slothbar-unit-backlight-hover-format ()
  "Backlight hover state brightens its progress bar."
  (let ((m (slothbar-backlight-create)))
    (cl-letf (((symbol-function 'slothbar-backlight-current-progress)
               (lambda () "bar")))
      (setf (slothbar-backlight-hover m) t)
      (should (string-match-p
               (regexp-quote "^B") (alist-get ?p (slothbar-backlight--format-fn-spec m)))))))

(ert-deftest slothbar-unit-date-hover-whole-module ()
  "Date hover covers the whole module area."
  (let ((m (slothbar-date-create)))
    (slothbar-module-hover m 1 0)
    (should (slothbar-date-hover m))
    (slothbar-module-hover m nil nil)
    (should-not (slothbar-date-hover m))))

(ert-deftest slothbar-unit-volume-progress-hit-region ()
  "The marked progress bar maps click positions to percentages."
  (let ((m (slothbar-volume-create))
        (slothbar-volume-progress-increment 50)
        (set-percent nil))
    (setf (slothbar-module-text-layout m)
          (list '(:mark-extent ?v)
                (fontsloth-layout-glyph-position-create :x 10 :width 5)
                (fontsloth-layout-glyph-position-create :x 15 :width 5)
                (fontsloth-layout-glyph-position-create :x 20 :width 5)
                (fontsloth-layout-glyph-position-create :x 25 :width 5)
                '(:end-extent)))
    (should (equal (slothbar-volume--progress-region m) '(15 . 25)))
    (should (= 0 (slothbar-volume--percent-at-x m 15)))
    (should (= 50 (slothbar-volume--percent-at-x m 20)))
    (should (= 90 (slothbar-volume--percent-at-x m 24)))
    (should-not (slothbar-volume--percent-at-x m 25))
    (cl-letf (((symbol-function 'slothbar-volume--set-volume)
               (lambda (_m percent) (setq set-percent percent) t)))
      (should (slothbar-module-click m 20 0 :left))
      (should (= set-percent 50)))))

(ert-deftest slothbar-unit-volume-scroll-action ()
  "Scrolling nudges volume by the configured step."
  (let ((m (slothbar-volume-create))
        (slothbar-volume-scroll-step 7)
        (nudges nil))
    (cl-letf (((symbol-function 'slothbar-volume--nudge)
               (lambda (_m delta) (push delta nudges) t)))
      (should (slothbar-module-action m :scroll-up 0 0))
      (should (slothbar-module-action m :scroll-down 0 0))
      (should (equal nudges '(-7 7))))))

(ert-deftest slothbar-unit-volume-status-plist ()
  "Volume status includes percentage and mute state."
  (let ((m (slothbar-volume-create))
        (volume-backend 'volume-amixer-backend))
    (cl-letf (((symbol-function 'volume-get) (lambda () 42))
              ((symbol-function 'volume-default-channel) (lambda () "Master"))
              ((symbol-function 'volume-amixer-call) (lambda (&rest _) "[42%] [off]")))
      (let ((status (slothbar-volume--get-status m)))
        (should (= 42 (plist-get status :percent)))
        (should (plist-get status :muted))
        (should (equal (alist-get ?i (slothbar-volume--format-spec m status))
                       (string (cdr (assoc -1 (slothbar-module-icon m))))))))))

(ert-deftest slothbar-unit-volume-backend-error ()
  "A volume backend failure retains the last good reading."
  (let ((module (slothbar-volume-create :name "volume")))
    (setf (slothbar-volume-last-status module) 42)
    (cl-letf (((symbol-function 'volume-get)
               (lambda ()
                 (error "Process `amixer get Capture' exited abnormally"))))
      (should (= 42 (plist-get (slothbar-volume--get-status module) :percent)))
      (should-not
       (condition-case nil
           (progn (slothbar-module-update-status module) nil)
         (error t)))
      (should (= 42 (slothbar-volume-last-status module))))))

(ert-deftest slothbar-unit-backlight-progress-hit-region ()
  "The marked backlight progress bar maps clicks to percentages."
  (let ((m (slothbar-backlight-create))
        (slothbar-backlight-progress-increment 50)
        (set-percent nil))
    (setf (slothbar-module-text-layout m)
          (list '(:mark-extent ?b)
                (fontsloth-layout-glyph-position-create :x 10 :width 5)
                (fontsloth-layout-glyph-position-create :x 15 :width 5)
                (fontsloth-layout-glyph-position-create :x 20 :width 5)
                (fontsloth-layout-glyph-position-create :x 25 :width 5)
                '(:end-extent)))
    (should (equal (slothbar-backlight--progress-region m) '(15 . 25)))
    (should (= 0 (slothbar-backlight--percent-at-x m 15)))
    (should (= 50 (slothbar-backlight--percent-at-x m 20)))
    (should (= 90 (slothbar-backlight--percent-at-x m 24)))
    (should-not (slothbar-backlight--percent-at-x m 25))
    (cl-letf (((symbol-function 'slothbar-backlight--set-percent)
               (lambda (_m percent) (setq set-percent percent) t)))
      (should (slothbar-module-click m 20 0 :left))
      (should (= set-percent 50)))))

(ert-deftest slothbar-unit-backlight-scroll-action ()
  "Scrolling nudges the backlight in the expected direction."
  (let ((m (slothbar-backlight-create))
        (nudges nil))
    (cl-letf (((symbol-function 'slothbar-backlight--nudge)
               (lambda (_m up) (push up nudges) t)))
      (should (slothbar-module-action m :scroll-up 0 0))
      (should (slothbar-module-action m :scroll-down 0 0))
      (should (equal nudges '(nil t))))))

(ert-deftest slothbar-unit-explicit-empty-bar-modules ()
  "A bar can explicitly opt out of the global module list."
  (let ((slothbar-modules (list (slothbar-module-create :name "global"))))
    (let ((bar (slothbar-create :config '(:modules nil))))
      (slothbar--construct-modules bar)
      (should-not (slothbar-module-list bar)))
    (let ((bar (slothbar-create :config '(:id "inherits"))))
      (slothbar--construct-modules bar)
      (should (= 1 (length (slothbar-module-list bar)))))))

(cl-defstruct (slothbar-unit-present-backend
               (:include slothbar-unit-backend))
  "A test backend that records presentations."
  presents)

(cl-defmethod slothbar-backend-present
  ((backend slothbar-unit-present-backend) bar _layout damage)
  "Record BAR and DAMAGE for BACKEND."
  (push (list bar damage)
        (slothbar-unit-present-backend-presents backend)))

(ert-deftest slothbar-unit-multi-bar-damage ()
  "A damaged bar is presented independently of the other bars."
  (let* ((backend (make-slothbar-unit-present-backend :kind 'test))
         (bar-a (slothbar-create :display-backend backend
                                 :pixel-width 100 :pixel-height 20))
         (bar-b (slothbar-create :display-backend backend
                                 :pixel-width 100 :pixel-height 20))
         (module-a (slothbar-module-create :name "a" :format "" :width 10))
         (module-b (slothbar-module-create :name "b" :format "" :width 10))
         (slothbar--bars (list bar-a bar-b))
         (slothbar--bar bar-a)
         (slothbar--enabled t)
         (slothbar--geometry-changed? nil)
         (slothbar-modules nil))
    (setf (slothbar-module-list bar-a) (list module-a)
          (slothbar-module-list bar-b) (list module-b))
    (slothbar-refresh-modules)
    (should (= 2 (length (slothbar-unit-present-backend-presents backend))))
    (setf (slothbar-unit-present-backend-presents backend) nil
          (slothbar-module-needs-refresh? module-a) t)
    (slothbar-refresh-modules)
    (let ((presents (slothbar-unit-present-backend-presents backend)))
      (should (= 1 (length presents)))
      (should (eq (caar presents) bar-a))
      (should (cadar presents))
      (should-not (assq bar-b presents)))))

(ert-deftest slothbar-unit-click-dispatch ()
  "Clicks are routed to the module under the pointer."
  (let* ((left (slothbar-unit-clickable-create :name "left" :width 10))
         (right (slothbar-unit-clickable-create :name "right" :width 10))
         (slothbar--last-layout
          (list (list (list 0 0) left)
                (list (list 20 0) right)))
         (slothbar-height 30))
    (should (slothbar--click 5 10 :left))
    (should (equal (slothbar-unit-clickable-clicks left)
                   '((5 10 :left))))
    (should (null (slothbar-unit-clickable-clicks right)))
    (should (slothbar--click 25 3 :right))
    (should (equal (slothbar-unit-clickable-clicks right)
                   '((5 3 :right))))
    (should-not (slothbar--click 100 3 :left))))

(cl-defstruct (slothbar-unit-output-backend
               (:include slothbar-unit-backend))
  "A test backend with named outputs."
  outputs)

(cl-defmethod slothbar-backend-output-names
  ((backend slothbar-unit-output-backend))
  "Return the fake output names for BACKEND."
  (slothbar-unit-output-backend-outputs backend))

(cl-defstruct (slothbar-unit-singleton
               (:include slothbar-module))
  "A module that may only appear once across all bars.")

(cl-defmethod slothbar-module-singleton-id
  ((_m slothbar-unit-singleton))
  "A test singleton identifier."
  'unit-singleton)

(ert-deftest slothbar-unit-exit-cancels-orphan-module-timers ()
  "Exit reaches modules not currently reachable through a bar."
  (let* ((module (slothbar-module-create :name "orphan"))
         (slothbar--bars nil)
         (slothbar--bar nil)
         (slothbar--modules (list module))
         (exited nil))
    (cl-letf (((symbol-function 'slothbar-module-exit)
               (lambda (m)
                 (when (eq m module) (setq exited t))))
              ((symbol-function 'slothbar-focus--reset) #'ignore)
              ((symbol-function 'slothbar-sysinfo--reset) #'ignore))
      (slothbar-exit))
    (should exited)))

(ert-deftest slothbar-unit-module-refresh-timer-idempotent ()
  "Starting the module refresh timer cancels any existing timer first."
  (let ((slothbar--module-refresh-timer 'existing-timer)
        (cancelled nil)
        (scheduled nil))
    (cl-letf (((symbol-function 'cancel-timer)
               (lambda (timer) (setq cancelled timer)))
              ((symbol-function 'run-at-time)
               (lambda (&rest _) (setq scheduled 'new-timer) 'new-timer)))
      (slothbar--start-module-refresh-timer))
    (should (eq cancelled 'existing-timer))
    (should (eq scheduled 'new-timer))
    (should (eq slothbar--module-refresh-timer 'new-timer))))

(ert-deftest slothbar-unit-watch-slothbar-modules-fallback ()
  "The modules watcher reloads only bars inheriting slothbar-modules."
  (let ((inherited (slothbar-create :config '(:width 100)))
        (explicit (slothbar-create :config '(:modules nil)))
        (slothbar--bars nil)
        (slothbar-modules nil)
        (seen nil))
    (setq slothbar--bars (list inherited explicit))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_delay _repeat function) (funcall function)))
              ((symbol-function 'slothbar--reload-bar-modules)
               (lambda (bar) (push bar seen))))
      (slothbar--watch-slothbar-modules nil '(new-modules) 'set nil))
    (should (equal seen (list inherited)))))

(cl-defstruct (slothbar-unit-lifecycle
               (:include slothbar-module)
               (:constructor slothbar-unit-lifecycle-create))
  "A module that records its init and exit events."
  events)

(cl-defmethod slothbar-module-init ((m slothbar-unit-lifecycle))
  "Record initialization of M."
  (push 'init (slothbar-unit-lifecycle-events m))
  (setf (slothbar-module-initialized m) t))

(cl-defmethod slothbar-module-exit ((m slothbar-unit-lifecycle))
  "Record exit of M."
  (push 'exit (slothbar-unit-lifecycle-events m))
  (setf (slothbar-module-initialized m) nil))

(ert-deftest slothbar-unit-reconcile-invalid-layout-warns ()
  "Invalid bar layouts warn and leave existing bars intact."
  (let* ((backend (make-slothbar-unit-output-backend
                   :kind 'test :outputs '("A")))
         (slothbar--backend backend)
         (slothbar--bars nil)
         (slothbar--enabled nil)
         (slothbar-modules nil)
         (warnings nil)
         (slothbar-bars
          (list (list :id "keep" :output "A" :width 100))))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display)
                 '((x-offset . 0) (y-offset . 0)
                   (width . 500) (height . 500))))
              ((symbol-function 'display-warning)
               (lambda (_type message &rest _)
                 (push message warnings)))
              ((symbol-function 'run-at-time)
               (lambda (&rest _) nil)))
      (slothbar--reconcile-bars)
      (should (= 1 (length slothbar--bars)))
      (let ((bar (car slothbar--bars)))
        (setq slothbar-bars
              (list
               (list
                :start (list (list :id "a" :output "A" :width 300))
                :end (list (list :id "b" :output "A" :width 300)))))
        (slothbar--reconcile-bars)
        (should (= 1 (length slothbar--bars)))
        (should (eq bar (car slothbar--bars)))
        (should (= 1 (length warnings)))
        (should (string-match-p
                 "Invalid slothbar-bars layout" (car warnings)))))))

(ert-deftest slothbar-unit-reconcile-replaces-bar-modules ()
  "Changing a running bar's :modules replaces those modules in place."
  (let* ((slothbar-modules nil)
         (backend (make-slothbar-unit-output-backend
                   :kind 'test :outputs '("A")))
         (old-module (slothbar-unit-lifecycle-create :name "old"))
         (new-module (slothbar-unit-lifecycle-create :name "new"))
         (bar (slothbar-create
               :id '("main" "A")
               :config '(:id "main" :output "A" :modules nil
                         :width 100 :height 20
                         :offset-x 0 :offset-y 0)
               :output "A" :pixel-width 100 :pixel-height 20
               :x-offset 0 :y-offset 0))
         (slothbar--backend backend)
         (slothbar--bars (list bar))
         (slothbar--enabled nil)
         (slothbar-bars
          (list (list :id "main" :output "A"
                      :modules (list new-module)
                      :width 100 :height 20
                      :offset-x 0 :offset-y 0))))
    (setf (slothbar-module-list bar) (list old-module))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display)
                 '((x-offset . 0) (y-offset . 0)
                   (width . 1000) (height . 700)))))
      (slothbar--reconcile-bars))
    (should (eq bar (car slothbar--bars)))
    (should (equal (slothbar-module-list bar) (list new-module)))
    (should (equal (slothbar-unit-lifecycle-events old-module) '(exit)))
    (should (equal (slothbar-unit-lifecycle-events new-module) '(init)))))

(ert-deftest slothbar-unit-watch-slothbar-bars ()
  "Changing slothbar-bars while running schedules reconciliation."
  (let ((slothbar-bars '((:id old)))
        (slothbar--enabled t)
        (called nil))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_delay _repeat function) (funcall function)))
              ((symbol-function 'slothbar--reconcile-bars)
               (lambda () (setq called t))))
      (slothbar--watch-slothbar-bars nil '((:id new)) 'set nil))
    (should called)))

(cl-defstruct (slothbar-unit-failing-init (:include slothbar-module))
  "A module whose initialization fails.")

(cl-defmethod slothbar-module-init ((_m slothbar-unit-failing-init))
  "Simulate a module that cannot start, e.g. missing /sys."
  (error "missing /sys"))

(cl-defstruct (slothbar-unit-failing-refresh (:include slothbar-module))
  "A module whose refresh fails.")

(cl-defmethod slothbar-module-refresh ((_m slothbar-unit-failing-refresh))
  "Simulate a module refresh failure."
  (error "refresh failed"))

(ert-deftest slothbar-unit-module-init-failure-contained ()
  "A failing module is disabled without aborting bar startup."
  (let* ((bad (make-slothbar-unit-failing-init :name "bad"))
         (good (slothbar-module-create :name "good"))
         (bar (slothbar-create :module-list (list bad good))))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (&rest _) nil)))
      (slothbar--init-modules bar)
      (should (equal (slothbar-module-list bar) (list good)))
      (should-not (slothbar-module-initialized bad)))))

(ert-deftest slothbar-unit-module-refresh-failure-contained ()
  "A failing refresh removes the module instead of signaling."
  (let* ((bad (make-slothbar-unit-failing-refresh :name "bad"))
         (bar (slothbar-create :module-list (list bad)))
         (slothbar--modules (list bad)))
    (setf (slothbar-module-bar bad) bar)
    (cl-letf (((symbol-function 'display-warning)
               (lambda (&rest _) nil)))
      (should-not (slothbar--module-refresh-safe bad))
      (should (null (slothbar-module-list bar))))))

(ert-deftest slothbar-unit-startup-failure-recovery ()
  "A fatal startup error cleans up and clears `slothbar-mode'."
  (let ((slothbar-mode t)
        (exited nil)
        (cleaned nil))
    (cl-letf (((symbol-function 'slothbar--start)
               (lambda () (error "missing /sys")))
              ((symbol-function 'slothbar-exit)
               (lambda () (setq exited t)))
              ((symbol-function 'slothbar--cleanup-mode-hooks)
               (lambda () (setq cleaned t)))
              ((symbol-function 'display-warning)
               (lambda (&rest _) nil)))
      (slothbar--start-safe)
      (should exited)
      (should cleaned)
      (should-not slothbar-mode))))

(ert-deftest slothbar-unit-singleton-bar-modules ()
  "Singleton modules are only constructed on the first bar that claims them."
  (let* ((bar-a (slothbar-create :config '(:modules nil)))
         (bar-b (slothbar-create :config '(:modules nil)))
         (one (make-slothbar-unit-singleton :name "one"))
         (two (make-slothbar-unit-singleton :name "two")))
    (setf (slothbar-module-list bar-a) (list one)
          (slothbar-config bar-b) (list :modules (list two)))
    (let ((slothbar--bars (list bar-a bar-b)))
      (slothbar--construct-modules bar-b)
      (should-not (slothbar-module-list bar-b)))
    (let ((bar-c (slothbar-create
                  :config (list :modules (list one two))))
          (slothbar--bars nil))
      (slothbar--construct-modules bar-c)
      (should (equal (slothbar-module-list bar-c) (list one))))))

(ert-deftest slothbar-unit-default-bar-config ()
  "An explicit bar list replaces the legacy default bar."
  (let ((slothbar-bars nil)
        (slothbar-modules nil))
    (should-not (slothbar--bar-configs)))
  (let ((slothbar-bars nil)
        (slothbar-modules '(slothbar-date-create)))
    (should (equal (slothbar--bar-configs) '(nil))))
  (let ((slothbar-bars '((:id one)))
        (slothbar-modules '(slothbar-date-create)))
    (should (equal (slothbar--bar-configs) '((:id one))))))

(ert-deftest slothbar-unit-bar-output-specs ()
  "Bar definitions expand per output, named output, or default output."
  (let ((backend (make-slothbar-unit-output-backend
                  :kind 'test :outputs '("A" "B")))
        (slothbar-bars
         (list (list :id 'each :output :each)
               (list :id 'listed :output '("B" "C"))
               (list :id 'named :output "A")
               (list :id 'default))))
    (should
     (equal
      (mapcar (lambda (spec)
                (list (plist-get (plist-get spec :config) :id)
                      (plist-get spec :output)))
              (slothbar--desired-bar-specs backend))
      '((each "A") (each "B")
        (listed "B")
        (named "A")
        (default nil))))))

(ert-deftest slothbar-unit-content-damage ()
  "Content damage covers old and new module rectangles."
  (let* ((module (slothbar-module-create :name "damage" :width 10))
         (old-layout (list (list (list 0 0) module)))
         (new-layout (list (list (list 5 0) module))))
    (should (equal (slothbar--content-damage
                    old-layout (list (cons module 10))
                    new-layout (list module))
                   '((0 15))))
    (should (equal (slothbar--merge-damage
                    '((0 10) (5 15) (20 30)))
                   '((0 15) (20 30))))))

(ert-deftest slothbar-unit-shifted-module-damage ()
  "A width change damages modules shifted by right alignment."
  (let* ((backend (make-slothbar-unit-backend :kind 'test))
         (module-a (slothbar-module-create :name "a" :width 10))
         (module-b (slothbar-module-create :name "b" :width 10))
         (bar (slothbar-create :display-backend backend
                               :pixel-width 100 :pixel-height 20
                               :module-list (list :right module-a module-b)))
         (slothbar--bars (list bar))
         (slothbar--bar bar)
         (slothbar--enabled t)
         (slothbar-modules (list :right module-a module-b))
         (presents nil))
    (setf (slothbar-placements bar)
          (slothbar-layout-coordinate
           (slothbar-layout (list :right module-a module-b)) 0 0 100))
    (setf (slothbar-module-needs-refresh? module-b) t)
    (cl-letf (((symbol-function 'slothbar-module-refresh)
               (lambda (module)
                 (when (eq module module-b)
                   (setf (slothbar-module-width module-b) 20))
                 nil))
              ((symbol-function 'slothbar-backend-present)
               (lambda (_backend _bar _layout damage)
                 (setq presents damage))))
      (slothbar-refresh-modules nil bar))
    (should (equal presents '((70 100))))))

(ert-deftest slothbar-unit-bar-local-refresh ()
  "Refreshing with a bar refreshes only that bar."
  (let* ((backend (make-slothbar-unit-backend :kind 'test))
         (module-a (slothbar-module-create :name "a" :width 10))
         (module-b (slothbar-module-create :name "b" :width 10))
         (bar-a (slothbar-create :id "a" :display-backend backend
                                 :module-list (list module-a)
                                 :pixel-width 100 :pixel-height 20))
         (bar-b (slothbar-create :id "b" :display-backend backend
                                 :module-list (list module-b)
                                 :pixel-width 100 :pixel-height 20))
         (slothbar--bars (list bar-a bar-b))
         (slothbar--bar bar-a)
         (presented nil))
    (setf (slothbar-module-needs-refresh? module-a) t
          (slothbar-module-needs-refresh? module-b) t)
    (cl-letf (((symbol-function 'slothbar-backend-present)
               (lambda (_backend bar &rest _)
                 (push (slothbar-id bar) presented)))
              ((symbol-function 'slothbar-module-refresh)
               (lambda (_module) nil)))
      (slothbar-refresh-modules nil bar-a))
    (should (equal presented '("a")))))

(ert-deftest slothbar-unit-theme-change-updates-every-bar ()
  "Theme changes update module colors in every bar."
  (let* ((backend (make-slothbar-unit-backend :kind 'test))
         (m-a (slothbar-module-create :name "a"))
         (m-b (slothbar-module-create :name "b"))
         (bar-a (slothbar-create :display-backend backend
                                 :module-list (list m-a)))
         (bar-b (slothbar-create :display-backend backend
                                 :module-list (list m-b)))
         (slothbar--bars (list bar-a bar-b))
         (slothbar--enabled t)
         (refreshed nil))
    (cl-letf (((symbol-function 'slothbar--background-color)
               (lambda () 'background))
              ((symbol-function 'slothbar--foreground-color)
               (lambda () 'foreground))
              ((symbol-function 'run-with-idle-timer)
               (lambda (_seconds _repeat function) (funcall function)))
              ((symbol-function 'slothbar--refresh)
               (lambda (&optional _) (setq refreshed t)))
              ((symbol-function 'slothbar-refresh-modules)
               (lambda (&optional _) nil)))
      (slothbar--on-theme-change nil))
    (dolist (module (list m-a m-b))
      (should (eq (slothbar-module-rgb-background-color
                   (slothbar-module-colors module))
                  'background))
      (should (eq (slothbar-module-rgb-foreground-color
                   (slothbar-module-colors module))
                  'foreground))
      (should (slothbar-module-needs-refresh? module)))
    (should refreshed)))

(ert-deftest slothbar-unit-multi-bar-pointer-routing ()
  "Pointer motion and clicks are routed to the bar that received them."
  (let* ((backend (make-slothbar-unit-backend :kind 'test))
         (other-backend (make-slothbar-unit-backend :kind 'other))
         (bar-a (slothbar-create :id "a" :display-backend backend
                                 :pixel-width 100 :pixel-height 30))
         (bar-b (slothbar-create :id "b" :display-backend backend
                                 :pixel-width 100 :pixel-height 30))
         (module-a (slothbar-unit-clickable-create :name "a" :width 10))
         (module-b (slothbar-unit-clickable-create :name "b" :width 10))
         (slothbar--bars (list bar-a bar-b))
         (slothbar--bar bar-a)
         (slothbar--enabled t))
    (setf (slothbar-placements bar-a)
          (list (list (list 10 0) module-a))
          (slothbar-placements bar-b)
          (list (list (list 0 0) module-b)))
    ;; Motion is dispatched to the receiving bar and uses bar-local coordinates.
    (should (slothbar--on-pointer-motion backend bar-b 4 5))
    (should (eq (slothbar-hovered-module bar-b) module-b))
    (should-not (slothbar-hovered-module bar-a))
    (should (equal (slothbar-unit-clickable-hovers module-b) '((4 5))))
    (should (slothbar--on-pointer-motion backend bar-a 12 5))
    (should (eq (slothbar-hovered-module bar-a) module-a))
    (should (eq (slothbar-hovered-module bar-b) module-b))
    (should (equal (slothbar-unit-clickable-hovers module-a) '((2 5))))
    ;; Leaving one bar clears only that bar's hover state.
    (slothbar--on-pointer-motion backend bar-b nil nil)
    (should-not (slothbar-hovered-module bar-b))
    (should (eq (slothbar-hovered-module bar-a) module-a))
    (should (equal (slothbar-unit-clickable-hovers module-b)
                   '((nil nil) (4 5))))
    ;; Clicks are dispatched to the correct bar and module.
    (should (slothbar--on-pointer-button backend bar-a 12 5 :left))
    (should (equal (slothbar-unit-clickable-clicks module-a)
                   '((2 5 :left))))
    (should-not (slothbar-unit-clickable-clicks module-b))
    (should (slothbar--on-pointer-button backend bar-b 4 5 :right))
    (should (equal (slothbar-unit-clickable-clicks module-b)
                   '((4 5 :right))))
    ;; Events from a different backend are ignored.
    (should-not (slothbar--on-pointer-button
                 other-backend bar-a 12 5 :left))))

(ert-deftest slothbar-unit-module-gating ()
  "Unsupported modules are dropped during module construction."
  (let ((slothbar--backend (make-slothbar-unit-backend :kind 'test))
        (slothbar-modules
         (list (slothbar-module-create :name "plain")
               (slothbar-unit-unsupported-create :name "x-only"))))
    (slothbar--construct-modules)
    (should (equal (mapcar #'slothbar-module-name slothbar--modules)
                   '("plain")))))

(require 'slothbar-workspaces)

(ert-deftest slothbar-unit-ext-workspace-status ()
  "Ext-workspace state flags map to the documented status lists."
  (should (equal (slothbar-workspaces--ext-workspace-status nil nil)
                 '(:inactive)))
  (should (equal (slothbar-workspaces--ext-workspace-status t nil)
                 '(:current)))
  (should (equal (slothbar-workspaces--ext-workspace-status nil t)
                 '(:urgent)))
  (should (equal (slothbar-workspaces--ext-workspace-status t t)
                 '(:current :urgent))))

(ert-deftest slothbar-unit-ext-workspace-coordinate-order ()
  "Ext-workspace coordinates sort lexicographically."
  (should (slothbar-workspaces--ext-workspace-coordinate-lessp
           '(1) '(2)))
  (should (slothbar-workspaces--ext-workspace-coordinate-lessp
           '(1) '(1 0)))
  (should-not (slothbar-workspaces--ext-workspace-coordinate-lessp
               '(1 0) '(1)))
  (should-not (slothbar-workspaces--ext-workspace-coordinate-lessp
               '(1) '(1)))
  (cl-letf (((symbol-function 'slothbar-workspaces--workspace-coordinates)
             (lambda (workspace) (plist-get workspace :coordinates))))
    (should
     (equal (mapcar (lambda (workspace)
                      (plist-get workspace :name))
                    (slothbar-workspaces--ext-workspace-sort
                     (list '(:name "unset" :coordinates nil)
                           '(:name "second" :coordinates (2))
                           '(:name "first" :coordinates (1))
                           '(:name "first-b" :coordinates (1 0)))))
            '("first" "first-b" "second" "unset")))))

(ert-deftest slothbar-unit-color-parse-embedded-codes ()
  "Color codes parse correctly after literal text."
  (should (equal (slothbar-color-parse-string "a^1b")
                 '("a" (:bg :reset) (:fg 1) (:reverse nil) "b")))
  (should (equal (slothbar-color-parse-string "a^f1b")
                 '("a" (:font 1) "b")))
  (should (equal (slothbar-color-parse-string "a^1b^0c")
                 '("a" (:bg :reset) (:fg 1) (:reverse nil)
                   "b" (:bg :reset) (:fg 0) (:reverse nil) "c"))))

(ert-deftest slothbar-unit-color-parse-balanced-forms ()
  "Parenthesized color forms may contain nested data."
  (should (equal (slothbar-color-parse-string
                  "^(:progress %p 10 (20 50 80))")
                 '((:progress %p 10 (20 50 80)))))
  (should (equal (slothbar-color-parse-string
                  "^(:zone %p -40 -64 -70 t)")
                 '((:zone %p -40 -64 -70 t))))
  (should (equal (slothbar-color-parse-string
                  "a^(:label \"a)\")b")
                 '("a" (:label "a)") "b")))
  (should (equal (slothbar-color-parse-string
                  "^(:outer (1 (2 3)))")
                 '((:outer (1 (2 3)))))))

(ert-deftest slothbar-unit-color-parse-extent-markers ()
  "Extent markers survive parsing as layout-only forms."
  (should (equal (slothbar-color-parse-string "^M0a^M;b")
                 '((:mark-extent ?0) "a" (:end-extent) "b")))
  (should (equal (slothbar-color-parse-string "^MZ")
                 '((:mark-extent ?Z))))
  (should (equal (slothbar-color-parse-string "^M;")
                 '((:end-extent))))
  (should (equal (slothbar-color-parse-string "^M abc")
                 '("^M abc")))
  (should (equal (slothbar-color-parse-string "")
                 '(""))))

(ert-deftest slothbar-unit-text-draw-ops-ignores-extent-markers ()
  "Extent markers do not create draw operations."
  (let* ((a (slothbar-unit--glyph ?a 0))
         (ops (slothbar-text-draw-ops
               (list '(:mark-extent ?0) a '(:end-extent)))))
    (should (= (length ops) 1))
    (should (equal (mapcar #'fontsloth-layout-glyph-position-parent
                           (slothbar-draw-op-glyph-positions (car ops)))
                   '(?a)))))

(ert-deftest slothbar-unit-tray-sni-attention-overlay-layout ()
  "NeedsAttention uses the attention icon and renders overlays."
  (require 'slothbar-tray-sni)
  (require 'slothbar-tray)
  (let* ((normal (list 8 8 (make-string (* 8 8 4) 1)))
         (attention (list 8 8 (make-string (* 8 8 4) 2)))
         (overlay (list 4 4 (make-string (* 4 4 4) 3)))
         (item (slothbar-tray-sni--item-create
                :status "NeedsAttention"
                :image normal :attention-image attention
                :overlay-image overlay))
         (module (slothbar-tray-create))
         (slothbar-tray-sni--items (list item)))
    (slothbar-tray-sni--layout module)
    (let ((images (slothbar-module-images module)))
      (should (= 2 (length images)))
      (should (= 2 (aref (nth 4 (car images)) 0)))
      (should (= 3 (aref (nth 4 (cadr images)) 0))))))

(ert-deftest slothbar-unit-icon-preferred-subdirs ()
  "Preferred themes are returned in configured order and missing ones skipped."
  (let* ((root (make-temp-file "slothbar-preferred-" t))
         (alpha (expand-file-name "alpha" root))
         (beta (expand-file-name "beta" root)))
    (unwind-protect
        (progn
          (make-directory alpha)
          (make-directory beta)
          (should
           (equal
            (mapcar #'file-name-base
                    (slothbar-icon--preferred-subdirs
                     (list root) '("beta" "missing" "alpha")))
            '("beta" "alpha"))))
      (delete-directory root t))))

(ert-deftest slothbar-unit-icon-preferred-background ()
  "Preferred themes are selected from the frame background mode."
  (let* ((root (make-temp-file "slothbar-background-" t))
         (dark (expand-file-name "dark-theme" root))
         (light (expand-file-name "light-theme" root))
         (slothbar-icon-preferred-themes
          '((dark "dark-theme") (light "light-theme"))))
    (unwind-protect
        (progn
          (make-directory dark)
          (make-directory light)
          (cl-letf (((symbol-function 'frame-parameter)
                     (lambda (&rest _) 'light)))
            (should
             (equal (mapcar #'file-name-base
                            (slothbar-icon--preferred-subdirs (list root)))
                    '("light-theme")))))
      (delete-directory root t))))

(ert-deftest slothbar-unit-icon-background-cache ()
  "Changing background mode does not reuse the previous directory cache."
  (let* ((root (make-temp-file "slothbar-bg-cache-" t))
         (dark (expand-file-name "dark-theme" root))
         (light (expand-file-name "light-theme" root))
         (slothbar-icon-preferred-themes
          '((dark "dark-theme") (light "light-theme"))))
    (unwind-protect
        (progn
          (make-directory dark)
          (make-directory light)
          (slothbar-icon-clear-cache)
          (cl-letf (((symbol-function 'slothbar-icon-roots)
                     (lambda () (list root)))
                    ((symbol-function 'frame-parameter)
                     (lambda (&rest _) 'dark)))
            (should (member dark (slothbar-icon-dirs nil))))
          (cl-letf (((symbol-function 'slothbar-icon-roots)
                     (lambda () (list root)))
                    ((symbol-function 'frame-parameter)
                     (lambda (&rest _) 'light)))
            (should (member light (slothbar-icon-dirs nil)))))
      (slothbar-icon-clear-cache)
      (delete-directory root t))))

(ert-deftest slothbar-unit-icon-preferred-cache-invalidation ()
  "Changing preferred themes clears the icon caches."
  (let ((slothbar-icon-preferred-themes '((dark "old-theme")))
        (cleared nil))
    (cl-letf (((symbol-function 'slothbar-icon-clear-cache)
               (lambda () (setq cleared t)))
              ((symbol-function 'run-at-time)
               (lambda (_delay _repeat function) (funcall function))))
      (slothbar-icon--watch-preferred-themes
       nil '((dark "new-theme")) 'set nil)
      (should cleared))))

(ert-deftest slothbar-unit-icon-theme-inheritance-chain ()
  "Transitive Inherits entries resolve and stop on cycles."
  (let* ((root (make-temp-file "slothbar-inherit-" t))
         (child (expand-file-name "child" root))
         (parent (expand-file-name "parent" root))
         (grand (expand-file-name "grand" root)))
    (unwind-protect
        (progn
          (make-directory child)
          (make-directory parent)
          (make-directory grand)
          (with-temp-file (expand-file-name "index.theme" child)
            (insert "[Icon Theme]\nInherits=parent\n"))
          (with-temp-file (expand-file-name "index.theme" parent)
            (insert "[Icon Theme]\nInherits=grand,child\n"))
          (should
           (equal (slothbar-icon--theme-inherited-dirs child (list root))
                  (list parent grand))))
      (delete-directory root t))))

(ert-deftest slothbar-unit-icon-height-selection ()
  "The resolver chooses the nearest available fixed-size icon."
  (let* ((root (make-temp-file "slothbar-height-" t))
         (small (expand-file-name "24x24/apps" root))
         (large (expand-file-name "48x48/apps" root))
         (small-icon (expand-file-name "height-icon.png" small))
         (large-icon (expand-file-name "height-icon.png" large)))
    (unwind-protect
        (progn
          (make-directory small t)
          (make-directory large t)
          (write-region "" nil small-icon)
          (write-region "" nil large-icon)
          (slothbar-test-write-icon-theme-cache root)
          (should (equal small-icon
                         (slothbar-icon-find "height-icon" (list root) 20)))
          (should (equal large-icon
                         (slothbar-icon-find "height-icon" (list root) 40))))
      (delete-directory root t))))

(ert-deftest slothbar-unit-icon-direct-theme-file ()
  "Icons directly in an explicit theme path are found."
  (let* ((root (make-temp-file "slothbar-direct-icon-" t))
         (icon (expand-file-name "steam.png" root)))
    (unwind-protect
        (progn
          (write-region "" nil icon)
          (should (equal icon
                         (slothbar-icon-find "steam" (list root)))))
      (delete-directory root t))))

(ert-deftest slothbar-unit-icon-no-cache-fallback ()
  "A theme without icon-theme.cache is scanned directly."
  (let* ((root (make-temp-file "slothbar-no-cache-" t))
         (dir (expand-file-name "48x48/apps" root))
         (icon (expand-file-name "no-cache-icon.png" dir)))
    (unwind-protect
        (progn
          (make-directory dir t)
          (write-region "" nil icon)
          (should (equal icon
                         (slothbar-icon-find "no-cache-icon" (list root)))))
      (delete-directory root t))))

(ert-deftest slothbar-unit-icon-scalable-svg ()
  "Scalable SVG directories are valid fallback matches."
  (let* ((root (make-temp-file "slothbar-scalable-" t))
         (dir (expand-file-name "scalable/apps" root))
         (icon (expand-file-name "scalable-icon.svg" dir)))
    (unwind-protect
        (progn
          (make-directory dir t)
          (write-region "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"8\" height=\"8\"/>" nil icon)
          (slothbar-test-write-icon-theme-cache root)
          (should (equal icon
                         (slothbar-icon-find "scalable-icon" (list root) 24))))
      (delete-directory root t))))

(ert-deftest slothbar-unit-sni-takeover ()
  "A secondary host promotes itself and retains items."
  (let ((slothbar-tray-sni--secondary-host t)
        (slothbar-tray-sni--service-owned nil)
        (slothbar-tray-sni--watcher-signal-objects '(watch-signal))
        (slothbar-tray-sni--host-service-owned t)
        (slothbar-tray-sni--items '(retained-item))
        (installed nil)
        (unregistered nil))
    (cl-letf (((symbol-function 'dbus-register-service)
               (lambda (&rest _) :primary-owner))
              ((symbol-function 'dbus-unregister-object)
               (lambda (object) (push object unregistered)))
              ((symbol-function 'dbus-unregister-service)
               (lambda (&rest _) nil))
              ((symbol-function 'slothbar-tray-sni--install-primary-watcher)
               (lambda () (setq installed t))))
      (slothbar-tray-sni--take-over-watcher))
    (should installed)
    (should-not slothbar-tray-sni--secondary-host)
    (should-not slothbar-tray-sni--host-service-owned)
    (should (equal unregistered '(watch-signal)))
    (should (equal slothbar-tray-sni--items '(retained-item)))))

(ert-deftest slothbar-unit-sni-restore-legacy-service ()
  "Legacy string service entries restore at the default item path."
  (let ((slothbar-tray-sni--known-services '(":1.99"))
        (restored nil))
    (cl-letf (((symbol-function 'dbus-get-name-owner)
               (lambda (&rest _) ":1.99"))
              ((symbol-function 'slothbar-tray-sni--add-item)
               (lambda (service path) (setq restored (cons service path)))))
      (slothbar-tray-sni--restore-known-items))
    (should (equal restored '(":1.99" . "/StatusNotifierItem")))))

(ert-deftest slothbar-unit-sni-watcher-entry ()
  "Watcher entries accept service/path and service:path forms."
  (should (equal (slothbar-tray-sni--parse-watcher-entry
                  ":1.23/org/ayatana/NotificationItem/steam")
                 '(":1.23" . "/org/ayatana/NotificationItem/steam")))
  (should (equal (slothbar-tray-sni--parse-watcher-entry
                  ":1.23:/org/ayatana/NotificationItem/steam")
                 '(":1.23" . "/org/ayatana/NotificationItem/steam")))
  (should (equal (slothbar-tray-sni--parse-watcher-entry
                  "org.kde.StatusNotifierItem-1")
                 '("org.kde.StatusNotifierItem-1"
                   . "/StatusNotifierItem")))
  (should (equal (slothbar-tray-sni--parse-watcher-entry
                  "org.example.Item/given/path")
                 '("org.example.Item" . "/given/path"))))

(ert-deftest slothbar-unit-tray-sni-icon-name-lookup ()
  "IconName resolves a PNG under a supplied theme path."
  (require 'slothbar-tray-sni)
  (let ((dir (make-temp-file "slothbar-icons-" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "hicolor/48x48/apps" dir) t)
          (let ((path (expand-file-name "hicolor/48x48/apps/test-icon.png" dir)))
            (write-region "" nil path)
            (slothbar-test-write-icon-theme-cache dir)
            (should (equal path
                           (slothbar-tray-sni--find-icon
                            "test-icon" (list dir))))))
      (delete-directory dir t))))

(ert-deftest slothbar-unit-tray-sni-image-decode ()
  "ARGB32 icon data converts and scales to RGBA."
  (require 'slothbar-tray-sni)
  (let ((image (slothbar-tray-sni--scale-image
                1 1 (unibyte-string #x80 #xff #x00 #x00) 2)))
    (should (= 2 (nth 0 image)))
    (should (= 2 (nth 1 image)))
    (should (equal (list (aref (nth 2 image) 0)
                         (aref (nth 2 image) 1)
                         (aref (nth 2 image) 2)
                         (aref (nth 2 image) 3))
                   '(255 0 0 128)))))

(ert-deftest slothbar-unit-workspaces-source-subscription ()
  "Each workspace source is set up and torn down once."
  (let ((slothbar-workspaces--source-subscribers (make-hash-table :test 'eq))
        (setups 0)
        (teardowns 0))
    (cl-letf (((symbol-function 'slothbar-workspaces--setup-source)
               (lambda (_source) (cl-incf setups)))
              ((symbol-function 'slothbar-workspaces--teardown-source)
               (lambda (_source) (cl-incf teardowns))))
      (slothbar-workspaces--subscribe-source 'ewmh)
      (slothbar-workspaces--subscribe-source 'ewmh)
      (should (= setups 1))
      (should (= 2 (gethash 'ewmh slothbar-workspaces--source-subscribers)))
      (slothbar-workspaces--unsubscribe-source 'ewmh)
      (should (= teardowns 0))
      (slothbar-workspaces--unsubscribe-source 'ewmh)
      (should (= teardowns 1))
      (should (= 0 (gethash 'ewmh slothbar-workspaces--source-subscribers))))))

(ert-deftest slothbar-unit-workspaces-scroll-actions ()
  "Workspace scroll actions move through the visible workspace list."
  (let* ((m (slothbar-workspaces-create))
         (cache (make-hash-table :test 'equal))
         (activated nil))
    (setf (slothbar-module-cache m) cache)
    (map-put! cache 'ws-list
              '(("1" (:current))
                ("2" (:inactive))
                ("3" (:inactive))))
    (cl-letf (((symbol-function 'slothbar-workspaces--activate)
               (lambda (index)
                 (push index activated)
                 t)))
      (should (slothbar-module-action m :scroll-down 0 0))
      (should (slothbar-module-action m :scroll-up 0 0))
      (should (equal activated '(2 1)))))
  (let* ((m (slothbar-workspaces-create))
         (cache (make-hash-table :test 'equal)))
    (setf (slothbar-module-cache m) cache)
    (map-put! cache 'ws-list '(("only" (:current))))
    (should-not (slothbar-module-action m :scroll-down 0 0))))

(ert-deftest slothbar-unit-workspaces-click-regions ()
  "Workspace extent markers produce clickable x ranges."
  (let* ((m (slothbar-workspaces-create))
         (a (slothbar-unit--glyph ?1 10))
         (b (slothbar-unit--glyph ?\] 15))
         (c (slothbar-unit--glyph ?2 30)))
    (setf (slothbar-module-text-layout m)
          (list '(:mark-extent ?0) a b '(:end-extent)
                '(:mark-extent ?1) c '(:end-extent)))
    (should (equal (slothbar-workspaces--click-regions m)
                   '((?0 10 20) (?1 30 35)))))
  (let ((spec (slothbar-workspaces--format-fn-spec
               '(("1" (:current)) ("2" (:inactive))))))
    (should (string-match-p "\\^M0" (alist-get ?w spec)))
    (should (string-match-p "\\^M;" (alist-get ?w spec)))))

(ert-deftest slothbar-unit-format-compile ()
  "Format tokens compile to the expected `format-spec' forms."
  (let ((fields '((:cpu . ?c) (:name . ?n) (:string . "s"))))
    (should (equal (slothbar-format-compile '("CPU " :cpu) fields)
                   "CPU %c"))
    (should (equal (slothbar-format-compile
                    (list (list :cpu :width 4 :pad :zero :suffix "%"))
                    fields)
                   "%04c%%"))
    (should (equal (slothbar-format-compile
                    (list (cons :cpu 4))
                    fields)
                   "%4c"))
    (should (equal (slothbar-format-compile
                    (list (list :cpu :pad :left :width 4))
                    fields)
                   "%-4c"))
    (should (equal (slothbar-format-compile
                    (list (list :cpu :truncate :left :width 5))
                    fields)
                   "%<5c"))
    (should (equal (slothbar-format-compile
                    (list (list :cpu :truncate :right :width 5))
                    fields)
                   "%>5c"))
    (should (equal (slothbar-format-compile
                    (list (list :cpu :case :upper))
                    fields)
                   "%^c"))
    (should (equal (slothbar-format-compile
                    (list (list :cpu :case :lower))
                    fields)
                   "%_c"))
    (should (equal (slothbar-format-compile
                    (list (list :cpu :width 5 :precision 2))
                    fields)
                   "%5.2c"))
    (should (equal (slothbar-format-compile
                    (list (list :cpu :prefix "[" :suffix "%]"))
                    fields)
                   "[%c%%]"))
    (should (equal (slothbar-format-compile
                    (list (list :anything :char ?z))
                    nil)
                   "%z"))
    (should (equal (slothbar-format-compile '(:string) fields)
                   "%s"))
    (should (equal (slothbar-format-compile '("100%" :cpu) fields)
                   "100%%%c"))
    (should (equal (slothbar-format-compile '("^1CPU^0 " :cpu) fields)
                   "^1CPU^0 %c"))))

(ert-deftest slothbar-unit-format-directives ()
  "Progress and zone directives compile to value-aware slots."
  (let* ((fields '((:cpu-usage . ?c) (:quality . ?q)))
         (progress (slothbar-format-compile-plan
                    '((:progress :cpu-usage 10 (20 50 80)))
                    fields))
         (progress-slot (car (slothbar-format-plan-slots progress)))
         (zone (slothbar-format-compile-plan
                '((:zone :quality 20 50 90 t))
                fields))
         (zone-slot (car (slothbar-format-plan-slots zone))))
    (should (eq :progress (slothbar-format-slot-kind progress-slot)))
    (should (eq :cpu-usage (slothbar-format-slot-source progress-slot)))
    (should (string-match-p "\\["
                            (slothbar-format-slot-value progress-slot 55)))
    (should (eq :zone (slothbar-format-slot-kind zone-slot)))
    (should (eq :quality (slothbar-format-slot-source zone-slot)))
    (should (stringp (slothbar-format-slot-value zone-slot 10)))
    (let ((zone-slot
           (car (slothbar-format-plan-slots
                 (slothbar-format-compile-plan
                  '((:zone :quality 20 50 90))
                  fields)))))
      (should (equal (slothbar-format-slot-value zone-slot 95)
                     "^4^;"))
      (should (equal (slothbar-format-slot-value zone-slot nil) ""))))
  (let* ((fields '((:cpu-usage . ?c) (:quality . ?q)))
         (styled (slothbar-format-compile-plan
                  '((:progress :cpu-usage 10 (20 50 80)
                    :fill ?# :blank ?. :right ?\] :left ?\[))
                  fields))
         (styled-slot (car (slothbar-format-plan-slots styled))))
    (should (equal (slothbar-format-slot-args styled-slot)
                   '(10 (20 50 80) :fill ?# :blank ?. :right ?\] :left ?\[)))
    (should (string-match-p "#" (slothbar-format-slot-value styled-slot 55))))
  (let* ((plan (slothbar-format-compile-plan
                '((:progress :cpu-usage 10 (20 50 80)))
                (slothbar-sysinfo-field-characters)))
         (slot (car (slothbar-format-plan-slots plan)))
         (spec (slothbar-sysinfo--format-values
                '((:cpu-usage . 55)) plan)))
    (should (string-match-p "\\[" (alist-get (slothbar-format-slot-char slot)
                                               spec)))))

(ert-deftest slothbar-unit-format-compile-format-spec ()
  "Compiled format strings work with `format-spec'."
  (let ((format
         (slothbar-format-compile
          (list (list :cpu :width 4 :pad :zero)
                " "
                (list :name :width 5 :truncate :right))
          '((:cpu . ?c) (:name . ?n)))))
    (should (equal format "%04c %>5n"))
    (should (equal (format-spec format '((?c . "12") (?n . "abcdef")))
                   "0012 abcde"))))

(ert-deftest slothbar-unit-format-compile-errors ()
  "The compiler rejects unknown fields and malformed options."
  (should-error (slothbar-format-compile '(:missing) '((:cpu . ?c))))
  (should-error (slothbar-format-compile
                 (list (list :cpu :bogus 1))
                 '((:cpu . ?c))))
  (should-error (slothbar-format-compile
                 (list (list :cpu :pad :middle))
                 '((:cpu . ?c))))
  (should-error (slothbar-format-compile
                 (list (list :cpu :width -1))
                 '((:cpu . ?c))))
  (should-error (slothbar-format-compile '(:cpu) '((:cpu . ?%)))))

(ert-deftest slothbar-unit-sysinfo-registry ()
  "Sysinfo fields have unique keys and resolve through the compiler."
  (let ((characters (mapcar #'slothbar-sysinfo-field-char
                            slothbar-sysinfo-fields))
        (keywords (mapcar #'slothbar-sysinfo-field-keyword
                          slothbar-sysinfo-fields)))
    (should (= (length characters)
               (length (delete-dups (copy-sequence characters)))))
    (should (= (length keywords)
               (length (delete-dups (copy-sequence keywords))))))
  (let ((field (slothbar-sysinfo-find-field :cpu-usage)))
    (should field)
    (should (= (slothbar-sysinfo-field-char field) ?c))
    (should (eq (slothbar-sysinfo-field-formatter field) 'percent))
    (should (eq (slothbar-sysinfo-find-field-by-char ?c) field)))
  (dolist (field slothbar-sysinfo-fields)
    (should (assq (slothbar-sysinfo-field-formatter field)
                  slothbar-sysinfo--formatters)))
  (should (equal (slothbar-sysinfo-compile-format
                  (list (list :cpu-usage :width 4 :suffix "%")))
                 "%4c%%")))

(ert-deftest slothbar-unit-sysinfo-formatters ()
  "Sysinfo formatters render values in their display units."
  (should (equal (slothbar-sysinfo-format-percent 42.4 0) "42"))
  (should (equal (slothbar-sysinfo-format-percent 42.4 1) "42.4"))
  (should (equal (slothbar-sysinfo-format-byte-count 0) "0B"))
  (should (equal (slothbar-sysinfo-format-byte-count 1024) "1.0KiB"))
  (should (equal (slothbar-sysinfo-format-byte-count 1536 0) "2KiB"))
  (should (equal (slothbar-sysinfo-format-rate 1024) "1.0KiB/s"))
  (should (equal (slothbar-sysinfo-format-duration 59) "59s"))
  (should (equal (slothbar-sysinfo-format-duration 3661) "1h 1m"))
  (should (equal (slothbar-sysinfo-format-duration 90061) "1d 1h"))
  (should (equal (slothbar-sysinfo-format-load 1.234) "1.23"))
  (should (equal (slothbar-sysinfo-format-frequency 3200000000) "3.2GHz"))
  (should (equal (slothbar-sysinfo-format-frequency 800000000) "800MHz"))
  (should (equal (slothbar-sysinfo-format-temperature 42.24 1) "42.2°C"))
  (let ((field (slothbar-sysinfo-find-field :cpu-usage)))
    (should (equal (slothbar-sysinfo-format-value field 42) "42"))
    (should (equal (slothbar-sysinfo-format-value field nil)
                   slothbar-sysinfo-missing))))

(ert-deftest slothbar-unit-sysinfo-parsers ()
  "Pure sysinfo parsers handle representative Linux data."
  (let ((meminfo
         (slothbar-sysinfo-parse-meminfo
          (concat "MemTotal:       16384000 kB\n"
                  "MemFree:         8000000 kB\n"
                  "MemAvailable:   12000000 kB\n"
                  "Buffers:          100000 kB\n"
                  "Cached:          4000000 kB\n"
                  "SwapTotal:       2000000 kB\n"
                  "SwapFree:        1500000 kB\n"))))
    (should (= (alist-get :memory-total meminfo)
               (* 16384000 1024)))
    (should (= (alist-get :memory-free meminfo)
               (* 8000000 1024)))
    (should (= (alist-get :memory-available meminfo)
               (* 12000000 1024)))
    (should (= (alist-get :swap-total meminfo)
               (* 2000000 1024))))
  (let* ((previous
          (slothbar-sysinfo-parse-cpu-stat
           "cpu  100 0 100 800 0 0 0 0 0 0\n"))
         (current
          (slothbar-sysinfo-parse-cpu-stat
           "cpu  200 0 150 900 0 0 0 0 0 0\n")))
    (should (= (alist-get :total previous) 1000))
    (should (= (alist-get :idle previous) 800))
    (should (= (slothbar-sysinfo-cpu-usage previous current) 60.0)))
  (let ((load (slothbar-sysinfo-parse-loadavg
               "0.50 0.25 0.10 3/123 4567\n")))
    (should (= (alist-get :load-1 load) 0.5))
    (should (= (alist-get :load-5 load) 0.25))
    (should (= (alist-get :running load) 3))
    (should (= (alist-get :total load) 123)))
  (should (= (slothbar-sysinfo-parse-uptime "12345.67 999.0\n")
             12345.67))
  (let* ((net (slothbar-sysinfo-parse-net-dev
               (concat "Inter-|   Receive                          |  Transmit\n"
                       " face |bytes    packets errs drop fifo frame compressed multicast|bytes    packets errs drop fifo colls carrier compressed\n"
                       "  eth0: 1000 10 0 0 0 0 0 0 2000 20 0 0 0 0 0 0\n")))
         (stats (cdr (assoc "eth0" net))))
    (should (= (alist-get :rx-bytes stats) 1000))
    (should (= (alist-get :rx-packets stats) 10))
    (should (= (alist-get :tx-bytes stats) 2000))
    (should (= (alist-get :tx-packets stats) 20)))
  (let ((os (slothbar-sysinfo-parse-os-release
             "NAME=\"Guix System\"\nID=guix\n")))
    (should (equal (cdr (assoc "NAME" os)) "Guix System"))
    (should (equal (cdr (assoc "ID" os)) "guix")))
  (let ((cpu (slothbar-sysinfo-parse-cpuinfo
              "model name\t: Example CPU\ncpu MHz\t\t: 3200.000\n")))
    (should (equal (alist-get :cpu-brand cpu) "Example CPU"))
    (should (= (alist-get :cpu-frequency cpu) 3200000000.0))))


(ert-deftest slothbar-unit-sysinfo-update-intervals ()
  "Sysinfo providers run only when their interval has elapsed."
  (let* ((state (slothbar-sysinfo-state-create))
         (calls nil)
         (slothbar-sysinfo--providers
          (list (cons 'once (lambda (_state _now)
                              (push 'once calls) '((:a . 1))))
                (cons 'fast (lambda (_state _now)
                              (push 'fast calls) '((:b . 2))))
                (cons 'slow (lambda (_state _now)
                              (push 'slow calls) '((:c . 3))))))
         (slothbar-sysinfo-intervals
          '((once . nil) (fast . 1) (slow . 10))))
    (slothbar-sysinfo-update state 100)
    (should (equal (reverse calls) '(once fast slow)))
    (should (= (alist-get :a (slothbar-sysinfo-state-values state)) 1))
    (should (= (alist-get :b (slothbar-sysinfo-state-values state)) 2))
    (should (= (alist-get :c (slothbar-sysinfo-state-values state)) 3))
    (setq calls nil)
    (slothbar-sysinfo-update state 100.5)
    (should (null calls))
    (slothbar-sysinfo-update state 101.1)
    (should (equal calls '(fast)))
    (setq calls nil)
    (slothbar-sysinfo-update state 111.1)
    (should (equal (reverse calls) '(fast slow)))
    (setq calls nil)
    (slothbar-sysinfo-update state 120 t)
    (should (equal (reverse calls) '(once fast slow)))))

(ert-deftest slothbar-unit-sysinfo-provider-cpu ()
  "The CPU provider tracks counters and exposes cpuinfo fields."
  (let ((stat "cpu  100 0 100 800 0 0 0 0 0 0\n")
        (cpuinfo (concat "processor\t: 0\n"
                         "model name\t: Example CPU\n"
                         "cpu MHz\t\t: 1000.000\n"
                         "processor\t: 1\n")))
    (cl-letf (((symbol-function 'slothbar-sysinfo--read-file)
               (lambda (path)
                 (cond ((equal path "/proc/stat") stat)
                       ((equal path "/proc/cpuinfo") cpuinfo)))))
      (let* ((state (slothbar-sysinfo-state-create))
             (first (slothbar-sysinfo--read-cpu state 0)))
        (should-not (alist-get :cpu-usage first))
        (should (equal (alist-get :cpu-brand first) "Example CPU"))
        (should (= (alist-get :cpu-frequency first) 1000000000.0))
        (should (= (alist-get :cpu-count first) 2))
        (setq stat "cpu  200 0 150 900 0 0 0 0 0 0\n")
        (let ((second (slothbar-sysinfo--read-cpu state 1)))
          (should (= (alist-get :cpu-usage second) 60.0)))))))

(ert-deftest slothbar-unit-sysinfo-provider-memory-network-disk ()
  "Memory, network, and disk providers derive their values from samples."
  (let ((meminfo (concat "MemTotal:       1000 kB\n"
                         "MemFree:         500 kB\n"
                         "MemAvailable:    750 kB\n"
                         "SwapTotal:       200 kB\n"
                         "SwapFree:         50 kB\n")))
    (cl-letf (((symbol-function 'slothbar-sysinfo--read-file)
               (lambda (path)
                 (when (equal path "/proc/meminfo") meminfo))))
      (let ((values (slothbar-sysinfo--read-memory
                     (slothbar-sysinfo-state-create) 0)))
        (should (= (alist-get :memory-total values) (* 1000 1024)))
        (should (= (alist-get :memory-used values) (* 250 1024)))
        (should (= (alist-get :memory-usage values) 25.0))
        (should (= (alist-get :swap-usage values) 75.0)))))
  (let ((netdev (concat "  eth0: 100 1 0 0 0 0 0 0 200 2 0 0 0 0 0 0\n")))
    (cl-letf (((symbol-function 'slothbar-sysinfo--read-file)
               (lambda (path)
                 (when (equal path "/proc/net/dev") netdev))))
      (let ((state (slothbar-sysinfo-state-create)))
        (let ((first (slothbar-sysinfo--read-network state 100)))
          (should (equal (alist-get :net-interface first) "eth0"))
          (should (= (alist-get :net-down first) 0.0))
          (should (= (alist-get :net-up first) 0.0)))
        (setq netdev "  eth0: 1100 1 0 0 0 0 0 0 2200 2 0 0 0 0 0 0\n")
        (let ((second (slothbar-sysinfo--read-network state 110)))
          (should (= (alist-get :net-down second) 100.0))
          (should (= (alist-get :net-up second) 200.0))))))
  (cl-letf (((symbol-function 'file-system-info)
             (lambda (_path) '(1000 250 0))))
    (let ((values (slothbar-sysinfo--read-disk
                   (slothbar-sysinfo-state-create) 0)))
      (should (= (alist-get :disk-total values) 1000))
      (should (= (alist-get :disk-used values) 750))
      (should (= (alist-get :disk-usage values) 75.0)))))

(ert-deftest slothbar-unit-sysinfo-module-render ()
  "Sysinfo module rendering applies field formatting and missing values."
  (let* ((values '((:cpu-usage . 42) (:memory-usage . 17)))
         (format (slothbar-sysinfo-compile-format
                  '((:cpu-usage :width 3 :suffix "%")
                    " "
                    (:memory-usage :width 3 :suffix "%")))))
    (should (equal (slothbar-sysinfo--render format values)
                   " 42%  17%"))
    (should (equal (slothbar-sysinfo--render "%c" nil) "--"))))

(ert-deftest slothbar-unit-sysinfo-directives-before-layout ()
  "Sysinfo directives become trusted markup before field substitution."
  (let* ((plan (slothbar-format-compile-plan
                '((:zone :cpu-usage 20 50 90)
                  (:cpu-usage :width 3 :pad zero))
                (slothbar-sysinfo-field-characters)))
         (values '((:cpu-usage . 95)))
         (format (slothbar-sysinfo--expand-directives plan values)))
    (should (string-match-p "\\^4\\^;" format))
    (should (string-match-p "%" format))
    (should (equal (slothbar-sysinfo--render-plan plan values)
                   "^4^;095"))))

(ert-deftest slothbar-unit-sysinfo-module-update ()
  "The sysinfo module updates its format spec and text."
  (let ((m (slothbar-sysinfo-create))
        (slothbar-sysinfo-format
         '((:cpu-usage :width 3 :suffix "%")
           " "
           (:memory-usage :width 3 :suffix "%"))))
    (setf (slothbar-sysinfo-state m) (slothbar-sysinfo-state-create))
    (cl-letf (((symbol-function 'slothbar-sysinfo-collect)
               (lambda (&optional _state _now _force)
                 '((:cpu-usage . 5) (:memory-usage . 10)))))
      (slothbar-module-update-status m))
    (should (equal (slothbar-module-text m) "  5%  10%"))
    (should (equal (alist-get ?c (slothbar-module-format-spec m)) "5"))
    (should (slothbar-module-needs-refresh? m))))

(ert-deftest slothbar-unit-sysinfo-shared-provider ()
  "One provider tick updates all subscribed sysinfo modules."
  (let* ((m-a (slothbar-sysinfo-create))
         (m-b (slothbar-sysinfo-create))
         (slothbar-sysinfo--subscribers (list m-a m-b))
         (slothbar-sysinfo--shared-state (slothbar-sysinfo-state-create))
         (slothbar-sysinfo-format '((:cpu-usage :width 3)))
         (updates 0))
    (cl-letf (((symbol-function 'slothbar-sysinfo-update)
               (lambda (state &optional _now _force)
                 (cl-incf updates)
                 (setf (slothbar-sysinfo-state-values state)
                       '((:cpu-usage . 5)))
                 state)))
      (slothbar-sysinfo--provider-tick))
    (should (= updates 1))
    (should (equal (slothbar-module-text m-a) "  5"))
    (should (equal (slothbar-module-text m-b) "  5"))))

(ert-deftest slothbar-unit-sysinfo-percent-suffix ()
  "A literal percent in a colored suffix renders once."
  (let ((format (slothbar-sysinfo-compile-format
                 '((:cpu-usage :width 3 :suffix "^[^6%^]")))))
    (should (equal (slothbar-sysinfo--render format '((:cpu-usage . 3)))
                   "  3^[^6%^]"))))

(ert-deftest slothbar-unit-format-compile-plan-decimals ()
  "Format plans keep repeated fields separate for per-token decimals."
  (let* ((fields '((:cpu . ?c)))
         (plan (slothbar-format-compile-plan
                '((:cpu :decimals 0)
                  " "
                  (:cpu :decimals 1))
                fields))
         (slots (slothbar-format-plan-slots plan)))
    (should (= (length slots) 2))
    (should (equal (mapcar #'slothbar-format-slot-keyword slots)
                   '(:cpu :cpu)))
    (should (equal (mapcar (lambda (slot)
                             (plist-get (slothbar-format-slot-options slot)
                                        :decimals))
                           slots)
                   '(0 1)))
    (should-not (equal (slothbar-format-slot-char (nth 0 slots))
                       (slothbar-format-slot-char (nth 1 slots))))
    (should (equal (slothbar-format-compile
                    '((:cpu :decimals 1))
                    fields)
                   "%c"))
    (should-error (slothbar-format-compile-plan
                   '((:cpu :decimals -1))
                   fields))))

(ert-deftest slothbar-unit-sysinfo-token-decimals ()
  "Sysinfo honors per-token decimal overrides."
  (let* ((plan (slothbar-format-compile-plan
                '((:cpu-usage :decimals 1)
                  " "
                  (:cpu-usage :decimals 0))
                (slothbar-sysinfo-field-characters))))
    (should (equal (slothbar-sysinfo--render-plan
                    plan '((:cpu-usage . 12.34)))
                   "12.3 12")))
  (let ((m (slothbar-sysinfo-create))
        (slothbar-sysinfo-format
         '((:cpu-usage :decimals 1)
           " "
           (:cpu-usage :decimals 0))))
    (setf (slothbar-sysinfo-state m) (slothbar-sysinfo-state-create))
    (cl-letf (((symbol-function 'slothbar-sysinfo-collect)
               (lambda (&optional _state _now _force)
                 '((:cpu-usage . 12.34)))))
      (slothbar-module-update-status m))
    (should (equal (slothbar-module-text m) "12.3 12"))))

(ert-deftest slothbar-unit-font-fallback-chain ()
  "Fallback paths follow the primary and are not promoted."
  (let ((slothbar-font--color-code-map (vector "/primary" nil))
        (slothbar-font--fallback-code-map
         (vector '("/fallback-1" "/fallback-2") '("/fallback"))))
    (should (equal (slothbar-font--chain 0)
                   '("/primary" "/fallback-1" "/fallback-2")))
    (should-not (slothbar-font--chain 1))))

(ert-deftest slothbar-unit-font-fallback-resolution ()
  "Fallback candidate names resolve to available font paths."
  (let ((slothbar-font-candidate-fallbacks
         '(("Available" "Missing") ("Second"))))
    (cl-letf (((symbol-function 'slothbar-font--filename-search)
               (lambda (names)
                 (pcase (car names)
                   ("Available" "/available")
                   ("Second" "/second")
                   (_ nil)))))
      (let ((map (slothbar-font-map-candidate-fallbacks)))
        (should (equal (aref map 0) '("/available")))
        (should (equal (aref map 1) '("/second")))))))

(ert-deftest slothbar-unit-font-vertical-offset ()
  "Vertical offset centers a line box in the bar."
  (cl-letf (((symbol-function 'fontsloth-scale-horizontal-line-metrics)
             (lambda (_font _px)
               (fontsloth-line-metrics-create 10 2 0))))
    (let ((slothbar-height 30))
      (should (= (slothbar-font--vertical-offset 'font 12) -11.0)))
    (let ((slothbar-height 8))
      (should (= (slothbar-font--vertical-offset 'font 12) 0.0)))))

(ert-deftest slothbar-unit-font-height-watcher ()
  "The font-size watcher refreshes geometry when the bar height changes."
  (let ((slothbar-height 20)
        (slothbar--enabled t)
        (slothbar--geometry-changed? nil)
        (slothbar-font-px-size nil)
        (refreshed nil))
    (cl-letf (((symbol-function 'slothbar-font--precompute-px-sizes)
               (lambda (&rest _) :resized))
              ((symbol-function 'run-at-time)
               (lambda (_time _repeat fn) (funcall fn)))
              ((symbol-function 'slothbar-refresh)
               (lambda () (setq refreshed t))))
      (slothbar-font--watch-px-size 'slothbar-height 24 'set nil)
      (should (eq slothbar-font-px-size :resized))
      (should slothbar--geometry-changed?)
      (should refreshed))))

(ert-deftest slothbar-unit-refresh-uses-global-height ()
  "Refresh updates bar height from the global `slothbar-height'."
  (let* ((bar (slothbar-create
               :config '(:output :each :bottom nil)
               :output "A" :pixel-height 20 :pixel-width 100))
         (slothbar--bars (list bar))
         (slothbar-height 30)
         (slothbar--geometry-changed? nil))
    (cl-letf (((symbol-function 'slothbar--find-display-geometry)
               (lambda (_display)
                 '((x-offset . 0) (y-offset . 10)
                   (width . 800) (height . 200))))
              ((symbol-function 'run-at-time)
               (lambda (&rest _) nil)))
      (slothbar-refresh))
    (should (= 30 (slothbar-pixel-height bar)))
    (should (vectorp (slothbar-font-px-sizes bar)))
    (should slothbar--geometry-changed?)))

(ert-deftest slothbar-unit-font-px-scale-watcher ()
  "Changing the font scale recomputes pixel sizes."
  (let ((slothbar-height 30)
        (slothbar-font-px-scale 1.0)
        (slothbar-font-px-size nil)
        (heights nil))
    (cl-letf (((symbol-function 'slothbar-font--precompute-px-sizes)
               (lambda (height)
                 (push height heights)
                 :scaled))
              ((symbol-function 'run-at-time)
               (lambda (&rest _) nil)))
      (slothbar-font--watch-px-scale
       'slothbar-font-px-scale 0.5 'set nil)
      (should (equal heights '(30)))
      (should (eq slothbar-font-px-size :scaled)))))

(ert-deftest slothbar-unit-font-candidates-live-refresh ()
  "Installing a new candidate map recomputes sizes and redraws bars."
  (let ((slothbar-height 30)
        (slothbar--enabled t)
        (slothbar-font-px-size nil)
        (slothbar-font--color-code-map (make-vector 10 nil))
        (slothbar--geometry-changed? nil)
        (refreshed nil)
        (candidates (vector "font")))
    (cl-letf (((symbol-function 'slothbar-font--precompute-px-sizes)
               (lambda (&optional _height _map) :resized))
              ((symbol-function 'run-at-time)
               (lambda (_time _repeat fn) (funcall fn)))
              ((symbol-function 'slothbar-refresh-modules)
               (lambda () (setq refreshed t))))
      (slothbar-font--apply-color-code-map candidates)
      (should (eq slothbar-font--color-code-map candidates))
      (should (eq slothbar-font-px-size :resized))
      (should slothbar--geometry-changed?)
      (should refreshed))))

(ert-deftest slothbar-unit-debug-info-string ()
  "Debug output works with no state and with a live bar."
  (let ((slothbar--backend nil)
        (slothbar--bars nil)
        (slothbar--bar nil)
        (slothbar--visible nil))
    (let ((text (slothbar-debug-info-string)))
      (should (string-match-p "backend: none" text))
      (should (string-match-p "bars: none" text))))
  (let* ((backend (slothbar-backend--make :kind 'test))
         (module (slothbar-module-create :name "debug-module" :width 12))
         (bar (slothbar-create
               :id '(0 "test")
               :output "test"
               :display-backend backend
               :pixel-width 100
               :pixel-height 20
               :module-list (list module)))
         (slothbar--backend backend)
         (slothbar--bars (list bar))
         (slothbar--bar bar)
         (slothbar--visible t))
    (let ((text (slothbar-debug-info-string)))
      (should (string-match-p "backend: test" text))
      (should (string-match-p "bar id=(0 \"test\")" text))
      (should (string-match-p "debug-module" text)))))

(ert-deftest slothbar-unit-layout-substituted-values-literal ()
  "Substituted format values are never interpreted as color codes."
  (dolist (value '("*slothbar-eshell*"
                   "123title"
                   "^1title"
                   "a^1b^2c"))
    (let ((text nil))
      (cl-letf (((symbol-function 'slothbar-font--chain)
                 (lambda (_fidx) '("font")))
                ((symbol-function 'fontsloth-load-font)
                 (lambda (_path) 'font))
                ((symbol-function 'slothbar-module--create-layout-from-fonts)
                 (lambda (txt &rest _args)
                   (setq text txt)
                   nil)))
        (let ((slothbar-font-px-size (vector 10))
              (slothbar-font-px-delta (vector 0)))
          (slothbar-module--layout-format "^8%z" `((?z . ,value)) 0)))
      (should (equal text value)))))

(ert-deftest slothbar-unit-layout-format-parse-before-spec ()
  "Colors are parsed in the format before literal values are substituted."
  (let ((parsed nil))
    (cl-letf (((symbol-function 'slothbar-color-parse-string)
               (lambda (string)
                 (setq parsed string)
                 nil)))
      (slothbar-module--layout-format "%z" '((?z . "^1red")) 0))
    (should (equal parsed "%z"))))

(ert-deftest slothbar-unit-cl-print-objects ()
  "Custom printers keep live slothbar objects compact."
  (require 'cl-print)
  (let* ((module (slothbar-module-create :name "printer" :width 12))
         (bar (slothbar-create
               :id '("test" "output")
               :pixel-width 100
               :pixel-height 20
               :module-list (list module)))
         (backend (slothbar-backend--make :kind 'test))
         (color (slothbar-color-rgb-create
                 :red 1 :green 2 :blue 3 :alpha 4)))
    (should (string-prefix-p "#<slothbar"
                             (cl-prin1-to-string bar)))
    (should (string-prefix-p "#<slothbar-module"
                             (cl-prin1-to-string module)))
    (should (string-prefix-p "#<slothbar-backend"
                             (cl-prin1-to-string backend)))
    (should (string-prefix-p "#<slothbar-color "
                             (cl-prin1-to-string color)))
    (let ((slothbar-print-multiline nil))
      (should (string-prefix-p "#<slothbar "
                               (cl-prin1-to-string bar)))
      (should-not (string-match-p "\n" (cl-prin1-to-string bar))))))

(ert-deftest slothbar-unit-helpful-pp-advice ()
  "The Helpful advice uses compact printing only for slothbar values."
  (let* ((module (slothbar-module-create :name "helpful" :width 12))
         (bar (slothbar-create :id '("helpful" "output")
                               :pixel-width 100
                               :pixel-height 20
                               :module-list (list module)))
         (fallback (lambda (value) value)))
    (should (slothbar--helpful-printable-value-p bar))
    (should (slothbar--helpful-printable-value-p (list module)))
    (should (string-prefix-p
             "#<slothbar"
             (slothbar--helpful-pretty-print-advice fallback bar)))
    (should (equal "plain"
                   (slothbar--helpful-pretty-print-advice
                    fallback "plain")))))

(ert-deftest slothbar-unit-color-brighten ()
  "Brightening clamps channels and preserves alpha."
  (let* ((color (slothbar-color-rgb-create
                 :red 100 :green 200 :blue 300 :alpha 5000))
         (bright (slothbar-color-brighten color 2)))
    (should (= (slothbar-color-rgb-red bright) 200))
    (should (= (slothbar-color-rgb-green bright) 400))
    (should (= (slothbar-color-rgb-blue bright) 600))
    (should (= (slothbar-color-rgb-alpha bright) 5000)))
  (let ((bright (slothbar-color-brighten
                 (slothbar-color-rgb-create
                  :red #xff00 :green #xffff :blue 1)
                 10)))
    (should (= (slothbar-color-rgb-red bright) #xffff))
    (should (= (slothbar-color-rgb-green bright) #xffff))
    (should (= (slothbar-color-rgb-blue bright) 10))))

(ert-deftest slothbar-unit-text-draw-ops-bright ()
  "The ^B state brightens only its glyph run."
  (let* ((a (slothbar-unit--glyph ?a 0))
         (b (slothbar-unit--glyph ?b 6))
         (ops (slothbar-text-draw-ops
               (list '(:bright t) a '(:bright nil) b)))
         (normal (slothbar-color-find 0 t)))
    (should (= (length ops) 2))
    (should (equal (slothbar-draw-op-color (nth 0 ops))
                   (slothbar-color-brighten normal)))
    (should (equal (slothbar-draw-op-color (nth 1 ops)) normal))))

(ert-deftest slothbar-unit-workspaces-hover-markers ()
  "Only the hovered workspace label gets a bright range."
  (let ((hovered (alist-get
                  ?w (slothbar-workspaces--format-fn-spec
                      '(("1" (:current)) ("2" (:inactive))) 0)))
        (plain (alist-get
                ?w (slothbar-workspaces--format-fn-spec
                    '(("1" (:current)) ("2" (:inactive))) 1))))
    (should (string-match-p (regexp-quote "^B") hovered))
    (should (string-match-p "\\^b" hovered))
    (should-not (string-match-p (regexp-quote "^B")
                                (substring plain 0
                                           (string-match "\\^M1" plain))))
    (should (string-match-p (regexp-quote "^B") plain))))

(cl-defstruct (slothbar-unit-focus-backend
               (:include slothbar-unit-backend))
  "A test backend that reports a focused window."
  focused)

(cl-defmethod slothbar-backend-focused-window
  ((backend slothbar-unit-focus-backend))
  "Return the fake focused window for BACKEND."
  (slothbar-unit-focus-backend-focused backend))

(ert-deftest slothbar-unit-focus-hook-refcount ()
  "Focus hook remains installed while any focus module is active."
  (let ((slothbar-focus--subscribers 0)
        (slothbar-focus--refresh-timer nil))
    (slothbar-focus--subscribe)
    (slothbar-focus--subscribe)
    (should (= slothbar-focus--subscribers 2))
    (should (memq #'slothbar-focus--on-change
                  slothbar-backend-focused-window-change-hook))
    (slothbar-focus--unsubscribe)
    (should (= slothbar-focus--subscribers 1))
    (should (memq #'slothbar-focus--on-change
                  slothbar-backend-focused-window-change-hook))
    (slothbar-focus--unsubscribe)
    (should (= slothbar-focus--subscribers 0))
    (should-not (memq #'slothbar-focus--on-change
                      slothbar-backend-focused-window-change-hook))))

(ert-deftest slothbar-unit-focus-render ()
  "Focus formatting uses title and app-id with empty fallbacks."
  (should (equal (slothbar-focus--render
                  "%a: %t" '(:title "Hello" :app-id "app.org"))
                 "app.org: Hello"))
  (should (equal (slothbar-focus--render "%t" nil) ""))
  (let ((slothbar-focus-truncate-to-width 5))
    (should (<= (length (slothbar-focus--truncate "abcdefgh")) 5)))
  (let ((m (slothbar-focus-create :format "%a: %t")))
    (setf (slothbar-module-text m) "")
    (should (equal (slothbar-focus-format-format m) ""))
    (setf (slothbar-module-text m) "Hello")
    (should (equal (slothbar-focus-format-format m) "%a: %t"))))

(ert-deftest slothbar-unit-focus-module-update ()
  "The focus module reads its backend and updates format-spec and text."
  (let* ((backend (make-slothbar-unit-focus-backend
                   :kind 'test
                   :focused '(:title "Hello" :app-id "app.org")))
         (m (slothbar-focus-create :format "%a: %t")))
    (let ((slothbar--backend backend))
      (slothbar-module-update-status m))
    (should (equal (slothbar-module-text m) "app.org: Hello"))
    (should (equal (alist-get ?t (slothbar-module-format-spec m)) "Hello"))
    (should (equal (alist-get ?a (slothbar-module-format-spec m)) "app.org"))
    (should (slothbar-module-needs-refresh? m))))

(ert-deftest slothbar-unit-tray-sni-icon-theme-string ()
  "IconThemePath may arrive as a single string."
  (require 'slothbar-tray-sni)
  (let ((dir (make-temp-file "slothbar-icon-theme-" t)))
    (unwind-protect
        (make-directory (expand-file-name "48x48/apps" dir) t)
        (let ((path (expand-file-name "48x48/apps/steam.png" dir)))
          (write-region "" nil path)
          (slothbar-test-write-icon-theme-cache dir)
          (should (equal path
                         (slothbar-tray-sni--find-icon "steam" dir))))
      (delete-directory dir t))))

(ert-deftest slothbar-unit-tray-sni-unique-owner-removal ()
  "Unique-name StatusNotifierItems are removed when their owner exits."
  (require 'slothbar-tray-sni)
  (let* ((item (slothbar-tray-sni--item-create
                :service ":1.99" :path "/org/ayatana/NotificationItem/probe"))
         (slothbar-tray-sni--items (list item))
         (removed nil))
    (cl-letf (((symbol-function 'slothbar-tray-sni--remove-item)
               (lambda (service path)
                 (setq removed (list service path)))))
      (slothbar-tray-sni--on-name-owner-changed ":1.99" ":1.99" ""))
    (should (equal removed
                   '(":1.99" "/org/ayatana/NotificationItem/probe")))))

(ert-deftest slothbar-unit-ewmh-destroyed-window ()
  "A vanished client window yields nil EWMH properties."
  (require 'slothbar-ewmh)
  (cl-letf (((symbol-function 'slothbar-xcb-connection)
             (lambda () 'fake-connection))
            ((symbol-function 'xcb:-+request-unchecked)
             (lambda (&rest _) 'request))
            ((symbol-function 'xcb:-+reply)
             (lambda (&rest _) nil)))
    (should-not (slothbar-ewmh--get-window-property
                 123 'xcb:ewmh:get-_NET_WM_STATE))
    (should-not (slothbar-ewmh--window-urgent-p 123))))

(ert-deftest slothbar-unit-menu-submenu-back ()
  "Submenus prepend a Back row and can return to the parent menu."
  (let* ((child (slothbar-dbusmenu-item--make
                 :id 2 :label "Child" :visible t :enabled t))
         (sub (slothbar-dbusmenu-item--make
               :id 1 :label "Settings" :visible t :enabled t
               :children (list child)))
         (root (slothbar-dbusmenu-item--make
                :id 0 :label "Root" :children (list sub)))
         (dbusmenu (slothbar-dbusmenu--make :root root))
         (menu (slothbar-menu-create dbusmenu))
         (shown nil)
         (hidden nil))
    (should (= 1 (length (slothbar-menu-rows menu))))
    (should (equal "Settings ▸"
                   (slothbar-menu-row-label
                    (car (slothbar-menu-rows menu)))))
    (let ((submenu (slothbar-menu-create sub menu "Settings" dbusmenu)))
      (should (equal "back"
                     (slothbar-menu-row-type
                      (car (slothbar-menu-rows submenu)))))
      (should (equal "← Settings"
                     (slothbar-menu-row-label
                      (car (slothbar-menu-rows submenu)))))
      (should (member "Child"
                      (mapcar #'slothbar-menu-row-label
                              (slothbar-menu-rows submenu))))
      (cl-letf (((symbol-function 'slothbar-menu--hide)
                 (lambda (m) (push m hidden)))
                ((symbol-function 'run-at-time)
                 (lambda (_delay _repeat function) (funcall function)))
                ((symbol-function 'slothbar-menu-show)
                 (lambda (m _bar _x _y) (push m shown) t)))
        (slothbar-menu-click menu 5 5 :left)
        (let ((shown-sub (car shown)))
          (should (eq (slothbar-menu-parent shown-sub) menu))
          (should (equal "back"
                         (slothbar-menu-row-type
                          (car (slothbar-menu-rows shown-sub)))))
          (should (equal "← Settings"
                         (slothbar-menu-row-label
                          (car (slothbar-menu-rows shown-sub)))))
          (slothbar-menu-click shown-sub 5 5 :left)
          (should (eq (car shown) menu)))))))

(ert-deftest slothbar-unit-tray-module-offset ()
  "The SNI anchor uses the tray module's bar placement."
  (require 'slothbar-tray-sni)
  (let* ((bar (slothbar-create :id 'anchor-test))
         (module (slothbar-tray-create))
         (other (slothbar-module-create :name "other")))
    (setf (slothbar-module-bar module) bar
          (slothbar-placements bar)
          (list (list (list 100 0) other)
                (list (list 240 0) module)))
    (should (= 240 (slothbar-tray-sni--module-offset module)))))

(ert-deftest slothbar-unit-menu-font-chain ()
  "Menu font resolution preserves preference order and de-duplicates paths."
  (let ((slothbar-menu-font-candidates '("A" "B" "A"))
        (slothbar-menu--font-path-cache nil)
        (slothbar-menu--font-chain-cache nil))
    (cl-letf (((symbol-function 'slothbar-font--filename-search)
               (lambda (names)
                 (pcase (car names)
                   ("A" "/fonts/a")
                   ("B" "/fonts/b")
                   (_ nil))))
              ((symbol-function 'fontsloth-load-font)
               (lambda (path) (list 'font path))))
      (should (equal '("/fonts/a" "/fonts/b")
                     (slothbar-menu--font-paths)))
      (should (equal '((font "/fonts/a") (font "/fonts/b"))
                     (slothbar-menu--fonts))))))

(ert-deftest slothbar-unit-menu-font-chain-group-fallback ()
  "Menu inheritance skips missing fonts within each canonical group."
  (let ((slothbar-menu-font-candidates nil)
        (slothbar-font-candidates '(("missing" "A") ("missing2" "C")))
        (slothbar-menu--font-path-cache nil)
        (slothbar-menu--font-chain-cache nil))
    (cl-letf (((symbol-function 'slothbar-font--filename-search)
               (lambda (names)
                 (cl-loop for name in names
                          when (pcase name
                                 ("A" "/fonts/a")
                                 ("C" "/fonts/c")
                                 (_ nil))
                          return it))))
      (should (equal '("/fonts/a" "/fonts/c")
                     (slothbar-menu--font-paths))))))

(ert-deftest slothbar-unit-menu-font-chain-dedup ()
  "Different candidate names resolving to one path yield one menu font."
  (let ((slothbar-menu-font-candidates '("A" "B"))
        (slothbar-menu--font-path-cache nil)
        (slothbar-menu--font-chain-cache nil))
    (cl-letf (((symbol-function 'slothbar-font--filename-search)
               (lambda (_names) "/fonts/same")))
      (should (equal '("/fonts/same")
                     (slothbar-menu--font-paths))))))

(ert-deftest slothbar-unit-menu-text-width-chain ()
  "Menu text width is measured through the resolved font chain."
  (let* ((seen nil)
         (layout (fontsloth-layout-create :current-pos 42.5)))
    (cl-letf (((symbol-function 'slothbar-menu--fonts)
               (lambda () '(primary fallback)))
              ((symbol-function 'slothbar-menu--px) (lambda () 12.0))
              ((symbol-function 'slothbar-module--create-layout-from-fonts)
               (lambda (text fonts px x)
                 (setq seen (list text fonts px x))
                 layout)))
      (should (= 42 (slothbar-menu--text-width "abc")))
      (should (equal '("abc" (primary fallback) 12.0 0) seen)))))

(ert-deftest slothbar-unit-menu-font-chain-inherits ()
  "An unset menu chain inherits one available font per canonical group."
  (let ((slothbar-menu-font-candidates nil)
        (slothbar-font-candidates '(("A" "B") ("C" "A")))
        (slothbar-menu--font-path-cache nil)
        (slothbar-menu--font-chain-cache nil))
    (cl-letf (((symbol-function 'slothbar-font--filename-search)
               (lambda (names)
                 (pcase (car names)
                   ("A" "/fonts/a")
                   ("B" "/fonts/b")
                   ("C" "/fonts/c")
                   (_ nil)))))
      (should (equal '("/fonts/a" "/fonts/c")
                     (slothbar-menu--font-paths))))))

(ert-deftest slothbar-unit-menu-render-fallback-font ()
  "Menu rendering rasterizes with the font recorded for each glyph."
  (let* ((used-font nil)
         (glyph (fontsloth-layout-glyph-position-create
                 :key (fontsloth-layout-glyph-raster-config-create
                       :glyph-id 42 :px 12.0 :font-identity "fallback")
                 :x 0 :y 0 :width 5 :height 8 :font-index 1))
         (layout (fontsloth-layout-create :output (list glyph))))
    (cl-letf (((symbol-function 'slothbar-menu--fonts)
               (lambda () '(primary fallback)))
              ((symbol-function 'slothbar-menu--px) (lambda () 12.0))
              ((symbol-function 'slothbar-module--create-layout-from-fonts)
               (lambda (&rest _) layout))
              ((symbol-function 'fontsloth-font-rasterize)
               (lambda (font _glyph _px)
                 (setq used-font font)
                 nil)))
      (slothbar-menu--render-label
       (make-string (* 20 20 4) 0) 20 20 0 0 "x" nil))
    (should (eq 'fallback used-font))))

(ert-deftest slothbar-unit-menu-font-config-invalidation ()
  "Changing menu font configuration clears caches and requests refresh."
  (let ((slothbar-menu--font-path-cache '(names . paths))
        (slothbar-menu--font-chain-cache '(paths . fonts))
        (refreshed nil))
    (cl-letf (((symbol-function 'slothbar-menu--refresh-fonts)
               (lambda () (setq refreshed t))))
      (slothbar-menu--watch-font-config
       'slothbar-menu-font-candidates '("Font") 'set nil)
      (should refreshed)))
  (let ((slothbar-menu--font-path-cache '(names . paths))
        (slothbar-menu--font-chain-cache '(paths . fonts)))
    (slothbar-menu--invalidate-font-cache)
    (should-not slothbar-menu--font-path-cache)
    (should-not slothbar-menu--font-chain-cache)))

(ert-deftest slothbar-unit-menu-font-refresh-active ()
  "Changing menu fonts rebuilds an open menu with the new chain."
  (let* ((menu (slothbar-menu--make
                :popup 'popup :dbusmenu 'dbusmenu))
         (slothbar-menu--active menu)
         (rebuilt nil))
    (cl-letf (((symbol-function 'slothbar-menu--rebuild)
               (lambda (_menu) (setq rebuilt t)))
              ((symbol-function 'run-at-time)
               (lambda (_delay _repeat function) (funcall function))))
      (slothbar-menu--refresh-fonts)
      (should rebuilt))))

(ert-deftest slothbar-unit-menu-cjk-fallback-integration ()
  "Menu chain falls back to Maple Mono NF CN for CJK/icon glyphs."
  (skip-unless (executable-find "fc-match"))
  (let* ((primary-path
          (string-trim
           (shell-command-to-string
            "fc-match -f '%{file}' 'Cantarell'")))
         (cjk-path
          (string-trim
           (shell-command-to-string
            "fc-match -f '%{file}' 'Maple Mono NF CN'"))))
    (skip-unless (and (file-readable-p primary-path)
                      (file-readable-p cjk-path)))
    (let ((primary (fontsloth-load-font primary-path :cache 'bypass))
          (fallback (fontsloth-load-font cjk-path :cache 'bypass))
          (cjk ?中)
          (icon #xf015))
      (skip-unless (and (not (fontsloth-font-has-glyph-p primary cjk))
                        (fontsloth-font-has-glyph-p fallback cjk)))
      (let* ((layout (slothbar-module--create-layout-from-fonts
                      (string cjk) (list primary fallback) 24 0))
             (positions (fontsloth-layout-output layout)))
        (should (= 1 (length positions)))
        (should (= 1 (fontsloth-layout-glyph-position-font-index
                      (car positions)))))
      (cl-letf (((symbol-function 'slothbar-menu--fonts)
                 (lambda () (list primary fallback)))
                ((symbol-function 'slothbar-menu--px) (lambda () 24)))
        (should (> (slothbar-menu--text-width (string cjk)) 0))
        (let ((frame (make-string (* 100 30 4) 0)))
          (slothbar-menu--render-label
           frame 100 30 0 0 (string cjk)
           (slothbar-color-from-name "#ffffff"))
          (should (cl-loop for i below (length frame) by 4
                           thereis (> (aref frame (+ i 3)) 0)))))
      (when (fontsloth-font-has-glyph-p fallback icon)
        (let* ((layout (slothbar-module--create-layout-from-fonts
                        (string icon) (list primary fallback) 24 0))
               (positions (fontsloth-layout-output layout)))
          (should (= 1 (length positions)))
          (should (= 1 (fontsloth-layout-glyph-position-font-index
                        (car positions)))))))))

(ert-deftest slothbar-unit-menu-columns ()
  "Menu rows reserve indicator and shortcut columns."
  (let* ((check (slothbar-dbusmenu-item--make
                 :id 1 :label "Checked" :visible t :enabled t
                 :toggle-type "checkmark" :toggle-state 1))
         (radio (slothbar-dbusmenu-item--make
                 :id 2 :label "Radio" :visible t :enabled t
                 :toggle-type "radio" :toggle-state 0))
         (save (slothbar-dbusmenu-item--make
                :id 3 :label "Save" :visible t :enabled t
                :shortcut '(("Control" "S"))))
         (root (slothbar-dbusmenu-item--make
                :id 0 :children (list check radio save)))
         (menu (slothbar-menu-create
                (slothbar-dbusmenu--make :root root))))
    (should (> (slothbar-menu-indicator-width menu) 0))
    (should (> (slothbar-menu-label-x menu) slothbar-menu-padding))
    (let ((rows (slothbar-menu-rows menu)))
      (should (equal "✓" (slothbar-menu-row-indicator (nth 0 rows))))
      (should (equal "○" (slothbar-menu-row-indicator (nth 1 rows))))
      (should (equal "Ctrl+S" (slothbar-menu-row-shortcut (nth 2 rows))))
      (should (>= (slothbar-menu-row-shortcut-x (nth 2 rows))
                  (slothbar-menu-row-label-x (nth 2 rows)))))))

(ert-deftest slothbar-unit-menu-mnemonic-labels ()
  "Single underscores are GTK mnemonics.  Doubled underscores are literal."
  (should (equal "VPN Connections"
                 (slothbar-menu--display-label "_VPN Connections")))
  (should (equal "Connection Information"
                 (slothbar-menu--display-label "Connection _Information")))
  (should (equal "a_b"
                 (slothbar-menu--display-label "a__b")))
  (let* ((item (slothbar-dbusmenu-item--make
                :id 1 :label "_VPN Connections"
                :visible t :enabled t))
         (menu (slothbar-menu-create
                (slothbar-dbusmenu--make
                 :root (slothbar-dbusmenu-item--make
                        :id 0 :children (list item)))))
         (row (car (slothbar-menu-rows menu))))
    (should (equal "VPN Connections" (slothbar-menu-row-label row)))))

(ert-deftest slothbar-unit-menu-icon-name ()
  "Menu rows resolve icon-name through the shared icon resolver."
  (skip-unless (executable-find slothbar-icon-svg-rasterizer))
  (let* ((root (make-temp-file "slothbar-menu-icon-" t))
         (icon-dir (expand-file-name "24x24" root))
         (icon (expand-file-name "menu-svg-icon.svg" icon-dir)))
    (unwind-protect
        (progn
          (make-directory icon-dir)
          (with-temp-file icon
            (insert "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"8\" height=\"8\">"
                    "<rect width=\"8\" height=\"8\" fill=\"#00ff00\"/></svg>"))
          (slothbar-test-write-icon-theme-cache root)
          (cl-letf (((symbol-function 'slothbar-icon-dirs)
                     (lambda (&optional _theme-paths) (list root))))
            (let* ((item (slothbar-dbusmenu-item--make
                          :id 1 :label "Icon Item" :visible t :enabled t
                          :icon-name "menu-svg-icon"))
                   (menu (slothbar-menu-create
                          (slothbar-dbusmenu--make
                           :root (slothbar-dbusmenu-item--make
                                  :id 0 :children (list item)))))
                   (row (car (slothbar-menu-rows menu)))
                   (image (slothbar-menu-row-icon row)))
              (should image)
              (should (>= (slothbar-menu-indicator-width menu)
                          (nth 0 image))))))
      (delete-directory root t))))

(ert-deftest slothbar-unit-tray-icon-theme-inheritance ()
  "Icon lookup follows index.theme Inherits chains."
  (let* ((root (make-temp-file "slothbar-theme-" t))
         (child (expand-file-name "child" root))
         (parent (expand-file-name "parent" root))
         (icon-dir (expand-file-name "24x24" parent))
         (icon (expand-file-name "inherited.png" icon-dir)))
    (unwind-protect
        (progn
          (make-directory child)
          (make-directory parent)
          (make-directory icon-dir)
          (with-temp-file (expand-file-name "index.theme" child)
            (insert "[Icon Theme]\nInherits=parent\n"))
          (with-temp-file icon (insert "not a png"))
          (should (member parent
                          (slothbar-tray-sni--icon-dirs (list child))))
          (should (equal icon
                         (slothbar-tray-sni--find-icon
                          "inherited" (list child)))))
      (delete-directory root t))))

(ert-deftest slothbar-unit-tray-icon-svg ()
  "SVG icons are found and rasterized when rsvg-convert is available."
  (let* ((root (make-temp-file "slothbar-svg-" t))
         (icon-dir (expand-file-name "24x24" root))
         (icon (expand-file-name "svg-icon.svg" icon-dir)))
    (unwind-protect
        (make-directory icon-dir)
        (progn
          (with-temp-file icon
            (insert "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"8\" height=\"8\">"
                    "<rect width=\"8\" height=\"8\" fill=\"#ff0000\"/></svg>"))
          (slothbar-test-write-icon-theme-cache root)
          (should (equal icon
                         (slothbar-tray-sni--find-icon "svg-icon" (list root))))
          (skip-unless (executable-find slothbar-tray-svg-rasterizer))
          (let ((image (slothbar-tray-sni--load-icon "svg-icon" (list root) 4)))
            (should image)
            (should (= 4 (nth 1 image)))))
      (delete-directory root t))))

(ert-deftest slothbar-unit-calendar-modifiers ()
  "Calendar modifier and Roman numeral helpers behave predictably."
  (should (equal "007" (slothbar-calendar-apply-modifiers 7 ?0 3 ?\s t)))
  (should (equal " 7" (slothbar-calendar-apply-modifiers 7 ?_ 2 ?0 t)))
  (should (equal "-0044" (slothbar-calendar-apply-modifiers -44 ?0 4 ?0 t)))
  (should (equal "-00044" (slothbar-calendar-apply-modifiers -44 ?0 5 ?0 t)))
  (should (equal " -44" (slothbar-calendar-apply-modifiers -44 ?_ 4 ?0 t)))
  (should (equal "abc" (slothbar-calendar-apply-modifiers "AbC" ?# nil nil nil)))
  (should (equal "MCMXCIV" (slothbar-calendar-roman-numeral 1994))))

(ert-deftest slothbar-unit-calendar-registry ()
  "Custom calendars resolve tokens and leave unknown directives alone."
  (let ((name 'slothbar-unit-calendar)
        (time (date-to-time "2026-12-05 12:00:00")))
    (unwind-protect
        (progn
          (slothbar-register-calendar
           name
           :resolve-fn
           (lambda (_abs _decoded _time _zone)
             '((?X "AbC" nil nil) (?n 7 ?0 t))))
          (should
           (equal "AbC 007 abc"
                  (slothbar-format-calendar-time-string
                   name "%X %03n %#X" time nil)))
          (should
           (equal (format-time-string "%H:%M" time nil)
                  (slothbar-format-calendar-time-string
                   name "%H:%M" time nil)))
          (should-error
           (slothbar-format-calendar-time-string
            'slothbar-unknown-calendar "%Y" time nil)))
      (remhash name slothbar-calendar-registry))))

(ert-deftest slothbar-unit-calendar-known-dates ()
  "Stable calendar backends agree with known 2026-12-05 conversions."
  (let ((time (date-to-time "2026-12-05 12:00:00")))
    (should (equal "2026-W49-6"
                   (slothbar-format-iso-time-string "%F" time nil)))
    (should (equal "2026-11-22"
                   (slothbar-format-julian-time-string "%Y-%m-%d" time nil)))
    (should (equal "1743-03-26"
                   (slothbar-format-coptic-time-string "%Y-%m-%d" time nil)))
    (should (equal "2019-03-26"
                   (slothbar-format-ethiopic-time-string "%Y-%m-%d" time nil)))
    (should (equal "235-03-15"
                   (slothbar-format-french-time-string "%Y-%m-%d" time nil)))))

(ert-deftest slothbar-unit-calendar-french-decimal-ampm ()
  "French decimal half-day fields reflect decimal hours and AM/PM."
  (let ((midnight (encode-time (list 0 0 0 20 3 2024 nil nil 0)))
        (six (encode-time (list 0 0 6 20 3 2024 nil nil 0)))
        (noon (encode-time (list 0 0 12 20 3 2024 nil nil 0))))
    (should (equal "05| 5|AM|am|00:00:00"
                   (slothbar-format-french-time-string
                    "%02I|%_2l|%p|%P|%T" midnight "UTC")))
    (should (equal "02| 2|AM|am|02:50:00"
                   (slothbar-format-french-time-string
                    "%02I|%_2l|%p|%P|%T" six "UTC")))
    (should (equal "05| 5|PM|pm|05:00:00"
                   (slothbar-format-french-time-string
                    "%02I|%_2l|%p|%P|%T" noon "UTC")))))

(ert-deftest slothbar-unit-calendar-chinese-huangdi-leap ()
  "Chinese New Year years and leap-month dates format correctly."
  (let ((new-years '((2024 2 10 "4721|01|01|Month 1|正月|初一")
                     (2025 1 29 "4722|01|01|Month 1|正月|初一")
                     (2026 2 17 "4723|01|01|Month 1|正月|初一")))
        (leap-months '((2017 7 23 "4714|06|01|Leap Month 6|閏六月|初一|4714-06L-01")
                       (2020 5 23 "4717|04|01|Leap Month 4|閏四月|初一|4717-04L-01")
                       (2023 3 22 "4720|02|01|Leap Month 2|閏二月|初一|4720-02L-01")
                       (2025 7 25 "4722|06|01|Leap Month 6|閏六月|初一|4722-06L-01"))))
    (dolist (case new-years)
      (pcase-let* ((`(,year ,month ,day ,expected) case)
                   (time (date-to-time
                          (format "%04d-%02d-%02d 12:00:00" year month day))))
        (should (equal expected
                       (slothbar-format-chinese-time-string
                        "%Y|%02m|%02d|%B|%h|%D" time nil)))))
    (dolist (case leap-months)
      (pcase-let* ((`(,year ,month ,day ,expected) case)
                   (time (date-to-time
                          (format "%04d-%02d-%02d 12:00:00" year month day))))
        (should (equal expected
                       (slothbar-format-chinese-time-string
                        "%Y|%02m|%02d|%B|%h|%D|%F" time nil))))))

    (should (equal "丙午"
                   (slothbar-format-chinese-time-string
                    "%·" (date-to-time "2026-02-17 12:00:00") nil))))

(ert-deftest slothbar-unit-calendar-chinese-cycle-width ()
  "Chinese cycle %C is a two-digit field and %-C is unpadded."
  (let ((time (date-to-time "2026-02-17 12:00:00")))
    (should (equal "78|78|78"
                   (slothbar-format-chinese-time-string
                    "%C|%-C|%02C" time nil)))))

(ert-deftest slothbar-unit-calendar-bahai-dates ()
  "Bahá'í dates include Naw-Rúz and the Bahá year."
  (let ((calendar-latitude nil)
        (calendar-longitude nil))
    (should (equal "181|01|01|Bahá|Bahá"
                   (slothbar-format-bahai-time-string
                    "%Y|%02m|%02d|%B|%E"
                    (date-to-time "2024-03-20 12:00:00") nil)))
    (should (equal "182|01|01|Bahá|Bahá"
                   (slothbar-format-bahai-time-string
                    "%Y|%02m|%02d|%B|%E"
                    (date-to-time "2025-03-20 12:00:00") nil)))))

(ert-deftest slothbar-unit-calendar-hebrew-gematria ()
  "Hebrew years and days format with Gematria numerals."
  (should (equal "ט״ו" (slothbar-hebrew-gematria 15)))
  (should (equal "ט״ז" (slothbar-hebrew-gematria 16)))
  (should (equal "תשפ״ו" (slothbar-hebrew-gematria-year 5786)))
  (should (equal "תשפ״ו"
                 (slothbar-format-hebrew-time-string
                  "%·" (date-to-time "2025-09-23 12:00:00") nil))))

(ert-deftest slothbar-unit-calendar-view-hebrew ()
  "Hebrew views use RTL rows and select the year style consistently."
  (let* ((slothbar-hebrew-day-style 'arabic)
         (view (slothbar-calendar-view 'hebrew 5786 1)))
    (should (equal "Tishri 5786"
                   (slothbar-calendar-view-title view)))
    (let ((days (delq nil (apply #'append
                                (slothbar-calendar-view-rows view)))))
      (should (equal (number-sequence 1 30)
                     (sort (copy-sequence days) #'<))))
    (should (equal '(5 4 3 2 1 nil nil)
                   (car (slothbar-calendar-view-rows view)))))
  (let* ((slothbar-hebrew-day-style 'gematria)
         (view (slothbar-calendar-view 'hebrew 5786 1)))
    (should (equal "Tishri תשפ״ו"
                   (slothbar-calendar-view-title view)))
    (should (= 7 (slothbar-calendar-view-week-length view)))
    (should (= 0 (slothbar-calendar-view-week-start view)))
    (should (equal "Sha" (aref (slothbar-calendar-view-weekdays view) 0)))
    (should (equal '(5785 12) (slothbar-calendar-view-previous view)))
    (should (equal '(5786 2) (slothbar-calendar-view-next view)))
    (should (= 30 (length (delq nil (apply #'append
                                           (slothbar-calendar-view-rows view))))))))

(ert-deftest slothbar-unit-calendar-current-hebrew ()
  "Hebrew current-date resolution returns civil month order."
  (should (equal '(5786 1)
                 (slothbar-calendar-current-year-month
                  'hebrew (date-to-time "2025-09-23 12:00:00")))))

(ert-deftest slothbar-unit-calendar-hebrew-gematria-days ()
  "The Hebrew view can label day cells with Gematria numerals."
  (let* ((slothbar-hebrew-day-style 'gematria)
         (view (slothbar-calendar-view 'hebrew 5786 1)))
    (should (member "א׳"
                    (delq nil (apply #'append
                                    (slothbar-calendar-view-rows view)))))))

(ert-deftest slothbar-unit-calendar-hebrew-dates ()
  "Hebrew dates include Rosh Hashanah and a leap-month year."
  (let ((calendar-latitude nil)
        (calendar-longitude nil))
    (should (equal "5785|07|01|Tishri|01|"
                   (slothbar-format-hebrew-time-string
                    "%Y|%02m|%02d|%B|%02O|%L"
                    (date-to-time "2024-10-03 12:00:00") nil)))
    (should (equal "5786|07|01|Tishri|01|"
                   (slothbar-format-hebrew-time-string
                    "%Y|%02m|%02d|%B|%02O|%L"
                    (date-to-time "2025-09-23 12:00:00") nil)))
    (should (equal "5784|12|01|Adar I|06|Leap"
                   (slothbar-format-hebrew-time-string
                    "%Y|%02m|%02d|%B|%02O|%L"
                    (date-to-time "2024-02-10 12:00:00") nil)))))

(ert-deftest slothbar-unit-calendar-islamic-dates ()
  "Islamic dates include Ramadan and Eid al-Fitr."
  (let ((calendar-latitude nil)
        (calendar-longitude nil))
    (should (equal "1445|09|01|Ramadan|Al-Ithnayn"
                   (slothbar-format-islamic-time-string
                    "%Y|%02m|%02d|%B|%A"
                    (date-to-time "2024-03-11 12:00:00") nil)))
    (should (equal "1445|10|01|Shawwal|Al-Arba'a"
                   (slothbar-format-islamic-time-string
                    "%Y|%02m|%02d|%B|%A"
                    (date-to-time "2024-04-10 12:00:00") nil)))))

(ert-deftest slothbar-unit-calendar-islamic-arabic-indic ()
  "Islamic %· uses Arabic-Indic digits."
  (should (equal "١٤٤٥" (slothbar-islamic--arabic-indic 1445)))
  (should (equal "١٤٤٥"
                 (slothbar-format-islamic-time-string
                  "%·" (date-to-time "2024-03-11 12:00:00") nil))))

(ert-deftest slothbar-unit-calendar-view-islamic ()
  "Islamic views expose month navigation and selectable digit styles."
  (let ((view (slothbar-calendar-view 'islamic 1445 9)))
    (should (equal "Ramadan 1445"
                   (slothbar-calendar-view-title view)))
    (should (= 7 (slothbar-calendar-view-week-length view)))
    (should (= 0 (slothbar-calendar-view-week-start view)))
    (should (slothbar-calendar-view-rtl view))
    (should (equal "Aha" (aref (slothbar-calendar-view-weekdays view) 0)))
    (should (equal '(1445 8) (slothbar-calendar-view-previous view)))
    (should (equal '(1445 10) (slothbar-calendar-view-next view)))
    (should (equal (number-sequence 1 30)
                   (sort (copy-sequence
                          (delq nil (apply #'append
                                          (slothbar-calendar-view-rows view))))
                         #'<)))
    (should (equal '(nil 1 2 3 4 5 6)
                   (car (slothbar-calendar-view-rows view)))))
  (let* ((slothbar-islamic-day-style 'arabic-indic)
         (view (slothbar-calendar-view 'islamic 1445 9)))
    (should (equal "Ramadan ١٤٤٥"
                   (slothbar-calendar-view-title view)))
    (should (member "١"
                    (delq nil (apply #'append
                                    (slothbar-calendar-view-rows view)))))))

(ert-deftest slothbar-unit-calendar-week-start-preference ()
  "Julian and Islamic views honor a non-Sunday week start."
  (let* ((calendar-week-start-day 6)
         (view (slothbar-calendar-view 'islamic 1445 9)))
    (should (= 6 (slothbar-calendar-view-week-start view)))
    (should (equal "Sab" (aref (slothbar-calendar-view-weekdays view) 6)))
    (should (equal '(nil nil 1 2 3 4 5)
                   (car (slothbar-calendar-view-rows view)))))
  (let* ((calendar-week-start-day 1)
         (view (slothbar-calendar-view 'julian 2026 1)))
    (should (= 1 (slothbar-calendar-view-week-start view)))
    (should (equal "Mon" (aref (slothbar-calendar-view-weekdays view) 1)))
    (should (equal '(nil nil 1 2 3 4 5)
                   (car (slothbar-calendar-view-rows view))))))

(ert-deftest slothbar-unit-calendar-current-islamic ()
  "Islamic current-date resolution returns the Hijri year and month."
  (should (equal '(1445 9)
                 (slothbar-calendar-current-year-month
                  'islamic (date-to-time "2024-03-11 12:00:00")))))

(ert-deftest slothbar-unit-date-mayan-render ()
  "Mayan geometry and rendering produce the hero and cycle sections."
  (let* ((abs (calendar-absolute-from-gregorian '(12 21 2012)))
         (view (slothbar-calendar-view 'mayan abs 0))
         (labels nil)
         (slothbar--bar nil)
         (slothbar-width 0))
    (cl-letf (((symbol-function 'slothbar-menu--text-width)
               (lambda (text) (length (or text ""))))
              ((symbol-function 'slothbar-menu--fill)
               (lambda (&rest _) nil))
              ((symbol-function 'slothbar-menu--render-label)
               (lambda (_frame _width _height _x _y text _color)
                 (push text labels)))
              ((symbol-function 'slothbar--background-color)
               (lambda () (slothbar-color-from-name "#000000")))
              ((symbol-function 'slothbar--foreground-color)
               (lambda () (slothbar-color-from-name "#ffffff"))))
      (pcase-let* ((`(,width ,height ,cell ,row-height)
                    (slothbar-date--calendar-geometry view)))
        (should (> width 0))
        (should (> height 0))
        (should (> cell 0))
        (let ((frame (slothbar-date--calendar-render
                      view width height cell row-height)))
          (should (= (length frame) (* width height 4)))))
      (should (member "Tzolk'in" labels))
      (should (member "Haab'" labels))
      (should (member "Long Count 13.0.0.0.0" labels)))))

(ert-deftest slothbar-unit-calendar-mayan-view ()
  "Mayan views expose the hero, trecena, Haab winal, and Long Count."
  (let* ((abs (calendar-absolute-from-gregorian '(12 21 2012)))
         (view (slothbar-calendar-view 'mayan abs 0))
         (data (slothbar-calendar-view-mayan view)))
    (should (equal "4 Ahau 3 Kankin"
                   (slothbar-calendar-view-title view)))
    (should (= 13 (length (plist-get data :tzolkin))))
    (should (= 3 (plist-get data :tzolkin-current)))
    (should (= 20 (length (plist-get data :haab))))
    (should (= 3 (plist-get data :haab-current)))
    (should (equal "13.0.0.0.0" (plist-get data :long-count)))
    (should (equal '(734857 0) (slothbar-calendar-view-previous view)))
    (should (equal '(734859 0) (slothbar-calendar-view-next view))))
  (should (equal "𝋭.𝋠.𝋠"
                 (slothbar-format-mayan-time-string
                  "%·" (date-to-time "2012-12-21 12:00:00") nil)))
  (let* ((slothbar-mayan-day-style 'mayan)
         (abs (calendar-absolute-from-gregorian '(12 21 2012)))
         (view (slothbar-calendar-view 'mayan abs 0))
         (data (slothbar-calendar-view-mayan view)))
    (should (string-match-p "𝋤 Ahau 𝋣 Kankin"
                            (slothbar-calendar-view-title view)))
    (should (member "𝋠" (plist-get data :haab)))))

(ert-deftest slothbar-unit-calendar-current-mayan ()
  "Mayan current-date resolution returns the absolute Mayan day."
  (let ((abs (calendar-absolute-from-gregorian '(12 21 2012))))
    (should (equal (list abs 0)
                   (slothbar-calendar-current-year-month
                    'mayan (date-to-time "2012-12-21 12:00:00"))))))

(ert-deftest slothbar-unit-calendar-mayan-long-count ()
  "The Mayan Long Count ending the 13th baktun formats correctly."
  (let ((time (date-to-time "2012-12-21 12:00:00")))
    (should (equal "13.0.0.0.0|Kankin|03|4 Ahau"
                   (slothbar-format-mayan-time-string
                    "%L|%B|%02d|%E" time nil)))
    (should (equal "13.00.00.00.00"
                   (slothbar-format-mayan-time-string
                    "%C.%K.%Y.%U.%k" time nil)))
    (should (equal "13.0.0.0.0"
                   (slothbar-format-mayan-time-string
                    "%-C.%-K.%-Y.%-U.%-k" time nil)))))

(ert-deftest slothbar-unit-calendar-persian-nowruz ()
  "Persian Nowruz starts Farvardin of the Solar Hijri year."
  (should (equal "1403|01|01|Farvardin"
                 (slothbar-format-persian-time-string
                  "%Y|%02m|%02d|%B"
                  (date-to-time "2024-03-20 12:00:00") nil)))
  (should (equal "1404|01|01|Farvardin"
                 (slothbar-format-persian-time-string
                  "%Y|%02m|%02d|%B"
                  (date-to-time "2025-03-20 12:00:00") nil))))

(ert-deftest slothbar-unit-calendar-persian-view ()
  "Persian views use Saturday week starts and the Persian year style."
  (let ((view (slothbar-calendar-view 'persian 1404 1)))
    (should (equal "Farvardin 1404"
                   (slothbar-calendar-view-title view)))
    (should (= 6 (slothbar-calendar-view-week-start view)))
    (should (slothbar-calendar-view-rtl view))
    (should (equal "Sha" (aref (slothbar-calendar-view-weekdays view) 6)))
    (should (equal '(1403 12) (slothbar-calendar-view-previous view)))
    (should (equal '(1404 2) (slothbar-calendar-view-next view)))
    (should (= 31 (length (delq nil (apply #'append
                                          (slothbar-calendar-view-rows view)))))))
  (let ((slothbar-persian-day-style 'ext-arabic-indic))
    (let ((view (slothbar-calendar-view 'persian 1404 1)))
      (should (equal "Farvardin ۱۴۰۴"
                     (slothbar-calendar-view-title view)))
      (should (member "۱" (delq nil (apply #'append
                                        (slothbar-calendar-view-rows view)))))))
  (should (equal "۱۴۰۵" (slothbar-persian--ext-arabic-indic 1405)))
  (should (equal "۱۴۰۴"
                 (slothbar-format-persian-time-string
                  "%·" (date-to-time "2025-03-20 12:00:00") nil))))

(ert-deftest slothbar-unit-calendar-persian-leap ()
  "Persian Esfand has 29 or 30 days according to the solar year."
  (should (= 30 (slothbar-persian--month-days 1404 12)))
  (should (= 29 (slothbar-persian--month-days 1403 12))))

(ert-deftest slothbar-unit-calendar-current-persian ()
  "Persian current-date resolution returns the Solar Hijri year and month."
  (should (equal '(1404 1)
                 (slothbar-calendar-current-year-month
                  'persian (date-to-time "2025-03-20 12:00:00")))))

(ert-deftest slothbar-unit-calendar-julian-roman ()
  "Julian Roman style applies to the header year and day cells."
  (let ((slothbar-julian-day-style 'roman))
    (should (equal "XXIX" (slothbar-julian--number-label 29)))
    (should (equal "MMXXVI" (slothbar-julian--number-label 2026)))
    (should (equal "-1" (slothbar-julian--number-label -1))))
  (let ((view (slothbar-calendar-view 'julian 2026 1)))
    (should (equal "January 2026" (slothbar-calendar-view-title view)))
    (should (equal '(2025 12) (slothbar-calendar-view-previous view)))
    (should (equal '(2026 2) (slothbar-calendar-view-next view)))
    (should (equal (number-sequence 1 31)
                   (delq nil (apply #'append
                                   (slothbar-calendar-view-rows view))))))
  (let* ((slothbar-julian-day-style 'roman)
         (view (slothbar-calendar-view 'julian 2026 1)))
    (should (equal "January MMXXVI"
                   (slothbar-calendar-view-title view)))
    (should (member "I"
                    (delq nil (apply #'append
                                    (slothbar-calendar-view-rows view)))))))

(ert-deftest slothbar-unit-date-current-period-rollover ()
  "Opening the current period advances after a day or month boundary."
  (let ((m (slothbar-date-create :calendar 'gregorian))
        (now '(2026 1)))
    (cl-letf (((symbol-function 'slothbar-calendar-current-year-month)
               (lambda (&optional _calendar) now)))
      (slothbar-date--calendar-sync m)
      (should (equal (list (slothbar-date-calendar-year m)
                           (slothbar-date-calendar-month m))
                     '(2026 1)))
      (setq now '(2026 2))
      (slothbar-date--calendar-sync m)
      (should (equal (list (slothbar-date-calendar-year m)
                           (slothbar-date-calendar-month m))
                     '(2026 2)))
      (setf (slothbar-date-calendar-year m) 2025
            (slothbar-date-calendar-month m) 12)
      (setq now '(2026 3))
      (slothbar-date--calendar-sync m)
      (should (equal (list (slothbar-date-calendar-year m)
                           (slothbar-date-calendar-month m))
                     '(2025 12)))))
  (let ((m (slothbar-date-create :calendar 'mayan))
        (now (list 100 0)))
    (cl-letf (((symbol-function 'slothbar-calendar-current-year-month)
               (lambda (&optional _calendar) now)))
      (slothbar-date--calendar-sync m)
      (should (= 100 (slothbar-date-calendar-year m)))
      (setq now (list 101 0))
      (slothbar-date--calendar-sync m)
      (should (= 101 (slothbar-date-calendar-year m))))))

(ert-deftest slothbar-unit-calendar-julian-bissextile ()
  "Julian bissextile numbering repeats 24 and shifts later days."
  (should (= 24 (slothbar-julian--bissextile-day 2024 2 24)))
  (should (= 24 (slothbar-julian--bissextile-day 2024 2 25)))
  (should (= 25 (slothbar-julian--bissextile-day 2024 2 26)))
  (should (= 28 (slothbar-julian--bissextile-day 2024 2 29)))
  (should (= 25 (slothbar-julian--bissextile-day 2023 2 25)))
  (dolist (case '(("2024-03-08" "24|24")
                  ("2024-03-09" "25|24")
                  ("2024-03-10" "26|25")
                  ("2024-03-13" "29|28")))
    (should (equal (cadr case)
                   (slothbar-format-julian-time-string
                    "%d|%f"
                    (date-to-time (concat (car case) " 12:00:00"))
                    nil))))
  (let* ((slothbar-julian-bissextile-display t)
         (view (slothbar-calendar-view 'julian 2024 2))
         (days (delq nil (apply #'append
                                (slothbar-calendar-view-rows view)))))
    (should (= 29 (length days)))
    (should (= 2 (cl-count 24 days)))
    (should-not (memq 29 days))))

(ert-deftest slothbar-unit-calendar-julian-leap ()
  "Julian February has 29 days in years divisible by four."
  (let ((view (slothbar-calendar-view 'julian 2024 2)))
    (should (= 29 (length (delq nil (apply #'append
                                          (slothbar-calendar-view-rows view)))))))
  (let ((view (slothbar-calendar-view 'julian 2023 2)))
    (should (= 28 (length (delq nil (apply #'append
                                          (slothbar-calendar-view-rows view))))))))

(ert-deftest slothbar-unit-calendar-current-julian ()
  "Julian current-date resolution returns the Julian year and month."
  (should (equal '(2026 11)
                 (slothbar-calendar-current-year-month
                  'julian (date-to-time "2026-12-05 12:00:00")))))

(ert-deftest slothbar-unit-calendar-julian-bce ()
  "Julian formatting handles proleptic BCE years."
  (let ((year-1bce
         (encode-time (list 0 0 12 1 1 -1 nil t nil)))
        (year-2bce
         (encode-time (list 0 0 12 1 1 -2 nil t nil)))
        (year-1ce
         (encode-time (list 0 0 12 1 1 1 nil t nil))))
    (should (equal "-0001/01/02"
                   (slothbar-format-julian-time-string
                    "%Y/%m/%d" year-1bce "UTC")))
    (should (equal "-0002/01/02"
                   (slothbar-format-julian-time-string
                    "%Y/%m/%d" year-2bce "UTC")))
    (should (equal "0001/01/03"
                   (slothbar-format-julian-time-string
                    "%Y/%m/%d" year-1ce "UTC")))
    (should (equal "-0001/01/02|2|BCE"
                   (slothbar-format-julian-time-string
                    "%Y/%m/%d|%O|%E" year-1bce "UTC")))
    (should (equal "-0002/01/02|3|BCE"
                   (slothbar-format-julian-time-string
                    "%Y/%m/%d|%O|%E" year-2bce "UTC")))
    (should (equal "0001/01/03|1|CE"
                   (slothbar-format-julian-time-string
                    "%Y/%m/%d|%O|%E" year-1ce "UTC")))
    (should (equal "-0001/01/02|02|-01"
                   (slothbar-format-julian-time-string
                    "%Y/%m/%d|%y|%C" year-1bce "UTC")))
    (should (equal "-0002/01/02|03|-01"
                   (slothbar-format-julian-time-string
                    "%Y/%m/%d|%y|%C" year-2bce "UTC")))
    (should (equal "0001/01/03|01|00"
                   (slothbar-format-julian-time-string
                    "%Y/%m/%d|%y|%C" year-1ce "UTC")))))

(ert-deftest slothbar-unit-calendar-julian-ides ()
  "Julian 15 March 44 BCE matches JDN 1705426 and historical era output."
  (let ((ides (encode-time (list 0 0 12 13 3 -43 nil t nil))))
    (should (equal "Wednesday, March 15, 44 BCE"
                   (slothbar-format-julian-time-string
                    "%A, %B %-d, %O %E" ides "UTC")))
    (should (equal "15 Mar 44 bce"
                   (slothbar-format-julian-time-string
                    "%-d %b %O %#E" ides "UTC")))
    (should (equal "-0043-03-15"
                   (slothbar-format-julian-time-string "%F" ides "UTC")))
    (should (equal "03/15/44"
                   (slothbar-format-julian-time-string "%D" ides "UTC")))
    (should (equal "03/15/-0043"
                   (slothbar-format-julian-time-string "%x" ides "UTC")))))

(ert-deftest slothbar-unit-calendar-F-width-flags ()
  "%F honors width and padding flags for function-backed calendars."
  (let ((chinese (date-to-time "2025-07-25 12:00:00"))
        (julian (date-to-time "2026-12-05 12:00:00")))
    (dolist (case '(("%F" "4722-06L-01")
                    ("%6F" "004722-06L-01")
                    ("%06F" "004722-06L-01")
                    ("%-6F" "4722-06L-01")
                    ("%_6F" "  4722-06L-01")))
      (should (equal (cadr case)
                     (slothbar-format-chinese-time-string
                      (car case) chinese nil))))
    (dolist (case '(("%F" "2026-11-22")
                    ("%6F" "002026-11-22")
                    ("%06F" "002026-11-22")
                    ("%-6F" "2026-11-22")
                    ("%_6F" "  2026-11-22")))
      (should (equal (cadr case)
                     (slothbar-format-julian-time-string
                      (car case) julian nil))))))

(ert-deftest slothbar-unit-calendar-view-iso ()
  "ISO panels expose five weeks, week labels, and cell month metadata."
  (let ((view (slothbar-calendar-view 'iso 2026 1)))
    (should (equal "2026 · W01–W05"
                   (slothbar-calendar-view-title view)))
    (should (= 8 (slothbar-calendar-view-week-length view)))
    (should (equal "Wk" (aref (slothbar-calendar-view-weekdays view) 0)))
    (should (equal "Mon" (aref (slothbar-calendar-view-weekdays view) 1)))
    (should (= 1 (slothbar-calendar-view-first-week view)))
    (should (= 5 (slothbar-calendar-view-week-count view)))
    (should (equal '("W01" 29 30 31 1 2 3 4)
                   (car (slothbar-calendar-view-rows view))))
    (should (equal '(nil 12 12 12 1 1 1 1)
                   (car (slothbar-calendar-view-cell-months view))))
    (should (equal '(2026 6) (slothbar-calendar-view-next view))))
  (let ((view (slothbar-calendar-view 'iso 2025 49)))
    (should (equal "2025-W49 ‥ 2026-W01"
                   (slothbar-calendar-view-title view)))
    (should (equal '(2025 44) (slothbar-calendar-view-previous view)))
    (should (equal '(2026 2) (slothbar-calendar-view-next view)))))

(ert-deftest slothbar-unit-date-calendar-majority-month ()
  "ISO tinting uses the month with the most cells, not the first day."
  (should (= 1 (slothbar-date--calendar-majority-month
                '((nil 12 12 12 1 1 1 1)
                  (nil 1 1 1 1 1 1 1)
                  (nil 1 1 1 1 1 1 1))))
          )
  (should (= 12 (slothbar-date--calendar-majority-month
                 '((nil 12 12 12 12 1 1 1)
                   (nil 12 12 12 12 12 12 12))))))

(ert-deftest slothbar-unit-calendar-iso-current-cell ()
  "ISO panels mark today's date only when it is inside the panel."
  (cl-letf (((symbol-function 'calendar-current-date)
             (lambda () '(12 5 2026))))
    (let ((view (slothbar-calendar-view 'iso 2026 49)))
      (should (equal '(0 . 6)
                     (slothbar-calendar-view-current-cell view))))
    (let ((view (slothbar-calendar-view 'iso 2026 1)))
      (should-not (slothbar-calendar-view-current-cell view)))))

(ert-deftest slothbar-unit-calendar-current-iso ()
  "ISO current-date resolution returns the ISO week-year and week."
  (should (equal '(2026 49)
                 (slothbar-calendar-current-year-month
                  'iso (date-to-time "2026-12-05 12:00:00")))))

(ert-deftest slothbar-unit-calendar-iso-bce ()
  "ISO negative week-years use unsigned %y and signed astronomical %C."
  (let ((year-3bce
         (encode-time (list 0 0 12 1 1 -3 nil t nil)))
        (year-2bce
         (encode-time (list 0 0 12 1 1 -2 nil t nil)))
        (year-1ce
         (encode-time (list 0 0 12 1 1 1 nil t nil))))
    (should (equal "-0003|03|-01"
                   (slothbar-format-iso-time-string
                    "%G|%y|%C" year-3bce "UTC")))
    (should (equal "-0002|02|-01"
                   (slothbar-format-iso-time-string
                    "%G|%y|%C" year-2bce "UTC")))
    (should (equal "0001|01|00"
                   (slothbar-format-iso-time-string
                    "%G|%y|%C" year-1ce "UTC")))))

(ert-deftest slothbar-unit-calendar-literal-percent ()
  "A literal %% survives the custom calendar formatter."
  (let ((julian (date-to-time "2026-12-05 12:00:00"))
        (chinese (date-to-time "2026-02-17 12:00:00")))
    (should (equal "%Y|2026-11-22"
                   (slothbar-format-julian-time-string
                    "%%Y|%F" julian nil)))
    (should (equal "%|2026-W49-6"
                   (slothbar-format-iso-time-string
                    "%%|%F" julian nil)))
    (should (equal "%|4723"
                   (slothbar-format-chinese-time-string
                    "%%|%Y" chinese nil)))))

(ert-deftest slothbar-unit-calendar-registry-loaded ()
  "Every built-in calendar registers a resolver."
  (dolist (name '(bahai chinese coptic ethiopic french hebrew islamic
                  iso julian mayan persian))
    (should (slothbar-calendar-spec-p
             (gethash name slothbar-calendar-registry)))))

(ert-deftest slothbar-unit-calendar-sunset-no-location ()
  "Without location the sunset rollover leaves the instant unchanged."
  (let ((calendar-latitude nil)
        (calendar-longitude nil)
        (time (date-to-time "2026-12-05 12:00:00")))
    (should (eq time (slothbar-calendar-sunset-rollover time nil)))))

(ert-deftest slothbar-unit-calendar-sunset-rollover-dst ()
  "Sunset rollover advances at Amsterdam sunset across standard time and DST."
  (let ((calendar-latitude 52.31)
        (calendar-longitude 4.76)
        (tz "Europe/Amsterdam"))
    (let* ((winter-before
            (encode-time (list 0 15 16 6 12 2026 nil -1 tz)))
           (winter-after
            (encode-time (list 0 45 16 6 12 2026 nil -1 tz)))
           (summer-before
            (encode-time (list 0 40 21 15 7 2026 nil -1 tz)))
           (summer-after
            (encode-time (list 0 10 22 15 7 2026 nil -1 tz))))
      (should (equal "14 Qawl 183"
                     (slothbar-format-bahai-time-string
                      "%e %B %Y" winter-before tz)))
      (should (equal "15 Qawl 183"
                     (slothbar-format-bahai-time-string
                      "%e %B %Y" winter-after tz)))
      (should (equal " 3 Kalimát 183"
                     (slothbar-format-bahai-time-string
                      "%e %B %Y" summer-before tz)))
      (should (equal " 4 Kalimát 183"
                     (slothbar-format-bahai-time-string
                      "%e %B %Y" summer-after tz)))
      (should (equal (format-time-string "%Y-%m-%d" winter-before tz)
                     (format-time-string
                      "%Y-%m-%d"
                      (slothbar-calendar-sunset-rollover winter-before tz)
                      tz)))
      (should (equal "2026-12-07"
                     (format-time-string
                      "%Y-%m-%d"
                      (slothbar-calendar-sunset-rollover winter-after tz)
                      tz)))
      (should (equal (format-time-string "%Y-%m-%d" summer-before tz)
                     (format-time-string
                      "%Y-%m-%d"
                      (slothbar-calendar-sunset-rollover summer-before tz)
                      tz)))
      (should (equal "2026-07-16"
                     (format-time-string
                      "%Y-%m-%d"
                      (slothbar-calendar-sunset-rollover summer-after tz)
                      tz))))))

(ert-deftest slothbar-unit-date-month-grid ()
  "Month grids expose Monday/Sunday starts and month arithmetic."
  (should (equal '((nil nil 1 2 3 4 5)
                    (6 7 8 9 10 11 12)
                    (13 14 15 16 17 18 19)
                    (20 21 22 23 24 25 26)
                    (27 28 29 30 31 nil nil))
                 (slothbar-date--month-grid 2026 12 0)))
  (should (equal '((nil 1 2 3 4 5 6)
                    (7 8 9 10 11 12 13)
                    (14 15 16 17 18 19 20)
                    (21 22 23 24 25 26 27)
                    (28 29 30 31 nil nil nil))
                 (slothbar-date--month-grid 2026 12 1)))
  (should (equal '(2027 1) (slothbar-date--month-shift 2026 12 1)))
  (should (equal '(2025 12) (slothbar-date--month-shift 2026 1 -1))))

(ert-deftest slothbar-unit-popup-opacity-default ()
  "Popup opacity defaults to fully opaque and is in the documented range."
  (should (boundp 'slothbar-popup-opacity))
  (should (<= 0 slothbar-popup-opacity))
  (should (<= slothbar-popup-opacity 1))
  (should (boundp 'slothbar-popup-background-opacity))
  (should (null slothbar-popup-background-opacity))
  (should (boundp 'slothbar-xcb-popup-argb))
  (should slothbar-xcb-popup-argb))

(ert-deftest slothbar-unit-menu-source-over-alpha ()
  "Text and image blends preserve translucent destination alpha."
  (let ((frame (make-string 4 0)))
    (aset frame 3 128)
    (slothbar-menu--blend-image frame 1 1 0 0 (list 1 1 [255 255 255 128]))
    (should (equal (vconcat frame) [170 170 170 191])))
  (let ((frame (make-string 4 0)))
    (aset frame 3 255)
    (slothbar-menu--blend-image frame 1 1 0 0 (list 1 1 [255 255 255 128]))
    (should (equal (vconcat frame) [128 128 128 255]))))

(ert-deftest slothbar-unit-popup-background-opacity-watcher ()
  "Background-opacity changes redraw every active popup."
  (let* ((redraws 0)
         (popup (slothbar-popup--make
                 :redraw-function (lambda () (cl-incf redraws))))
         (slothbar-popup--active (list popup)))
    (slothbar-popup--watch-background-opacity
     'slothbar-popup-background-opacity 0.5 'set nil)
    (should (= redraws 1))
    (slothbar-popup--watch-background-opacity
     'slothbar-popup-background-opacity 0.5 'let nil)
    (should (= redraws 1))))

(ert-deftest slothbar-unit-popup-background-alpha ()
  "Background opacity resolves to an 8-bit alpha value."
  (let ((slothbar-popup-background-opacity nil))
    (should (= 255 (slothbar-popup--background-alpha))))
  (let ((slothbar-popup-background-opacity 0.5))
    (should (= 128 (slothbar-popup--background-alpha))))
  (let ((slothbar-popup-background-opacity 2.0))
    (should (= 255 (slothbar-popup--background-alpha)))))

(ert-deftest slothbar-unit-menu-fill-background-alpha ()
  "Menu background fills honor an explicit alpha byte."
  (let ((frame (make-string 4 0))
        (color (slothbar-color-from-name "red")))
    (slothbar-menu--fill frame 1 1 color 128)
    (should (= 128 (aref frame 3)))))

(ert-deftest slothbar-unit-popup-opacity-watcher ()
  "Opacity changes are forwarded to every active popup backend."
  (let* ((popup (slothbar-popup--make :backend 'fake :state 'state))
         (slothbar-popup--active (list popup))
         (calls nil))
    (cl-letf (((symbol-function 'slothbar-backend-set-popup-opacity)
               (lambda (backend state opacity)
                 (push (list backend state opacity) calls))))
      (slothbar-popup--watch-opacity
       'slothbar-popup-opacity 0.25 'set nil)
      (should (equal calls '((fake state 0.25))))
      (setq calls nil)
      (slothbar-popup--watch-opacity
       'slothbar-popup-opacity 0.25 'let nil)
      (should-not calls))))

(ert-deftest slothbar-unit-wayland-popup-opacity ()
  "Wayland popup conversion applies opacity and premultiplies ARGB."
  (skip-unless (require 'slothbar-backend-wayland nil t))
  (let ((data (make-string 8 0)))
    (aset data 0 255)
    (aset data 3 255)
    (aset data 5 255)
    (aset data 7 128)
    (should (equal (vconcat (slothbar-backend-wayland--rgba->bgra data 1.0))
                   [0 0 255 255 0 128 0 128]))
    (should (equal (vconcat (slothbar-backend-wayland--rgba->bgra data 0.5))
                   [0 0 128 128 0 64 0 64]))))

(ert-deftest slothbar-unit-date-current-day ()
  "The date view records the current day only for the current month."
  (let ((module (slothbar-date-create))
        (slothbar-date-calendar (slothbar-date-calendar (slothbar-date-create))))
    (setf (slothbar-date-calendar module) 'gregorian
          (slothbar-date-calendar-year module) 2026
          (slothbar-date-calendar-month module) 12
          (slothbar-date-calendar-context module) 'gregorian)
    (cl-letf (((symbol-function 'slothbar-calendar-current-year-month)
               (lambda (&rest _) '(2026 12)))
              ((symbol-function 'slothbar-format-calendar-time-string)
               (lambda (&rest _) "08")))
      (should (= 8 (slothbar-calendar-view-current-day
                    (slothbar-date--calendar-view module)))))))

(ert-deftest slothbar-unit-date-week-start-watcher ()
  "Date modules refcount the week-start watcher and refresh open popups."
  (let ((slothbar-date--week-start-subscribers 0)
        (slothbar-date--open-modules nil)
        (added 0)
        (removed 0)
        (refreshed nil)
        (m1 (slothbar-date-create))
        (m2 (slothbar-date-create)))
    (cl-letf (((symbol-function 'add-variable-watcher)
               (lambda (_symbol _function) (cl-incf added)))
              ((symbol-function 'remove-variable-watcher)
               (lambda (_symbol _function) (cl-incf removed)))
              ((symbol-function 'run-at-time)
               (lambda (_delay _repeat function) (funcall function)))
              ((symbol-function 'slothbar-date--calendar-refresh)
               (lambda (module) (push module refreshed))))
      (slothbar-date--subscribe-week-start)
      (slothbar-date--subscribe-week-start)
      (should (= 2 slothbar-date--week-start-subscribers))
      (should (= 1 added))
      (setq slothbar-date--open-modules (list m1 m2))
      (slothbar-date--week-start-changed
       'calendar-week-start-day 1 'set nil)
      (should (equal (list m2 m1) refreshed))
      (setq refreshed nil)
      (slothbar-date--week-start-changed
       'calendar-week-start-day 1 'let nil)
      (should-not refreshed)
      (slothbar-date--unsubscribe-week-start)
      (should (= 1 slothbar-date--week-start-subscribers))
      (slothbar-date--unsubscribe-week-start)
      (should (= 0 slothbar-date--week-start-subscribers))
      (should (= 1 removed)))))

(ert-deftest slothbar-unit-calendar-gregorian-registry ()
  "Gregorian is a first-class calendar with Roman %· output."
  (let ((time (date-to-time "2026-12-05 12:00:00")))
    (should (slothbar-calendar-spec-p
             (gethash 'gregorian slothbar-calendar-registry)))
    (should (equal "MMXXVI"
                   (slothbar-format-gregorian-time-string "%·" time nil)))
    (should (equal "2026|12|05|MMXXVI"
                   (slothbar-format-calendar-time-string
                    'gregorian "%Y|%m|%d|%·" time nil)))))

(ert-deftest slothbar-unit-calendar-view-gregorian ()
  "Gregorian calendar views expose a normalized seven-column grid."
  (let* ((calendar-week-start-day 0)
         (view (slothbar-calendar-view 'gregorian 2026 12)))
    (should (slothbar-calendar-view-p view))
    (should (string-match-p "2026" (slothbar-calendar-view-title view)))
    (should (= 7 (slothbar-calendar-view-week-length view)))
    (should (= 0 (slothbar-calendar-view-week-start view)))
    (should (= 7 (length (slothbar-calendar-view-weekdays view))))
    (should (equal '(2026 11) (slothbar-calendar-view-previous view)))
    (should (equal '(2027 1) (slothbar-calendar-view-next view)))
    (should (equal (slothbar-date--month-grid 2026 12 0)
                   (slothbar-calendar-view-rows view))))
  (let* ((calendar-week-start-day 1)
         (view (slothbar-calendar-view 'gregorian 2026 12)))
    (should (= 1 (slothbar-calendar-view-week-start view)))
    (should (equal "Mon"
                   (aref (slothbar-calendar-view-weekdays view) 1)))
    (should (equal (slothbar-date--month-grid 2026 12 1)
                   (slothbar-calendar-view-rows view))))
  (should-not (slothbar-calendar-view 'no-such-calendar 2026 12)))

(ert-deftest slothbar-unit-date-calendar-view-bahai-current ()
  "A Bahá’í popup view starts from the Bahá’í current year, not Gregorian."
  (let* ((m (slothbar-date-create))
         (current (slothbar-calendar-current-year-month 'bahai)))
    (setf (slothbar-date-calendar m) 'bahai)
    (setf (slothbar-date-calendar-year m) 2026
          (slothbar-date-calendar-month m) 12
          (slothbar-date-calendar-context m) 'gregorian)
    (let ((view (slothbar-date--calendar-view m)))
      (should (string-match-p (number-to-string (nth 0 current))
                              (slothbar-calendar-view-title view)))
      (should-not (string-match-p "2026"
                                  (slothbar-calendar-view-title view))))
      (should (eq 'bahai (slothbar-date-calendar-context m)))))

(ert-deftest slothbar-unit-calendar-view-bahai ()
  "Bahá’í views expose 19-day months, Ayyám-i-Há, and month navigation."
  (let ((view (slothbar-calendar-view 'bahai 181 1)))
    (should (string-match-p "Bahá 181" (slothbar-calendar-view-title view)))
    (should (= 7 (slothbar-calendar-view-week-length view)))
    (should (= 6 (slothbar-calendar-view-week-start view)))
    (should (equal '(180 20) (slothbar-calendar-view-previous view)))
    (should (equal '(181 2) (slothbar-calendar-view-next view)))
    (should (equal (number-sequence 1 19)
                   (delq nil (apply #'append
                                   (slothbar-calendar-view-rows view))))))
  (let ((view (slothbar-calendar-view 'bahai 181 19)))
    (should (string-match-p "Ayyám-i-Há 181"
                            (slothbar-calendar-view-title view)))
    (should (equal '(181 18) (slothbar-calendar-view-previous view)))
    (should (equal '(181 20) (slothbar-calendar-view-next view)))
    (should (memq (length (delq nil (apply #'append
                                            (slothbar-calendar-view-rows view))))
                  '(4 5))))
  (let ((view (slothbar-calendar-view 'bahai 181 20)))
    (should (string-match-p "181" (slothbar-calendar-view-title view)))
    (should (equal '(181 19) (slothbar-calendar-view-previous view)))
    (should (equal '(182 1) (slothbar-calendar-view-next view)))))

(ert-deftest slothbar-unit-calendar-bahai-day-style ()
  "Baha'i views can use Arabic-Indic year and day numerals."
  (let ((slothbar-bahai-day-style 'arabic-indic))
    (let ((view (slothbar-calendar-view 'bahai 181 1)))
      (should (equal "Bahá ١٨١"
                     (slothbar-calendar-view-title view)))
      (should (member "١"
                      (delq nil (apply #'append
                                      (slothbar-calendar-view-rows view))))))
    (should (equal "١٨١" (slothbar-bahai--number-label 181)))))

(ert-deftest slothbar-unit-calendar-view-chinese ()
  "Chinese views expose the header, leap months, and lunar day grids."
  (let ((view (slothbar-calendar-view 'chinese 4723 1)))
    (should (string-match-p "4723 丙午" (slothbar-calendar-view-title view)))
    (should (string-match-p "78/43" (slothbar-calendar-view-title view)))
    (should (string-match-p "正月" (slothbar-calendar-view-title view)))
    (should (string-match-p "M1" (slothbar-calendar-view-title view)))
    (should (= 1 (slothbar-calendar-view-week-start view)))
    (should (equal "Mon"
                   (aref (slothbar-calendar-view-weekdays view) 1)))
    (should (equal '(4722 12) (slothbar-calendar-view-previous view)))
    (should (equal '(4723 2) (slothbar-calendar-view-next view)))
    (should (equal (number-sequence 1 30)
                   (delq nil (apply #'append
                                   (slothbar-calendar-view-rows view))))))
  (let ((view (slothbar-calendar-view 'chinese 4722 6.5)))
    (should (string-match-p "閏六月" (slothbar-calendar-view-title view)))
    (should (string-match-p "Leap M6"
                            (slothbar-calendar-view-title view)))
    (should (equal '(4722 6) (slothbar-calendar-view-previous view)))
    (should (equal '(4722 7) (slothbar-calendar-view-next view)))))

(ert-deftest slothbar-unit-calendar-current-chinese ()
  "Chinese current-date resolution uses the Huangdi year and raw month."
  (should (equal '(4723 1)
                 (slothbar-calendar-current-year-month
                  'chinese (date-to-time "2026-02-17 12:00:00")))))

(ert-deftest slothbar-unit-calendar-chinese-hanzi-days ()
  "The Chinese view can label cells with traditional day names."
  (let* ((slothbar-chinese-day-style 'hanzi)
         (view (slothbar-calendar-view 'chinese 4723 1)))
    (should (equal "初一"
                   (car (delq nil (apply #'append
                                         (slothbar-calendar-view-rows view))))))))

(ert-deftest slothbar-unit-calendar-coptic-epact ()
  "Coptic years use Epact numerals and %· reflects the Era of Martyrs."
  (should (equal "𐋫𐋥" (slothbar-coptic-epact-numeral 25)))
  (should (equal "𐋡𐋠𐋹𐋭𐋣"
                 (slothbar-coptic-epact-numeral 1743)))
  (should (equal "𐋡𐋠𐋹𐋭𐋣"
                 (slothbar-format-coptic-time-string
                  "%·" (date-to-time "2026-12-05 12:00:00") nil))))

(ert-deftest slothbar-unit-calendar-view-coptic ()
  "Coptic views expose 30-day months, epagomenal days, and navigation."
  (let ((view (slothbar-calendar-view 'coptic 1743 3)))
    (should (string-match-p "Hatur 1743" (slothbar-calendar-view-title view)))
    (should (= 7 (slothbar-calendar-view-week-length view)))
    (should (= 0 (slothbar-calendar-view-week-start view)))
    (should (equal '(1743 2) (slothbar-calendar-view-previous view)))
    (should (equal '(1743 4) (slothbar-calendar-view-next view)))
    (should (equal (number-sequence 1 30)
                   (delq nil (apply #'append
                                   (slothbar-calendar-view-rows view))))))
  (let ((view (slothbar-calendar-view 'coptic 1743 13)))
    (should (string-match-p "al-Nasi 1743"
                            (slothbar-calendar-view-title view)))
    (should (equal '(1743 12) (slothbar-calendar-view-previous view)))
    (should (equal '(1744 1) (slothbar-calendar-view-next view)))
    (should (= 6 (length (delq nil (apply #'append
                                          (slothbar-calendar-view-rows view))))))))

(ert-deftest slothbar-unit-calendar-current-coptic ()
  "Coptic current-date resolution returns the Era of Martyrs year and month."
  (should (equal '(1743 3)
                 (slothbar-calendar-current-year-month
                  'coptic (date-to-time "2026-12-05 12:00:00")))))

(ert-deftest slothbar-unit-calendar-coptic-epact-days ()
  "The Coptic view can label day cells with Epact numerals."
  (let* ((slothbar-coptic-day-style 'epact)
         (view (slothbar-calendar-view 'coptic 1743 3)))
    (should (equal "𐋡"
                   (car (delq nil (apply #'append
                                         (slothbar-calendar-view-rows view))))))))

(ert-deftest slothbar-unit-calendar-french-rural ()
  "French rural day names are exposed through %r."
  (should (equal "Jour du Chevreuil"
                 (slothbar-format-french-time-string
                  "%r" (date-to-time "2026-12-05 12:00:00") nil)))
  (should (equal "Jour du Cyprès"
                 (slothbar-format-french-time-string
                  "%r" (date-to-time "2026-12-07 12:00:00") nil))))

(ert-deftest slothbar-unit-calendar-view-french ()
  "French views use Roman-year/rural headers and décade-width rows."
  (let ((view (slothbar-calendar-view 'french 2 1)))
    (should (equal "Vendémiaire II · Jour du Raisin"
                   (slothbar-calendar-view-title view)))
    (should (= 10 (slothbar-calendar-view-week-length view)))
    (should (= 0 (slothbar-calendar-view-week-start view)))
    (should (equal '(1 13) (slothbar-calendar-view-previous view)))
    (should (equal '(2 2) (slothbar-calendar-view-next view)))
    (should (equal (number-sequence 1 30)
                   (delq nil (apply #'append
                                   (slothbar-calendar-view-rows view))))))
  (let ((view (slothbar-calendar-view 'french 3 13)))
    (should (= 6 (length (delq nil (apply #'append
                                          (slothbar-calendar-view-rows view))))))
    (should (equal '(3 12) (slothbar-calendar-view-previous view)))
    (should (equal '(4 1) (slothbar-calendar-view-next view)))))

(ert-deftest slothbar-unit-calendar-current-french ()
  "French current-date resolution returns the Republican year and month."
  (should (equal '(235 3)
                 (slothbar-calendar-current-year-month
                  'french (date-to-time "2026-12-07 12:00:00")))))

(ert-deftest slothbar-unit-calendar-ethiopic-geez ()
  "Ethiopic years use Geʿez numerals and %· reflects the Ethiopic year."
  (should (equal "፩" (slothbar-ethiopic-geez-numeral 1)))
  (should (equal "፳፭" (slothbar-ethiopic-geez-numeral 25)))
  (should (equal "፻" (slothbar-ethiopic-geez-numeral 100)))
  (should (equal "፳፻፲፱" (slothbar-ethiopic-geez-numeral 2019)))
  (should (equal "፳፻፲፱"
                 (slothbar-format-ethiopic-time-string
                  "%·" (date-to-time "2026-12-05 12:00:00") nil))))

(ert-deftest slothbar-unit-calendar-view-ethiopic ()
  "Ethiopic views expose 30-day months, Paguem, and navigation."
  (let ((view (slothbar-calendar-view 'ethiopic 2019 3)))
    (should (string-match-p "Khedar 2019" (slothbar-calendar-view-title view)))
    (should (= 7 (slothbar-calendar-view-week-length view)))
    (should (= 0 (slothbar-calendar-view-week-start view)))
    (should (equal '(2019 2) (slothbar-calendar-view-previous view)))
    (should (equal '(2019 4) (slothbar-calendar-view-next view)))
    (should (equal (number-sequence 1 30)
                   (delq nil (apply #'append
                                   (slothbar-calendar-view-rows view))))))
  (let ((view (slothbar-calendar-view 'ethiopic 2019 13)))
    (should (string-match-p "Paguem 2019"
                            (slothbar-calendar-view-title view)))
    (should (equal '(2019 12) (slothbar-calendar-view-previous view)))
    (should (equal '(2020 1) (slothbar-calendar-view-next view)))
    (should (= 6 (length (delq nil (apply #'append
                                          (slothbar-calendar-view-rows view))))))))

(ert-deftest slothbar-unit-calendar-current-ethiopic ()
  "Ethiopic current-date resolution returns the Ethiopic year and month."
  (should (equal '(2019 3)
                 (slothbar-calendar-current-year-month
                  'ethiopic (date-to-time "2026-12-05 12:00:00")))))

(ert-deftest slothbar-unit-calendar-ethiopic-geez-days ()
  "The Ethiopic view can label day cells with Geʿez numerals."
  (let* ((slothbar-ethiopic-day-style 'geez)
         (view (slothbar-calendar-view 'ethiopic 2019 3)))
    (should (equal "፩"
                   (car (delq nil (apply #'append
                                         (slothbar-calendar-view-rows view))))))))

(ert-deftest slothbar-unit-calendar-current-bahai ()
  "Bahá’í current-date resolution maps Ayyám-i-Há and ‘Alá’ to pseudo-months."
  (should (equal '(181 1)
                 (slothbar-calendar-current-year-month
                  'bahai (date-to-time "2024-03-20 12:00:00"))))
  (should (equal '(180 20)
                 (slothbar-calendar-current-year-month
                  'bahai (date-to-time "2024-03-19 12:00:00")))))

(ert-deftest slothbar-unit-calendar-view-normalize ()
  "Custom view plists normalize with explicit and default geometry."
  (let ((view (slothbar-calendar--normalize-view
               '(:title "Custom" :week-length 10 :week-start 1
                 :rows ((1 2 3 4 5 6 7 8 9 10))))))
    (should (slothbar-calendar-view-p view))
    (should (equal "Custom" (slothbar-calendar-view-title view)))
    (should (= 10 (slothbar-calendar-view-week-length view)))
    (should (= 1 (slothbar-calendar-view-week-start view)))
    (should (equal '((1 2 3 4 5 6 7 8 9 10))
                   (slothbar-calendar-view-rows view)))))

(ert-deftest slothbar-unit-calendar-current-year-month ()
  "Calendar current-date resolution supports Gregorian and custom specs."
  (let ((time (date-to-time "2026-12-07 12:00:00")))
    (should (equal '(2026 12)
                   (slothbar-calendar-current-year-month 'gregorian time)))
    (unwind-protect
        (progn
          (slothbar-register-calendar
           'unit-current-calendar
           :current-fn (lambda (_time _zone) '(42 7)))
          (should (equal '(42 7)
                         (slothbar-calendar-current-year-month
                          'unit-current-calendar time)))
          (should-not (slothbar-calendar-current-year-month
                       'no-such-calendar time)))
      (remhash 'unit-current-calendar slothbar-calendar-registry))))

(ert-deftest slothbar-unit-date-calendar-popup-open ()
  "Opening the date calendar creates a popup and presents the rendered view."
  (let* ((m (slothbar-date-create))
         (bar (slothbar-create :pixel-width 100 :pixel-height 20))
         (popup (slothbar-popup--make :backend 'test :bar bar :state 'state
                                      :x 0 :y 0 :width 100 :height 100))
         (presented nil))
    (setf (slothbar-module-bar m) bar
          (slothbar-date-calendar-year m) 2026
          (slothbar-date-calendar-month m) 12)
    (cl-letf (((symbol-function 'slothbar-date--calendar-geometry)
               (lambda (&rest _) (list 100 100 10 20)))
              ((symbol-function 'slothbar-popup-create)
               (lambda (&rest _) popup))
              ((symbol-function 'slothbar-date--calendar-render)
               (lambda (&rest _) "FRAME"))
              ((symbol-function 'slothbar-popup-present)
               (lambda (_popup frame) (setq presented frame)))
              ((symbol-function 'slothbar-popup-destroy)
               (lambda (&rest _) nil)))
      (should (eq popup (slothbar-date--calendar-open m 0)))
      (should (eq popup (slothbar-date-calendar-popup m)))
      (should (equal "FRAME" presented))
      (slothbar-date--calendar-close m)
      (should-not (slothbar-date-calendar-popup m)))))

(ert-deftest slothbar-unit-date-calendar-click-deferred ()
  "Calendar open is deferred out of the pointer dispatch."
  (let ((m (slothbar-date-create))
        (opened nil))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_delay _repeat function) (funcall function)))
              ((symbol-function 'slothbar-date--calendar-open)
               (lambda (&rest _) (setq opened t))))
      (slothbar-module-click m 3 4 :left)
      (should opened))))

(ert-deftest slothbar-unit-date-calendar-geometry-width ()
  "Calendar geometry uses the widest weekday heading for every column."
  (let ((view (slothbar-calendar--normalize-view
               '(:week-length 10
                 :weekdays ["Sun" "Mon" "Wed" "Thu" "Fri" "Sat"]
                 :rows ((1 2 3 4 5 6 7 8 9 10))))))
    (cl-letf (((symbol-function 'slothbar-menu--text-width)
               (lambda (text) (if (equal text "Wed") 24 10))))
      (pcase-let* ((`(,width _height ,cell _row-height)
                    (slothbar-date--calendar-geometry view)))
        (should (= 10 (slothbar-calendar-view-week-length view)))
        (should (= 24 cell))
        (should (>= width (+ (* 10 cell)
                             (* 2 slothbar-menu-padding))))))))

(ert-deftest slothbar-unit-date-calendar-title-lines ()
  "Wide headers split into two centered lines and truncate with an ellipsis."
  (cl-letf (((symbol-function 'slothbar-menu--text-width)
             (lambda (text) (length text))))
    (let ((lines (slothbar-date--calendar-title-lines
                  "4723 丙午 · 78/43 · Fire Horse · 正月 · Month 1" 18)))
      (should (= 2 (length lines)))
      (should (cl-every (lambda (line) (<= (length line) 18)) lines)))
    (let ((lines (slothbar-date--calendar-title-lines
                  "ABCDEFGHIJKLMNOPQRSTUVWXYZ" 5)))
      (should (= 1 (length lines)))
      (should (string-suffix-p "…" (car lines))))))

(ert-deftest slothbar-unit-date-calendar-render-bottom-row ()
  "The last day row stays inside the rendered frame."
  (let ((positions nil)
        (view (slothbar-calendar--normalize-view
               '(:title "TITLE"
                 :week-length 7
                 :week-start 0
                 :weekdays ["S" "M" "T" "W" "T" "F" "S"]
                 :rows ((1 2 3 4 5 6 7)
                        (8 9 10 11 12 13 14))))))
    (cl-letf (((symbol-function 'slothbar-menu--text-width)
               (lambda (_text) 10))
              ((symbol-function 'slothbar-menu--fill)
               (lambda (&rest _) nil))
              ((symbol-function 'slothbar-menu--render-label)
               (lambda (_frame _width _height x y text _color)
                 (push (cons text y) positions)))
              ((symbol-function 'slothbar--background-color)
               (lambda () (slothbar-color-from-name "#000000")))
              ((symbol-function 'slothbar--foreground-color)
               (lambda () (slothbar-color-from-name "#ffffff"))))
      (slothbar-date--calendar-render view 100 80 10 20))
    (let ((last (cdr (assoc "9" positions))))
      (should last)
      (should (< last 80)))))

(ert-deftest slothbar-unit-date-calendar-column-gap ()
  "Column gaps add space between, but not after, calendar columns."
  (let ((view (slothbar-calendar--normalize-view
               '(:title "T"
                 :week-length 7
                 :week-start 0
                 :weekdays ["S" "M" "T" "W" "T" "F" "S"]
                 :rows ((1 2 3 4 5 6 7)))))
        (slothbar--bar nil)
        (slothbar-width 0))
    (cl-letf (((symbol-function 'slothbar-menu--text-width)
               (lambda (_text) 10)))
      (let ((slothbar-date-calendar-column-gap 0))
        (pcase-let* ((`(,plain-width _height ,cell _row-height)
                      (slothbar-date--calendar-geometry view)))
          (let ((slothbar-date-calendar-column-gap 2))
            (pcase-let* ((`(,gapped-width _height _cell _row-height)
                          (slothbar-date--calendar-geometry view)))
              (should (= (+ plain-width (* 6 2)) gapped-width))
              (should (= cell (slothbar-date--calendar-cell-width view))))))))))

(ert-deftest slothbar-unit-date-calendar-anchor-x ()
  "Calendar popups align to the module's left or right edge."
  (let ((bar (slothbar-create :pixel-width 200)))
    ;; Left-side module: popup left edge at module left.
    (should (= 10 (slothbar-date--calendar-anchor-x bar 10 30 100)))
    ;; Right-side module: popup right edge at module right.
    (should (= 80 (slothbar-date--calendar-anchor-x bar 150 30 100)))))

(ert-deftest slothbar-unit-date-calendar-cycle ()
  "Calendar month navigation uses the normalized view's previous/next."
  (let ((m (slothbar-date-create))
        (refreshed nil))
    (setf (slothbar-date-calendar-year m) 2026
          (slothbar-date-calendar-month m) 12)
    (cl-letf (((symbol-function 'slothbar-date--calendar-refresh)
               (lambda (&rest _) (setq refreshed t))))
      (should (slothbar-date--calendar-cycle m 1))
      (should (equal 2027 (slothbar-date-calendar-year m)))
      (should (equal 1 (slothbar-date-calendar-month m)))
      (should refreshed))))

(ert-deftest slothbar-unit-date-set-current-calendar ()
  "Interactive calendar values are coerced and set the module preference."
  (let ((module (slothbar-date-create)))
    (cl-letf (((symbol-function 'slothbar-module--find-visible-by-name)
               (lambda (_name) module)))
      (slothbar-date-set-current-calendar "julian")
      (should (eq 'julian (slothbar-date-preferred-calendar module)))
      (should (null (slothbar-date-calendar module)))
      (should (slothbar-module-needs-refresh? module))
      (slothbar-date-set-current-calendar 'persian)
      (should (eq 'persian (slothbar-date-preferred-calendar module)))
      (should (null (slothbar-date-calendar module)))
      (setf (slothbar-date-calendar module) 'islamic)
      (slothbar-date-set-current-calendar 'julian)
      (should (eq 'julian (slothbar-date-preferred-calendar module)))
      (should (eq 'islamic (slothbar-date-calendar module))))))

(ert-deftest slothbar-unit-date-cycle-current-format ()
  "The interactive date-format command cycles the selected visible module."
  (let ((m (slothbar-date-create))
        (step nil))
    (cl-letf (((symbol-function 'slothbar-module--find-visible-by-name)
               (lambda (_name) m))
              ((symbol-function 'slothbar-date--cycle-format)
               (lambda (_module arg) (setq step arg))))
      (slothbar-date-cycle-current-format 3)
      (should (= 3 step)))))

(ert-deftest slothbar-unit-date-format-presets ()
  "Date scroll actions cycle and wrap format presets per module."
  (let ((m (slothbar-date-create))
        (slothbar-date-formats '((first . "ONE")
                                 (second . "TWO")
                                 (third . "THREE"))))
    (should (= 0 (slothbar-date-format-index m)))
    (slothbar-module-action m :scroll-down nil nil)
    (should (equal "TWO" (slothbar-module-format m)))
    (should (= 1 (slothbar-date-format-index m)))
    (should (slothbar-module-needs-refresh? m))
    (slothbar-module-action m :scroll-up nil nil)
    (should (equal "ONE" (slothbar-module-format m)))
    (slothbar-module-action m :scroll-up nil nil)
    (should (equal "THREE" (slothbar-module-format m)))
    (should (= 2 (slothbar-date-format-index m)))
    (slothbar-module-action m :scroll-down nil nil)
    (should (equal "ONE" (slothbar-module-format m)))))

(ert-deftest slothbar-unit-date-preset-seasonal-marker ()
  "Every default date preset carries the seasonal zone-color marker."
  (dolist (entry slothbar-date-formats)
    (let ((format (if (consp (cdr entry)) (cadr entry) (cdr entry))))
      (should (string-match-p (regexp-quote "%ζ^;") format)))))

(ert-deftest slothbar-unit-date-calendar-preset ()
  "Calendar presets store a calendar symbol and resolve at format time."
  (let ((m (slothbar-date-create))
        (slothbar-date-formats '((plain . "TIME")
                                 (julian . ("%F" julian)))))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (&rest _) (error "unexpected warning"))))
      (slothbar-module-action m :scroll-down nil nil)
      (should (eq 'julian (slothbar-date-calendar m)))
      (should (string-match-p "[0-9]"
                              (slothbar-date-format-format m)))
      (slothbar-module-action m :scroll-down nil nil)
      (should (null (slothbar-date-calendar m)))
      (should (equal "TIME" (slothbar-date-format-format m)))))
  (let ((m (slothbar-date-create))
        (slothbar-date-formats '((bahai . ("%Y" bahai)))))
    (setf (slothbar-date-calendar-year m) 2026
          (slothbar-date-calendar-month m) 12)
    (slothbar-module-action m :scroll-down nil nil)
    (should (eq 'bahai (slothbar-date-calendar m)))
    (should (null (slothbar-date-calendar-year m)))
    (should (null (slothbar-date-calendar-month m)))))

(ert-deftest slothbar-unit-date-invalid-calendar-warning ()
  "An unknown preset calendar warns, then uses the preferred calendar."
  (let ((m (slothbar-date-create))
        (warnings 0)
        (slothbar-date-formats '((plain . "TIME")
                                 (bad . ("%Y" no-such-calendar))))
        (slothbar-date-preferred-calendar 'gregorian))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (&rest _) (cl-incf warnings))))
      (slothbar-module-action m :scroll-down nil nil)
      (should (= 1 warnings))
      (should (eq 'no-such-calendar (slothbar-date-calendar m)))
      (let ((formatted (slothbar-date-format-format m)))
        (should (and (= 4 (length formatted))
                     (cl-every (lambda (char) (and (>= char ?0) (<= char ?9))) formatted))))
      (should (= 1 warnings)))))

(ert-deftest slothbar-unit-date-preferred-formatter ()
  "The module preferred calendar controls formatting until overridden."
  (let ((m (slothbar-date-create))
        (slothbar-date-preferred-calendar 'persian))
    (setf (slothbar-date-preferred-calendar m) 'julian
          (slothbar-module-format m) "%·")
    (should (string-match-p "[IVX]" (slothbar-date-format-format m)))
    (setf (slothbar-date-calendar m) 'persian)
    (should (string-match-p "[۰-۹]" (slothbar-date-format-format m)))))

(ert-deftest slothbar-unit-date-preferred-calendar-precedence ()
  "Explicit calendar beats module preference, then global preference."
  (let ((m (slothbar-date-create))
        (slothbar-date-preferred-calendar 'bahai))
    (should (eq 'bahai (slothbar-date--select-calendar m)))
    (setf (slothbar-date-preferred-calendar m) 'julian)
    (should (eq 'julian (slothbar-date--select-calendar m)))
    (setf (slothbar-date-calendar m) 'persian)
    (should (eq 'persian (slothbar-date--select-calendar m)))
    (setf (slothbar-date-calendar m) nil)
    (should (eq 'julian (slothbar-date--select-calendar m)))
    (setf (slothbar-date-preferred-calendar m) nil)
    (should (eq 'bahai (slothbar-date--select-calendar m)))
    (setq slothbar-date-preferred-calendar nil)
    (should (eq 'gregorian (slothbar-date--select-calendar m)))))

(ert-deftest slothbar-unit-xcb-bar-geometry ()
  "The XCB backend resolves geometry from each bar."
  (require 'slothbar-backend-xcb)
  (let ((bar (slothbar-create :pixel-width 200
                              :pixel-height 20
                              :x-offset 1080
                              :y-offset 700
                              :bottom t)))
    (should (equal (slothbar-backend-xcb--bar-geometry bar)
                   '(:x 1080 :y 700 :width 200 :height 20 :bottom t))))
  (let ((slothbar-width 500)
        (slothbar-height 30)
        (slothbar-offset-x 4)
        (slothbar-offset-y 5)
        (slothbar-is-bottom t))
    (should (equal (slothbar-backend-xcb--bar-geometry nil)
                   '(:x 4 :y 5 :width 500 :height 30 :bottom t)))))

(ert-deftest slothbar-unit-xcb-bar-struts ()
  "The XCB backend gives each bar struts over its own edge span."
  (require 'slothbar-backend-xcb)
  (let ((slothbar-margin-y 2)
        (top (slothbar-create :pixel-width 200
                              :pixel-height 20
                              :x-offset 0
                              :y-offset 0))
        (end (slothbar-create :pixel-width 200
                              :pixel-height 24
                              :x-offset 1080
                              :y-offset 0))
        (bottom (slothbar-create :pixel-width 300
                                 :pixel-height 20
                                 :x-offset 0
                                 :y-offset 700
                                 :bottom t)))
    (should (equal (slothbar-backend-xcb--bar-struts top 720)
                   '(22 0 0 0 199 0 0)))
    (should (equal (slothbar-backend-xcb--bar-struts end 720)
                   '(26 0 0 1080 1279 0 0)))
    (should (equal (slothbar-backend-xcb--bar-struts bottom 720)
                   '(0 22 0 0 0 0 299)))))

(provide 'slothbar-unit-test)
;;; slothbar-unit-test.el ends here
