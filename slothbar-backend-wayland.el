;;; slothbar-backend-wayland.el --- Wayland display backend for slothbar  -*- lexical-binding: t -*-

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

;; GNU Emacs is free software: you can redistribute it and/or modify it under
;; the terms of the GNU General Public License as published by the Free
;; Software Foundation, either version 3 of the License, or (at your option)
;; any later version.

;; GNU Emacs is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License for
;; more details.

;; You should have received a copy of the GNU General Public License along
;; with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Part of slothbar.
;;
;; A wlr-layer-shell bar rendered into wl_shm buffers.  Glyphs come from
;; fontsloth's A8 rasterizer and are blended into an ARGB8888 frame by
;; `slothbar-text-draw-ops'.  X-specific painting lives in
;; slothbar-render-xcb.el; this backend never needs an X connection.

;;; Code:

(require 'cl-lib)
(require 'cl-print)
(require 'pcase)

;; elwl is optional at package build/load time.  X11 users do not need it;
;; the Wayland backend reports a clear error only when requested.
(defvar slothbar-backend-wayland--elwl-available-p nil)
(defvar slothbar-backend-wayland--elwl-load-error nil)

(condition-case err
    (progn
      (dolist (feature '(elwl
                         elwl-connection
                         elwl-layer-shell
                         elwl-output
                         elwl-protocol
                         elwl-registry
                         elwl-foreign-toplevel
                         elwl-seat
                         elwl-shm
                         elwl-surface
                         elwl-workspace
                         elwl-xdg))
        (unless (require feature nil t)
          (error "Missing elwl component %s" feature)))
      (setq slothbar-backend-wayland--elwl-available-p t))
  (error
   (setq slothbar-backend-wayland--elwl-load-error
         (error-message-string err))))

;; elwl is loaded dynamically when available.  These declarations let the
;; Wayland backend byte-compile in an X-only package.
(declare-function elwl-compositor-create-surface "elwl" (&rest args))
(declare-function elwl-connect "elwl" (&rest args))
(declare-function elwl-disconnect "elwl" (&rest args))
(declare-function elwl-dispatch "elwl" (&rest args))
(declare-function elwl-foreign-toplevel-app-id "elwl" (&rest args))
(declare-function elwl-foreign-toplevel-manager-bind "elwl" (&rest args))
(declare-function elwl-foreign-toplevel-manager-dead-p "elwl" (&rest args))
(declare-function elwl-foreign-toplevel-manager-focused "elwl" (&rest args))
(declare-function elwl-foreign-toplevel-manager-stop "elwl" (&rest args))
(declare-function elwl-foreign-toplevel-title "elwl" (&rest args))
(declare-function elwl-get-registry "elwl" (&rest args))
(declare-function elwl-layer-shell-bind "elwl" (&rest args))
(declare-function elwl-layer-shell-create "elwl" (&rest args))
(declare-function elwl-layer-surface-ack-configure "elwl" (&rest args))
(declare-function elwl-layer-surface-destroy "elwl" (&rest args))
(declare-function elwl-layer-surface-set-anchor "elwl" (&rest args))
(declare-function elwl-layer-surface-set-exclusive-zone "elwl" (&rest args))
(declare-function elwl-layer-surface-set-keyboard-interactivity "elwl" (&rest args))
(declare-function elwl-layer-surface-set-margin "elwl" (&rest args))
(declare-function elwl-layer-surface-get-popup "elwl" (&rest args))
(declare-function elwl-layer-surface-set-size "elwl" (&rest args))
(declare-function elwl-object-add-listener "elwl" (&rest args))
(declare-function elwl-object-version "elwl" (&rest args))
(declare-function elwl-output-geometry "elwl" (&rest args))
(declare-function elwl-output-list "elwl" (&rest args))
(declare-function elwl-output-modes "elwl" (&rest args))
(declare-function elwl-output-name "elwl" (&rest args))
(declare-function elwl-output-object "elwl" (&rest args))
(declare-function elwl-output-p "elwl" (&rest args))
(declare-function elwl-output-scale "elwl" (&rest args))
(declare-function elwl-output-sync "elwl" (&rest args))
(declare-function elwl-output-watch "elwl" (&rest args))
(declare-function elwl-pointer-object "elwl" (&rest args))
(declare-function elwl-pointer-release "elwl" (&rest args))
(declare-function elwl-protocol-load-ext-workspace "elwl" (&rest args))
(declare-function elwl-protocol-load-layer-shell "elwl" (&rest args))
(declare-function elwl-protocol-load-wayland "elwl" (&rest args))
(declare-function elwl-protocol-load-xdg-shell "elwl" (&rest args))
(declare-function elwl-protocol-load-wlr-foreign-toplevel "elwl" (&rest args))
(declare-function elwl-registry-bind "elwl" (&rest args))
(declare-function elwl-registry-find "elwl" (&rest args))
(declare-function elwl-roundtrip "elwl" (&rest args))
(declare-function elwl-seat-bind "elwl" (&rest args))
(declare-function elwl-seat-capabilities "elwl" (&rest args))
(declare-function elwl-seat-get-pointer "elwl" (&rest args))
(declare-function elwl-seat-object "elwl" (&rest args))
(declare-function elwl-seat-release "elwl" (&rest args))
(declare-function elwl-shm-buffer-destroy "elwl" (&rest args))
(declare-function elwl-shm-buffer-free-p "elwl" (&rest args))
(declare-function elwl-shm-buffer-object "elwl" (&rest args))
(declare-function elwl-shm-buffer-p "elwl" (&rest args))
(declare-function elwl-shm-buffer-write "elwl" (&rest args))
(declare-function elwl-shm-create-pool "elwl" (&rest args))
(declare-function elwl-shm-pool-create-buffer "elwl" (&rest args))
(declare-function elwl-shm-pool-destroy "elwl" (&rest args))
(declare-function elwl-shm-pool-p "elwl" (&rest args))
(declare-function elwl-xdg-create-popup "elwl" (&rest args))
(declare-function elwl-xdg-create-positioner "elwl" (&rest args))
(declare-function elwl-xdg-positioner-destroy "elwl" (&rest args))
(declare-function elwl-xdg-positioner-set-anchor "elwl" (&rest args))
(declare-function elwl-xdg-positioner-set-anchor-rect "elwl" (&rest args))
(declare-function elwl-xdg-positioner-set-constraint-adjustment "elwl" (&rest args))
(declare-function elwl-xdg-positioner-set-gravity "elwl" (&rest args))
(declare-function elwl-xdg-positioner-set-reactive "elwl" (&rest args))
(declare-function elwl-xdg-positioner-set-size "elwl" (&rest args))
(declare-function elwl-xdg-popup-configured-p "elwl" (&rest args))
(declare-function elwl-xdg-popup-destroy "elwl" (&rest args))
(declare-function elwl-xdg-popup-done-p "elwl" (&rest args))
(declare-function elwl-xdg-shell-bind "elwl" (&rest args))
(declare-function elwl-layer-surface-for-surface "elwl" (surface))
(declare-function elwl-layer-surface-request-configure "elwl" (layer-surface))
(declare-function elwl-surface-attach "elwl" (&rest args))
(declare-function elwl-surface-unmap "elwl" (surface))
(declare-function elwl-layer-surface-ack-latest "elwl" (layer-surface serial))
(declare-function elwl-surface-commit "elwl" (&rest args))
(declare-function elwl-surface-destroy "elwl" (&rest args))
(declare-function elwl-surface-present "elwl" (&rest args))
(declare-function elwl-surface-set-buffer-scale "elwl" (&rest args))
(declare-function elwl-workspace-manager-bind "elwl" (&rest args))
(declare-function elwl-workspace-manager-dead "elwl" (&rest args))
(declare-function elwl-workspace-manager-done "elwl" (&rest args))
(declare-function elwl-workspace-manager-stop "elwl" (&rest args))
(declare-function slothbar-popup-dispatch-motion "slothbar-popup" (backend surface x y))
(declare-function slothbar-popup-dispatch-button "slothbar-popup" (backend surface x y button))
(declare-function slothbar-popup-dispatch-done "slothbar-popup" (backend state))

(require 'fontsloth)
(require 'fontsloth-layout)

(require 'slothbar)
(require 'slothbar-backend)
(require 'slothbar-color)
(require 'slothbar-draw-op)
(require 'slothbar-font)
(require 'slothbar-log)
(require 'slothbar-module)
(require 'slothbar-popup)

(defcustom slothbar-wayland-hide-style 'offset
  "How the Wayland backend hides a bar.
`offset' keeps the layer surface mapped and moves it off its output by
its own height plus margins, releasing the exclusive zone.  Hiding and
showing are then plain state commits, which works on compositors that do
not restore a layer surface reliably after an unmap commit.
`unmap' detaches the surface buffer and remaps on show, reapplying the
layer state and waiting for the compositor's configure first."
  :type '(choice (const offset) (const unmap))
  :group 'slothbar)

(cl-defstruct
    (slothbar-backend-wayland
     (:include slothbar-backend)
     (:constructor slothbar-backend-wayland--make)
     (:copier nil))
  "A Wayland layer-shell display backend."
  connection
  registry
  compositor
  shm
  layer-shell
  xdg-wm
  outputs
  scale-watched
  ext-workspace-manager
  foreign-toplevel-manager
  seat
  pointer
  pointer-surface
  pointer-x
  pointer-y
  (glyph-cache (make-hash-table :test 'equal) :type 'hash-table))

(cl-defstruct
    (slothbar-backend-wayland-surface
     (:constructor slothbar-backend-wayland-surface--make)
     (:copier nil))
  "Per-bar Wayland layer surface and frame state."
  backend
  bar
  output
  surface
  layer-surface
  (scale 1 :type 'integer)
  (logical-width 0 :type 'integer)
  (logical-height 0 :type 'integer)
  (frame-width 0 :type 'integer)
  (frame-height 0 :type 'integer)
  (frame-stride 0 :type 'integer)
  (configured-serial nil)
  (rendered nil)
  (presented nil)
  (hidden nil)
  (pending nil)
  pool
  buffers
  retired
  frame
  (module-ops (make-hash-table :test 'eq) :type 'hash-table))

(cl-defstruct
    (slothbar-backend-wayland-popup
     (:constructor slothbar-backend-wayland-popup--make)
     (:copier nil))
  "A Wayland xdg popup anchored to a slothbar bar."
  backend
  bar
  surface
  xdg-popup
  positioner
  width
  height
  scale
  (configured nil)
  (done nil)
  pool
  buffers
  frame)

(cl-defmethod cl-print-object
    ((surface slothbar-backend-wayland-surface) stream)
  "Print SURFACE compactly to STREAM for use in Help and `cl-prin1'."
  (let ((output (slothbar-backend-wayland-surface-output surface)))
    (slothbar--print-object-fields
     stream "#<slothbar-surface"
     (list
      (format "output=%S"
              (if (and output (fboundp 'elwl-output-p)
                       (elwl-output-p output))
                  (elwl-output-name output)
                output))
      (format "scale=%s" (slothbar-backend-wayland-surface-scale surface))
      (format "logical=%dx%d"
              (slothbar-backend-wayland-surface-logical-width surface)
              (slothbar-backend-wayland-surface-logical-height surface))
      (format "frame=%dx%d"
              (slothbar-backend-wayland-surface-frame-width surface)
              (slothbar-backend-wayland-surface-frame-height surface))
      (format "visible=%S"
              (slothbar-visible
               (slothbar-backend-wayland-surface-bar surface)))))))

(defun slothbar-backend-wayland-create ()
  "Create an unopened Wayland backend."
  (unless slothbar-backend-wayland--elwl-available-p
    (user-error
     "Slothbar's Wayland backend requires elwl: %s"
     (or slothbar-backend-wayland--elwl-load-error
         "elwl is not installed or not loadable")))
  (slothbar-backend-wayland--make :kind 'wayland))

(cl-defmethod slothbar-backend-supports-p
  ((backend slothbar-backend-wayland) feature)
  "Return t if the Wayland BACKEND supports FEATURE."
  (or (memq feature '(surface exclusive-zone layer-shell buffer-scale popup))
      (and (eq feature 'pointer-input)
           (slothbar-backend-wayland-pointer backend))
      (and (eq feature 'ext-workspace)
           (slothbar-backend-ext-workspace-manager backend))
      (and (eq feature 'focused-window)
           (let ((manager
                  (slothbar-backend-wayland-foreign-toplevel-manager backend)))
             (and manager
                  (not (elwl-foreign-toplevel-manager-dead-p manager)))))))

(defun slothbar-backend-wayland--bar-for-pointer (backend)
  "Return BACKEND's bar under the pointer, if any."
  (cl-find-if
   (lambda (bar)
     (let ((state (slothbar-surface bar)))
       (and state
            (eq (slothbar-backend-wayland-pointer-surface backend)
                (slothbar-backend-wayland-surface-surface state)))))
   (slothbar-backend-bars backend)))

(defun slothbar-backend-wayland--pointer-motion (backend x y)
  "Dispatch pointer motion at X,Y on BACKEND over a bar or popup."
  (if-let* ((bar (slothbar-backend-wayland--bar-for-pointer backend)))
      (condition-case err
          (run-hook-with-args
           'slothbar-backend-pointer-motion-hook
           backend bar
           (and x (round x))
           (and y (round y)))
        (error
         (slothbar--log-debug* "pointer motion hook error: %S" err)))
    (when (fboundp 'slothbar-popup-dispatch-motion)
      (slothbar-popup-dispatch-motion
       backend (slothbar-backend-wayland-pointer-surface backend)
       (and x (round x)) (and y (round y))))))

(defun slothbar-backend-wayland--ensure-pointer (backend)
  "Create BACKEND's pointer when the seat advertises one."
  (let ((seat (slothbar-backend-wayland-seat backend)))
    (when (and seat
               (memq 'pointer (elwl-seat-capabilities seat))
               (null (slothbar-backend-wayland-pointer backend)))
      (let ((pointer (elwl-seat-get-pointer seat)))
        (setf (slothbar-backend-wayland-pointer backend) pointer)
        (elwl-object-add-listener
         (elwl-pointer-object pointer) 'enter
         (lambda (_object arguments)
           (setf (slothbar-backend-wayland-pointer-surface backend)
                 (alist-get 'surface arguments)
                 (slothbar-backend-wayland-pointer-x backend)
                 (alist-get 'surface-x arguments)
                 (slothbar-backend-wayland-pointer-y backend)
                 (alist-get 'surface-y arguments))
           (slothbar-backend-wayland--pointer-motion
            backend
            (slothbar-backend-wayland-pointer-x backend)
            (slothbar-backend-wayland-pointer-y backend))))
        (elwl-object-add-listener
         (elwl-pointer-object pointer) 'motion
         (lambda (_object arguments)
           (setf (slothbar-backend-wayland-pointer-x backend)
                 (alist-get 'surface-x arguments)
                 (slothbar-backend-wayland-pointer-y backend)
                 (alist-get 'surface-y arguments))
           (slothbar-backend-wayland--pointer-motion
            backend
            (slothbar-backend-wayland-pointer-x backend)
            (slothbar-backend-wayland-pointer-y backend))))
        (elwl-object-add-listener
         (elwl-pointer-object pointer) 'leave
         (lambda (_object _arguments)
           (slothbar-backend-wayland--pointer-motion backend nil nil)
           (setf (slothbar-backend-wayland-pointer-surface backend) nil)))
        (elwl-object-add-listener
         (elwl-pointer-object pointer) 'button
         (lambda (_object arguments)
           (slothbar-backend-wayland--pointer-button
            backend arguments)))
        (elwl-object-add-listener
         (elwl-pointer-object pointer) 'axis
         (lambda (_object arguments)
           (slothbar-backend-wayland--pointer-axis
            backend arguments)))))))

(defun slothbar-backend-wayland--pointer-axis (backend arguments)
  "Dispatch a vertical pointer axis event from ARGUMENTS on BACKEND."
  (let ((axis (alist-get 'axis arguments))
        (value (alist-get 'value arguments)))
    (when (and (or (null axis) (memq axis '(vertical vertical-scroll 0)))
               (numberp value)
               (/= value 0))
      (when-let* ((bar (slothbar-backend-wayland--bar-for-pointer backend)))
        (let ((action (if (> value 0) :scroll-down :scroll-up)))
          (condition-case err
              (run-hook-with-args
               'slothbar-backend-pointer-button-hook
               backend bar
               (round (or (slothbar-backend-wayland-pointer-x backend) 0))
               (round (or (slothbar-backend-wayland-pointer-y backend) 0))
               action)
            (error
             (slothbar--log-debug*
              "pointer axis hook error: %S" err))))))))

(defun slothbar-backend-wayland--pointer-button (backend arguments)
  "Dispatch a pointer button event from ARGUMENTS on BACKEND."
  (when (or (eq (alist-get 'state arguments) 'pressed)
            (eql (alist-get 'state arguments) 1))
    (let* ((button (pcase (alist-get 'button arguments)
                     (272 :left)
                     (273 :right)
                     (274 :middle)))
           (x (round (or (slothbar-backend-wayland-pointer-x backend) 0)))
           (y (round (or (slothbar-backend-wayland-pointer-y backend) 0)))
           (bar (slothbar-backend-wayland--bar-for-pointer backend)))
      (when button
        (if bar
            (condition-case err
                (run-hook-with-args
                 'slothbar-backend-pointer-button-hook
                 backend bar x y button)
              (error
               (slothbar--log-debug*
                "pointer button hook error: %S" err)))
          (when (fboundp 'slothbar-popup-dispatch-button)
            (slothbar-popup-dispatch-button
             backend (slothbar-backend-wayland-pointer-surface backend)
             x y button)))))))

(cl-defmethod slothbar-backend-focused-window
  ((backend slothbar-backend-wayland))
  "Return the focused Wayland BACKEND toplevel's title and app-id."
  (let* ((manager
          (slothbar-backend-wayland-foreign-toplevel-manager backend))
         (toplevel (and manager
                        (elwl-foreign-toplevel-manager-focused manager))))
    (when toplevel
      (list :title (elwl-foreign-toplevel-title toplevel)
            :app-id (elwl-foreign-toplevel-app-id toplevel)
            :icon nil))))

(cl-defmethod slothbar-backend-ext-workspace-manager
  ((backend slothbar-backend-wayland))
  "Return the live ext-workspace manager for BACKEND, if any."
  (let ((manager (slothbar-backend-wayland-ext-workspace-manager backend)))
    (and manager
         (not (elwl-workspace-manager-dead manager))
         manager)))

(cl-defmethod slothbar-backend-output ((backend slothbar-backend-wayland))
  "Return BACKEND's selected Wayland output object.
The bar may hold either a resolved `elwl-output' or the output name from
its configuration; resolve names against the backend's output list."
  (let ((output (and slothbar--bar (slothbar-output slothbar--bar))))
    (cond
     ((elwl-output-p output) (elwl-output-object output))
     ((stringp output)
      (let ((found (cl-find output
                            (slothbar-backend-wayland-outputs backend)
                            :key #'elwl-output-name :test #'equal)))
        (and found (elwl-output-object found))))
     (t nil))))

(cl-defmethod slothbar-backend-output-name
    ((backend slothbar-backend-wayland) output)
  "Return OUTPUT's wl_output name in BACKEND."
  (cond
   ((elwl-output-p output) (elwl-output-name output))
   ((and (fboundp 'elwl-object-p) (elwl-object-p output))
    (let ((wrapped (cl-find output
                            (slothbar-backend-wayland-outputs backend)
                            :key #'elwl-output-object :test #'eq)))
      (and wrapped (elwl-output-name wrapped))))
   ((stringp output) output)
   (t nil)))

(cl-defmethod slothbar-backend-output-names ((backend slothbar-backend-wayland))
  "Return the names of BACKEND's connected outputs."
  (delq nil
        (mapcar #'elwl-output-name
                (slothbar-backend-wayland-outputs backend))))

;;; Colors and pixels

(defun slothbar-backend-wayland--color-vector (color)
  "Return an 8-bit (B G R A) vector for COLOR."
  (let ((color (or color
                   (slothbar-color-from-plist '(:red 0 :green 0 :blue 0))))
        (vector (make-vector 4 255)))
    (aset vector 0 (logand #xff (ash (slothbar-color-rgb-blue color) -8)))
    (aset vector 1 (logand #xff (ash (slothbar-color-rgb-green color) -8)))
    (aset vector 2 (logand #xff (ash (slothbar-color-rgb-red color) -8)))
    (aset vector 3 (logand #xff (ash (slothbar-color-rgb-alpha color) -8)))
    vector))

(defun slothbar-backend-wayland--pixel (color)
  "Return one opaque little-endian BGRA pixel for COLOR."
  (let ((v (slothbar-backend-wayland--color-vector color)))
    (unibyte-string (aref v 0) (aref v 1) (aref v 2) 255)))

(defun slothbar-backend-wayland--row (width color)
  "Return WIDTH pixels of COLOR as a unibyte BGRA row."
  (let ((pixel (slothbar-backend-wayland--pixel color)))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (dotimes (_ width) (insert pixel))
      (buffer-string))))

(defun slothbar-backend-wayland--blank-frame (surface)
  "Return a background-filled frame for SURFACE."
  (let* ((width (slothbar-backend-wayland-surface-frame-width surface))
         (height (slothbar-backend-wayland-surface-frame-height surface))
         (row (slothbar-backend-wayland--row
               width (slothbar--background-color))))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (dotimes (_ height) (insert row))
      (buffer-string))))

(defun slothbar-backend-wayland--clear-frame (surface frame)
  "Clear FRAME in place with SURFACE's background color."
  (let* ((width (slothbar-backend-wayland-surface-frame-width surface))
         (height (slothbar-backend-wayland-surface-frame-height surface))
         (stride (slothbar-backend-wayland-surface-frame-stride surface))
         (row (slothbar-backend-wayland--row
               width (slothbar--background-color))))
    (dotimes (y height)
      (store-substring frame (* y stride) row))
    frame))

(defun slothbar-backend-wayland--fill-rect
    (frame stride x y width height color)
  "Fill a rectangle in FRAME with COLOR.
FRAME a unibyte BGRA frame
STRIDE bytes per row
X, Y, WIDTH, HEIGHT the rectangle in buffer pixels
COLOR a `slothbar-color-rgb'"
  (when (and (> width 0) (> height 0))
    (let* ((frame-width (/ stride 4))
           (frame-height (/ (length frame) stride))
           (left (max 0 x))
           (right (min frame-width (+ x width)))
           (visible-width (- right left)))
      (when (> visible-width 0)
        (let* ((row (slothbar-backend-wayland--row width color))
               (start (* 4 (- left x)))
               (row (substring row start (+ start (* 4 visible-width)))))
          (dotimes (row-index height)
            (let ((draw-y (+ y row-index)))
              (when (and (>= draw-y 0) (< draw-y frame-height))
                (store-substring frame
                                 (+ (* draw-y stride) (* left 4))
                                 row)))))))))

(defun slothbar-backend-wayland--blend-glyph
    (frame stride frame-width frame-height fg bg left top pixmap width height)
  "Blend a WIDTH x HEIGHT A8 glyph PIXMAP into FRAME.
FRAME-WIDTH and FRAME-HEIGHT are the bounds of FRAME.
STRIDE is the Y factor for the PIXMAP index.
FG and BG are 8-bit (B G R A) vectors.  LEFT and TOP are buffer pixels."
  (dotimes (row height)
    (let ((y (+ top row)))
      (when (and (>= y 0) (< y frame-height))
        (dotimes (col width)
          (let ((x (+ left col))
                (alpha (aref pixmap (+ col (* row width)))))
            (when (and (> alpha 0) (>= x 0) (< x frame-width))
              (let* ((index (+ (* y stride) (* x 4)))
                     (source-alpha (/ (* alpha (aref fg 3)) 255))
                     (inverse (- 255 source-alpha)))
                (aset frame index
                      (/ (+ (* (aref fg 0) source-alpha)
                            (* (aref bg 0) inverse))
                         255))
                (aset frame (1+ index)
                      (/ (+ (* (aref fg 1) source-alpha)
                            (* (aref bg 1) inverse))
                         255))
                (aset frame (+ index 2)
                      (/ (+ (* (aref fg 2) source-alpha)
                            (* (aref bg 2) inverse))
                         255))
                (aset frame (+ index 3) 255)))))))))

;;; Glyph rasterization

(defun slothbar-backend-wayland--glyph (backend font-path glyph-id px scale)
  "Return a cached `fontsloth-metrics+pixmap' for GLYPH-ID in BACKEND.
FONT-PATH is the selected font path; PX is the logical pixel size and SCALE
the output buffer scale."
  (let ((key (list font-path glyph-id px scale)))
    (or (gethash key (slothbar-backend-wayland-glyph-cache backend))
        (let ((font (and font-path (fontsloth-load-font font-path))))
          (when font
            (let ((entry (fontsloth-font-rasterize
                          font glyph-id (* px scale))))
              (when entry
                (puthash key entry
                         (slothbar-backend-wayland-glyph-cache backend)))
              entry))))))

(defun slothbar-backend-wayland--glyph-top
    (glyph-y raster-height scale module-y)
  "Return the buffer-space top of a glyph.
GLYPH-Y is fontsloth's negative baseline offset, RASTER-HEIGHT the scaled
glyph bitmap height, SCALE the output scale, and MODULE-Y the module's
placement."
  (- (* scale module-y)
     (round (* scale glyph-y))
     raster-height))

(defun slothbar-backend-wayland--draw-ops
    (surface module ops module-x module-y)
  "Draw MODULE's OPS into SURFACE at MODULE-X, MODULE-Y."
  (let* ((backend (slothbar-backend-wayland-surface-backend surface))
         (scale (slothbar-backend-wayland-surface-scale surface))
         (frame (slothbar-backend-wayland-surface-frame surface))
         (stride (slothbar-backend-wayland-surface-frame-stride surface))
         (frame-width (slothbar-backend-wayland-surface-frame-width surface))
         (frame-height (slothbar-backend-wayland-surface-frame-height surface))
         (colors (slothbar-module-colors module))
         (bg (slothbar-backend-wayland--color-vector
              (or (slothbar-module-rgb-background-color colors)
                  (slothbar--background-color)))))
    (dolist (op ops)
      (let ((fg (slothbar-backend-wayland--color-vector
                 (slothbar-draw-op-color op))))
        (dolist (pos (slothbar-draw-op-glyph-positions op))
          (when (fontsloth-layout-glyph-position-p pos)
            (pcase-let* (((cl-struct
                           fontsloth-layout-glyph-position
                           key x y (user-data font-data)
                           (font-index font-index)) pos)
                         ((cl-struct
                           fontsloth-layout-glyph-raster-config
                           glyph-id px) key)
                         (font-path
                          (if (listp font-data)
                              (nth font-index font-data)
                            (slothbar-font-find font-data)))
                         (entry (slothbar-backend-wayland--glyph
                                 backend font-path glyph-id px scale)))
              (when entry
                (pcase-let* (((cl-struct
                               fontsloth-metrics+pixmap metrics pixmap) entry)
                             ((cl-struct fontsloth-metrics
                                         width height) metrics)
                             (left (truncate (* scale (+ module-x x))))
                             (top (slothbar-backend-wayland--glyph-top
                                   y height scale module-y)))
                  (slothbar-backend-wayland--blend-glyph
                   frame stride frame-width frame-height fg bg
                   left top pixmap width height))))))))))

(defun slothbar-backend-wayland--draw-module
    (surface module placement-x placement-y)
  "Draw MODULE into SURFACE at PLACEMENT-X, PLACEMENT-Y."
  (let* ((scale (slothbar-backend-wayland-surface-scale surface))
         (width (* scale (slothbar-module-width module)))
         (height (* scale (slothbar-backend-wayland-surface-logical-height surface)))
         (colors (slothbar-module-colors module))
         (background (or (slothbar-module-rgb-background-color colors)
                         (slothbar--background-color))))
    (slothbar-backend-wayland--fill-rect
     (slothbar-backend-wayland-surface-frame surface)
     (slothbar-backend-wayland-surface-frame-stride surface)
     (* scale placement-x) (* scale placement-y)
     width height background)
    (slothbar-backend-wayland--draw-ops
     surface module
     (gethash module (slothbar-backend-wayland-surface-module-ops surface))
     placement-x placement-y)
    (slothbar-backend-wayland--draw-images
     surface module placement-x placement-y)))

(defun slothbar-backend-wayland--blend-image
    (frame stride frame-width frame-height left top width height data)
  "Blend a WIDTH x HEIGHT RGBA image into FRAME.
FRAME-WIDTH and FRAME-HEIGHT are the bounds of FRAME.
STRIDE is the Y factor for the PIXMAP index.
DATA contains straight-alpha RGBA bytes.  LEFT and TOP are buffer pixels."
  (dotimes (row height)
    (let ((y (+ top row)))
      (when (and (>= y 0) (< y frame-height))
        (dotimes (col width)
          (let ((x (+ left col)))
            (when (and (>= x 0) (< x frame-width))
              (let* ((src (+ (* row width 4) (* col 4)))
                     (alpha (aref data (+ src 3))))
                (when (> alpha 0)
                  (let* ((index (+ (* y stride) (* x 4)))
                         (inverse (- 255 alpha)))
                    ;; DATA is straight RGBA, while the frame is BGRA.
                    (aset frame index
                          (/ (+ (* (aref data (+ src 2)) alpha)
                                (* (aref frame index) inverse))
                             255))
                    (aset frame (1+ index)
                          (/ (+ (* (aref data (1+ src)) alpha)
                                (* (aref frame (1+ index)) inverse))
                             255))
                    (aset frame (+ index 2)
                          (/ (+ (* (aref data src) alpha)
                                (* (aref frame (+ index 2)) inverse))
                             255))
                    (aset frame (+ index 3) 255)))))))))))

(defun slothbar-backend-wayland--scale-image
    (data width height new-width new-height)
  "Scale straight RGBA DATA from WIDTH x HEIGHT to NEW-WIDTH x NEW-HEIGHT."
  (if (and (= width new-width) (= height new-height))
      data
    (let ((out (make-string (* new-width new-height 4) 0)))
      (dotimes (y new-height)
        (let ((sy (min (1- height)
                       (floor (/ (* y height) (float new-height))))))
          (dotimes (x new-width)
            (let* ((sx (min (1- width)
                            (floor (/ (* x width) (float new-width)))))
                   (source (* (+ sx (* sy width)) 4))
                   (target (* (+ x (* y new-width)) 4)))
              (dotimes (n 4)
                (aset out (+ target n) (aref data (+ source n))))))))
      out)))

(defun slothbar-backend-wayland--draw-images
    (surface module placement-x placement-y)
  "Draw MODULE's image placements into SURFACE."
  (let* ((scale (slothbar-backend-wayland-surface-scale surface))
         (frame (slothbar-backend-wayland-surface-frame surface))
         (stride (slothbar-backend-wayland-surface-frame-stride surface))
         (frame-width (slothbar-backend-wayland-surface-frame-width surface))
         (frame-height (slothbar-backend-wayland-surface-frame-height surface)))
    (dolist (image (slothbar-module-images module))
      (pcase-let ((`(,x ,y ,width ,height ,data) image))
        (let* ((buffer-width (truncate (* scale width)))
               (buffer-height (truncate (* scale height)))
               (buffer-data
                (slothbar-backend-wayland--scale-image
                 data width height buffer-width buffer-height)))
          (slothbar-backend-wayland--blend-image
           frame stride frame-width frame-height
           (truncate (* scale (+ placement-x x)))
           (truncate (* scale (+ placement-y y)))
           buffer-width buffer-height buffer-data))))))

(defun slothbar-backend-wayland--damage-intersects-p (x width damage)
  "Return non-nil when X..X+WIDTH intersects one of DAMAGE's spans."
  (or (null damage)
      (cl-some (lambda (span)
                 (and (< (car span) (+ x width))
                      (> (cadr span) x)))
               damage)))

(defun slothbar-backend-wayland--compose-frame (surface layout damage)
  "Compose LAYOUT into SURFACE's frame, redrawing DAMAGE spans.
When DAMAGE is nil, clear and redraw the whole frame."
  (let* ((existing (slothbar-backend-wayland-surface-frame surface))
         (frame (or existing
                    (slothbar-backend-wayland--blank-frame surface)))
         (full (or (null damage)
                   (null existing)
                   (not (slothbar-backend-wayland-surface-rendered surface))))
         (scale (slothbar-backend-wayland-surface-scale surface))
         (stride (slothbar-backend-wayland-surface-frame-stride surface))
         (height (slothbar-backend-wayland-surface-frame-height surface)))
    (if full
        (slothbar-backend-wayland--clear-frame surface frame)
      (dolist (span damage)
        (slothbar-backend-wayland--fill-rect
         frame stride
         (truncate (* scale (car span))) 0
         (truncate (* scale (- (cadr span) (car span)))) height
         (slothbar--background-color))))
    (dolist (placement layout)
      (pcase-let ((`((,x ,y) ,module) placement))
        (when (and (slothbar-module-p module)
                   (slothbar-backend-wayland--damage-intersects-p
                    x (slothbar-module-width module) damage))
          (slothbar-backend-wayland--draw-module surface module x y))))
    (setf (slothbar-backend-wayland-surface-frame surface) frame)
    frame))

;;; Shm buffers

(defun slothbar-backend-wayland--release-listener (surface)
  "Return a buffer-release listener for SURFACE."
  (lambda (_object _arguments)
    (when (slothbar-backend-wayland-surface-pending surface)
      (setf (slothbar-backend-wayland-surface-pending surface) nil)
      (run-at-time
       0 nil
       (lambda ()
         (when (and (slothbar-enabled-p)
                    (not (slothbar-backend-wayland-surface-hidden surface)))
           (let ((bar (slothbar-backend-wayland-surface-bar surface))
                 (frame (slothbar-backend-wayland-surface-frame surface)))
             (if (and bar frame (slothbar-visible bar))
                 (slothbar-backend-wayland--present-frame surface frame)
               (slothbar-refresh-modules nil bar)))))))))

(defun slothbar-backend-wayland--rebuild-frame (surface)
  "Create a pool, two buffers, and a blank frame for SURFACE."
  (let* ((backend (slothbar-backend-wayland-surface-backend surface))
         (scale (slothbar-backend-wayland-surface-scale surface))
         (logical-width (slothbar-backend-wayland-surface-logical-width surface))
         (logical-height (slothbar-backend-wayland-surface-logical-height surface))
         (width (* logical-width scale))
         (height (* logical-height scale))
         (stride (* width 4))
         (bytes (* stride height))
         (old-pool (slothbar-backend-wayland-surface-pool surface))
         (old-buffers (slothbar-backend-wayland-surface-buffers surface))
         (shm (slothbar-backend-wayland-shm backend)))
    (when old-pool
      (push (cons old-pool old-buffers)
            (slothbar-backend-wayland-surface-retired surface)))
    (let* ((pool (elwl-shm-create-pool shm (* bytes 2)))
           (buffers (list (elwl-shm-pool-create-buffer
                           pool width height 'argb8888 0)
                          (elwl-shm-pool-create-buffer
                           pool width height 'argb8888 bytes))))
      (dolist (buffer buffers)
        (elwl-object-add-listener
         (elwl-shm-buffer-object buffer) 'release
         (slothbar-backend-wayland--release-listener surface)))
      (setf (slothbar-backend-wayland-surface-pool surface) pool
            (slothbar-backend-wayland-surface-buffers surface) buffers
            (slothbar-backend-wayland-surface-frame-width surface) width
            (slothbar-backend-wayland-surface-frame-height surface) height
            (slothbar-backend-wayland-surface-frame-stride surface) stride
            (slothbar-backend-wayland-surface-frame surface)
            (slothbar-backend-wayland--blank-frame surface)
            (slothbar-backend-wayland-surface-rendered surface) nil
            (slothbar-backend-wayland-surface-presented surface) nil
            (slothbar-backend-wayland-surface-pending surface) nil)
      ;; A blank frame needs a full compose and present on the next refresh.
      (when-let* ((bar (slothbar-backend-wayland-surface-bar surface)))
        (setf (slothbar-placements bar) nil)))
    surface))

(defun slothbar-backend-wayland--destroy-pool (pool buffers)
  "Destroy BUFFERS and POOL."
  (dolist (buffer buffers)
    (when (elwl-shm-buffer-p buffer)
      (elwl-shm-buffer-destroy buffer)))
  (when (elwl-shm-pool-p pool)
    (elwl-shm-pool-destroy pool)))

(defun slothbar-backend-wayland--cleanup-retired (surface)
  "Destroy SURFACE's retired pools after their buffers are no longer needed."
  (let ((retired (slothbar-backend-wayland-surface-retired surface)))
    (while retired
      (let ((pair (pop retired)))
        (slothbar-backend-wayland--destroy-pool (car pair) (cdr pair))))
    (setf (slothbar-backend-wayland-surface-retired surface) nil)))

(defun slothbar-backend-wayland--present-frame (surface frame)
  "Present FRAME on SURFACE atomically.
Return non-nil if a buffer was presented."
  (let ((buffer (cl-find-if #'elwl-shm-buffer-free-p
                            (slothbar-backend-wayland-surface-buffers surface))))
    (if (not buffer)
        (progn
          (setf (slothbar-backend-wayland-surface-pending surface) t)
          nil)
      (elwl-shm-buffer-write buffer frame)
      (let ((wl-surface
             (slothbar-backend-wayland-surface-surface surface))
            (scale (slothbar-backend-wayland-surface-scale surface)))
        (when (< (elwl-object-version wl-surface) 3)
          (setq scale nil))
        (elwl-surface-present
         wl-surface buffer
         :scale scale
         :damage (list 0 0
                       (slothbar-backend-wayland-surface-logical-width surface)
                       (slothbar-backend-wayland-surface-logical-height surface))
         :x 0 :y 0))
      (slothbar-backend-wayland--cleanup-retired surface)
      (setf (slothbar-backend-wayland-surface-pending surface) nil
            (slothbar-backend-wayland-surface-presented surface) t)
      t)))

;;; Popups

(defun slothbar-backend-wayland--popup-create (backend bar x y width height)
  "Create a popup for BAR at X,Y with WIDTH and HEIGHT in BACKEND."
  (let* ((xdg-wm (slothbar-backend-wayland-xdg-wm backend))
         (bar-state (slothbar-surface bar))
         (scale (if bar-state
                    (slothbar-backend-wayland-surface-scale bar-state)
                  1))
         (surface (elwl-compositor-create-surface
                   (slothbar-backend-wayland-compositor backend)))
         (positioner (elwl-xdg-create-positioner xdg-wm))
         (popup (slothbar-backend-wayland-popup--make
                 :backend backend :bar bar :surface surface
                 :positioner positioner :width width :height height
                 :scale scale))
         (xdg-popup nil))
    (let ((bottom (or (plist-get (slothbar-config bar) :bottom)
                      slothbar-is-bottom)))
      (elwl-xdg-positioner-set-size positioner width height)
      (elwl-xdg-positioner-set-anchor-rect positioner x y 1 1)
      (elwl-xdg-positioner-set-anchor
       positioner (if bottom 'top-right 'bottom-right))
      (elwl-xdg-positioner-set-gravity
       positioner (if bottom 'top-right 'bottom-right)))
    (elwl-xdg-positioner-set-constraint-adjustment positioner '(slide-x slide-y))
    (elwl-xdg-positioner-set-reactive positioner)
    (setq xdg-popup
          (elwl-xdg-create-popup
           xdg-wm surface nil positioner
           :on-configure
           (lambda (_popup _arguments)
             (setf (slothbar-backend-wayland-popup-configured popup) t))
           :on-done
           (lambda (_popup)
             (setf (slothbar-backend-wayland-popup-done popup) t)
             (when (fboundp 'slothbar-popup-dispatch-done)
               (slothbar-popup-dispatch-done backend popup)))))
    (setf (slothbar-backend-wayland-popup-xdg-popup popup) xdg-popup)
    (elwl-layer-surface-get-popup
     (slothbar-backend-wayland-surface-layer-surface bar-state)
     xdg-popup)
    (elwl-surface-commit surface)
    (unless (slothbar-backend-wayland--wait-for
             backend
             (lambda () (slothbar-backend-wayland-popup-configured popup))
             5)
      (slothbar-backend-destroy-popup backend popup)
      (error "Wayland popup did not configure"))
    (let* ((pixel-width (* width scale))
           (pixel-height (* height scale))
           (bytes (* pixel-width pixel-height 4))
           (shm (slothbar-backend-wayland-shm backend))
           (pool (elwl-shm-create-pool shm (* bytes 3)))
           (buffers (list (elwl-shm-pool-create-buffer
                           pool pixel-width pixel-height 'argb8888 0)
                          (elwl-shm-pool-create-buffer
                           pool pixel-width pixel-height 'argb8888 bytes)
                          (elwl-shm-pool-create-buffer
                           pool pixel-width pixel-height 'argb8888
                           (* bytes 2)))))
      (setf (slothbar-backend-wayland-popup-pool popup) pool
            (slothbar-backend-wayland-popup-buffers popup) buffers))
    popup))

(cl-defmethod slothbar-backend-create-popup
    ((backend slothbar-backend-wayland) bar x y width height)
  "Create a Wayland popup for BAR in BACKEND."
  (when (and (slothbar-backend-wayland-xdg-wm backend)
             (slothbar-surface bar))
    (slothbar-backend-wayland--popup-create backend bar x y width height)))

(cl-defmethod slothbar-backend-popup-surface
    ((_backend slothbar-backend-wayland) (popup slothbar-backend-wayland-popup))
  "Return POPUP's raw wl_surface."
  (slothbar-backend-wayland-popup-surface popup))

(cl-defmethod slothbar-backend-popup-configured-p
    ((_backend slothbar-backend-wayland) (popup slothbar-backend-wayland-popup))
  "Return non-nil when POPUP has configured."
  (slothbar-backend-wayland-popup-configured popup))

(cl-defmethod slothbar-backend-popup-done-p
    ((_backend slothbar-backend-wayland) (popup slothbar-backend-wayland-popup))
  "Return non-nil when POPUP has been dismissed."
  (slothbar-backend-wayland-popup-done popup))

(defun slothbar-backend-wayland--popup-opacity ()
  "Return the configured popup opacity, clamped to 0.0..1.0."
  (max 0.0 (min 1.0 (float (or slothbar-popup-opacity 1.0)))))

(defun slothbar-backend-wayland--rgba->bgra (data &optional opacity)
  "Convert straight RGBA DATA to premultiplied BGRA for shm buffers.
OPACITY defaults to 1.0 and may be any finite number."
  (let ((out (make-string (length data) 0))
        (opacity (max 0.0 (min 1.0 (float (or opacity 1.0))))))
    (cl-loop for i from 0 below (length data) by 4
             do (let* ((alpha (round (* (aref data (+ i 3)) opacity)))
                       (red (aref data i))
                       (green (aref data (1+ i)))
                       (blue (aref data (+ i 2))))
                  (aset out i (/ (* blue alpha) 255))
                  (aset out (1+ i) (/ (* green alpha) 255))
                  (aset out (+ i 2) (/ (* red alpha) 255))
                  (aset out (+ i 3) alpha)))
    out))

(cl-defmethod slothbar-backend-present-popup
    ((_backend slothbar-backend-wayland) (popup slothbar-backend-wayland-popup)
     frame)
  "Present logical RGBA FRAME in POPUP."
  (let* ((scale (slothbar-backend-wayland-popup-scale popup))
         (width (slothbar-backend-wayland-popup-width popup))
         (height (slothbar-backend-wayland-popup-height popup))
         (buffer-width (* width scale))
         (buffer-height (* height scale))
         (scaled (slothbar-backend-wayland--scale-image
                  frame width height buffer-width buffer-height))
         (buffer
          (cl-find-if #'elwl-shm-buffer-free-p
                      (slothbar-backend-wayland-popup-buffers popup))))
    (when buffer
      (setf (slothbar-backend-wayland-popup-frame popup) frame)
      (elwl-shm-buffer-write
       buffer
       (slothbar-backend-wayland--rgba->bgra
        scaled (slothbar-backend-wayland--popup-opacity)))
      (elwl-surface-present
       (slothbar-backend-wayland-popup-surface popup)
       buffer
       :scale (if (>= (elwl-object-version
                       (slothbar-backend-wayland-popup-surface popup))
                      3)
                  scale nil)
       :damage (list 0 0 width height)
       :x 0 :y 0)
      t)))

(cl-defmethod slothbar-backend-set-popup-opacity
    ((backend slothbar-backend-wayland) (popup slothbar-backend-wayland-popup)
     opacity)
  "Re-present POPUP with OPACITY on BACKEND."
  (when-let* ((frame (slothbar-backend-wayland-popup-frame popup)))
    (let ((slothbar-popup-opacity opacity))
      (slothbar-backend-present-popup backend popup frame))))

(cl-defmethod slothbar-backend-destroy-popup
    ((_backend slothbar-backend-wayland) (popup slothbar-backend-wayland-popup))
  "Destroy POPUP and its Wayland resources."
  (when-let* ((xdg-popup (slothbar-backend-wayland-popup-xdg-popup popup)))
    (elwl-xdg-popup-destroy xdg-popup))
  (when-let* ((surface (slothbar-backend-wayland-popup-surface popup)))
    (elwl-surface-destroy surface))
  (when-let* ((positioner (slothbar-backend-wayland-popup-positioner popup)))
    (elwl-xdg-positioner-destroy positioner))
  (slothbar-backend-wayland--destroy-pool
   (slothbar-backend-wayland-popup-pool popup)
   (slothbar-backend-wayland-popup-buffers popup))
  (setf (slothbar-backend-wayland-popup-xdg-popup popup) nil
        (slothbar-backend-wayland-popup-surface popup) nil
        (slothbar-backend-wayland-popup-positioner popup) nil
        (slothbar-backend-wayland-popup-pool popup) nil
        (slothbar-backend-wayland-popup-buffers popup) nil)
  nil)

;;; Layer-shell configuration

(defun slothbar-backend-wayland--exclusive-zone (surface)
  "Return SURFACE's exclusive zone."
  (+ (slothbar-backend-wayland-surface-logical-height surface)
     slothbar-margin-y))

(defun slothbar-backend-wayland--output-logical-width (surface)
  "Return SURFACE's output logical width, or nil when unknown."
  (let* ((output (slothbar-backend-wayland-surface-output surface))
         (scale (max 1 (or (slothbar-backend-wayland-surface-scale surface) 1)))
         (modes (and output (elwl-output-modes output)))
         (mode (or (cl-find-if
                    (lambda (mode)
                      (memq 'current (plist-get mode :flags)))
                    modes)
                   (cl-find-if
                    (lambda (mode)
                      (memq 'preferred (plist-get mode :flags)))
                    modes)
                   (car modes)))
         (width (plist-get mode :width))
         (height (plist-get mode :height))
         (geometry (and output (elwl-output-geometry output)))
         (transform (format "%s" (plist-get geometry :transform))))
    (when (member transform '("90" "270" "flipped_90" "flipped_270"))
      (setq width height))
    (and (integerp width) (> width 0)
         (max 1 (floor (/ width scale))))))

(defun slothbar-backend-wayland--apply-layer-state (surface visible)
  "Apply size, anchors, margins, and zone to SURFACE's layer surface.
VISIBLE non-nil reserves the bar's exclusive zone."
  (let* ((layer (slothbar-backend-wayland-surface-layer-surface surface))
         (bar (slothbar-backend-wayland-surface-bar surface))
         (width (max 1 (or (and bar (slothbar-pixel-width bar))
                           slothbar-width
                           1)))
         (local-x (if bar (slothbar-local-x-offset bar) 0))
         (bottom (if bar (slothbar-bottom bar) slothbar-is-bottom))
         (output-width
          (or (slothbar-backend-wayland--output-logical-width surface)
              (and (integerp slothbar-width) (> slothbar-width 0)
                   slothbar-width)
              (+ local-x width)))
         (right-margin (max 0 (- output-width local-x width))))
    ;; A positive exclusive zone is only meaningful when the surface is
    ;; anchored to one edge or an edge plus both perpendicular edges.
    ;; Anchoring left and right with width 0 lets margins select the segment.
    (elwl-layer-surface-set-size
     layer 0 (slothbar-backend-wayland-surface-logical-height surface))
    (elwl-layer-surface-set-anchor
     layer (if bottom '(bottom left right) '(top left right)))
    (elwl-layer-surface-set-margin
     layer
     (if bottom 0 slothbar-margin-y)
     right-margin
     (if bottom slothbar-margin-y 0)
     local-x)
    (elwl-layer-surface-set-keyboard-interactivity layer 'none)
    (elwl-layer-surface-set-exclusive-zone
     layer (if visible (slothbar-backend-wayland--exclusive-zone surface) 0))
    layer))

(defun slothbar-backend-wayland--offset-margin (surface)
  "Return top, right, bottom and left margins that move SURFACE off output.
Used by `slothbar-wayland-hide-style' `offset'."
  (let* ((bar (slothbar-backend-wayland-surface-bar surface))
         (local-x (if bar (slothbar-local-x-offset bar) 0))
         (bottom (if bar (slothbar-bottom bar) slothbar-is-bottom))
         (offset (- (+ (slothbar-backend-wayland-surface-logical-height surface)
                       slothbar-margin-y
                       1))))
    (if bottom
        (list 0 0 offset local-x)
      (list offset 0 0 local-x))))

(defun slothbar-backend-wayland--on-configure (surface arguments)
  "Handle a layer-surface configure for SURFACE with ARGUMENTS."
  ;; A configure the compositor sent before the unmap commit is invalid:
  ;; acknowledging one is a protocol error.  Remapping waits for the
  ;; configure that the remap commit requests.
  (unless (slothbar-backend-wayland-surface-hidden surface)
    (let* ((bar (slothbar-backend-wayland-surface-bar surface))
           (serial (alist-get 'serial arguments))
           (width (alist-get 'width arguments))
           (height (alist-get 'height arguments))
           (first (null (slothbar-backend-wayland-surface-configured-serial surface)))
           (remap (and (not first)
                       (not (slothbar-backend-wayland-surface-presented surface))))
           (initial (or first remap))
           (new-width (if (and (integerp width) (> width 0))
                          width
                        (slothbar-backend-wayland-surface-logical-width surface))))
      (elwl-layer-surface-ack-latest
       (slothbar-backend-wayland-surface-layer-surface surface) serial)
      (setf (slothbar-backend-wayland-surface-configured-serial surface) serial)
      (when (and height (> height 0)
                 (/= height (slothbar-backend-wayland-surface-logical-height surface)))
        (slothbar--log-debug*
         "wayland configure height %s differs from slothbar-height %s"
         height (slothbar-backend-wayland-surface-logical-height surface)))
      (when (or initial
                (/= new-width (slothbar-backend-wayland-surface-logical-width surface)))
        (setf (slothbar-backend-wayland-surface-logical-width surface) new-width)
        (when bar
          (setf (slothbar-pixel-width bar) new-width))
        (when (eq bar slothbar--bar)
          (setq slothbar-width new-width))
        (slothbar-backend-wayland--rebuild-frame surface)
        (when bar
          (setf (slothbar-placements bar) nil))
        (unless initial
          (run-at-time 0 nil
                       (lambda () (slothbar-refresh-modules nil bar)))))
      ;; The configure that answers a remap commit has to put the frame back
      ;; on the surface; the first configure is presented by the refresh that
      ;; follows bar creation.
      (when (and remap bar)
        (run-at-time 0 nil
                     (lambda () (slothbar-refresh-modules nil bar)))))))

(defun slothbar-backend-wayland--select-output (outputs)
  "Choose an output from OUTPUTS using `slothbar-preferred-display'."
  (or (and slothbar-preferred-display
           (cl-find slothbar-preferred-display outputs
                    :key #'elwl-output-name :test #'equal))
      (car outputs)))

(defun slothbar-backend-wayland--apply-surface-scale (surface scale)
  "Apply output SCALE to SURFACE and rebuild its frame."
  (unless (eql scale (slothbar-backend-wayland-surface-scale surface))
    (setf (slothbar-backend-wayland-surface-scale surface) scale)
    (when-let* ((bar (slothbar-backend-wayland-surface-bar surface)))
      (setf (slothbar-scale bar) scale))
    ;; The buffer scale is applied by `elwl-surface-present' together with
    ;; the next buffer, so the old frame is never committed under a new
    ;; scale.
    (slothbar-backend-wayland--rebuild-frame surface)
    (setq slothbar--geometry-changed? t)
    (run-at-time 0 nil #'slothbar-refresh-modules)))

(defun slothbar-backend-wayland--watch-output-scale (backend output)
  "Watch OUTPUT's scale changes on BACKEND."
  (unless (memq output (slothbar-backend-wayland-scale-watched backend))
    (push output (slothbar-backend-wayland-scale-watched backend))
    (elwl-object-add-listener
     (elwl-output-object output) 'scale
     (lambda (_object arguments)
       (let ((factor (alist-get 'factor arguments)))
         (when factor
           (dolist (bar (slothbar-backend-bars backend))
             (let ((surface (slothbar-surface bar)))
               (when (and surface
                          (eq output
                              (slothbar-backend-wayland-surface-output
                               surface)))
                 (slothbar-backend-wayland--apply-surface-scale
                  surface factor))))))))))

(defun slothbar-backend-wayland--watch-output-scales (backend)
  "Watch all known output scales on BACKEND."
  (dolist (output (slothbar-backend-wayland-outputs backend))
    (slothbar-backend-wayland--watch-output-scale backend output)))

(defun slothbar-backend-wayland--wait-for (backend predicate seconds)
  "Dispatch BACKEND until PREDICATE is true or SECONDS elapse."
  (let ((deadline (+ (float-time) seconds)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (elwl-dispatch (slothbar-backend-wayland-connection backend) 0.1))
    (funcall predicate)))

;;; Backend protocol

(cl-defmethod slothbar-backend-open ((backend slothbar-backend-wayland))
  "Open BACKEND's shared Wayland connection and protocol managers."
  (condition-case err
      (let* ((protocols (list (elwl-protocol-load-wayland)
                              (elwl-protocol-load-layer-shell)
                              (elwl-protocol-load-xdg-shell)
                              (elwl-protocol-load-ext-workspace)
                              (elwl-protocol-load-wlr-foreign-toplevel)))
             (connection (elwl-connect protocols)))
        (setf (slothbar-backend-wayland-connection backend) connection)
        (let ((registry (elwl-get-registry connection)))
          (setf (slothbar-backend-wayland-registry backend) registry)
          (elwl-roundtrip connection)
          (setf (slothbar-backend-wayland-compositor backend)
                (elwl-registry-bind registry 'wl-compositor 4)
                (slothbar-backend-wayland-shm backend)
                (elwl-registry-bind registry 'wl-shm 1)
                (slothbar-backend-wayland-layer-shell backend)
                (elwl-layer-shell-bind registry)
                (slothbar-backend-wayland-xdg-wm backend)
                (elwl-xdg-shell-bind registry))
          (when (elwl-registry-find registry 'wl-seat)
            (let ((seat (elwl-seat-bind registry)))
              (setf (slothbar-backend-wayland-seat backend) seat)
              ;; The initial capability list arrives on the next roundtrip.
              (elwl-object-add-listener
               (elwl-seat-object seat) 'capabilities
               (lambda (_object _arguments)
                 (slothbar-backend-wayland--ensure-pointer backend)))))
          (let ((outputs (elwl-output-sync registry)))
            ;; Names and scale arrive as events.
            (elwl-roundtrip connection)
            (slothbar-backend-wayland--ensure-pointer backend)
            (setf (slothbar-backend-wayland-outputs backend) outputs)
            (slothbar-backend-wayland--watch-output-scales backend)
            (elwl-output-watch
             registry
             (lambda (_action _output)
               ;; Never dispatch recursively from this callback.  Let the
               ;; registry finish delivering output events, then reconcile.
               (run-at-time
                0.1 nil
                (lambda ()
                  (when (slothbar-backend-wayland-connection backend)
                    (setf (slothbar-backend-wayland-outputs backend)
                          (elwl-output-list registry))
                    (slothbar-backend-wayland--watch-output-scales backend)
                    (run-hook-with-args
                     'slothbar-backend-output-change-hook backend)))))))
          (when (elwl-registry-find registry 'zwlr-foreign-toplevel-manager-v1)
            (let ((manager
                   (elwl-foreign-toplevel-manager-bind
                    registry nil
                    (lambda (_manager)
                      (condition-case hook-err
                          (run-hook-with-args
                           'slothbar-backend-focused-window-change-hook
                           backend)
                        (error
                         (slothbar--log-debug*
                          "focused-window change hook error: %S"
                          hook-err)))))))
              (setf (slothbar-backend-wayland-foreign-toplevel-manager backend)
                    manager)
              (elwl-roundtrip connection)))
          ;; ext-workspace is optional: the compositor may not advertise it.
          (when (elwl-registry-find registry 'ext-workspace-manager-v1)
            (let ((manager
                   (elwl-workspace-manager-bind
                    registry nil
                    (lambda (_manager)
                      (condition-case hook-err
                          (run-hook-with-args
                           'slothbar-backend-workspace-change-hook backend)
                        (error
                         (slothbar--log-debug*
                          "workspace change hook error: %S" hook-err)))))))
              (setf (slothbar-backend-wayland-ext-workspace-manager backend)
                    manager)
              (unless (slothbar-backend-wayland--wait-for
                       backend
                       (lambda () (elwl-workspace-manager-done manager))
                       2)
                (slothbar--log-debug*
                 "ext-workspace initial sync timed out"))))
          backend))
    (error
     (ignore-errors (slothbar-backend-close backend))
     (signal (car err) (cdr err)))))

(cl-defmethod slothbar-backend-create-bar
    ((backend slothbar-backend-wayland) (bar slothbar))
  "Create BAR's layer surface on BACKEND."
  (let* ((outputs (slothbar-backend-wayland-outputs backend))
         (requested (slothbar-output bar))
         (output (cond
                  ((and (stringp requested)
                        (cl-find requested outputs
                                 :key #'elwl-output-name :test #'equal))
                   (cl-find requested outputs
                            :key #'elwl-output-name :test #'equal))
                  ((elwl-output-p requested) requested)
                  (t (slothbar-backend-wayland--select-output outputs))))
         (scale (or (and output (elwl-output-scale output)) 1))
         (surface (elwl-compositor-create-surface
                   (slothbar-backend-wayland-compositor backend)))
         (layer (elwl-layer-shell-create
                 (slothbar-backend-wayland-layer-shell backend)
                 surface
                 :layer 'top
                 :namespace "slothbar"
                 :output (and output (elwl-output-object output))))
         (state (slothbar-backend-wayland-surface--make
                 :backend backend
                 :bar bar
                 :output output
                 :surface surface
                 :layer-surface layer
                 :scale scale
                 :logical-width (max 1 (or (slothbar-pixel-width bar)
                                           slothbar-width 1))
                 :logical-height (max 1 (or (slothbar-pixel-height bar)
                                            slothbar-height)))))
    (setf (slothbar-output bar) output
          (slothbar-surface bar) state)
    (push bar (slothbar-backend-bars backend))
    (when (>= (elwl-object-version surface) 3)
      (elwl-surface-set-buffer-scale surface scale))
    (elwl-object-add-listener
     layer 'configure
     (lambda (_object arguments)
       (slothbar-backend-wayland--on-configure state arguments)))
    (slothbar-backend-wayland--rebuild-frame state)
    (slothbar-backend-wayland--apply-layer-state state nil)
    (elwl-surface-commit surface)
    (unless (slothbar-backend-wayland--wait-for
             backend
             (lambda ()
               (slothbar-backend-wayland-surface-configured-serial state))
             5)
      (error "Timed out waiting for a layer-surface configure"))
    state))

(cl-defmethod slothbar-backend-update-bar
    ((_backend slothbar-backend-wayland) (bar slothbar))
  "Keep BAR's existing Wayland layer surface for an in-place update.
`slothbar-backend-show' reapplies its size, margins, and exclusive zone."
  (and (slothbar-surface bar) t))

(cl-defmethod slothbar-backend-destroy-bar
    ((backend slothbar-backend-wayland) (bar slothbar))
  "Destroy BAR's layer surface and buffers on BACKEND."
  (when (fboundp 'slothbar-popup-close-for-bar)
    (slothbar-popup-close-for-bar bar))
  (let ((surface (slothbar-surface bar)))
    (when surface
      (when (slothbar-backend-wayland-surface-layer-surface surface)
        (ignore-errors
          (elwl-layer-surface-destroy
           (slothbar-backend-wayland-surface-layer-surface surface))))
      (when (slothbar-backend-wayland-surface-surface surface)
        (ignore-errors
          (elwl-surface-destroy
           (slothbar-backend-wayland-surface-surface surface))))
      (ignore-errors
        (slothbar-backend-wayland--destroy-pool
         (slothbar-backend-wayland-surface-pool surface)
         (slothbar-backend-wayland-surface-buffers surface)))
      (let ((retired (slothbar-backend-wayland-surface-retired surface)))
        (while retired
          (let ((pair (pop retired)))
            (ignore-errors
              (slothbar-backend-wayland--destroy-pool (car pair) (cdr pair)))))))
    (setf (slothbar-surface bar) nil
          (slothbar-backend-bars backend)
          (delq bar (slothbar-backend-bars backend)))))

(cl-defmethod slothbar-backend-close ((backend slothbar-backend-wayland))
  "Tear down BACKEND's shared Wayland objects and connection."
  (when (slothbar-backend-wayland-ext-workspace-manager backend)
    (ignore-errors
      (elwl-workspace-manager-stop
       (slothbar-backend-wayland-ext-workspace-manager backend))))
  (when (slothbar-backend-wayland-foreign-toplevel-manager backend)
    (ignore-errors
      (elwl-foreign-toplevel-manager-stop
       (slothbar-backend-wayland-foreign-toplevel-manager backend))))
  (when (slothbar-backend-wayland-pointer backend)
    (ignore-errors
      (elwl-pointer-release (slothbar-backend-wayland-pointer backend))))
  (when (slothbar-backend-wayland-seat backend)
    (ignore-errors
      (elwl-seat-release (slothbar-backend-wayland-seat backend))))
  (when (slothbar-backend-wayland-connection backend)
    (ignore-errors
      (elwl-disconnect (slothbar-backend-wayland-connection backend))))
  (setf (slothbar-backend-wayland-connection backend) nil
        (slothbar-backend-wayland-registry backend) nil
        (slothbar-backend-wayland-compositor backend) nil
        (slothbar-backend-wayland-shm backend) nil
        (slothbar-backend-wayland-layer-shell backend) nil
        (slothbar-backend-wayland-outputs backend) nil
        (slothbar-backend-wayland-ext-workspace-manager backend) nil
        (slothbar-backend-wayland-foreign-toplevel-manager backend) nil
        (slothbar-backend-wayland-seat backend) nil
        (slothbar-backend-wayland-pointer backend) nil
        (slothbar-backend-wayland-pointer-surface backend) nil
        (slothbar-backend-wayland-pointer-x backend) nil
        (slothbar-backend-wayland-pointer-y backend) nil)
  nil)

(cl-defmethod slothbar-backend-show
    ((_backend slothbar-backend-wayland) (bar slothbar))
  "Show BAR and reserve its exclusive zone."
  (when-let* ((surface (slothbar-surface bar)))
    (let ((width (max 1 (or (slothbar-pixel-width bar) slothbar-width 1)))
          (height (max 1 (or (slothbar-pixel-height bar) slothbar-height))))
      (when (or (/= width
                    (slothbar-backend-wayland-surface-logical-width surface))
                (/= height
                    (slothbar-backend-wayland-surface-logical-height surface)))
        (setf (slothbar-backend-wayland-surface-logical-width surface) width
              (slothbar-backend-wayland-surface-logical-height surface) height)
        (slothbar-backend-wayland--rebuild-frame surface)))
    (let ((was-hidden (slothbar-backend-wayland-surface-hidden surface)))
      (setf (slothbar-backend-wayland-surface-hidden surface) nil)
      (slothbar-backend-wayland--apply-layer-state surface t)
      (if (and was-hidden (eq slothbar-wayland-hide-style 'unmap))
          ;; The unmap commit made the compositor reset the layer state, so
          ;; ask for a fresh configure; the frame is presented from the
          ;; configure listener, after its acknowledgement is sent.
          (elwl-layer-surface-request-configure
           (slothbar-backend-wayland-surface-layer-surface surface))
        (if (and (slothbar-backend-wayland-surface-rendered surface)
                 (slothbar-backend-wayland-surface-frame surface))
            (slothbar-backend-wayland--present-frame
             surface (slothbar-backend-wayland-surface-frame surface))
          (elwl-surface-commit
           (slothbar-backend-wayland-surface-surface surface)))))))

(cl-defmethod slothbar-backend-hide
    ((_backend slothbar-backend-wayland) (bar slothbar))
  "Hide BAR and release its exclusive zone.
See `slothbar-wayland-hide-style' for how the surface is taken off screen."
  (when-let* ((surface (slothbar-surface bar)))
    (setf (slothbar-backend-wayland-surface-pending surface) nil
          (slothbar-backend-wayland-surface-presented surface) nil
          (slothbar-backend-wayland-surface-hidden surface) t)
    (let ((layer (slothbar-backend-wayland-surface-layer-surface surface))
          (wl-surface (slothbar-backend-wayland-surface-surface surface)))
      (elwl-layer-surface-set-exclusive-zone layer 0)
      (if (eq slothbar-wayland-hide-style 'unmap)
          (elwl-surface-unmap wl-surface)
        (apply #'elwl-layer-surface-set-margin layer
               (slothbar-backend-wayland--offset-margin surface))
        (elwl-surface-commit wl-surface)))))

(defun slothbar-backend-wayland--module-surface (module)
  "Return the Wayland surface state owning MODULE."
  (let ((bar (slothbar-module--bar module)))
    (and bar (slothbar-surface bar))))

(cl-defmethod slothbar-backend-add-module
    ((_backend slothbar-backend-wayland) (module slothbar-module))
  "Register MODULE with BACKEND."
  (when-let* ((surface (slothbar-backend-wayland--module-surface module)))
    (puthash module nil
             (slothbar-backend-wayland-surface-module-ops surface)))
  module)

(cl-defmethod slothbar-backend-remove-module
    ((_backend slothbar-backend-wayland) (module slothbar-module))
  "Forget MODULE in BACKEND."
  (when-let* ((surface (slothbar-backend-wayland--module-surface module)))
    (remhash module
             (slothbar-backend-wayland-surface-module-ops surface))))

(cl-defmethod slothbar-backend-draw-module
    ((_backend slothbar-backend-wayland) (module slothbar-module))
  "Compute MODULE's draw operations for BACKEND."
  (when-let* ((surface (slothbar-backend-wayland--module-surface module)))
    (puthash module
             (slothbar-text-draw-ops (slothbar-module-text-layout module))
             (slothbar-backend-wayland-surface-module-ops surface))))

(cl-defmethod slothbar-backend-reset-module-cache
    ((_backend slothbar-backend-wayland) (module slothbar-module))
  "Forget MODULE's cached draw operations in BACKEND."
  (when-let* ((surface (slothbar-backend-wayland--module-surface module)))
    (remhash module
             (slothbar-backend-wayland-surface-module-ops surface))))

(cl-defmethod slothbar-backend-present
    ((_backend slothbar-backend-wayland) (bar slothbar) layout damage)
  "Compose LAYOUT into BAR's frame and present it when visible."
  (when-let* ((surface (slothbar-surface bar)))
    (let ((frame (slothbar-backend-wayland--compose-frame
                  surface layout damage)))
      (setf (slothbar-backend-wayland-surface-rendered surface) t)
      (when (slothbar-visible bar)
        (slothbar-backend-wayland--present-frame surface frame)))))

(provide 'slothbar-backend-wayland)
;;; slothbar-backend-wayland.el ends here
