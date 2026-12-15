;;; slothbar-backend-xcb.el --- X11 display backend for slothbar  -*- lexical-binding: t -*-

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
;; The xcb display backend: owns the X connection, the dock window, the
;; background pixmap, and each module's pixmap/GC/glyphset.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'pcase)

(require 'xcb)
(require 'xcb-icccm)
(require 'xcb-ewmh)
(require 'xcb-keysyms)
(require 'fontsloth-layout)

(require 'slothbar)
(require 'slothbar-backend)
(require 'slothbar-color)
(require 'slothbar-font)
(require 'slothbar-log)
(require 'slothbar-module)
(require 'slothbar-draw-op)
(require 'slothbar-render-xcb)
(require 'slothbar-popup)

(declare-function slothbar-popup--at-surface "slothbar-popup" (backend surface))
(declare-function slothbar-popup-dispatch-motion "slothbar-popup" (backend surface x y))
(declare-function slothbar-popup-dispatch-button "slothbar-popup" (backend surface x y button))
(declare-function slothbar-popup-state "slothbar-popup" (popup))
(declare-function slothbar-popup-done-function "slothbar-popup" (popup))
(declare-function slothbar-popup-destroy "slothbar-popup" (popup))

(defgroup slothbar-backend-xcb nil
  "X11/xcb backend options."
  :group 'slothbar)

(defcustom slothbar-xcb-popup-argb t
  "Use a 32-bit ARGB X11 popup when the server exposes a suitable visual.
This enables true background transparency when a compositing manager is
present.  The default is t.  Opaque fallback remains available if the server
has no suitable visual."
  :type 'boolean
  :group 'slothbar-backend-xcb)

(cl-defstruct
    (slothbar-backend-xcb
     (:include slothbar-backend)
     (:constructor slothbar-backend-xcb--make)
     (:copier nil))
  "An xcb display backend."
  connection)

(cl-defstruct
    (slothbar-backend-xcb-surface
     (:constructor slothbar-backend-xcb-surface--make)
     (:copier nil))
  "Per-bar X window and pixel resources."
  backend
  bar
  window
  gc
  pixmap
  (module-surfaces (make-hash-table :test 'eq) :type 'hash-table))

(cl-defstruct
    (slothbar-backend-xcb-popup
     (:constructor slothbar-backend-xcb-popup--make)
     (:copier nil))
  "An override-redirect X popup anchored to a slothbar bar."
  backend
  bar
  window
  gc
  pixmap
  width
  height
  depth
  argb
  visual
  colormap
  frame
  (configured nil)
  (done nil))

(cl-defstruct
    (slothbar-backend-xcb--module-surface
     (:constructor slothbar-backend-xcb--module-surface-create)
     (:copier nil))
  "Pixel resources for one module on the xcb backend."
  pixmap
  picture
  pens
  gc
  gs
  cache
  width
  height)

(defun slothbar-backend-xcb--current-surface ()
  "Return the current bar's xcb surface, if any."
  (let ((bar slothbar--bar))
    (and bar (slothbar-surface bar))))

(defun slothbar-backend-xcb-window (_backend)
  "Return BACKEND's current bar window id."
  (let ((surface (slothbar-backend-xcb--current-surface)))
    (and surface (slothbar-backend-xcb-surface-window surface))))

(defun slothbar-backend-xcb-gc (_backend)
  "Return BACKEND's current bar GC id."
  (let ((surface (slothbar-backend-xcb--current-surface)))
    (and surface (slothbar-backend-xcb-surface-gc surface))))

(defun slothbar-backend-xcb-pixmap (_backend)
  "Return BACKEND's current bar background pixmap id."
  (let ((surface (slothbar-backend-xcb--current-surface)))
    (and surface (slothbar-backend-xcb-surface-pixmap surface))))

(defun slothbar-backend-xcb-module-surfaces (_backend)
  "Return BACKEND's current bar module-surface table."
  (let ((surface (slothbar-backend-xcb--current-surface)))
    (and surface (slothbar-backend-xcb-surface-module-surfaces surface))))

(defun slothbar-backend-xcb-create ()
  "Create an unopened xcb backend."
  (slothbar-backend-xcb--make :kind 'xcb))

(cl-defmethod slothbar-backend-supports-p
  ((_backend slothbar-backend-xcb) feature)
  "Return t if the xcb backend supports X-specific FEATUREs."
  (memq feature '(system-tray ewmh randr pointer-input focused-window popup)))

(cl-defmethod slothbar-backend-ext-workspace-manager
  ((_backend slothbar-backend-xcb))
  "The xcb backend has no ext-workspace manager."
  nil)

(cl-defmethod slothbar-backend-output ((_backend slothbar-backend-xcb))
  "The xcb backend has no Wayland output."
  nil)

(cl-defmethod slothbar-backend-output-names ((_backend slothbar-backend-xcb))
  "Return the X monitor names reported by Emacs."
  (delq nil
        (mapcar (lambda (monitor) (alist-get 'name monitor))
                (display-monitor-attributes-list))))

(cl-defmethod slothbar-backend-focused-window ((backend slothbar-backend-xcb))
  "Return the active EWMH window's title and class for the XCB BACKEND."
  (let ((connection (slothbar-backend-xcb-connection backend))
        (root (slothbar-backend-xcb--root-window-id backend)))
    (when (and connection root)
      (let ((active (ignore-errors
                      (slot-value
                       (xcb:+request-unchecked+reply
                           connection
                         (make-instance 'xcb:ewmh:get-_NET_ACTIVE_WINDOW
                                        :window root))
                       'value))))
        (when (and active (/= active 0))
          (let* ((title
                  (or (ignore-errors
                        (slot-value
                         (xcb:+request-unchecked+reply
                             connection
                           (make-instance 'xcb:ewmh:get-_NET_WM_NAME
                                          :window active))
                         'value))
                      (ignore-errors
                        (slot-value
                         (xcb:+request-unchecked+reply
                             connection
                           (make-instance 'xcb:icccm:get-WM_NAME
                                          :window active))
                         'value))))
                 (class-reply
                  (ignore-errors
                    (xcb:+request-unchecked+reply
                        connection
                      (make-instance 'xcb:icccm:get-WM_CLASS
                                     :window active))))
                 (app-id (or (and class-reply
                                  (slot-value class-reply 'class-name))
                             (and class-reply
                                  (slot-value class-reply 'instance-name)))))
            (list :title title :app-id app-id :icon nil)))))))

;;; Accessors for X-only modules

(defun slothbar-xcb-connection ()
  "Return the active xcb connection, or nil."
  (when (slothbar-backend-xcb-p slothbar--backend)
    (slothbar-backend-xcb-connection slothbar--backend)))

(defun slothbar-xcb-window ()
  "Return the active slothbar X window, or nil."
  (let ((surface (and slothbar--bar (slothbar-surface slothbar--bar))))
    (and surface (slothbar-backend-xcb-surface-window surface))))

(defun slothbar-xcb-root-window-id ()
  "Return the root window id of the active xcb connection, or nil."
  (let ((backend slothbar--backend))
    (when (slothbar-backend-xcb-p backend)
      (slothbar-backend-xcb--root-window-id backend))))

(defun slothbar-backend-xcb--root-window-id (backend)
  "Return BACKEND's root window id."
  (slot-value (car (slot-value
                    (xcb:get-setup (slothbar-backend-xcb-connection backend))
                    'roots))
              'root))

;;; Colors

(defun slothbar-backend-xcb--background-pixel ()
  "Return the current background color as an X pixel."
  (slothbar-render-color->pixel (slothbar--background-color)))

(defun slothbar-backend-xcb--foreground-pixel ()
  "Return the current foreground color as an X pixel."
  (slothbar-render-color->pixel (slothbar--foreground-color)))

;;; Struts and window geometry

(defun slothbar-backend-xcb--surface (bar)
  "Return BAR's xcb surface."
  (and bar (slothbar-surface bar)))

(defun slothbar-backend-xcb--bar-width (bar)
  "Return BAR's pixel width, falling back to global width settings."
  (let ((width (and bar (slothbar-pixel-width bar))))
    (if (and (numberp width) (> width 0))
        width
      (max 1 (or slothbar-width 1)))))

(defun slothbar-backend-xcb--bar-height (bar)
  "Return BAR's pixel height, falling back to global height settings."
  (let ((height (and bar (slothbar-pixel-height bar))))
    (if (and (numberp height) (> height 0))
        height
      (max 1 (or slothbar-height 1)))))

(defun slothbar-backend-xcb--bar-geometry (bar)
  "Return a plist describing BAR's root rectangle and edge."
  (list :x (if bar (slothbar-x-offset bar) slothbar-offset-x)
        :y (if bar (slothbar-y-offset bar) slothbar-offset-y)
        :width (slothbar-backend-xcb--bar-width bar)
        :height (slothbar-backend-xcb--bar-height bar)
        :bottom (if bar (slothbar-bottom bar) slothbar-is-bottom)))

(defun slothbar-backend-xcb--do-struts
    (backend bar top bottom left top-start-x top-end-x
             bottom-start-x bottom-end-x)
  "Do requests for struts on BAR's window for the xcb BACKEND.
TOP, BOTTOM, LEFT are the strut sizes.  TOP-START-X and TOP-END-X delimit
the top strut; BOTTOM-START-X and BOTTOM-END-X delimit the bottom strut."
  (let ((connection (slothbar-backend-xcb-connection backend))
        (surface (slothbar-backend-xcb--surface bar)))
    (when surface
      (let ((window (slothbar-backend-xcb-surface-window surface)))
        (xcb:+request connection
            (make-instance 'xcb:ewmh:set-_NET_WM_STRUT
                           :window window
                           :left left
                           :right 0
                           :top top
                           :bottom bottom))
        (xcb:+request connection
            (make-instance 'xcb:ewmh:set-_NET_WM_STRUT_PARTIAL
                           :window window
                           :left left
                           :right 0
                           :top top
                           :bottom bottom
                           :left-start-y 0
                           :left-end-y 0
                           :right-start-y 0
                           :right-end-y 0
                           :top-start-x top-start-x
                           :top-end-x top-end-x
                           :bottom-start-x bottom-start-x
                           :bottom-end-x bottom-end-x))))))

(defun slothbar-backend-xcb--bar-struts (bar root-window-height)
  "Return struts for BAR given ROOT-WINDOW-HEIGHT.
The value is a list (TOP BOTTOM LEFT TOP-START-X TOP-END-X
BOTTOM-START-X BOTTOM-END-X).  Bars placed on one edge each declare their
own horizontal span, so window managers can combine adjacent bars."
  (let* ((geom (slothbar-backend-xcb--bar-geometry bar))
         (x (plist-get geom :x))
         (y (plist-get geom :y))
         (width (plist-get geom :width))
         (height (plist-get geom :height))
         (bottom (plist-get geom :bottom))
         (start-x x)
         (end-x (max start-x (1- (+ x width))))
         (top (if bottom 0 (+ y height slothbar-margin-y)))
         (bottom-strut (if bottom
                           (max 0 (+ (- root-window-height y)
                                     slothbar-margin-y))
                         0)))
    (list top bottom-strut 0
          (if bottom 0 start-x)
          (if bottom 0 end-x)
          (if bottom start-x 0)
          (if bottom end-x 0))))

(defun slothbar-backend-xcb--configure-struts (backend bar &optional hide?)
  "Configure BAR's struts on BACKEND.
If HIDE? is non-nil, configure struts to make the bar invisible."
  (if hide?
      (slothbar-backend-xcb--do-struts backend bar 0 0 0 0 0 0 0)
    (let* ((root-window-height
            (slot-value
             (xcb:+request-unchecked+reply
                 (slothbar-backend-xcb-connection backend)
               (make-instance 'xcb:GetGeometry
                              :drawable
                              (slothbar-backend-xcb--root-window-id
                               backend)))
             'height))
           (struts (slothbar-backend-xcb--bar-struts
                    bar root-window-height)))
      (apply #'slothbar-backend-xcb--do-struts
             backend bar struts))))

(defun slothbar-backend-xcb--configure-geom (backend bar)
  "Configure BAR's window geometry on BACKEND."
  (when-let* ((surface (slothbar-backend-xcb--surface bar)))
    (let* ((geom (slothbar-backend-xcb--bar-geometry bar))
           (ecw (xcb:+request-checked+request-check
                    (slothbar-backend-xcb-connection backend)
                  (make-instance 'xcb:ConfigureWindow
                                 :window
                                 (slothbar-backend-xcb-surface-window surface)
                                 :value-mask (logior xcb:ConfigWindow:X
                                                     xcb:ConfigWindow:Y
                                                     xcb:ConfigWindow:Width
                                                     xcb:ConfigWindow:Height)
                                 :x (plist-get geom :x)
                                 :y (plist-get geom :y)
                                 :width (plist-get geom :width)
                                 :height (plist-get geom :height)))))
      (slothbar--log-debug*
       "slothbar-refresh: configure window errors: %s" ecw))))

(defun slothbar-backend-xcb--configure-pos (backend bar)
  "Configure BAR's window position on BACKEND."
  (when-let* ((surface (slothbar-backend-xcb--surface bar)))
    (let* ((geom (slothbar-backend-xcb--bar-geometry bar))
           (ecw (xcb:+request-checked+request-check
                    (slothbar-backend-xcb-connection backend)
                  (make-instance 'xcb:ConfigureWindow
                                 :window
                                 (slothbar-backend-xcb-surface-window surface)
                                 :value-mask (logior xcb:ConfigWindow:X
                                                     xcb:ConfigWindow:Y)
                                 :x (plist-get geom :x)
                                 :y (plist-get geom :y)))))
      (slothbar--log-debug*
       "slothbar-refresh: configure window errors: %s" ecw))))

(defun slothbar-backend-xcb--change-background (backend bar &optional color)
  "Change BAR's background pixel attribute in BACKEND with optional COLOR."
  (when-let* ((surface (slothbar-backend-xcb--surface bar)))
    (let* ((geom (slothbar-backend-xcb--bar-geometry bar))
           (connection (slothbar-backend-xcb-connection backend))
           (window (slothbar-backend-xcb-surface-window surface))
           (gc (slothbar-backend-xcb-surface-gc surface))
           (pixmap (slothbar-backend-xcb-surface-pixmap surface)))
      (xcb:+request connection
          (make-instance 'xcb:ChangeWindowAttributes
                         :window window
                         :value-mask (logior xcb:CW:BackPixmap
                                             xcb:CW:BackPixel)
                         :background-pixmap xcb:BackPixmap:ParentRelative
                         :background-pixel
                         (or color (slothbar-backend-xcb--background-pixel))))
      (xcb:+request-checked+request-check connection
          (make-instance 'xcb:ChangeGC
                         :gc gc
                         :value-mask (logior xcb:GC:Background
                                             xcb:GC:Foreground)
                         :background (slothbar-backend-xcb--background-pixel)
                         :foreground (slothbar-backend-xcb--background-pixel)))
      (slothbar-render-fill-rectangle
       connection gc pixmap
       (plist-get geom :width) (plist-get geom :height)))))

(defun slothbar-backend-xcb--configure-wm-hints (backend bar)
  "Configure BAR's icccm and ewmh hints on BACKEND."
  (when-let* ((surface (slothbar-backend-xcb--surface bar)))
    (let* ((geom (slothbar-backend-xcb--bar-geometry bar))
           (connection (slothbar-backend-xcb-connection backend))
           (window (slothbar-backend-xcb-surface-window surface)))
      (xcb:+request-checked connection
          (make-instance 'xcb:icccm:set-WM_SIZE_HINTS
                         :window window
                         :data (xcb:icccm:-WM_SIZE_HINTS
                                :x (plist-get geom :x)
                                :y (plist-get geom :y)
                                :width (plist-get geom :width)
                                :height (plist-get geom :height))))
      (xcb:+request-checked connection
          (make-instance 'xcb:ewmh:set-_NET_WM_DESKTOP
                         :window window
                         :data #xFFFFFFFF)))))

;;; Showing and hiding

(cl-defmethod slothbar-backend-show
    ((backend slothbar-backend-xcb) (bar slothbar))
  "Map BAR and reserve its space in BACKEND."
  (when-let* ((surface (slothbar-backend-xcb--surface bar)))
    (slothbar-backend-xcb--configure-geom backend bar)
    (slothbar-backend-xcb--change-background backend bar)
    (slothbar-backend-xcb--configure-struts backend bar)
    (slothbar-backend-xcb--configure-wm-hints backend bar)
    (let ((connection (slothbar-backend-xcb-connection backend)))
      (xcb:+request connection
          (make-instance 'xcb:MapWindow
                         :window
                         (slothbar-backend-xcb-surface-window surface)))
      (slothbar-backend-xcb--configure-pos backend bar)
      (xcb:flush connection))))

(cl-defmethod slothbar-backend-hide
    ((backend slothbar-backend-xcb) (bar slothbar))
  "Unmap BAR and release its reserved space in BACKEND."
  (when-let* ((surface (slothbar-backend-xcb--surface bar)))
    (slothbar-backend-xcb--configure-struts backend bar t)
    (let ((connection (slothbar-backend-xcb-connection backend)))
      (xcb:+request connection
          (make-instance 'xcb:UnmapWindow
                         :window
                         (slothbar-backend-xcb-surface-window surface)))
      (xcb:flush connection))))

;;; Presentation

(defun slothbar-backend-xcb--damage-intersects-p (x width damage)
  "Return non-nil when X..X+WIDTH intersects a DAMAGE span."
  (or (null damage)
      (cl-some (lambda (span)
                 (and (< (car span) (+ x width))
                      (> (cadr span) x)))
               damage)))

(cl-defmethod slothbar-backend-present
    ((backend slothbar-backend-xcb) (bar slothbar) layout damage)
  "Draw LAYOUT into BAR and update its X window in BACKEND."
  (when-let* ((surface (slothbar-backend-xcb--surface bar)))
    (let* ((geom (slothbar-backend-xcb--bar-geometry bar))
           (bar-width (plist-get geom :width))
           (bar-height (plist-get geom :height))
           (connection (slothbar-backend-xcb-connection backend))
           (window (slothbar-backend-xcb-surface-window surface))
           (gc (slothbar-backend-xcb-surface-gc surface))
           (pixmap (slothbar-backend-xcb-surface-pixmap surface))
           (module-surfaces
            (slothbar-backend-xcb-surface-module-surfaces surface)))
      (if (null damage)
          (xcb:+request connection
              (make-instance 'xcb:CopyArea
                             :src-drawable pixmap
                             :dst-drawable window
                             :gc gc
                             :src-x 0 :src-y 0 :dst-x 0 :dst-y 0
                             :width bar-width :height bar-height))
        (dolist (segment damage)
          (pcase-let ((`(,left ,right) segment))
            (xcb:+request connection
                (make-instance 'xcb:CopyArea
                               :src-drawable pixmap
                               :dst-drawable window
                               :gc gc
                               :src-x left :src-y 0
                               :dst-x left :dst-y 0
                               :width (- right left)
                               :height bar-height)))))
      (dolist (placement layout)
        (pcase-let* ((`((,x ,y) ,m) placement)
                     (width (slothbar-module-width m))
                     (module-surface (gethash m module-surfaces)))
          (when (and module-surface
                     (slothbar-backend-xcb--module-surface-pixmap
                      module-surface)
                     (slothbar-backend-xcb--damage-intersects-p
                      x width damage))
            (xcb:+request connection
                (make-instance 'xcb:CopyArea
                               :src-drawable
                               (slothbar-backend-xcb--module-surface-pixmap
                                module-surface)
                               :dst-drawable window
                               :gc (slothbar-backend-xcb--module-surface-gc
                                    module-surface)
                               :src-x 0 :src-y 0 :dst-x x :dst-y y
                               :width width
                               :height bar-height)))
          (slothbar-module-reposition m x y)))
      (xcb:flush connection))))

;;; Module pixel resources

(defun slothbar-backend-xcb--module-surface-table (module)
  "Return MODULE's owning bar surface table, if any."
  (let ((bar (slothbar-module--bar module)))
    (when-let* ((surface (and bar (slothbar-surface bar))))
      (slothbar-backend-xcb-surface-module-surfaces surface))))

(cl-defmethod slothbar-backend-add-module
    ((backend slothbar-backend-xcb) (module slothbar-module))
  "Give BACKEND the pixel resources MODULE needs to draw."
  (when-let* ((table (slothbar-backend-xcb--module-surface-table module)))
    (pcase-let* ((bar (slothbar-module--bar module))
           (bar-surface (slothbar-surface bar))
           (connection (slothbar-backend-xcb-connection backend))
           (pixmap (xcb:generate-id connection))
           (gc (xcb:generate-id connection))
           ((cl-struct slothbar-module width colors) module)
           (height (slothbar-backend-xcb--bar-height bar))
           (background-pixel
            (slothbar-render-color->pixel
             (slothbar-module-rgb-background-color colors))))
      (slothbar-render-create-pixmap connection pixmap width height)
      (let ((egc
             (xcb:+request-checked+request-check connection
                 (make-instance 'xcb:CreateGC
                                :cid gc
                                :drawable
                                (slothbar-backend-xcb-surface-window
                                 bar-surface)
                                :value-mask (logior xcb:GC:Background
                                                    xcb:GC:Foreground
                                                    xcb:GC:GraphicsExposures)
                                :background background-pixel
                                :foreground background-pixel
                                :graphics-exposures 0))))
        (slothbar--log-debug* "create %s gc, errors %s"
                              (slothbar-module-name module) egc))
      (slothbar-render-fill-rectangle connection gc pixmap width height)
      (puthash module
               (slothbar-backend-xcb--module-surface-create
                :pixmap pixmap
                :picture (slothbar-render-create-picture connection pixmap)
                :pens (make-hash-table :test 'equal)
                :gc gc
                :gs (slothbar-render-create-glyphset connection)
                :cache (make-hash-table :test 'equal)
                :width width
                :height height)
               table))))

(cl-defmethod slothbar-backend-draw-module
    ((backend slothbar-backend-xcb) (module slothbar-module))
  "Draw MODULE's text layout with BACKEND."
  (let* ((table (slothbar-backend-xcb--module-surface-table module))
         (surface (and table (gethash module table))))
    (when surface
      (slothbar-backend-xcb--prepare-module backend surface module)
      (slothbar-backend-xcb--load-glyphs backend module surface)
      (slothbar-backend-xcb--draw-text backend module surface))))

(cl-defmethod slothbar-backend-reset-module-cache
    ((_backend slothbar-backend-xcb) (module slothbar-module))
  "Discard BACKEND's render cache for MODULE."
  (let* ((table (slothbar-backend-xcb--module-surface-table module))
         (surface (and table (gethash module table))))
    (when surface
      (setf (slothbar-backend-xcb--module-surface-cache surface)
            (make-hash-table :test 'equal)))))

(defun slothbar-backend-xcb--module-surface-free-pens (connection surface)
  "Free cached pen pictures for SURFACE on CONNECTION."
  (let ((pens (slothbar-backend-xcb--module-surface-pens surface)))
    (when pens
      (maphash (lambda (_picture pen)
                 (xcb:+request connection
                     (make-instance 'xcb:render:FreePicture
                                    :picture pen)))
               pens)
      (clrhash pens))))

(cl-defmethod slothbar-backend-remove-module
    ((backend slothbar-backend-xcb) (module slothbar-module))
  "Release BACKEND's pixel resources for MODULE."
  (let* ((connection (slothbar-backend-xcb-connection backend))
         (surfaces (slothbar-backend-xcb--module-surface-table module))
         (surface (and surfaces (gethash module surfaces))))
    (when surface
      (slothbar-backend-xcb--module-surface-free-pens connection surface)
      (when (slothbar-backend-xcb--module-surface-picture surface)
        (xcb:+request connection
            (make-instance 'xcb:render:FreePicture
                           :picture
                           (slothbar-backend-xcb--module-surface-picture
                            surface))))
      (when (slothbar-backend-xcb--module-surface-pixmap surface)
        (xcb:+request connection
            (make-instance 'xcb:FreePixmap
                           :pixmap
                           (slothbar-backend-xcb--module-surface-pixmap
                            surface))))
      (when (slothbar-backend-xcb--module-surface-gc surface)
        (xcb:+request connection
            (make-instance 'xcb:FreeGC
                           :gc (slothbar-backend-xcb--module-surface-gc
                                surface))))
      (when (slothbar-backend-xcb--module-surface-gs surface)
        (let ((egs
               (xcb:+request-checked+request-check connection
                   (make-instance 'xcb:render:FreeGlyphSet
                                  :glyphset
                                  (slothbar-backend-xcb--module-surface-gs
                                   surface)))))
          (slothbar--log-debug* "trying to free glyphset, errors %s" egs)))
      (remhash module surfaces))))

(defun slothbar-backend-xcb--prepare-module (backend surface module)
  "Ensure SURFACE's pixmap matches MODULE and clear it before drawing.
A refreshed module may keep the same width while its text shrinks, so the
pixmap is always refilled with the module background.
This is done in the xcb BACKEND."
  (let* ((width (slothbar-module-width module))
         (height (slothbar-backend-xcb--bar-height
                  (slothbar-module--bar module)))
         (connection (slothbar-backend-xcb-connection backend))
         (colors (slothbar-module-colors module))
         (background-pixel
          (slothbar-render-color->pixel
           (slothbar-module-rgb-background-color colors)))
         (gc (slothbar-backend-xcb--module-surface-gc surface)))
    (unless (and (= width
                    (or (slothbar-backend-xcb--module-surface-width surface)
                        0))
                 (= height
                    (or (slothbar-backend-xcb--module-surface-height surface)
                        0)))
      (when (slothbar-backend-xcb--module-surface-picture surface)
        (xcb:+request connection
            (make-instance 'xcb:render:FreePicture
                           :picture
                           (slothbar-backend-xcb--module-surface-picture
                            surface))))
      (let ((pixmap (slothbar-backend-xcb--module-surface-pixmap surface)))
        (when pixmap
          (xcb:+request connection
              (make-instance 'xcb:FreePixmap :pixmap pixmap)))
        (let ((new-pixmap (xcb:generate-id connection)))
          (slothbar-render-create-pixmap connection new-pixmap
                                         width height)
          (setf (slothbar-backend-xcb--module-surface-pixmap surface)
                new-pixmap
                (slothbar-backend-xcb--module-surface-picture surface)
                (slothbar-render-create-picture connection new-pixmap)
                (slothbar-backend-xcb--module-surface-width surface)
                width
                (slothbar-backend-xcb--module-surface-height surface)
                height))))
    (xcb:+request-checked+request-check connection
        (make-instance 'xcb:ChangeGC
                       :gc gc
                       :value-mask (logior xcb:GC:Background
                                           xcb:GC:Foreground)
                       :background background-pixel
                       :foreground background-pixel))
    (slothbar-render-fill-rectangle
     connection gc
     (slothbar-backend-xcb--module-surface-pixmap surface)
     width height)
    surface))

(defun slothbar-backend-xcb--load-glyphs (backend module surface)
  "Load MODULE's glyphs into SURFACE for BACKEND."
  (dolist (pos (slothbar-module-text-layout module))
    (when (fontsloth-layout-glyph-position-p pos)
      (pcase-let* (((cl-struct
                     fontsloth-layout-glyph-position
                     key (parent char-code) (user-data font-data)
                     (font-index font-index)) pos)
                   (cache (slothbar-backend-xcb--module-surface-cache surface))
                   (cache-key (gethash char-code cache)))
        (unless (equal cache-key key)
          (let ((font-path
                 (if (listp font-data)
                     (nth font-index font-data)
                   (slothbar-font-find font-data))))
            (when font-path
              (slothbar-render-load-glyph
               (slothbar-backend-xcb-connection backend)
               (slothbar-backend-xcb--module-surface-gs surface)
               (fontsloth-load-font font-path)
               pos)
              (puthash char-code key cache))))))))

(defun slothbar-backend-xcb--draw-text (backend module surface)
  "Draw MODULE's text into SURFACE for BACKEND."
  (let ((pixmap (slothbar-backend-xcb--module-surface-pixmap surface))
        (gs (slothbar-backend-xcb--module-surface-gs surface)))
    (when (and pixmap gs)
      (let* ((connection (slothbar-backend-xcb-connection backend))
             (picture (slothbar-backend-xcb--module-surface-picture surface))
             (pens (slothbar-backend-xcb--module-surface-pens surface)))
        (dolist (op (slothbar-text-draw-ops
                     (slothbar-module-text-layout module)))
          (let* ((color (slothbar-draw-op-color op))
                 (key (and color
                           (list (slothbar-color-rgb-red color)
                                 (slothbar-color-rgb-green color)
                                 (slothbar-color-rgb-blue color)
                                 (slothbar-color-rgb-alpha color))))
                 (pen (or (and key (gethash key pens))
                          (and key
                               (puthash key
                                        (slothbar-render--create-pen
                                         connection color)
                                        pens)))))
            (slothbar-render-draw-text
             connection pixmap gs
             (slothbar-draw-op-glyph-positions op)
             color picture pen)))))))

;;; Popups

(defun slothbar-backend-xcb--popup-position (bar x y width height)
  "Return clamped root coordinates for a popup of WIDTH x HEIGHT on BAR at X,Y."
  (let* ((geom (slothbar-backend-xcb--bar-geometry bar))
         (bar-x (plist-get geom :x))
         (bar-y (plist-get geom :y))
         (bottom (plist-get geom :bottom))
         (display-geom (ignore-errors
                         (slothbar--find-display-geometry
                          (slothbar-output bar))))
         (mon-x (or (alist-get 'x-offset display-geom) 0))
         (mon-y (or (alist-get 'y-offset display-geom) 0))
         (mon-width (or (alist-get 'width display-geom) 0))
         (mon-height (or (alist-get 'height display-geom) 0))
         (popup-x (+ bar-x (or x 0)))
         (popup-y (if bottom
                      (- (+ bar-y (or y 0)) height)
                    (+ bar-y (or y 0))))
         (max-x (if (> mon-width 0)
                    (max mon-x (- (+ mon-x mon-width) width))
                  popup-x))
         (max-y (if (> mon-height 0)
                    (max mon-y (- (+ mon-y mon-height) height))
                  popup-y)))
    (list (max mon-x (min popup-x max-x))
          (max mon-y (min popup-y max-y)))))

;; Do not replace this with `xcb:renderutil:query-formats' or a raw
;; `QueryPictFormats' request.  That synchronous Render round-trip blocks
;; popup creation (under Xvfb).  The cached setup data is sufficient.
(defun slothbar-backend-xcb--argb-visual (connection)
  "Return a 32-bit TrueColor visual id on CONNECTION, or nil.
Use the cached X setup data so popup creation never performs a blocking
Render round-trip."
  (when-let* ((setup (xcb:get-setup connection))
              (screens (slot-value setup 'roots)))
    (cl-loop for screen in screens
             thereis
             (cl-loop for depth in (slot-value screen 'allowed-depths)
                      when (= 32 (slot-value depth 'depth))
                      thereis
                      (cl-loop for visual in (slot-value depth 'visuals)
                               when (and (= xcb:VisualClass:TrueColor
                                           (slot-value visual 'class))
                                         (= 8 (slot-value visual
                                                          'bits-per-rgb-value)))
                               return (slot-value visual 'visual-id))))))

(cl-defmethod slothbar-backend-create-popup
    ((backend slothbar-backend-xcb) bar x y width height)
  "Create an override-redirect popup for BAR in BACKEND."
  (when-let* ((surface (slothbar-surface bar))
              (connection (slothbar-backend-xcb-connection backend)))
    (when (and (> width 0) (> height 0))
     (let* ((window (xcb:generate-id connection))
           (gc (xcb:generate-id connection))
           (pixmap (xcb:generate-id connection))
           (root (slothbar-backend-xcb--root-window-id backend))
           (argb-visual (when slothbar-xcb-popup-argb
                         (slothbar-backend-xcb--argb-visual connection)))
           (argb (and argb-visual t))
           (depth (if argb
                      32
                    (slot-value (xcb:+request-unchecked+reply
                                    connection
                                    (make-instance 'xcb:GetGeometry
                                                   :drawable root))
                                'depth)))
           (visual (or argb-visual 0))
           (colormap (and argb (xcb:generate-id connection)))
           (background (slothbar-backend-xcb--background-pixel))
           (foreground (slothbar-backend-xcb--foreground-pixel))
           (popup (slothbar-backend-xcb-popup--make
                   :backend backend :bar bar :window window :gc gc
                   :pixmap pixmap :width width :height height
                   :depth depth :argb argb :visual visual :colormap colormap))
           (position (slothbar-backend-xcb--popup-position
                      bar x y width height))
           (popup-x (nth 0 position))
           (popup-y (nth 1 position)))
      (slothbar-render-create-pixmap connection pixmap width height depth)
      (when colormap
        (xcb:+request connection
            (make-instance 'xcb:CreateColormap
                           :alloc xcb:ColormapAlloc:None
                           :mid colormap
                           :window root
                           :visual visual)))
      (xcb:+request connection
          (make-instance 'xcb:CreateWindow
                         :depth depth
                         :wid window
                         :parent root
                         :override-redirect 1
                         :x popup-x
                         :y popup-y
                         :width width
                         :height height
                         :border-width 0
                         :class xcb:WindowClass:InputOutput
                         :visual visual
                         :value-mask (logior xcb:CW:BackPixel
                                             xcb:CW:BorderPixel
                                             (if colormap xcb:CW:Colormap 0)
                                             xcb:CW:EventMask)
                         :background-pixel (if argb 0 background)
                         :border-pixel 0
                         :colormap (or colormap 0)
                         :event-mask (logior xcb:EventMask:Exposure
                                             xcb:EventMask:ButtonPress
                                             xcb:EventMask:ButtonRelease
                                             xcb:EventMask:PointerMotion
                                             xcb:EventMask:EnterWindow
                                             xcb:EventMask:LeaveWindow)))
      (xcb:+request connection
          (make-instance 'xcb:icccm:set-WM_NAME
                         :window window :data "slothbar-popup"))
      (xcb:+request connection
          (make-instance 'xcb:ewmh:set-_NET_WM_WINDOW_TYPE
                         :window window
                         :data `(,xcb:Atom:_NET_WM_WINDOW_TYPE_POPUP_MENU)))
      (xcb:+request connection
          (make-instance 'xcb:ewmh:set-_NET_WM_STATE
                         :window window
                         :data `(,xcb:Atom:_NET_WM_STATE_ABOVE)))
      (unless argb
        (slothbar-backend-xcb--set-popup-opacity
         connection window slothbar-popup-opacity))
      (let ((egc
             (xcb:+request-checked+request-check connection
                 (make-instance 'xcb:CreateGC
                                :cid gc
                                :drawable window
                                :value-mask (logior xcb:GC:Background
                                                    xcb:GC:Foreground)
                                :background background
                                :foreground foreground))))
        (slothbar--log-debug* "popup create gc errors: %s" egc))
      (unless argb
        (slothbar-render-fill-rectangle connection gc pixmap width height))
      (xcb:+request connection
          (make-instance 'xcb:MapWindow :window window))
      (xcb:+request connection
          (make-instance 'xcb:ConfigureWindow
                         :window window
                         :value-mask xcb:ConfigWindow:StackMode
                         :stack-mode xcb:StackMode:Above))
      (slothbar-backend-xcb--grab-popup-pointer connection window)
      (xcb:flush connection)
      (setf (slothbar-backend-xcb-popup-configured popup) t)
      popup))))

(defun slothbar-backend-xcb--popup-opacity-value (&optional opacity)
  "Return OPACITY, defaulting to `slothbar-popup-opacity', as a CARDINAL."
  (round (* #xffffffff
            (max 0.0 (min 1.0
                             (float (or opacity slothbar-popup-opacity 1.0)))))))

(defun slothbar-backend-xcb--set-popup-opacity (connection window opacity)
  "Set WINDOW's EWMH opacity to OPACITY on CONNECTION."
  (xcb:icccm:intern-atoms connection '(_NET_WM_WINDOW_OPACITY))
  (xcb:+request connection
      (make-instance 'xcb:icccm:-ChangeProperty
                     :window window
                     :property (symbol-value
                                'xcb:Atom:_NET_WM_WINDOW_OPACITY)
                     :type xcb:Atom:CARDINAL
                     :format 32
                     :data (list (slothbar-backend-xcb--popup-opacity-value
                                  opacity)))))

(defun slothbar-backend-xcb--popup-opacity ()
  "Return the configured popup opacity, clamped to 0.0..1.0."
  (max 0.0 (min 1.0 (float (or slothbar-popup-opacity 1.0)))))

(defun slothbar-backend-xcb--rgba->argb (data &optional opacity)
  "Convert straight RGBA DATA to premultiplied ARGB ZPixmap bytes.
OPACITY defaults to 1.0."
  (let ((out (make-string (length data) 0))
        (lsb (bound-and-true-p xcb:lsb))
        (opacity (max 0.0 (min 1.0 (float (or opacity 1.0))))))
    (cl-loop for src from 0 below (length data) by 4
             for dst = src do
             (let* ((alpha (round (* (aref data (+ src 3)) opacity)))
                    (red (aref data src))
                    (green (aref data (1+ src)))
                    (blue (aref data (+ src 2))))
               (if lsb
                   (progn
                     (aset out dst (/ (* blue alpha) 255))
                     (aset out (1+ dst) (/ (* green alpha) 255))
                     (aset out (+ dst 2) (/ (* red alpha) 255))
                     (aset out (+ dst 3) alpha))
                 (progn
                   (aset out dst alpha)
                   (aset out (1+ dst) (/ (* red alpha) 255))
                   (aset out (+ dst 2) (/ (* green alpha) 255))
                   (aset out (+ dst 3) (/ (* blue alpha) 255))))))
    out))

(defun slothbar-backend-xcb--rgba->zpixmap (data)
  "Convert straight RGBA DATA to ZPixmap bytes for the X server."
  (let ((out (make-string (length data) 0))
        (lsb (bound-and-true-p xcb:lsb)))
    (cl-loop for src from 0 below (length data) by 4
             for dst = src do
             (if lsb
                 (progn
                   (aset out dst (aref data (+ src 2)))
                   (aset out (1+ dst) (aref data (1+ src)))
                   (aset out (+ dst 2) (aref data src)))
               (progn
                 (aset out dst (aref data src))
                 (aset out (1+ dst) (aref data (1+ src)))
                 (aset out (+ dst 2) (aref data (+ src 2)))))
             (aset out (+ dst 3) 0))
    out))

(defun slothbar-backend-xcb--put-image-chunks
    (connection pixmap gc width height depth data)
  "Upload DATA to PIXMAP on CONNECTION in request-sized row bands.
GC is the graphics context, WIDTH/HEIGHT/DEPTH describe the image, and
DATA is row-major ZPixmap bytes.  Splitting avoids exceeding the X
server's maximum request length, which is especially easy for tall
calendar popups."
  (let* ((max-request (max 256 (xcb:get-maximum-request-length connection)))
         (row-bytes (* width 4))
         (rows (max 1 (/ (- max-request 128) row-bytes))))
    (cl-loop for y from 0 below height by rows
             for chunk = (min rows (- height y))
             for start = (* y row-bytes)
             for end = (* (+ y chunk) row-bytes)
             do (xcb:+request connection
                    (make-instance 'xcb:PutImage
                                   :format xcb:ImageFormat:ZPixmap
                                   :drawable pixmap
                                   :gc gc
                                   :width width
                                   :height chunk
                                   :dst-x 0
                                   :dst-y y
                                   :left-pad 0
                                   :depth depth
                                   :data (substring data start end))))))

(cl-defmethod slothbar-backend-present-popup
    ((backend slothbar-backend-xcb) (popup slothbar-backend-xcb-popup) frame)
  "Present RGBA FRAME in POPUP on BACKEND."
  (when-let* ((connection (slothbar-backend-xcb-connection backend))
              (window (slothbar-backend-xcb-popup-window popup))
              (pixmap (slothbar-backend-xcb-popup-pixmap popup))
              (gc (slothbar-backend-xcb-popup-gc popup)))
    (let* ((width (slothbar-backend-xcb-popup-width popup))
           (height (slothbar-backend-xcb-popup-height popup))
           (depth (slothbar-backend-xcb-popup-depth popup))
           (argb (slothbar-backend-xcb-popup-argb popup))
           (data (if argb
                     (slothbar-backend-xcb--rgba->argb
                      frame (slothbar-backend-xcb--popup-opacity))
                   (slothbar-backend-xcb--rgba->zpixmap frame))))
      (setf (slothbar-backend-xcb-popup-frame popup) frame)
      (slothbar-backend-xcb--put-image-chunks
       connection pixmap gc width height depth data)
      (xcb:+request connection
          (make-instance 'xcb:CopyArea
                         :src-drawable pixmap
                         :dst-drawable window
                         :gc gc
                         :src-x 0 :src-y 0
                         :dst-x 0 :dst-y 0
                         :width width
                         :height height))
      (xcb:flush connection)
      t)))

(cl-defmethod slothbar-backend-popup-surface
    ((_backend slothbar-backend-xcb) (popup slothbar-backend-xcb-popup))
  "Return POPUP's X window id."
  (slothbar-backend-xcb-popup-window popup))

(cl-defmethod slothbar-backend-popup-configured-p
    ((_backend slothbar-backend-xcb) (popup slothbar-backend-xcb-popup))
  "Return non-nil when POPUP has been mapped."
  (slothbar-backend-xcb-popup-configured popup))

(cl-defmethod slothbar-backend-popup-done-p
    ((_backend slothbar-backend-xcb) (popup slothbar-backend-xcb-popup))
  "Return non-nil when POPUP has been destroyed."
  (slothbar-backend-xcb-popup-done popup))

(cl-defmethod slothbar-backend-set-popup-opacity
    ((backend slothbar-backend-xcb) (popup slothbar-backend-xcb-popup)
     opacity)
  "Update POPUP's X window opacity on BACKEND."
  (if (slothbar-backend-xcb-popup-argb popup)
      (when-let* ((frame (slothbar-backend-xcb-popup-frame popup)))
        (let ((slothbar-popup-opacity opacity))
          (slothbar-backend-present-popup backend popup frame)))
    (when-let* ((connection (slothbar-backend-xcb-connection backend))
                (window (slothbar-backend-xcb-popup-window popup)))
      (slothbar-backend-xcb--set-popup-opacity connection window opacity)
      (xcb:flush connection))))

(cl-defmethod slothbar-backend-destroy-popup
    ((backend slothbar-backend-xcb) (popup slothbar-backend-xcb-popup))
  "Destroy POPUP's X window and pixel resources in BACKEND."
  (let ((connection (slothbar-backend-xcb-connection backend)))
    (when connection
      (xcb:+request connection
          (make-instance 'xcb:UngrabPointer :time 0))
      (let ((window (slothbar-backend-xcb-popup-window popup)))
        (when window
          (xcb:+request connection
              (make-instance 'xcb:UnmapWindow :window window))
          (xcb:+request-checked+request-check connection
              (make-instance 'xcb:DestroyWindow :window window))))
      (let ((pixmap (slothbar-backend-xcb-popup-pixmap popup)))
        (when pixmap
          (xcb:+request connection
              (make-instance 'xcb:FreePixmap :pixmap pixmap))))
      (let ((gc (slothbar-backend-xcb-popup-gc popup)))
        (when gc
          (xcb:+request connection
              (make-instance 'xcb:FreeGC :gc gc))))
      (let ((colormap (slothbar-backend-xcb-popup-colormap popup)))
        (when colormap
          (xcb:+request connection
              (make-instance 'xcb:FreeColormap :cmap colormap))))
      (xcb:flush connection)))
  (setf (slothbar-backend-xcb-popup-window popup) nil
        (slothbar-backend-xcb-popup-pixmap popup) nil
        (slothbar-backend-xcb-popup-gc popup) nil
        (slothbar-backend-xcb-popup-colormap popup) nil
        (slothbar-backend-xcb-popup-frame popup) nil
        (slothbar-backend-xcb-popup-configured popup) nil
        (slothbar-backend-xcb-popup-done popup) t))

(defun slothbar-backend-xcb--refresh-popup-window (backend window)
  "Copy the active popup backing pixmap to WINDOW on BACKEND."
  (when (and (fboundp 'slothbar-popup--at-surface)
             (fboundp 'slothbar-popup-state))
    (when-let* ((popup (slothbar-popup--at-surface backend window))
                (state (slothbar-popup-state popup))
                (pixmap (slothbar-backend-xcb-popup-pixmap state))
                (gc (slothbar-backend-xcb-popup-gc state))
                (connection (slothbar-backend-xcb-connection backend)))
      (xcb:+request connection
          (make-instance 'xcb:CopyArea
                         :src-drawable pixmap
                         :dst-drawable window
                         :gc gc
                         :src-x 0 :src-y 0
                         :dst-x 0 :dst-y 0
                         :width (slothbar-backend-xcb-popup-width state)
                         :height (slothbar-backend-xcb-popup-height state)))
      (xcb:flush connection)
      t)))

;;; Event handling

(defun slothbar-backend-xcb--ensure-event-mask (backend win event)
  "Ensure WIN's event mask has EVENT on BACKEND."
  (let ((connection (slothbar-backend-xcb-connection backend)))
    (with-slots (your-event-mask)
        (xcb:+request-unchecked+reply connection
            (make-instance 'xcb:GetWindowAttributes :window win))
      (xcb:+request-checked+request-check connection
          (make-instance 'xcb:ChangeWindowAttributes
                         :window win
                         :value-mask xcb:CW:EventMask
                         :event-mask (logior event your-event-mask))))))

(defun slothbar-backend-xcb--clear-event-mask (win)
  "Clear the event mask from WIN."
  (xcb:+request-checked+request-check (slothbar-xcb-connection)
      (make-instance 'xcb:ChangeWindowAttributes
                     :window win
                     :value-mask xcb:CW:EventMask
                     :event-mask xcb:EventMask:NoEvent)))

(defun slothbar-backend-xcb--on-DestroyNotify (data _synthetic)
  "DestroyNotify.
DATA the event data"
  (slothbar--log-trace* "received destroynotify %s" data))

(defun slothbar-backend-xcb--on-ReparentNotify (data _synthetic)
  "ReparentNotify.
DATA the event data"
  (slothbar--log-trace* "received reparentnotify %s" data))

(defun slothbar-backend-xcb--on-ResizeRequest (data _synthetic)
  "ResizeRequest.
DATA the event data"
  (slothbar--log-trace* "received resizerequest %s" data))

(defun slothbar-backend-xcb--on-PropertyNotify (data _synthetic)
  "PropertyNotify.
DATA the event data"
  (slothbar--log-trace* "received propertynotify %s" data))

(defun slothbar-backend-xcb--on-ClientMessage (data _synthetic)
  "Handle client messages.
DATA the event data"
  (slothbar--log-trace* "received clientmessage %s" data))

(defun slothbar-backend-xcb--on-KeyPress (data _synthetic)
  "TODO: do something useful with keypress DATA."
  (let ((keypress (make-instance 'xcb:KeyPress)))
    (xcb:unmarshal keypress data)
    (with-slots (detail state) keypress
      (let ((keysym (xcb:keysyms:keycode->keysym
                     (slothbar-xcb-connection) detail state)))
        (slothbar--log-debug* "keypress: %s" keysym)))))

(defun slothbar-backend-xcb--bar-for-window (backend window)
  "Return BACKEND's bar whose X window is WINDOW."
  (cl-find-if
   (lambda (bar)
     (let ((surface (slothbar-surface bar)))
       (and surface
            (eql window (slothbar-backend-xcb-surface-window surface)))))
   (slothbar-backend-bars backend)))

(defun slothbar-backend-xcb--popup-for-window (backend window)
  "Return the active popup on BACKEND at WINDOW."
  (when (fboundp 'slothbar-popup--at-surface)
    (slothbar-popup--at-surface backend window)))

(defun slothbar-backend-xcb--dismiss-popup (backend window)
  "Dismiss the popup at WINDOW on BACKEND."
  (when-let* ((popup (slothbar-backend-xcb--popup-for-window backend window))
              (done (slothbar-popup-done-function popup)))
    (funcall done))
  (when-let* ((popup (slothbar-backend-xcb--popup-for-window backend window)))
    (when (slothbar-popup-state popup)
      (slothbar-popup-destroy popup))))

(defun slothbar-backend-xcb--grab-popup-pointer (connection window)
  "Grab the pointer for popup WINDOW on CONNECTION."
  (xcb:+request connection
      (make-instance 'xcb:GrabPointer
                     :owner-events 0
                     :grab-window window
                     :event-mask (logior xcb:EventMask:ButtonPress
                                         xcb:EventMask:ButtonRelease
                                         xcb:EventMask:PointerMotion
                                         xcb:EventMask:EnterWindow
                                         xcb:EventMask:LeaveWindow)
                     :pointer-mode xcb:GrabMode:Async
                     :keyboard-mode xcb:GrabMode:Async
                     :confine-to 0
                     :cursor 0
                     :time 0)))

(defun slothbar-backend-xcb--on-MotionNotify (backend data _synthetic)
  "Dispatch pointer motion event DATA on BACKEND."
  (let ((event (make-instance 'xcb:MotionNotify)))
    (xcb:unmarshal event data)
    (let ((window (slot-value event 'event))
          (bar (slothbar-backend-xcb--bar-for-window
                backend (slot-value event 'event))))
      (with-slots ((x event-x) (y event-y)) event
        (if bar
            (condition-case err
                (run-hook-with-args 'slothbar-backend-pointer-motion-hook
                                    backend bar x y)
              (error
               (slothbar--log-debug*
                "pointer motion hook error: %S" err)))
          (when (fboundp 'slothbar-popup-dispatch-motion)
            (slothbar-popup-dispatch-motion backend window x y)))))))

(defun slothbar-backend-xcb--on-LeaveNotify (backend data _synthetic)
  "Clear pointer hover state on BACKEND from DATA."
  (let ((event (make-instance 'xcb:LeaveNotify)))
    (xcb:unmarshal event data)
    (when (fboundp 'slothbar-popup-dispatch-motion)
      (slothbar-popup-dispatch-motion
       backend (slot-value event 'event) nil nil)))
  (dolist (bar (slothbar-backend-bars backend))
    (condition-case err
        (run-hook-with-args 'slothbar-backend-pointer-motion-hook
                            backend bar nil nil)
      (error
       (slothbar--log-debug*
        "pointer motion hook error: %S" err)))))

(defun slothbar-backend-xcb--on-ButtonPress (backend data _synthetic)
  "Dispatch a pointer button press event DATA on BACKEND."
  (let ((event (make-instance 'xcb:ButtonPress)))
    (xcb:unmarshal event data)
    (let ((window (slot-value event 'event))
          (bar (slothbar-backend-xcb--bar-for-window
                backend (slot-value event 'event))))
      (with-slots ((x event-x) (y event-y) detail) event
        (let ((button (pcase detail
                        (1 :left)
                        (2 :middle)
                        (3 :right)
                        (4 :scroll-up)
                        (5 :scroll-down))))
          (when button
            (if bar
                (condition-case err
                    (run-hook-with-args
                     'slothbar-backend-pointer-button-hook
                     backend bar x y button)
                  (error
                   (slothbar--log-debug*
                    "pointer button hook error: %S" err)))
              (when-let* ((popup (slothbar-backend-xcb--popup-for-window
                                  backend window))
                          (state (slothbar-popup-state popup)))
                (if (and (>= x 0) (< x (slothbar-backend-xcb-popup-width state))
                         (>= y 0) (< y (slothbar-backend-xcb-popup-height state)))
                    (when (fboundp 'slothbar-popup-dispatch-button)
                      (slothbar-popup-dispatch-button
                       backend window x y button))
                  (slothbar-backend-xcb--dismiss-popup backend window))))))))))

(defun slothbar-backend-xcb--on-Expose (data _synthetic)
  "Redraw the exposed bar or popup and restart the refresh timer.
DATA is the X Expose event."
  (slothbar--log-debug* "slothbar received expose %s" data)
  (let* ((event (make-instance 'xcb:Expose))
         (_ (xcb:unmarshal event data))
         (window (slot-value event 'window))
         (bar (and slothbar--backend
                   (slothbar-backend-xcb--bar-for-window
                    slothbar--backend window))))
    (when bar
      (dolist (m (slothbar-module-list bar))
        (when (slothbar-module-p m)
          (setf (slothbar-module-needs-refresh? m) t)))
      (run-at-time 0 nil
                   (lambda ()
                     (when (and slothbar--backend
                                (memq bar slothbar--bars))
                       (slothbar-refresh-modules nil bar)))))
    (when slothbar--backend
      (slothbar-backend-xcb--refresh-popup-window slothbar--backend window)))
  (when slothbar--enabled
    (when slothbar--module-refresh-timer
      (slothbar--log-debug* "slothbar restarting module refresh timer")
      (cancel-timer slothbar--module-refresh-timer)
      (setq slothbar--module-refresh-timer nil))
    (slothbar--start-module-refresh-timer))
  (when (and slothbar--enabled slothbar--geometry-changed?)
    (setq slothbar--geometry-changed? nil)
    (run-at-time 0 nil #'slothbar-refresh-modules)))

;;; Backend lifecycle

(cl-defmethod slothbar-backend-open ((backend slothbar-backend-xcb))
  "Open BACKEND's X connection.  Bar windows are created separately."
  (let ((connection (xcb:connect)))
    (setf (slothbar-backend-xcb-connection backend) connection)
    ;; apparently ewmh initializes icccm automatically
    (xcb:ewmh:init connection)
    (slothbar-backend-xcb--ensure-event-mask
     backend (slothbar-backend-xcb--root-window-id backend)
     xcb:EventMask:PropertyChange)
    (set-process-query-on-exit-flag (slot-value connection 'process) nil)
    ;; Attach event listeners.
    (xcb:+event connection 'xcb:DestroyNotify
                #'slothbar-backend-xcb--on-DestroyNotify)
    (xcb:+event connection 'xcb:ReparentNotify
                #'slothbar-backend-xcb--on-ReparentNotify)
    (xcb:+event connection 'xcb:ResizeRequest
                #'slothbar-backend-xcb--on-ResizeRequest)
    (xcb:+event connection 'xcb:PropertyNotify
                #'slothbar-backend-xcb--on-PropertyNotify)
    (xcb:+event connection 'xcb:ClientMessage
                #'slothbar-backend-xcb--on-ClientMessage)
    (xcb:+event connection 'xcb:KeyPress
                #'slothbar-backend-xcb--on-KeyPress)
    (xcb:+event connection 'xcb:ButtonPress
                (lambda (data synthetic)
                  (slothbar-backend-xcb--on-ButtonPress
                   backend data synthetic)))
    (xcb:+event connection 'xcb:MotionNotify
                (lambda (data synthetic)
                  (slothbar-backend-xcb--on-MotionNotify
                   backend data synthetic)))
    (xcb:+event connection 'xcb:LeaveNotify
                (lambda (data synthetic)
                  (slothbar-backend-xcb--on-LeaveNotify
                   backend data synthetic)))
    (xcb:+event connection 'xcb:Expose
                #'slothbar-backend-xcb--on-Expose)
    backend))

(cl-defmethod slothbar-backend-create-bar
    ((backend slothbar-backend-xcb) (bar slothbar))
  "Create BAR's dock window and pixel resources on BACKEND."
  (let* ((connection (slothbar-backend-xcb-connection backend))
         (background-pixel (slothbar-backend-xcb--background-pixel))
         (id (xcb:generate-id connection))
         (surface (slothbar-backend-xcb-surface--make
                   :backend backend
                   :bar bar
                   :window id
                   :gc (xcb:generate-id connection)
                   :pixmap (xcb:generate-id connection)))
         (geom (slothbar-backend-xcb--bar-geometry bar))
         (width (plist-get geom :width))
         (height (plist-get geom :height))
         (parent (slothbar-backend-xcb--root-window-id backend))
         (depth (slot-value (xcb:+request-unchecked+reply
                                connection
                                (make-instance 'xcb:GetGeometry
                                               :drawable parent))
                            'depth)))
    (setf (slothbar-surface bar) surface)
    (push bar (slothbar-backend-bars backend))
    (slothbar--log-debug* "Slothbar window id: %s" id)
    (xcb:+request connection
        (make-instance 'xcb:CreateWindow
                       :depth depth
                       :wid id
                       :parent parent
                       :override-redirect 1
                       :x (plist-get geom :x)
                       :y (plist-get geom :y)
                       :width width
                       :height height
                       :border-width 1
                       :class xcb:WindowClass:InputOutput
                       :visual 0
                       :value-mask (logior xcb:CW:BackPixmap
                                           (if background-pixel
                                               xcb:CW:BackPixel 0)
                                           xcb:CW:EventMask)
                       :background-pixmap xcb:BackPixmap:ParentRelative
                       :background-pixel background-pixel
                       :event-mask (logior xcb:EventMask:Exposure
                                           xcb:EventMask:KeyPress
                                           xcb:EventMask:ButtonPress
                                           xcb:EventMask:PointerMotion
                                           xcb:EventMask:LeaveWindow
                                           xcb:EventMask:PropertyChange
                                           xcb:EventMask:SubstructureNotify)))
    (xcb:+request connection
        (make-instance 'xcb:icccm:set-WM_NAME
                       :window id
                       :data "slothbar"))
    (xcb:+request connection
        (make-instance 'xcb:icccm:set-WM_CLASS
                       :window id
                       :instance-name "slothbar"
                       :class-name "Slothbar"))
    (xcb:+request connection
        (make-instance 'xcb:ewmh:set-_NET_WM_WINDOW_TYPE
                       :window id
                       :data `(,xcb:Atom:_NET_WM_WINDOW_TYPE_DOCK)))
    (xcb:+request connection
        (make-instance 'xcb:ewmh:set-_NET_WM_STATE
                       :window id
                       :data `(,xcb:Atom:_NET_WM_STATE_STICKY
                               ,xcb:Atom:_NET_WM_STATE_ABOVE)))
    (slothbar-render-create-pixmap connection
                                   (slothbar-backend-xcb-surface-pixmap surface)
                                   width height)
    (let ((egc
           (xcb:+request-checked+request-check connection
               (make-instance 'xcb:CreateGC
                              :cid (slothbar-backend-xcb-surface-gc surface)
                              :drawable id
                              :value-mask (logior xcb:GC:Background
                                                  xcb:GC:Foreground)
                              :background
                              (slothbar-backend-xcb--background-pixel)
                              :foreground
                              (slothbar-backend-xcb--foreground-pixel)))))
      (slothbar--log-debug* "slothbar init create gc errors: %s" egc))
    (slothbar-render-fill-rectangle
     connection
     (slothbar-backend-xcb-surface-gc surface)
     (slothbar-backend-xcb-surface-pixmap surface)
     width height)
    (xcb:flush connection)
    surface))

(cl-defmethod slothbar-backend-destroy-bar
    ((backend slothbar-backend-xcb) (bar slothbar))
  "Destroy BAR's window and pixel resources on BACKEND."
  (let* ((connection (slothbar-backend-xcb-connection backend))
         (surface (slothbar-surface bar)))
    (when (and connection surface)
      (let ((window (slothbar-backend-xcb-surface-window surface))
            (gc (slothbar-backend-xcb-surface-gc surface)))
        (when window
          (xcb:+request connection
              (make-instance 'xcb:UnmapWindow :window window)))
        (when gc
          (xcb:+request connection
              (make-instance 'xcb:FreeGC :gc gc)))
        (when window
          (xcb:+request-checked+request-check connection
              (make-instance 'xcb:DestroyWindow :window window))))
      (clrhash (slothbar-backend-xcb-surface-module-surfaces surface))
      (xcb:flush connection))
    (setf (slothbar-surface bar) nil
          (slothbar-backend-bars backend)
          (delq bar (slothbar-backend-bars backend)))))

(cl-defmethod slothbar-backend-close ((backend slothbar-backend-xcb))
  "Tear down BACKEND's connection."
  (let ((connection (slothbar-backend-xcb-connection backend)))
    (when connection
      (slothbar-render-clear-format-cache connection)
      (xcb:disconnect connection)
      (setf (slothbar-backend-xcb-connection backend) nil)))
  nil)

(provide 'slothbar-backend-xcb)
;;; slothbar-backend-xcb.el ends here
