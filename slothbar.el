;;; slothbar.el --- Emacs X window manager status bar -*- lexical-binding: t -*-

;; Copyright (C) 2025 Jo Gay <jo.gay@mailfence.com>

;; Author: Jo Gay <jo.gay@mailfence.com>
;;         Agnes Li <agnes.li@mailfence.com>
;; Version: 0.34.0
;; Homepage: https://codeberg.org/agnes-li/slothbar
;; Package-Requires: ((all-the-icons "5.0.0") (backlight "1.4") (compat "29.1") (dash "2.1.0") (f "0.20.0") (fontsloth "0.19.1") (log4e "0.3.3") (nerd-icons "0.1.0") (s "1.12.0") (volume "1.0") (xelb "0.18") (emacs "28.1"))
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

;; This package uses xelb to build a dock bar on X11 and elwl/wlr-layer-shell
;; to build a bar on Wayland.

;; An example configuration with use-package:
;;
;; Each entry in `slothbar-bars' is one bar definition.  Its :modules
;; value is the layout/module list.  The remaining keys configure the bar.

;; (use-package slothbar
;;   :config
;;   (require 'slothbar-module-requires)
;;   (setq slothbar-bars '((:modules
;;                          (:left
;;                           ;; XEmbed tray; skipped automatically on Wayland
;;                           slothbar-tray-create
;;                           slothbar-date-create
;;                           slothbar-workspaces-create
;;
;;                           :center slothbar-focus-create
;;                           :right slothbar-wifi-create
;;
;;                           ;; default output channel volume
;;                           slothbar-volume-create
;;                           ;; specify the Capture channel
;;                           ;; for microphone volume
;;                           (lambda ()
;;                            (slothbar-volume-create
;;                              :icon '((1 . ?󰍭) (110 . ?󰍬))
;;                              :channel "Capture"
;;                              :format "^8^f2^[^f4%i^]%p"))
;;                           slothbar-backlight-create
;;                           slothbar-battery-create)
;;                          :bottom t ; nil for top
;;                          ;; :each = one bar on every output
;;                          ;; "<output name>" = one specific output
;;                          :output :each)))
;;   ;; X RandR output hotplug.  Wayland output hotplug is automatic.
;;   (slothbar-randr-mode))

;; then M-x: slothbar-mode
;; To exit:
;; M-x: slothbar-mode

;; On first run, font discovery and loading can add a noticeable delay
;; before the bar appears.  With byte-compiled fontsloth and one of
;; the preferred nerd-bundle fonts available, an isolated cold-cache
;; load measured about 0.4 seconds in one test environment.
;; Interpreted fontsloth, or multiple very large fonts, can take
;; several seconds.  Fonts configured in slothbar-font-candidates are
;; cached for later runs, so warm starts are much faster.  Run `maak
;; test-font-cache' to re-measure; it reports which fontsloth file was
;; loaded.

;; Check the default value of slothbar-font-candidates in
;; slothbar-font.el to determine a minimal set of fonts.

;; E.g. if slothbar-font-candidates is:
;;   '(("Aporetic Sans" "IBM Plex Serif" "Deja Vu Serif" "Cantarell")
;;     ("Font Awesome")
;;     ("Aporetic Sans Mono" "IBM Plex Mono" "DejaVu Sans Mono:style=Book")
;;     ("all-the-icons")
;;     ("Symbols Nerd Font Mono"))
;; then for module format strings using:
;; + ^f0 ensure one of Aporetic Sans, IBM Plex Serif, Deja Vu Serif, or
;;   Cantarell is installed
;; + ^f1 install the free version of font awesome
;; + ^f2 ensure one of Aporetic Sans Mono, IBM Plex Mono, or Deja Vu Sans
;;   Mono is installed
;; + ^f3 run M-x all-the-icons-install-fonts (or install another way)
;; + ^f4 run M-x nerd-icons-install-fonts (or install another way)

;;; Code:

(require 'cl-lib)
(require 'cl-print)
(require 'fontsloth)
(require 'pcase)
(require 'seq)

(require 'slothbar-backend)
(require 'slothbar-bar-layout)
(require 'slothbar-color)
(require 'slothbar-module)
(require 'slothbar-util)
(require 'slothbar-log)

(defgroup slothbar nil
  "Slothbar is a status bar that displays as a dock or layer-shell window."
  :group 'display)

(defvar slothbar--enabled nil "Non-nil if slothbar is enabled.")

(cl-defstruct
    (slothbar
     (:constructor slothbar-create)
     (:copier nil))
  "A rendered status bar instance."
  id
  config
  display-backend
  output
  surface
  module-list
  placements
  hovered-module
  (pixel-width 0 :type 'integer)
  (pixel-height 0 :type 'integer)
  font-px-sizes
  (local-x-offset 0 :type 'integer)
  (layout-placed nil)
  (x-offset 0 :type 'integer)
  (y-offset 0 :type 'integer)
  (scale 1 :type 'integer)
  (bottom nil :type 'boolean)
  visible)

(defvar slothbar--bars nil
  "The active list of `slothbar' instances.")

(defvar slothbar--bar nil
  "The current `slothbar' instance during a scoped operation.")

(cl-defmethod cl-print-object ((bar slothbar) stream)
  "Print BAR compactly into STREAM.
This provides a compact representation for Help and `cl-prin1'."
  (slothbar--print-object-fields
   stream "#<slothbar"
   (list (format "id=%S" (slothbar-id bar))
         (format "size=%dx%d" (slothbar-pixel-width bar)
                 (slothbar-pixel-height bar))
         (format "scale=%s" (slothbar-scale bar))
         (format "visible=%S" (slothbar-visible bar))
         (format "modules=%d" (length (slothbar-module-list bar))))))

(defcustom slothbar-width (display-pixel-width)
  "Slothbar width.

Defaults to the width obtained from `display-pixel-width'.  The Wayland
backend replaces this with the width supplied by a layer-surface configure
event."
  :type 'integer
  :group 'slothbar)

(require 'slothbar-layout)

(defcustom slothbar-height 20
  "Slothbar height."
  :type 'integer
  :group 'slothbar)

(require 'slothbar-font)

(defcustom slothbar-offset-x 0
  "Bar display x offset in pixels."
  :type 'integer
  :group 'slothbar)

(defcustom slothbar-offset-y 0
  "Bar display y offset in pixels."
  :type 'integer
  :group 'slothbar)

(defcustom slothbar-margin-y 2
  "Gap in pixels between the bar and its anchored screen edge.
The gap is included in the X strut and Wayland exclusive zone, so tiled
windows stop at the bar's inner edge.  This currently applies globally to
all bars.  Per-bar margins and independent top/bottom margins are not yet
supported."
  :type 'integer
  :group 'slothbar)

(defcustom slothbar-preferred-display "eDP-1"
  "If multiple displays are connected:

- nil indicates to automatically choose one.  If the slothbar-randr
  extension is enabled, this will be the primary display
- string should be the display name as reported by
  `display-monitor-attributes-list' on X or by `wl_output.name' on Wayland"
  :type '(choice (const :tag "auto" nil)
		 string)
  :group 'slothbar)

(defcustom slothbar-is-bottom nil
  "Non-nil to position slothbar at the bottom of the display and nil for top."
  :type 'boolean
  :group 'slothbar)

(defcustom slothbar-modules nil
  "List of slothbar module constructor names with optional layout instructions.

E.g.: (:left
       `slothbar-tray-create' `slothbar-date-create'
       :right
       `slothbar-wifi-create' `slothbar-volume-create'
       `slothbar-backlight-create' `slothbar-battery-create')"
  :type '(repeat (choice (radio :tag "Layout instruction keyword" :value :left
                                (const :left) (const :right) (const :center))
                         (function :tag "Module constructor or lambda"
                                   :value slothbar-date-create)))
  :group 'slothbar
  :require 'slothbar-module-requires)

(defcustom slothbar-backend 'auto
  "Display backend to use.

`auto' prefers Wayland when WAYLAND_DISPLAY names an existing socket and the
elwl client is loadable; otherwise it uses xcb.  Set `xcb' or `wayland' to
choose explicitly."
  :type '(choice (const :tag "Automatic" auto)
                 (const :tag "X11 (xcb)" xcb)
                 (const :tag "Wayland" wayland))
  :group 'slothbar)

(defcustom slothbar-bars nil
  "Bar definitions.

When non-nil, this list is authoritative: one bar is created for each
entry and each matching output, and no legacy default bar is added.
When nil, a non-nil `slothbar-modules' creates one legacy bar.  When
both are nil, no bars are created.

Each entry is a plist with the following keys:

- `:id' distinguishes bars that would otherwise have the same output.
- `:output' selects the output or outputs:
  - nil or omitted: one bar on `slothbar-preferred-display', or the
    first connected output.
  - a string: one bar while that output exists.
  - a list of strings: one bar for each listed output that exists.
  - `:each': one bar for every connected output.
  Multiple entries may use `:each' to create multiple bars per output.
- `:modules' is the module list or layout instructions for this bar.
  Omitted means use `slothbar-modules'; nil means an empty bar.
- `:height', `:width', `:offset-x', `:offset-y', and `:bottom' override
  the corresponding global geometry settings.

Changing this variable while slothbar is running reconciles the bar list.
Bars with a `:id' are updated in place; bars without one are matched by
config index and output.

The XEmbed tray is single-instance: if it appears in more than one bar,
the first configured bar keeps it and later instances are skipped."
  :type '(repeat plist)
  :group 'slothbar
  :require 'slothbar-module-requires)

(defcustom slothbar-before-init-hook nil
  "Functions to run when before slothbar is initialized."
  :type 'hook
  :group 'slothbar)

(defcustom slothbar-before-module-init-hook nil
  "Functions to run before modules are initialized."
  :type 'hook
  :group 'slothbar)

(defcustom slothbar-after-init-hook nil
  "Functions to run when after slothbar is initialized."
  :type 'hook
  :group 'slothbar)

(defcustom slothbar-before-exit-hook nil
  "Functions to run when before slothbar exits."
  :type 'hook
  :group 'slothbar)

(defcustom slothbar-after-exit-hook nil
  "Functions to run when after slothbar exits."
  :type 'hook
  :group 'slothbar)

(defvar slothbar--modules nil
  "List of slothbar modules with optional layout instructions.")

(defvar slothbar--visible nil
  "Non-nil if the bar is visible.")

(defvar slothbar--last-layout nil
  "The most recent module layout, used to route pointer clicks.")

(defvar slothbar--hovered-module nil
  "The module currently under the pointer, or nil.")

(defmacro slothbar--global-minor-mode-body (name &optional init exit)
  "Global minor mode body for mode with NAME.

The INIT and EXIT functions are added to
`slothbar-before-module-init-hook' and `slothbar-before-exit-hook'
respectively.  If a display backend exists, the mode is immediately
enabled or disabled."
  (declare (indent 1) (debug t))
  (let* ((mode (intern (format "slothbar-%s-mode" name)))
         (init (or init (intern (format "slothbar-%s--init" name))))
         (exit (or exit (intern (format "slothbar-%s--exit" name)))))
    `(progn
       (cond
        (,mode
         (add-hook 'slothbar-before-module-init-hook #',init)
         (add-hook 'slothbar-before-exit-hook #',exit)
         (when slothbar--backend (,init)))
        (t
         (remove-hook 'slothbar-before-module-init-hook #',init)
         (remove-hook 'slothbar-before-exit-hook #',exit)
         (when slothbar--backend (,exit)))))))

(defsubst slothbar-enabled-p ()
  "Return t if slothbar is enabled."
  slothbar--enabled)

(defun slothbar--background-color ()
  "Return the current background color as a `slothbar-color-rgb'."
  (slothbar-color-from-name (slothbar-util--find-background-color)))

(defun slothbar--foreground-color ()
  "Return the current foreground color as a `slothbar-color-rgb'."
  (slothbar-color-from-name (slothbar-util--find-foreground-color)))

(defun slothbar--find-display-geometry (&optional display)
  "Find DISPLAY geometry as an alist of x-offset, y-offset, width, and height.

If DISPLAY is not found, the value chosen is the first found in
`display-monitor-attributes-list'."
  (let* ((all-attrs (display-monitor-attributes-list))
	 (display-attrs
	  (or (seq-some
	       (lambda (l) (when (equal (alist-get 'name l) display) l)) all-attrs)
	      (car all-attrs)))
	 (geom (alist-get 'geometry display-attrs)))
    `((x-offset . ,(car geom))
      (y-offset . ,(cadr geom))
      (width . ,(caddr geom))
      (height . ,(cadddr geom)))))

(defmacro slothbar--with-bar (bar &rest body)
  "Evaluate BODY with BAR as the current bar and geometry."
  (declare (indent 1) (debug t))
  `(let* ((,bar ,bar)
          (slothbar--bar ,bar)
          (slothbar-width (slothbar-pixel-width ,bar))
          (slothbar-height (slothbar-pixel-height ,bar))
          (slothbar-font-px-size (or (slothbar-font-px-sizes ,bar)
                                     slothbar-font-px-size))
          (slothbar-offset-x (slothbar-x-offset ,bar))
          (slothbar-offset-y (slothbar-y-offset ,bar))
          (slothbar-is-bottom (slothbar-bottom ,bar)))
     ,@body))

(defun slothbar-show ()
  "Show every active bar."
  (dolist (bar (or slothbar--bars (list slothbar--bar)))
    (when bar
      (slothbar--with-bar bar
        (let ((backend (slothbar-display-backend bar)))
          (when backend
            (slothbar-backend-show backend bar)
            (setf (slothbar-visible bar) t))))))
  (setq slothbar--visible t))

(defun slothbar-hide ()
  "Hide every active bar."
  (dolist (bar (or slothbar--bars (list slothbar--bar)))
    (when bar
      (slothbar--with-bar bar
        (let ((backend (slothbar-display-backend bar)))
          (when backend
            (slothbar-backend-hide backend bar)
            (setf (slothbar-visible bar) nil))))))
  (setq slothbar--visible nil))

(defun slothbar-hide-show ()
  "Hide slothbar if visible and show if hidden."
  (interactive)
  (if slothbar--visible
      (slothbar-hide)
    (slothbar-show)))

(defun slothbar--refresh (&optional unmap?)
  "Refresh the bar.

If UNMAP? is non-nil, first unmap the window."
  (when slothbar--visible
    (when unmap?
      (slothbar-hide))
    (slothbar-show)))

(defun slothbar--on-theme-change (_)
  "A function to run when the Emacs theme changes.

Remap colors in every bar and refresh the display."
  (setq slothbar-color-map-fg (slothbar-color--gen-color-map))
  (when (slothbar-enabled-p)
    (let ((background (slothbar--background-color))
          (foreground (slothbar--foreground-color))
          (bars (or slothbar--bars (list slothbar--bar))))
      (dolist (bar bars)
        (when bar
          (let ((modules (or (slothbar-module-list bar)
                             slothbar--modules)))
            (dolist (m modules)
              (when (slothbar-module-p m)
                (let ((colors (slothbar-module-colors m)))
                  (setf (slothbar-module-rgb-background-color colors)
                        background
                        (slothbar-module-rgb-foreground-color colors)
                        foreground
                        (slothbar-module-needs-refresh? m) t))))))))
    (run-with-idle-timer
     0 nil
     (lambda ()
       (slothbar--refresh t)
       (slothbar-refresh-modules)))))

(defvar slothbar--reported-module-failures (make-hash-table :test 'eq)
  "Modules whose failures have already been reported in this run.")

(defun slothbar--report-module-failure (module phase err)
  "Report MODULE's ERR during PHASE without signaling."
  (let ((name (if (slothbar-module-p module)
                  (or (slothbar-module-name module) "anonymous")
                "anonymous")))
    (slothbar--log-error "Slothbar module %s failed during %s: %S"
                         name phase err)
    (unless (gethash module slothbar--reported-module-failures)
      (puthash module t slothbar--reported-module-failures)
      (display-warning
       'slothbar
       (format "Slothbar module `%s' failed during %s: %s. It has been disabled for this run."
               name phase (error-message-string err))
       :warning))))

(defun slothbar--module-init-safe (module)
  "Initialize MODULE, returning non-nil when it succeeds."
  (condition-case err
      (progn
        (slothbar-module-init module)
        t)
    (error
     (slothbar--report-module-failure module "initialization" err)
     (ignore-errors (slothbar-module-exit module))
     (setf (slothbar-module-initialized module) nil)
     nil)))

(defun slothbar--module-refresh-safe (module)
  "Refresh MODULE, disabling it when it fails."
  (condition-case err
      (progn
        (slothbar-module-refresh module)
        t)
    (error
     (slothbar--report-module-failure module "refresh" err)
     (setf (slothbar-module-needs-refresh? module) nil)
     (ignore-errors (slothbar-module-exit module))
     (let ((bar (slothbar-module--bar module)))
       (when bar
         (setf (slothbar-module-list bar)
               (delq module (slothbar-module-list bar)))))
     (setq slothbar--modules (delq module slothbar--modules))
     nil)))

(defun slothbar--init-modules (bar)
  "Initialize BAR's modules, dropping modules that fail to initialize."
  (setf (slothbar-module-list bar)
        (cl-loop for module in (slothbar-module-list bar)
                 if (or (not (slothbar-module-p module))
                        (slothbar--module-init-safe module))
                 collect module)))

(defun slothbar--changed-placement-modules (old-layout new-layout modules)
  "Return MODULES whose placement differs between OLD-LAYOUT and NEW-LAYOUT."
  (cl-remove-if-not
   (lambda (module)
     (when (slothbar-module-p module)
       (let ((old (cl-find module old-layout :key #'cadr :test #'eq))
             (new (cl-find module new-layout :key #'cadr :test #'eq)))
         (not (and old new (equal (car old) (car new)))))))
   modules))

(defvar slothbar--geometry-changed? nil
  "Non-nil when the bar geometry changed.
Cleared by `slothbar-refresh-modules' after the change is processed.")

(cl-defun slothbar-refresh-modules (&optional modules bar)
  "Refresh bars whose modules or geometry changed, and present them.
MODULES, when non-nil, is used instead of each bar's module list.
When BAR is non-nil, only that bar is refreshed."
  (let ((geometry-changed slothbar--geometry-changed?)
        (bars (if bar (list bar)
                (or slothbar--bars (list slothbar--bar)))))
    (when geometry-changed
      (setq slothbar--geometry-changed? nil)
      (dolist (bar bars)
        (slothbar--with-bar bar
          (slothbar--refresh-bar-font-px-sizes bar)
          (dolist (m (slothbar-module-list bar))
            (when (slothbar-module-p m)
              (setf (slothbar-module-needs-refresh? m) t
                    (slothbar-module-cache m) (make-hash-table :test 'equal))
              (when (slothbar-display-backend bar)
                (slothbar-backend-reset-module-cache
                 (slothbar-display-backend bar) m))))))
      (slothbar--refresh))
    (dolist (bar bars)
      (when bar
        (slothbar--with-bar bar
          (let* ((modules (or modules
                              (slothbar-module-list bar)
                              slothbar--modules))
                 (width (slothbar-pixel-width bar))
                 (backend (slothbar-display-backend bar))
                 (dirty
                  (or geometry-changed
                      (cl-some (lambda (m)
                                 (and (slothbar-module-p m)
                                      (slothbar-module-needs-refresh? m)))
                               modules)))
                 (first (null (slothbar-placements bar))))
            (when (or dirty first)
              (let* ((dirty-modules
                      (cl-remove-if-not
                       (lambda (m)
                         (and (slothbar-module-p m)
                              (slothbar-module-needs-refresh? m)))
                       modules))
                     (old-layout
                      (or (slothbar-placements bar)
                          (slothbar-layout-coordinate
                           (slothbar-layout modules) 0 0 width)))
                     (old-widths
                      (cl-loop for placement in old-layout
                               collect (cons (cadr placement)
                                             (slothbar-module-width
                                              (cadr placement)))))
                     (prev-extents (slothbar-layout-extents old-layout)))
                (dolist (m modules)
                  (when (slothbar-module-p m)
                    (unless (slothbar--module-refresh-safe m)
                      (setq modules (delq m modules)))))
                (let* ((new-layout
                        (slothbar-layout-coordinate
                         (slothbar-layout modules) 0 0 width))
                       (new-extents (slothbar-layout-extents new-layout))
                       (extent-damage
                        (unless (equal prev-extents new-extents)
                          (slothbar-layout-subtract-extents
                           new-extents prev-extents)))
                       (changed-modules
                        (slothbar--changed-placement-modules
                         old-layout new-layout modules))
                       (damage
                        (unless first
                          (slothbar--merge-damage
                           (append
                            extent-damage
                            (slothbar--content-damage
                             old-layout old-widths new-layout
                             (append dirty-modules changed-modules)))))))
                  (setq slothbar--last-layout new-layout)
                  (setf (slothbar-placements bar) new-layout)
                  (when backend
                    (slothbar-backend-present
                     backend bar new-layout damage)))))))))))

(defun slothbar--merge-damage (spans)
  "Sort and merge horizontal damage SPANS."
  (let ((spans (sort (cl-remove-if-not
                     (lambda (span)
                       (and (consp span)
                            (numberp (car span))
                            (numberp (cadr span))
                            (< (car span) (cadr span))))
                     (copy-sequence spans))
                    (lambda (a b) (< (car a) (car b)))))
        (merged nil))
    (dolist (span spans)
      (if (and merged (<= (car span) (cadar merged)))
          (setf (cadar merged) (max (cadar merged) (cadr span)))
        (push (list (car span) (cadr span)) merged)))
    (nreverse merged)))

(defun slothbar--content-damage (old-layout old-widths new-layout modules)
  "Return damage spans for MODULES between OLD-LAYOUT and NEW-LAYOUT.
OLD-WIDTHS maps modules to their widths before refresh."
  (slothbar--merge-damage
   (cl-loop for module in modules
            when (slothbar-module-p module)
            append
            (let* ((old-placement
                    (cl-find module old-layout :key #'cadr :test #'eq))
                   (new-placement
                    (cl-find module new-layout :key #'cadr :test #'eq))
                   (old-width (cdr (assq module old-widths)))
                   (new-width (slothbar-module-width module))
                   (left (cond ((and old-placement new-placement)
                                (min (caar old-placement)
                                     (caar new-placement)))
                               (old-placement (caar old-placement))
                               (new-placement (caar new-placement))))
                   (right (cond ((and old-placement new-placement)
                                 (max (+ (caar old-placement) (or old-width 0))
                                      (+ (caar new-placement) new-width)))
                                (old-placement
                                 (+ (caar old-placement) (or old-width 0)))
                                (new-placement
                                 (+ (caar new-placement) new-width)))))
              (when (and left right) (list (list left right)))))))

(defun slothbar--module-placement-at (x y &optional bar)
  "Return BAR's layout placement containing X and Y, or nil."
  (let ((bar (or bar slothbar--bar)))
    (cl-find-if
     (lambda (placement)
       (pcase-let ((`((,px ,py) ,m) placement))
         (and (>= x px)
              (< x (+ px (slothbar-module-width m)))
              (>= y py)
              (< y (+ py (if bar
                              (slothbar-pixel-height bar)
                            slothbar-height))))))
     (or (and bar (slothbar-placements bar))
         slothbar--last-layout))))

(defun slothbar--click (x y button &optional bar)
  "Dispatch a click at X,Y with BUTTON to BAR's module under it.
X and Y are bar-local logical coordinates."
  (let ((placement (slothbar--module-placement-at x y bar)))
    (when placement
      (pcase-let ((`((,px ,py) ,m) placement))
        (slothbar-module-action m button (- x px) (- y py))))))

(defun slothbar--clear-hover (&optional bar)
  "Tell BAR's hovered module that the pointer has left it."
  (let ((bar (or bar slothbar--bar)))
    (when bar
      (let ((hovered (slothbar-hovered-module bar)))
        (when hovered
          (slothbar-module-hover hovered nil nil)
          (setf (slothbar-hovered-module bar) nil))))))

(defun slothbar--on-pointer-motion (backend bar x y)
  "Route pointer motion on BAR's BACKEND at X,Y to the module under it."
  (when (and slothbar--enabled bar
             (eq backend (slothbar-display-backend bar)))
    (slothbar--with-bar bar
      (let ((placement (and x y (slothbar--module-placement-at x y bar))))
        (if (null placement)
            (slothbar--clear-hover bar)
          (pcase-let ((`((,px ,py) ,m) placement))
            (unless (eq m (slothbar-hovered-module bar))
              (slothbar--clear-hover bar)
              (setf (slothbar-hovered-module bar) m))
            (slothbar-module-hover m (- x px) (- y py))))))))

(defun slothbar--on-pointer-button (backend bar x y button)
  "Route a pointer BUTTON press on BAR's BACKEND at X,Y to a module."
  (when (and slothbar--enabled bar
             (eq backend (slothbar-display-backend bar)))
    (slothbar--with-bar bar
      (slothbar--click x y button bar))))

(defun slothbar--watch-modules (_ nval oper where)
  "With OPER eq \\='set and nil WHERE, refresh `slothbar--modules' with NVAL."
  (when (and slothbar--enabled (not where) (eq 'set oper))
    ;; exit modules that have been removed
    (dolist (m slothbar--modules)
      (when (slothbar-module-p m)
        (unless (seq-contains-p nval m #'eq)
          (slothbar-module-exit m))))
    ;; check for uninitialized modules
    (dolist (m nval)
      (when (slothbar-module-p m)
        (unless (slothbar-module-initialized m)
          (unless (slothbar--module-init-safe m)
            (setq nval (delq m nval))))))
    (when slothbar--bar
      (setf (slothbar-module-list slothbar--bar) nval))
    (slothbar-refresh-modules nval)))


(defvar slothbar--module-refresh-timer nil)
(defun slothbar--start-module-refresh-timer ()
  "Start a timer to periodically refresh the modules.
Cancel any existing timer first so repeated startup paths cannot duplicate it."
  (when slothbar--module-refresh-timer
    (cancel-timer slothbar--module-refresh-timer))
  (setq slothbar--module-refresh-timer
        (run-at-time nil 10 #'slothbar-refresh-modules)))

(defun slothbar--construct-modules (&optional bar modules)
  "Construct MODULES for BAR, or the current environment when BAR is nil."
  (let* ((config (and bar (slothbar-config bar)))
         (constructors
          (cond
           (modules modules)
           ((and config (plist-member config :modules))
            (plist-get config :modules))
           (t slothbar-modules)))
         (backend (if bar (slothbar-display-backend bar) slothbar--backend))
         (built
          (seq-filter
           (lambda (m)
             (or (not (slothbar-module-p m))
                 (null backend)
                 (if (slothbar-module-supported-p m backend)
                     t
                   (message
                    "Slothbar: skipping %s; not supported on the %s backend"
                    (slothbar-module-name m)
                    (slothbar-backend-kind backend))
                   nil)))
           (mapcar (lambda (val)
                     (cond
                      ((or (keywordp val) (slothbar-module-p val))
                       val)
                      ((functionp val)
                       (funcall val))
                      ((and (listp val) (functionp (car val)))
                       (apply (car val) (cdr val)))
                      (t (error "Unsupported type in slothbar-bars: %s"
                                val))))
                   constructors))))
    ;; Set the backend before singleton filtering so backend-specific
    ;; singleton policies can inspect it.
    (dolist (m built)
      (when (slothbar-module-p m)
        (setf (slothbar-module-backend m) backend)))
    (let ((claimed
           (cl-loop for other in slothbar--bars
                    unless (eq other bar)
                    append (cl-loop for m in (slothbar-module-list other)
                                    when (slothbar-module-p m)
                                    collect (slothbar-module-singleton-id m))))
          (kept nil))
      (dolist (m built)
        (let ((id (and (slothbar-module-p m)
                       (slothbar-module-singleton-id m))))
          (cond
           ((and id (member id claimed))
            (message "Slothbar: skipping %s; %s is already provided"
                     (slothbar-module-name m) id))
           (t
            (when id (push id claimed))
            (push m kept)))))
      (setq built (nreverse kept)))
    (dolist (m built)
      (when (slothbar-module-p m)
        (setf (slothbar-module-bar m) bar)))
    (if bar
        (setf (slothbar-module-list bar) built)
      (setq slothbar--modules built))
    built))

(defun slothbar--bar-configs ()
  "Return the configured bar definitions.

A non-nil `slothbar-bars' is authoritative.  Otherwise, a non-nil
`slothbar-modules' creates the legacy single default bar.  With neither
configured, no bars are created."
  (cond
   (slothbar-bars slothbar-bars)
   (slothbar-modules (list nil))
   (t nil)))

(defun slothbar--refresh-bar-font-px-sizes (bar)
  "Recompute BAR's per-bar font pixel sizes."
  (setf (slothbar-font-px-sizes bar)
        (slothbar-font--precompute-px-sizes
         (slothbar-pixel-height bar)
         slothbar-font--color-code-map)))

(defun slothbar--bar-layout-outputs (output outputs)
  "Expand bar layout OUTPUT to a list of matching output names.
OUTPUTS is the list of available output names."
  (cond
   ((null output) (list nil))
   ((eq output :each) outputs)
   ((listp output)
    (cl-loop for name in output
             when (member name outputs)
             collect name))
   ((stringp output)
    (when (member output outputs)
      (list output)))
   (t nil)))

(defun slothbar--bar-rect (config geometry &optional local-x width)
  "Compute geometry for CONFIG in GEOMETRY.
LOCAL-X is the output-local bar x coordinate.  WIDTH is its resolved width.
When either is nil, retain legacy per-bar offset/width behavior."
  (let* ((height (or (plist-get config :height) slothbar-height))
         (bottom (if (plist-member config :bottom)
                     (plist-get config :bottom)
                   slothbar-is-bottom))
         (geom-x (alist-get 'x-offset geometry))
         (x-offset (if (numberp local-x)
                       (+ (or geom-x 0) local-x)
                     (or (plist-get config :offset-x) geom-x)))
         (width (if (numberp width)
                    width
                  (or (plist-get config :width)
                      (alist-get 'width geometry))))
         (y-offset (or (plist-get config :offset-y)
                       (if bottom
                           (- (+ (alist-get 'y-offset geometry)
                                 (alist-get 'height geometry))
                              height)
                         (alist-get 'y-offset geometry)))))
    (list :height height :bottom bottom
          :local-x (or local-x 0)
          :width width :x-offset x-offset :y-offset y-offset)))

(defun slothbar--make-bar
    (backend config index geometry &optional output placement)
  "Create a bar from CONFIG for BACKEND on OUTPUT.
INDEX identifies CONFIG among the bar definitions.  GEOMETRY supplies
fallback offsets.  PLACEMENT, when non-nil, supplies :x and :width from
bar-group layout."
  (let* ((local-x (and placement (plist-member placement :x)
                       (plist-get placement :x)))
         (placement-width (and placement
                               (plist-member placement :width)
                               (plist-get placement :width)))
         (rect (slothbar--bar-rect config geometry local-x placement-width))
         (height (plist-get rect :height))
         (bottom (plist-get rect :bottom))
         (local-x (plist-get rect :local-x))
         (width (plist-get rect :width))
         (x-offset (plist-get rect :x-offset))
         (y-offset (plist-get rect :y-offset)))
    (slothbar-create
     :id (list (or (plist-get config :id) index) output)
     :config config
     :display-backend backend
     :output output
     :pixel-width width
     :pixel-height height
     :font-px-sizes (slothbar-font--precompute-px-sizes
                     height slothbar-font--color-code-map)
     :local-x-offset local-x
     :layout-placed (and placement
                         (or (plist-member placement :x)
                             (plist-member placement :width))
                         t)
     :x-offset x-offset
     :y-offset y-offset
     :bottom bottom)))

(defvar slothbar--output-change-timer nil
  "Debounce timer for output changes.")

(defvar slothbar--reconciling nil
  "Non-nil while `slothbar--reconcile-bars' is running.")

(defvar slothbar--reconcile-pending nil
  "Non-nil when another reconciliation is needed.")

(defun slothbar--bar-layout-item-output (item group)
  "Return ITEM's output selector, falling back to GROUP's output."
  (let ((config (slothbar-bar-layout-item-config item)))
    (if (plist-member config :output)
        (plist-get config :output)
      (slothbar-bar-layout-group-output group))))

(defun slothbar--desired-bar-specs (backend)
  "Return desired bar specs for BACKEND from `slothbar-bars'."
  (let* ((outputs (slothbar-backend-output-names backend))
         (groups (slothbar-bar-layout-normalize
                  (slothbar--bar-configs)))
         (index-table (make-hash-table :test 'eq))
         (next-index 0)
         (specs nil))
    (dolist (group groups)
      (dolist (item (slothbar-bar-layout-group-items group))
        (when (eq :bar (slothbar-bar-layout-item-kind item))
          (puthash item next-index index-table)
          (setq next-index (1+ next-index)))))
    (dolist (group groups)
      (let* ((items (slothbar-bar-layout-group-items group))
             (bar-items
              (cl-remove-if-not
               (lambda (item)
                 (eq :bar (slothbar-bar-layout-item-kind item)))
               items))
             (flat (and (= 1 (length items))
                        (= 1 (length bar-items))
                        (null (slothbar-bar-layout-item-directive
                               (car bar-items))))))
        (if flat
            (let* ((item (car bar-items))
                   (config (slothbar-bar-layout-item-config item))
                   (index (gethash item index-table))
                   (group-outputs
                    (slothbar--bar-layout-outputs
                     (slothbar--bar-layout-item-output item group)
                     outputs)))
              (dolist (output group-outputs)
                (push (list :config config :index index :output output)
                      specs)))
          ;; Expand a group per output, filtering bars to those matching it.
          (let (candidate-outputs)
            (dolist (item bar-items)
              (dolist (output
                       (slothbar--bar-layout-outputs
                        (slothbar--bar-layout-item-output item group)
                        outputs))
                (unless (member output candidate-outputs)
                  (push output candidate-outputs))))
            (dolist (output (nreverse candidate-outputs))
              (let* ((filtered
                      (cl-remove-if-not
                       (lambda (item)
                         (if (eq :bar (slothbar-bar-layout-item-kind item))
                             (member
                              output
                              (slothbar--bar-layout-outputs
                               (slothbar--bar-layout-item-output item group)
                               outputs))
                           t))
                       items))
                     (group-for-output
                      (slothbar-bar-layout-group-create
                       :output output :items filtered))
                     (geom (slothbar--find-display-geometry
                            (or output slothbar-preferred-display)))
                     (available (or (alist-get 'width geom)
                                    slothbar-width
                                    0))
                     (placements
                      (slothbar-bar-layout group-for-output available)))
                (dolist (placement placements)
                  (let ((item (slothbar-bar-layout-placement-item placement)))
                    (when (eq :bar (slothbar-bar-layout-item-kind item))
                      (let* ((config
                              (slothbar-bar-layout-item-config item))
                             (index (gethash item index-table)))
                        (push (list
                               :config config :index index :output output
                               :x (slothbar-bar-layout-placement-x placement)
                               :width (slothbar-bar-layout-placement-width
                                       placement)
                               :layout t)
                              specs)))))))))))
    (nreverse specs)))

(defun slothbar--bar-by-id (id bars)
  "Return the bar in BARS whose id is ID."
  (cl-find id bars :key #'slothbar-id :test #'equal))

(defun slothbar--bar-key (bar)
  "Return the configuration key for BAR.
A bar with an explicit `:id' is matched by that id alone; otherwise it is
matched by its config index and output."
  (let ((id (plist-get (slothbar-config bar) :id)))
    (if id (list id) (slothbar-id bar))))

(defun slothbar--spec-key (spec)
  "Return the configuration key for bar spec SPEC."
  (let* ((config (plist-get spec :config))
         (id (plist-get config :id)))
    (if id
        (list id)
      (list (plist-get spec :index) (plist-get spec :output)))))

(defun slothbar--update-bar (backend bar spec)
  "Update BAR in place from SPEC.
Keep BAR's identity so a configured :id survives runtime configuration
changes.  Recreate only the BACKEND surface/modules that actually changed."
  (let* ((config (plist-get spec :config))
         (index (plist-get spec :index))
         (output (plist-get spec :output))
         (geom (slothbar--find-display-geometry
                (or output slothbar-preferred-display)))
         (placement-local-x (and (plist-member spec :x)
                                 (plist-get spec :x)))
         (placement-width (and (plist-member spec :width)
                               (plist-get spec :width)))
         (rect (slothbar--bar-rect config geom
                                   placement-local-x placement-width))
         (height (plist-get rect :height))
         (bottom (plist-get rect :bottom))
         (local-x (plist-get rect :local-x))
         (width (plist-get rect :width))
         (x-offset (plist-get rect :x-offset))
         (y-offset (plist-get rect :y-offset))
         (layout-placed
          (and (or (plist-member spec :x) (plist-member spec :width)) t))
         (old-config (slothbar-config bar))
         (old-output (slothbar-output bar))
         (old-height (slothbar-pixel-height bar))
         (old-width (slothbar-pixel-width bar))
         (old-local-x (slothbar-local-x-offset bar))
         (old-layout-placed (slothbar-layout-placed bar))
         (old-x (slothbar-x-offset bar))
         (old-y (slothbar-y-offset bar))
         (old-bottom (slothbar-bottom bar))
         (old-modules (if (plist-member old-config :modules)
                          (list (plist-get old-config :modules))
                        :inherit))
         (new-modules (if (plist-member config :modules)
                          (list (plist-get config :modules))
                        :inherit))
         (output-changed
          (or (not (equal (plist-get old-config :output)
                          (plist-get config :output)))
              (and output
                   (not (equal
                         (slothbar-backend-output-name backend output)
                         (slothbar-backend-output-name backend old-output))))))
         (width-changed (not (equal width old-width)))
         (surface-changed
          (or output-changed
              width-changed
              (not (equal height old-height))
              (not (equal x-offset old-x))
              (not (equal y-offset old-y))
              (not (equal bottom old-bottom))
              (not (equal local-x old-local-x))
              (not (equal layout-placed old-layout-placed))))
         (modules-changed (not (equal old-modules new-modules)))
         (changed (or surface-changed
                      modules-changed
                      (not (equal old-config config)))))
    (when changed
      (when (or surface-changed modules-changed)
        (dolist (m (slothbar-module-list bar))
          (when (slothbar-module-p m)
            (slothbar-module-exit m)))
        (setf (slothbar-module-list bar) nil))
      (when surface-changed
        (slothbar--with-bar bar
          (ignore-errors (slothbar-backend-destroy-bar backend bar))))
      (setf (slothbar-config bar) config
            (slothbar-id bar) (list (or (plist-get config :id) index) output)
            (slothbar-pixel-height bar) height
            (slothbar-pixel-width bar) width
            (slothbar-local-x-offset bar) local-x
            (slothbar-layout-placed bar) layout-placed
            (slothbar-x-offset bar) x-offset
            (slothbar-y-offset bar) y-offset
            (slothbar-bottom bar) bottom)
      (when surface-changed
        ;; Let the backend replace the configuration string with its
        ;; resolved output object for Wayland; otherwise retain it.
        (setf (slothbar-output bar) output))
      (slothbar--refresh-bar-font-px-sizes bar)
      (when (or surface-changed modules-changed)
        (slothbar--with-bar bar
          (when surface-changed
            (slothbar-backend-create-bar backend bar))
          (slothbar--construct-modules bar)
          (slothbar--init-modules bar)
          (when (and surface-changed
                     slothbar--enabled
                     (slothbar-visible bar))
            (slothbar-backend-show backend bar)))))
    changed))

(defun slothbar--reconcile-bars ()
  "Create, update, and destroy bars to match outputs and configuration."
  (when slothbar--reconciling
    (setq slothbar--reconcile-pending t))
  (unless slothbar--reconciling
    (setq slothbar--reconciling t)
    (unwind-protect
        (when slothbar--backend
          (let* ((backend slothbar--backend)
                 (specs (slothbar--desired-bar-specs backend))
                 (remaining (copy-sequence specs))
                 (existing slothbar--bars)
                 (kept nil)
                 (updated nil))
            ;; Update bars whose configured :id still exists; remove the rest.
            (dolist (bar existing)
              (let ((spec (cl-find (slothbar--bar-key bar)
                                   remaining
                                   :key #'slothbar--spec-key
                                   :test #'equal)))
                (if spec
                    (progn
                      (setq remaining (delq spec remaining))
                      (push bar kept)
                      (when (slothbar--update-bar backend bar spec)
                        (setq updated t)))
                  (slothbar--with-bar bar
                    (dolist (m (slothbar-module-list bar))
                      (when (slothbar-module-p m)
                        (slothbar-module-exit m)))
                    (ignore-errors
                      (slothbar-backend-destroy-bar backend bar))))))
            (setq kept (nreverse kept))
            ;; Keep the global bar list current while creating new bars so
            ;; module construction can see singleton modules already claimed.
            (setq slothbar--bars kept)
            ;; Add bars for new specs.
            (dolist (spec remaining)
              (let* ((config (plist-get spec :config))
                     (index (plist-get spec :index))
                     (output (plist-get spec :output))
                     (id (list (or (plist-get config :id) index) output)))
                (unless (slothbar--bar-by-id id kept)
                  (let* ((geom (slothbar--find-display-geometry
                                (or output slothbar-preferred-display)))
                         (bar (slothbar--make-bar
                               backend config index geom output spec)))
                    (setq kept (append kept (list bar)))
                    (setq slothbar--bars kept)
                    (slothbar--with-bar bar
                      (slothbar-backend-create-bar backend bar)
                      (slothbar--construct-modules bar)
                      (slothbar--init-modules bar)
                      (when slothbar--enabled
                        (slothbar-backend-show backend bar)
                        (setf (slothbar-visible bar) t)))))))
            (let ((changed
                   (not (equal (mapcar #'slothbar-id existing)
                               (mapcar #'slothbar-id kept)))))
              (setq slothbar--bars kept
                    slothbar--bar (car kept)
                    slothbar--modules (and kept
                                           (slothbar-module-list (car kept))))
              (when (and (or changed updated) slothbar--enabled)
                (run-at-time 0 nil #'slothbar-refresh-modules)))))
      (setq slothbar--reconciling nil)
      (when slothbar--reconcile-pending
        (setq slothbar--reconcile-pending nil)
        (run-at-time 0 nil #'slothbar--reconcile-bars)))))

(defun slothbar--on-output-change (backend)
  "Reconcile bars after BACKEND reports an output change."
  (when (and (eq backend slothbar--backend) slothbar--enabled)
    (when slothbar--output-change-timer
      (cancel-timer slothbar--output-change-timer))
    (setq slothbar--output-change-timer
          (run-at-time 0.1 nil
                       (lambda ()
                         (setq slothbar--output-change-timer nil)
                         (slothbar--reconcile-bars))))))

(defun slothbar--bar-inherits-modules-p (bar)
  "Return non-nil when BAR takes its modules from `slothbar-modules'."
  (not (plist-member (slothbar-config bar) :modules)))

(defun slothbar--reload-bar-modules (bar)
  "Exit and rebuild BAR's modules using its configured fallback."
  (dolist (m (slothbar-module-list bar))
    (when (slothbar-module-p m)
      (slothbar-module-exit m)))
  (setf (slothbar-module-list bar) nil)
  (slothbar--with-bar bar
    (slothbar--construct-modules bar)
    (slothbar--init-modules bar))
  (slothbar-refresh-modules nil bar))

(defun slothbar--watch-slothbar-modules (_ nval oper where)
  "(Re)construct inherited modules when `slothbar-modules' is modified.

`slothbar-modules' is considered modified when different from NVAL.
Bars with an explicit :modules entry keep their own module list.
Do this only when OPER eq \='set and WHERE is nil."
  (when (and (not where) (eq 'set oper)
             (not (equal nval slothbar-modules)))
    (run-at-time
     0 nil
     (lambda ()
       (if slothbar--bars
           (dolist (bar slothbar--bars)
             (when (slothbar--bar-inherits-modules-p bar)
               (slothbar--reload-bar-modules bar)))
         (if slothbar--bar
             (slothbar--reload-bar-modules slothbar--bar)
           (slothbar--construct-modules)))))))

(defun slothbar--watch-slothbar-bars (_ nval oper where)
  "Reconcile bars when `slothbar-bars' is modified.

`slothbar-bars' is considered modified when different from NVAL.
Do this only when OPER eq \='set, WHERE is nil, and slothbar is running."
  (when (and slothbar--enabled
             (not where)
             (eq 'set oper)
             (not (equal nval slothbar-bars)))
    (run-at-time 0 nil #'slothbar--reconcile-bars)))

(defun slothbar--start ()
  "Start slothbar: open the backend, create bars, and initialize modules."
  (clrhash slothbar--reported-module-failures)
  (run-hook-with-args 'slothbar-before-init-hook)
  (cl-assert (not slothbar--backend))
  (slothbar--log-enable-logging)
  (let ((geom (slothbar--find-display-geometry slothbar-preferred-display)))
    (setq slothbar-offset-x (alist-get 'x-offset geom)
	  slothbar-offset-y (if slothbar-is-bottom
                               (- (+ (alist-get 'y-offset geom)
                                     (alist-get 'height geom))
                                  slothbar-height)
                             (alist-get 'y-offset geom))
	  slothbar-width (alist-get 'width geom))
    (setq slothbar-font-px-size
          (slothbar-font--precompute-px-sizes
           slothbar-height slothbar-font--color-code-map))
    (setq slothbar--backend (slothbar-backend-create slothbar-backend))
    (slothbar-backend-open slothbar--backend)
    (run-hooks 'slothbar-before-module-init-hook)
    (slothbar--reconcile-bars)
    (add-hook 'slothbar-backend-output-change-hook
              #'slothbar--on-output-change)
    (add-hook 'slothbar-backend-pointer-button-hook
              #'slothbar--on-pointer-button)
    (add-hook 'slothbar-backend-pointer-motion-hook
              #'slothbar--on-pointer-motion)
    (add-variable-watcher 'slothbar-modules #'slothbar--watch-slothbar-modules)
    (add-variable-watcher 'slothbar-bars #'slothbar--watch-slothbar-bars)
    (add-variable-watcher 'slothbar--modules #'slothbar--watch-modules)
    (slothbar-show)
    (slothbar-refresh-modules)
    (setq slothbar--enabled t)
    (slothbar--start-module-refresh-timer)
    (run-hook-with-args 'slothbar-after-init-hook)))

(defun slothbar-refresh ()
  "Refresh bar geometry and modules."
  (interactive)
  (dolist (bar (or slothbar--bars (list slothbar--bar)))
    (when bar
      (let* ((config (slothbar-config bar))
             (display (or (slothbar-output bar)
                          (let ((configured (plist-get config :output)))
                            (and (stringp configured) configured))
                          slothbar-preferred-display))
             (geom (slothbar--find-display-geometry display))
             (height (or (plist-get config :height)
                         (slothbar-pixel-height bar)))
             (layout-placed (slothbar-layout-placed bar))
             (width (if layout-placed
                        (slothbar-pixel-width bar)
                      (or (plist-get config :width)
                          (alist-get 'width geom))))
             (x-offset (if layout-placed
                           (+ (or (alist-get 'x-offset geom) 0)
                              (slothbar-local-x-offset bar))
                         (or (plist-get config :offset-x)
                             (alist-get 'x-offset geom))))
             (y-offset (or (plist-get config :offset-y)
                           (if (slothbar-bottom bar)
                               (- (+ (alist-get 'y-offset geom)
                                     (alist-get 'height geom))
                                  height)
                             (alist-get 'y-offset geom)))))
        (setf (slothbar-pixel-width bar) width
              (slothbar-pixel-height bar) height
              (slothbar-x-offset bar) x-offset
              (slothbar-y-offset bar) y-offset)
        (slothbar--refresh-bar-font-px-sizes bar))))
  (setq slothbar--geometry-changed? t)
  (run-at-time 0 nil #'slothbar-refresh-modules))

;;;###autoload
(defun slothbar ()
  "Start slothbar."
  (if (display-graphic-p)
      (slothbar--start-safe)
    (message "Slothbar requires a graphical display to run")))

;;;###autoload
(defun slothbar-exit ()
  "Exit slothbar."
  (run-hook-with-args 'slothbar-before-exit-hook)
  (when slothbar--module-refresh-timer
    (cancel-timer slothbar--module-refresh-timer)
    (setq slothbar--module-refresh-timer nil))
  (when slothbar--output-change-timer
    (cancel-timer slothbar--output-change-timer)
    (setq slothbar--output-change-timer nil))
  (remove-hook 'slothbar-backend-output-change-hook
               #'slothbar--on-output-change)
  (remove-hook 'slothbar-backend-pointer-button-hook
               #'slothbar--on-pointer-button)
  (remove-hook 'slothbar-backend-pointer-motion-hook
               #'slothbar--on-pointer-motion)
  (let ((modules nil))
    (dolist (bar slothbar--bars)
      (slothbar--clear-hover bar)
      (setq modules (append (slothbar-module-list bar) modules)))
    ;; Recover modules that are no longer reachable through the active bars,
    ;; such as after a partial startup failure or a lost legacy bar.
    (when slothbar--bar
      (setq modules (append (slothbar-module-list slothbar--bar) modules)))
    (setq modules (append slothbar--modules modules))
    (dolist (m (cl-remove-duplicates
                (cl-remove-if-not #'slothbar-module-p modules)
                :test #'eq))
      (ignore-errors (slothbar-module-exit m))))
  (when (fboundp 'slothbar-focus--reset)
    (slothbar-focus--reset))
  (when (fboundp 'slothbar-sysinfo--reset)
    (slothbar-sysinfo--reset))
  (setq slothbar--last-layout nil)
  (setq slothbar--enabled nil)
  (remove-variable-watcher 'slothbar-modules #'slothbar--watch-slothbar-modules)
  (remove-variable-watcher 'slothbar-bars #'slothbar--watch-slothbar-bars)
  (remove-variable-watcher 'slothbar--modules #'slothbar--watch-modules)
  (when (fboundp 'slothbar-popup-close-all)
    (slothbar-popup-close-all))
  (dolist (bar slothbar--bars)
    (when slothbar--backend
      (ignore-errors
        (slothbar-backend-destroy-bar slothbar--backend bar))))
  (when slothbar--backend
    (slothbar-backend-close slothbar--backend)
    (run-hook-with-args 'slothbar-after-exit-hook))
  (setq slothbar--backend nil
        slothbar--bars nil
        slothbar--bar nil
        slothbar--modules nil
        slothbar--visible nil))

(defun slothbar--cleanup-mode-hooks ()
  "Remove hooks and watchers installed by `slothbar-mode'."
  (remove-hook 'enable-theme-functions #'slothbar--on-theme-change)
  (remove-hook 'disable-theme-functions #'slothbar--on-theme-change)
  (remove-variable-watcher 'slothbar-height #'slothbar-font--watch-px-size)
  (remove-variable-watcher 'slothbar-font-candidates
                           #'slothbar-font--watch-font-candidates)
  (remove-variable-watcher 'slothbar-font-candidate-fallbacks
                           #'slothbar-font--watch-font-fallbacks)
  (remove-variable-watcher 'slothbar-font--color-code-map
                           #'slothbar-font--watch-px-size))

(defun slothbar--start-safe ()
  "Start slothbar, reporting fatal errors without trapping the mode on."
  (condition-case err
      (slothbar--start)
    (error
     (slothbar--log-error "Slothbar startup failed: %S" err)
     (display-warning
      'slothbar
      (format "Slothbar failed to start: %s" (error-message-string err))
      :warning)
     (ignore-errors (slothbar-exit))
     (slothbar--cleanup-mode-hooks)
     (setq slothbar-mode nil))))

;;;###autoload
(define-minor-mode slothbar-mode
  "Slothbar-mode provides a window manager status bar."
  :global t
  :lighter " 🦥"
  (when (and slothbar-mode (not (slothbar-enabled-p)))
    (add-variable-watcher 'slothbar-height #'slothbar-font--watch-px-size)
    (add-hook 'enable-theme-functions #'slothbar--on-theme-change)
    (add-hook 'disable-theme-functions #'slothbar--on-theme-change)
    (setq  slothbar-color-map-fg (slothbar-color--gen-color-map)
           slothbar-font--color-code-map (slothbar-font-map-candidates)
           slothbar-font--fallback-code-map
           (slothbar-font-map-candidate-fallbacks))
    (add-variable-watcher 'slothbar-font-candidates
                          #'slothbar-font--watch-font-candidates)
    (add-variable-watcher 'slothbar-font-candidate-fallbacks
                          #'slothbar-font--watch-font-fallbacks)
    (add-variable-watcher 'slothbar-font--color-code-map
                          #'slothbar-font--watch-px-size)
    (slothbar))
  (when (not slothbar-mode)
    (slothbar-exit)
    (slothbar--cleanup-mode-hooks)))

(defun slothbar--helpful-printable-value-p (value)
  "Return non-nil when VALUE should use slothbar's `cl-print' methods."
  (or (slothbar-p value)
      (slothbar-module-p value)
      (slothbar-backend-p value)
      (slothbar-color-rgb-p value)
      (slothbar-module-rgb-p value)
      (and (proper-list-p value)
           (seq-some #'slothbar--helpful-printable-value-p value))))

(defun slothbar--helpful-pretty-print-advice (orig value)
  "Use `cl-prin1' for slothbar structures in Helpful.
ORIG is Helpful's pretty-printer
VALUE is the value being shown."
  (if (condition-case nil
          (slothbar--helpful-printable-value-p value)
        (error nil))
      (condition-case nil
          (let ((print-circle t))
            (cl-prin1-to-string value))
        (error (funcall orig value)))
    (funcall orig value)))

;;;###autoload
(defun slothbar-install-helpful-pp-advice ()
  "Make Helpful use slothbar's compact `cl-print-object' methods."
  (interactive)
  (unless (require 'helpful nil t)
    (user-error "Helpful is not installed"))
  (unless (advice-member-p #'slothbar--helpful-pretty-print-advice
                           'helpful--pretty-print)
    (advice-add 'helpful--pretty-print :around
                #'slothbar--helpful-pretty-print-advice))
  (message "Slothbar: Helpful pretty-printing advice enabled"))

;;;###autoload
(defun slothbar-remove-helpful-pp-advice ()
  "Remove slothbar's Helpful pretty-printing advice."
  (interactive)
  (when (and (fboundp 'helpful--pretty-print)
             (advice-member-p #'slothbar--helpful-pretty-print-advice
                              'helpful--pretty-print))
    (advice-remove 'helpful--pretty-print
                   #'slothbar--helpful-pretty-print-advice))
  (message "Slothbar: Helpful pretty-printing advice disabled"))

(defconst slothbar-debug-info-features
  '(system-tray ewmh randr pointer-input focused-window ext-workspace
    surface layer-shell buffer-scale exclusive-zone)
  "Backend capabilities reported by `slothbar-debug-info'.")

(defun slothbar--debug-truncate (text &optional limit)
  "Return TEXT shortened to LIMIT characters."
  (let ((text (or text ""))
        (limit (or limit 60)))
    (if (> (length text) limit)
        (concat (substring text 0 limit) "...")
      text)))

(defun slothbar--debug-output-label (backend output)
  "Return a printable label for OUTPUT on BACKEND."
  (cond
   ((null output) "nil")
   ((stringp output) output)
   ((and backend (fboundp 'slothbar-backend-output-name))
    (condition-case nil
        (or (slothbar-backend-output-name backend output) "unknown")
      (error "Unknown")))
   (t "unknown")))

(defun slothbar--debug-surface-info (bar)
  "Return a diagnostic line for BAR's backend surface."
  (let ((surface (slothbar-surface bar)))
    (cond
     ((null surface)
      "  surface: none\n")
     ((and (fboundp 'slothbar-backend-wayland-surface-p)
           (slothbar-backend-wayland-surface-p surface))
      (format
       "  surface: wayland output=%S scale=%s logical=%dx%d frame=%dx%d configured=%S rendered=%S presented=%S pending=%S buffers=%d retired=%d\n"
       (slothbar--debug-output-label
        (slothbar-display-backend bar)
        (slothbar-backend-wayland-surface-output surface))
       (slothbar-backend-wayland-surface-scale surface)
       (slothbar-backend-wayland-surface-logical-width surface)
       (slothbar-backend-wayland-surface-logical-height surface)
       (slothbar-backend-wayland-surface-frame-width surface)
       (slothbar-backend-wayland-surface-frame-height surface)
       (slothbar-backend-wayland-surface-configured-serial surface)
       (slothbar-backend-wayland-surface-rendered surface)
       (slothbar-backend-wayland-surface-presented surface)
       (slothbar-backend-wayland-surface-pending surface)
       (length (slothbar-backend-wayland-surface-buffers surface))
       (length (slothbar-backend-wayland-surface-retired surface))))
     ((and (fboundp 'slothbar-backend-xcb-surface-p)
           (slothbar-backend-xcb-surface-p surface))
      (format "  surface: xcb window=%S gc=%S pixmap=%S module-surfaces=%d\n"
              (slothbar-backend-xcb-surface-window surface)
              (and (slothbar-backend-xcb-surface-gc surface) t)
              (and (slothbar-backend-xcb-surface-pixmap surface) t)
              (hash-table-count
               (slothbar-backend-xcb-surface-module-surfaces surface))))
     (t
      (format "  surface: %s\n" (type-of surface))))))

(defun slothbar--debug-backend-info (backend)
  "Return diagnostic lines for BACKEND."
  (if (null backend)
      "backend: none\n"
    (let* ((kind (or (slothbar-backend-kind backend) 'unknown))
           (outputs (condition-case err
                        (slothbar-backend-output-names backend)
                      (error (list (format "<error: %s>"
                                           (error-message-string err))))))
           (features
            (mapcar
             (lambda (feature)
               (format "  %s: %s"
                       feature
                       (condition-case err
                           (if (slothbar-backend-supports-p backend feature)
                               "yes" "no")
                         (error (format "<error: %s>"
                                        (error-message-string err))))))
             slothbar-debug-info-features)))
      (concat
       (format "backend: %s bars=%d\n" kind
               (length (slothbar-backend-bars backend)))
       (format "  outputs: %S\n" outputs)
       (mapconcat #'identity features "\n")
       "\n"))))

(defun slothbar--debug-bar-info (backend bar)
  "Return diagnostic lines for BACKEND BAR."
  (let ((modules (slothbar-module-list bar)))
    (concat
     (format "bar id=%S output=%S visible=%S size=%dx%d offsets=%d,%d scale=%s bottom=%S modules=%d placements=%d\n"
             (slothbar-id bar)
             (slothbar--debug-output-label backend (slothbar-output bar))
             (slothbar-visible bar)
             (slothbar-pixel-width bar)
             (slothbar-pixel-height bar)
             (slothbar-x-offset bar)
             (slothbar-y-offset bar)
             (slothbar-scale bar)
             (slothbar-bottom bar)
             (length modules)
             (length (slothbar-placements bar)))
     (slothbar--debug-surface-info bar)
     (if (null modules)
         "  modules: none\n"
       (concat
        "  modules:\n"
        (mapconcat
         (lambda (module)
           (if (slothbar-module-p module)
               (format "    - %s initialized=%S needs-refresh=%S width=%s text=%S\n"
                       (or (slothbar-module-name module) "anonymous")
                       (slothbar-module-initialized module)
                       (slothbar-module-needs-refresh? module)
                       (slothbar-module-width module)
                       (slothbar--debug-truncate
                        (slothbar-module-text module)))
             (format "    - layout %S\n" module)))
         modules ""))))))

(defun slothbar-debug-info-string ()
  "Return a diagnostic report for the current slothbar state."
  (let* ((backend slothbar--backend)
         (bars (or slothbar--bars (and slothbar--bar (list slothbar--bar)))))
    (concat
     "Slothbar debug information\n"
     (format "enabled: %S visible: %S mode: %S\n"
             (slothbar-enabled-p)
             slothbar--visible
             (and (boundp 'slothbar-mode) slothbar-mode))
     (format "preferred-display: %S width: %s height: %s font-scale: %s print-multiline: %S\n"
             slothbar-preferred-display
             slothbar-width
             slothbar-height
             slothbar-font-px-scale
             slothbar-print-multiline)
     (format "timers: module-refresh=%S output-change=%S\n"
             (and (boundp 'slothbar--module-refresh-timer)
                  slothbar--module-refresh-timer)
             (and (boundp 'slothbar--output-change-timer)
                  slothbar--output-change-timer))
     (if (boundp 'slothbar-focus--subscribers)
         (format "focus: subscribers=%s timer=%S\n"
                 slothbar-focus--subscribers
                 (and (boundp 'slothbar-focus--refresh-timer)
                      slothbar-focus--refresh-timer))
       "focus: module not loaded\n")
     (if (boundp 'slothbar-sysinfo--subscribers)
         (format "sysinfo: subscribers=%d timer=%S\n"
                 (length slothbar-sysinfo--subscribers)
                 (and (boundp 'slothbar-sysinfo--provider-timer)
                      slothbar-sysinfo--provider-timer))
       "sysinfo: module not loaded\n")
     (format "reported module failures: %d\n\n"
             (if (boundp 'slothbar--reported-module-failures)
                 (hash-table-count slothbar--reported-module-failures)
               0))
     (slothbar--debug-backend-info backend)
     (if (null bars)
         "bars: none\n"
       (mapconcat (lambda (bar) (slothbar--debug-bar-info backend bar))
                  bars "\n")))))

;;;###autoload
(defun slothbar-debug-info ()
  "Display a diagnostic report for slothbar in *slothbar-debug-info*."
  (interactive)
  (let ((buffer (get-buffer-create "*slothbar-debug-info*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (slothbar-debug-info-string))
        (goto-char (point-min)))
      (special-mode)
      (setq buffer-read-only t))
    (pop-to-buffer buffer)))

(provide 'slothbar)

;;; slothbar.el ends here
