;;; slothbar-menu.el --- Backend-neutral menu model and renderer  -*- lexical-binding: t -*-

;; Copyright (C) 2025 Jo Gay <jo.gay@mailfence.com>

;; This program is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the Free
;; Software Foundation, either version 3 of the License, or (at your option)
;; any later version.

;;; Commentary:

;; A first single-level menu model.  It consumes a normalized dbusmenu tree,
;; computes row geometry, and renders a logical RGBA frame for a popup.  Input
;; and submenus are handled by the popup/menu controller.

;;; Code:

(require 'cl-lib)
(require 'fontsloth)
(require 'fontsloth-layout)

(require 'slothbar)
(require 'slothbar-color)
(require 'slothbar-dbusmenu)
(require 'slothbar-font)
(require 'slothbar-icon)
(require 'slothbar-module-)
(require 'slothbar-popup)

(defcustom slothbar-menu-padding 8
  "Horizontal padding inside menu items."
  :type 'natnum
  :group 'slothbar)

(defcustom slothbar-menu-font-candidates nil
  "Ordered font fallback chain for menu text.
A flat list of font names.  nil inherits the first available font
from each `slothbar-font-candidates' group, preserving group order."
  :type '(choice (const :tag "Inherit" nil)
                 (repeat string))
  :group 'slothbar)

(defvar slothbar-menu--font-path-cache nil
  "Cache of (CANDIDATES . PATHS) for the menu font chain.")

(defvar slothbar-menu--font-chain-cache nil
  "Cache of (PATHS . FONTS) for the menu font chain.")

(defvar slothbar-menu--active nil
  "The menu popup currently open, if any.")

(cl-defstruct (slothbar-menu-row
               (:constructor slothbar-menu-row--make)
               (:copier nil))
  "One rendered menu row."
  item
  label
  type
  y
  height
  indicator
  icon
  indicator-x
  label-x
  shortcut
  shortcut-x)

(cl-defstruct (slothbar-menu
               (:constructor slothbar-menu--make)
               (:copier nil))
  "A single-level menu."
  root
  rows
  width
  height
  default-row-height
  dbusmenu
  popup
  selected
  parent
  anchor-bar
  anchor-x
  anchor-y
  indicator-width
  shortcut-width
  label-x
  closing)

(defun slothbar-menu--invalidate-font-cache ()
  "Drop cached menu font paths and font objects."
  (setq slothbar-menu--font-path-cache nil
        slothbar-menu--font-chain-cache nil))

(defun slothbar-menu--refresh-fonts ()
  "Invalidate menu fonts and rebuild the open menu with the new chain."
  (slothbar-menu--invalidate-font-cache)
  (when (slothbar-menu-active-p)
    (run-at-time
     0 nil
     (lambda ()
       (when (slothbar-menu-active-p)
         (let ((menu slothbar-menu--active))
           (if (slothbar-menu-dbusmenu menu)
               (slothbar-menu--rebuild menu)
             (slothbar-menu-close menu))))))))

(defun slothbar-menu--watch-font-config (_ _nval oper where)
  "Refresh menu fonts when a font-related configuration changes.
Do this only when OPER eq \='set and WHERE is nil."
  (when (and (not where) (eq 'set oper))
    (slothbar-menu--refresh-fonts)))

(defun slothbar-menu--font-paths ()
  "Return the first available menu font path from each candidate group."
  (let ((candidates (or (mapcar #'list slothbar-menu-font-candidates)
                        slothbar-font-candidates))
        (cache slothbar-menu--font-path-cache))
    (if (and cache (equal candidates (car cache)))
        (cdr cache)
      (let ((paths
             (delete-dups
              (delq nil
                    (slothbar-font-map-candidates candidates t)))))
        (setq slothbar-menu--font-path-cache (cons candidates paths))
        paths))))

(defun slothbar-menu--fonts ()
  "Return the loaded menu font chain, primary font first."
  (let ((paths (slothbar-menu--font-paths))
        (cache slothbar-menu--font-chain-cache))
    (if (and cache (equal paths (car cache)))
        (cdr cache)
      (let ((fonts (mapcar #'fontsloth-load-font paths)))
        (setq slothbar-menu--font-chain-cache (cons paths fonts))
        fonts))))

(defun slothbar-menu--font ()
  "Return the primary menu font, or nil."
  (or (car (slothbar-menu--fonts))
      (when-let* ((path (slothbar-font-find 0)))
        (fontsloth-load-font path))))

(defun slothbar-menu--px ()
  "Return the primary menu font pixel size."
  (if-let* ((font (slothbar-menu--font)))
      (* slothbar-font-px-scale
         (fontsloth-font-compute-px font (or slothbar-height 20)))
    (+ (aref slothbar-font-px-size 0)
       (aref slothbar-font-px-delta 0))))

(defun slothbar-menu--text-width (text)
  "Return TEXT's rendered width in the menu font chain."
  (when-let* ((fonts (slothbar-menu--fonts)))
    (let ((layout (slothbar-module--create-layout-from-fonts
                   (or text "") fonts (slothbar-menu--px) 0)))
      (if layout (round (fontsloth-layout-current-pos layout)) 0))))

(defun slothbar-menu--text-height (text)
  "Return the rendered height of TEXT in the menu font chain."
  (when-let* ((fonts (slothbar-menu--fonts)))
    (let ((layout (slothbar-module--create-layout-from-fonts
                   (or text "") fonts (slothbar-menu--px) 0))
          (height 0))
      (when layout
        (dolist (pos (fontsloth-layout-output layout))
          (when (fontsloth-layout-glyph-position-p pos)
            (pcase-let* (((cl-struct fontsloth-layout-glyph-position key) pos)
                         ((cl-struct fontsloth-layout-glyph-raster-config
                                     glyph-id px) key)
                         (font-index
                          (fontsloth-layout-glyph-position-font-index pos))
                         (font (nth font-index fonts))
                         (entry (fontsloth-font-rasterize font glyph-id px)))
              (when entry
                (pcase-let* (((cl-struct fontsloth-metrics+pixmap metrics) entry)
                             ((cl-struct fontsloth-metrics (height glyph-height))
                              metrics))
                  (setq height (max height (round glyph-height)))))))))
      height)))

(defun slothbar-menu--describe-row (row)
  "Return a compact debug description of ROW."
  (let* ((item (slothbar-menu-row-item row))
         (label (or (slothbar-menu-row-label row) ""))
         (icon-name (and item (slothbar-dbusmenu-item-icon-name item)))
         (icon-data (and item (slothbar-dbusmenu-item-icon-data item)))
         (data-summary
          (cond ((null icon-data) "none")
                ((listp icon-data)
                 (format "present(%d items)" (length icon-data)))
                ((stringp icon-data)
                 (format "present(%d bytes)" (length icon-data)))
                (t "present"))))
    (format "label=%S icon-name=%S icon-data=%s toggle=%s/%s shortcut=%S"
            (if (> (length label) 48)
                (concat (substring label 0 48) "...")
              label)
            icon-name data-summary
            (and item (slothbar-dbusmenu-item-toggle-type item))
            (and item (slothbar-dbusmenu-item-toggle-state item))
            (slothbar-menu-row-shortcut row))))

(defun slothbar-menu--display-label (label)
  "Translate GTK menu mnemonics in LABEL for display.
A single underscore marks the next character as a mnemonic and is
removed.  Two underscores produce one literal underscore."
  (when label
    (let ((index 0)
          (length (length label))
          (chars nil))
      (while (< index length)
        (let ((char (aref label index)))
          (if (= char ?_)
              (if (and (< (1+ index) length)
                       (= (aref label (1+ index)) ?_))
                  (progn
                    (push "_" chars)
                    (setq index (+ index 2)))
                (setq index (1+ index)))
            (push (char-to-string char) chars)
            (setq index (1+ index)))))
      (apply #'concat (nreverse chars)))))

(defun slothbar-menu--indicator (item)
  "Return the indicator text for ITEM."
  (when item
    (let ((state (slothbar-dbusmenu-item-toggle-state item))
          (type (slothbar-dbusmenu-item-toggle-type item)))
      (cond
       ((equal type "checkmark") (if (eql state 1) "✓" " "))
       ((equal type "radio") (if (eql state 1) "●" "○"))
       ((or (and (stringp (slothbar-dbusmenu-item-icon-name item))
                 (not (string-empty-p (slothbar-dbusmenu-item-icon-name item))))
            (slothbar-dbusmenu-item-icon-data item))
        " ")
       (t nil)))))

(defun slothbar-menu--shortcut (value)
  "Return a display string for a dbusmenu shortcut VALUE."
  (let ((sequence
         (cond
          ((stringp value) (list value))
          ((and (listp value) (cl-every #'stringp value)) value)
          ((listp value) (cl-find-if #'consp value))
          (t nil))))
    (when sequence
      (mapconcat
       (lambda (key)
         (or (cdr (assoc key
                         '(("Control" . "Ctrl")
                           ("Ctrl" . "Ctrl")
                           ("Shift" . "Shift")
                           ("Alt" . "Alt")
                           ("Mod1" . "Alt")
                           ("Super" . "Super")
                           ("Mod4" . "Super")
                           ("Meta" . "Super"))))
             key))
       sequence "+"))))

(defun slothbar-menu-create (menu-or-root &optional parent back-label dbusmenu)
  "Create a single-level `slothbar-menu' from MENU-OR-ROOT.
MENU-OR-ROOT may be a `slothbar-dbusmenu' or a normalized root item.
For a submenu, PARENT, BACK-LABEL, and DBUSMENU are supplied."
  (let* ((root (if (slothbar-dbusmenu-p menu-or-root)
                   (slothbar-dbusmenu-root menu-or-root)
                 menu-or-root))
         (children (and root (slothbar-dbusmenu-item-children root)))
         (row-height (max 1 slothbar-height))
         (rows nil))
    (when parent
      (push (slothbar-menu-row--make
             :item nil :label (format "← %s"
                                      (or (slothbar-menu--display-label
                                           back-label)
                                          "Back"))
             :type "back" :height row-height)
            rows))
    (dolist (item children)
      (when (slothbar-dbusmenu-item-visible item)
        (let* ((separator (equal "separator"
                                 (slothbar-dbusmenu-item-type item)))
               (raw-label (or (slothbar-menu--display-label
                               (slothbar-dbusmenu-item-label item))
                              ""))
               (label (if (slothbar-dbusmenu-item-children item)
                          (concat raw-label " ▸")
                        raw-label)))
          (push (slothbar-menu-row--make
                 :item item :label label
                 :type (if separator "separator" "item")
                 :height row-height
                 :indicator (unless separator
                              (slothbar-menu--indicator item))
                 :icon (unless separator
                         (let ((icon-name
                                (slothbar-dbusmenu-item-icon-name item)))
                           (when (and (stringp icon-name)
                                      (not (string-empty-p icon-name)))
                             (slothbar-icon-load
                              icon-name nil (max 1 (- row-height 4))))))
                 :shortcut (unless separator
                             (slothbar-menu--shortcut
                              (slothbar-dbusmenu-item-shortcut item))))
                rows))))
    (setq rows (nreverse rows))
    (let* ((indicator-p (cl-some
                         (lambda (row)
                           (let ((indicator (slothbar-menu-row-indicator row)))
                             (and (stringp indicator)
                                  (not (string-empty-p indicator)))))
                         rows))
           (indicator-width
            (if indicator-p
                (max 1
                     (round (or (slothbar-menu--text-width "✓") 0))
                     (cl-loop for row in rows
                              maximize (or (nth 0 (slothbar-menu-row-icon row)) 0)))
              0))
           (indicator-gap (if indicator-p slothbar-menu-padding 0))
           (label-x (+ slothbar-menu-padding indicator-width indicator-gap))
           (label-width
            (cl-loop for row in rows
                     maximize (round
                               (or (slothbar-menu--text-width
                                    (slothbar-menu-row-label row))
                                   0))))
           (shortcut-width
            (cl-loop for row in rows
                     maximize (round
                               (or (slothbar-menu--text-width
                                    (or (slothbar-menu-row-shortcut row) ""))
                                   0))))
           (shortcut-gap (if (> shortcut-width 0)
                             slothbar-menu-padding
                           0))
           (width (max 1 (+ slothbar-menu-padding indicator-width indicator-gap
                            label-width shortcut-gap shortcut-width
                            slothbar-menu-padding)))
           (y 0))
      (dolist (row rows)
        (setf (slothbar-menu-row-y row) y
              (slothbar-menu-row-indicator-x row) slothbar-menu-padding
              (slothbar-menu-row-label-x row) label-x
              (slothbar-menu-row-shortcut-x row)
              (- width slothbar-menu-padding shortcut-width))
        (setq y (+ y row-height)))
      (slothbar-menu--make
       :root root :rows rows
       :width width :height (max 1 y)
       :default-row-height row-height
       :parent parent
       :indicator-width indicator-width
       :shortcut-width shortcut-width
       :label-x label-x
       :dbusmenu (or dbusmenu
                     (and (slothbar-dbusmenu-p menu-or-root) menu-or-root))))))

(defun slothbar-menu--mix-color (foreground background amount)
  "Mix FOREGROUND over BACKGROUND by AMOUNT, preserving opacity."
  (slothbar-color-rgb-create
   :red (round (+ (* (slothbar-color-rgb-red foreground) amount)
                  (* (slothbar-color-rgb-red background) (- 1 amount))))
   :green (round (+ (* (slothbar-color-rgb-green foreground) amount)
                    (* (slothbar-color-rgb-green background) (- 1 amount))))
   :blue (round (+ (* (slothbar-color-rgb-blue foreground) amount)
                   (* (slothbar-color-rgb-blue background) (- 1 amount))))
   :alpha #xffff))

(defun slothbar-menu--item-enabled-p (item)
  "Return non-nil when ITEM is enabled."
  (let ((enabled (and item (slothbar-dbusmenu-item-enabled item))))
    (not (or (null enabled) (eq enabled 0)))))

(defun slothbar-menu--rgba (color &optional alpha)
  "Return COLOR as an RGBA byte list, optionally overridden by ALPHA."
  (list (ash (slothbar-color-rgb-red color) -8)
        (ash (slothbar-color-rgb-green color) -8)
        (ash (slothbar-color-rgb-blue color) -8)
        (or alpha (ash (slothbar-color-rgb-alpha color) -8))))

(defun slothbar-menu--fill (frame width height color &optional alpha)
  "Fill a WIDTH x HEIGHT RGBA FRAME with COLOR and optional ALPHA."
  (let ((rgba (slothbar-menu--rgba color alpha)))
    (dotimes (y height)
      (dotimes (x width)
        (let ((offset (* (+ x (* y width)) 4)))
          (dotimes (n 4)
            (aset frame (+ offset n) (nth n rgba))))))))

(defun slothbar-menu--fill-row
    (frame width x y row-width height color &optional alpha)
  "Fill a WIDTH x HEIGHT row region in FRAME with COLOR and ALPHA."
  (let ((rgba (slothbar-menu--rgba color alpha)))
    (dotimes (dy height)
      (dotimes (dx row-width)
        (let ((px (+ x dx)) (py (+ y dy)))
          (when (and (>= px 0) (< px width))
            (let ((offset (* (+ px (* py width)) 4)))
              (dotimes (n 4)
                (aset frame (+ offset n) (nth n rgba))))))))))

(defun slothbar-menu--blend-pixel
    (frame offset source-red source-green source-blue alpha)
  "Source-over one pixel into FRAME at OFFSET.
SOURCE-RED, SOURCE-GREEN, and SOURCE-BLUE are straight RGB channels.
ALPHA is source coverage from 0..255; FRAME stores straight RGBA."
  (when (> alpha 0)
    (let* ((destination-alpha (aref frame (+ offset 3)))
           (inverse (- 255 alpha))
           (denominator (+ (* alpha 255)
                           (* destination-alpha inverse))))
      (when (> denominator 0)
        (dotimes (n 3)
          (let ((source (nth n
                             (list source-red source-green source-blue)))
                (destination (aref frame (+ offset n))))
            (aset frame (+ offset n)
                  (/ (+ (* source alpha 255)
                        (* destination destination-alpha inverse))
                     denominator))))
        (aset frame (+ offset 3) (/ denominator 255))))))

(defun slothbar-menu--blend-pixmap
    (frame width height left top glyph-width glyph-height pixmap color)
  "Blend an A8 WIDTH x HEIGHT PIXMAP into FRAME at LEFT, TOP using COLOR.
GLYPH-HEIGHT and GLYPH-WIDTH determine the number of rows and columns."
  (let ((rgba (slothbar-menu--rgba color)))
    (dotimes (row glyph-height)
      (let ((y (+ top row)))
        (when (and (>= y 0) (< y height))
          (dotimes (col glyph-width)
            (let ((x (+ left col)))
              (when (and (>= x 0) (< x width))
                (let* ((alpha (aref pixmap (+ col (* row glyph-width))))
                       (offset (* (+ x (* y width)) 4)))
                  (slothbar-menu--blend-pixel
                   frame offset (nth 0 rgba) (nth 1 rgba) (nth 2 rgba)
                   alpha))))))))))

(defun slothbar-menu--render-label
    (frame width height row-x row-y text color)
  "Blend TEXT into a WIDTH x HEIGHT RGBA FRAME at ROW-X, ROW-Y.
WIDTH and HEIGHT are frame dimensions used for clipping; they are not
the text dimensions.  ROW-X and ROW-Y are the text origin."
  (when-let* ((fonts (slothbar-menu--fonts))
              (layout (slothbar-module--create-layout-from-fonts
                       text fonts (slothbar-menu--px) row-x)))
    (dolist (pos (fontsloth-layout-output layout))
      (when (fontsloth-layout-glyph-position-p pos)
        (pcase-let* (((cl-struct fontsloth-layout-glyph-position
                                 key (x glyph-x) (y glyph-y)) pos)
                     ((cl-struct fontsloth-layout-glyph-raster-config
                                 glyph-id px) key)
                     (font-index
                      (fontsloth-layout-glyph-position-font-index pos))
                     (font (nth font-index fonts))
                     (entry (fontsloth-font-rasterize font glyph-id px)))
          (when entry
            (pcase-let* (((cl-struct fontsloth-metrics+pixmap metrics pixmap) entry)
                         ((cl-struct fontsloth-metrics
                                     (width glyph-width)
                                     (height glyph-height))
                          metrics)
                         (glyph-width (round glyph-width))
                         (glyph-height (round glyph-height))
                         (left (round glyph-x))
                         (top (+ row-y (- (round glyph-y)) (- glyph-height))))
              (slothbar-menu--blend-pixmap
               frame width height left top glyph-width glyph-height
               pixmap color))))))))

(defun slothbar-menu--blend-image (frame width height left top image)
  "Blend WIDTH x HEIGHT IMAGE into FRAME at LEFT, TOP."
  (pcase-let ((`(,image-width ,image-height ,data) image))
    (dotimes (row image-height)
      (let ((y (+ top row)))
        (when (and (>= y 0) (< y height))
          (dotimes (col image-width)
            (let ((x (+ left col)))
              (when (and (>= x 0) (< x width))
                (let* ((src (* (+ col (* row image-width)) 4))
                       (alpha (aref data (+ src 3)))
                       (offset (* (+ x (* y width)) 4)))
                  (slothbar-menu--blend-pixel
                   frame offset
                   (aref data src) (aref data (1+ src)) (aref data (+ src 2))
                   alpha))))))))))

(defun slothbar-menu-render-frame (menu)
  "Render MENU to a logical RGBA frame string."
  (let* ((width (max 1 (round (slothbar-menu-width menu))))
         (height (max 1 (round (slothbar-menu-height menu))))
         (frame (make-string (* width height 4) 0))
         (background (or (slothbar--background-color)
                         (slothbar-color-from-name "#000000")))
         (foreground (or (slothbar--foreground-color)
                         (slothbar-color-from-name "#ffffff")))
         (background-alpha (slothbar-popup--background-alpha)))
    (slothbar-menu--fill frame width height background background-alpha)
    (let ((index 0))
      (dolist (row (slothbar-menu-rows menu))
        (let ((row-y (slothbar-menu-row-y row))
              (row-height (slothbar-menu-row-height row)))
          (when (and (slothbar-menu-selected menu)
                     (= index (slothbar-menu-selected menu)))
            (slothbar-menu--fill-row
             frame width 0 row-y width row-height
             (slothbar-menu--mix-color foreground background 0.18)))
          (if (equal "separator" (slothbar-menu-row-type row))
              (slothbar-menu--fill-row
               frame width slothbar-menu-padding
               (+ row-y (max 0 (1- (/ row-height 2))))
               (max 1 (- width (* 2 slothbar-menu-padding))) 1 foreground)
            (let ((color
                   (if (or (equal "back" (slothbar-menu-row-type row))
                           (slothbar-menu--item-enabled-p
                            (slothbar-menu-row-item row)))
                       foreground
                     (slothbar-menu--mix-color foreground background 0.55)))
                  (indicator (slothbar-menu-row-indicator row))
                  (shortcut (slothbar-menu-row-shortcut row)))
              (if-let* ((icon (slothbar-menu-row-icon row)))
                  (slothbar-menu--blend-image
                   frame width height
                   (slothbar-menu-row-indicator-x row)
                   (+ row-y (/ (- row-height (nth 1 icon)) 2))
                   icon)
                (when (and (stringp indicator)
                           (not (string-empty-p indicator)))
                  (slothbar-menu--render-label
                   frame width height
                   (slothbar-menu-row-indicator-x row) row-y
                   indicator color)))
              (when shortcut
                (slothbar-menu--render-label
                 frame width height
                 (slothbar-menu-row-shortcut-x row) row-y
                 shortcut color))
              (slothbar-menu--render-label
               frame width height
               (slothbar-menu-row-label-x row) row-y
               (slothbar-menu-row-label row) color))))
        (setq index (1+ index))))
    frame))

(defun slothbar-menu--row-index-at-y (menu y)
  "Return MENU's row index at Y, or nil."
  (cl-loop for row in (slothbar-menu-rows menu)
           for index from 0
           when (and (>= y (slothbar-menu-row-y row))
                     (< y (+ (slothbar-menu-row-y row)
                             (slothbar-menu-row-height row))))
           return index))

(defun slothbar-menu-select (menu index)
  "Select row INDEX in MENU and redraw it when it changes."
  (unless (equal index (slothbar-menu-selected menu))
    (setf (slothbar-menu-selected menu) index)
    (when-let* ((popup (slothbar-menu-popup menu)))
      (slothbar-popup-present popup (slothbar-menu-render-frame menu))))
  index)

(defun slothbar-menu-motion (menu x y)
  "Update MENU's selected row for pointer position X,Y."
  (ignore x)
  (if (numberp y)
      (slothbar-menu-select menu (slothbar-menu--row-index-at-y menu y))
    (slothbar-menu-select menu nil)))

(defun slothbar-menu--hide (menu)
  "Hide MENU's popup without ending its dbusmenu session."
  (when-let* ((dbusmenu (slothbar-menu-dbusmenu menu)))
    (slothbar-dbusmenu-unwatch dbusmenu))
  (when-let* ((popup (slothbar-menu-popup menu)))
    ;; A deferred done event from this popup must not close its replacement.
    (setf (slothbar-popup-done-function popup) nil
          (slothbar-popup-motion-function popup) nil
          (slothbar-popup-button-function popup) nil
          (slothbar-popup-redraw-function popup) nil)
    (slothbar-popup-destroy popup))
  (when (eq menu slothbar-menu--active)
    (setq slothbar-menu--active nil))
  (setf (slothbar-menu-popup menu) nil
        (slothbar-menu-selected menu) nil))

(defun slothbar-menu-close (menu)
  "Close MENU's popup and tell its dbusmenu service it closed."
  (when-let* ((popup (slothbar-menu-popup menu)))
    (when-let* ((dbusmenu (slothbar-menu-dbusmenu menu))
                (root (slothbar-menu-root menu)))
      (slothbar--log-debug* "menu close dbusmenu=%s%s id=%s"
                            (slothbar-dbusmenu-service dbusmenu)
                            (slothbar-dbusmenu-path dbusmenu)
                            (slothbar-dbusmenu-item-id root))
      (ignore-errors
        (slothbar-dbusmenu-close
         dbusmenu (slothbar-dbusmenu-item-id root)))))
  (slothbar-menu--hide menu))

(defun slothbar-menu-active-p ()
  "Return non-nil when a menu popup is active."
  (and slothbar-menu--active
       (slothbar-menu-popup slothbar-menu--active)))

(defun slothbar-menu-close-active ()
  "Close the currently active menu, if any."
  (when (slothbar-menu-active-p)
    (slothbar-menu-close slothbar-menu--active)))

(defun slothbar-menu--watch (menu)
  "Refresh MENU when its dbusmenu service reports changes."
  (when-let* ((dbusmenu (slothbar-menu-dbusmenu menu)))
    (slothbar-dbusmenu-watch
     dbusmenu
     (lambda ()
       (run-at-time 0 nil (lambda () (slothbar-menu--refresh menu)))))))

(defun slothbar-menu--rebuild (menu)
  "Rebuild MENU from its current dbusmenu tree and replace its popup."
  (let* ((dbusmenu (slothbar-menu-dbusmenu menu))
         (parent (slothbar-menu-parent menu))
         (root (slothbar-menu-root menu))
         (item (and parent dbusmenu
                    (slothbar-dbusmenu-find-item
                     dbusmenu (slothbar-dbusmenu-item-id root))))
         (replacement
          (if parent
              (and item
                   (slothbar-menu-create
                    item parent
                    (slothbar-menu--display-label
                     (slothbar-dbusmenu-item-label item))
                    dbusmenu))
            (and dbusmenu (slothbar-menu-create dbusmenu)))))
    (when replacement
      (let ((bar (slothbar-menu-anchor-bar menu))
            (x (slothbar-menu-anchor-x menu))
            (y (slothbar-menu-anchor-y menu)))
        (slothbar-menu--hide menu)
        (slothbar-menu--show-deferred replacement bar x y))
      t)))

(defun slothbar-menu--refresh (menu)
  "Rebuild active MENU from its current dbusmenu tree."
  (when (and (slothbar-menu-popup menu)
             (not (slothbar-menu-closing menu))
             (slothbar-menu-dbusmenu menu)
             (slothbar-dbusmenu-refresh (slothbar-menu-dbusmenu menu)))
    (slothbar-menu--rebuild menu)))

(defun slothbar-menu--show-deferred (menu bar x y)
  "Show MENU at X, Y above BAR after pointer dispatch has finished."
  (run-at-time
   0 nil
   (lambda ()
     (unless (and slothbar-menu--active
                  (not (eq slothbar-menu--active menu)))
       (slothbar-menu-show menu bar x y)))))

(defun slothbar-menu--open-submenu (menu row)
  "Replace MENU's popup with ROW's submenu."
  (let* ((item (slothbar-menu-row-item row))
         (child (slothbar-menu-create
                 item menu
                 (or (slothbar-menu--display-label
                      (slothbar-dbusmenu-item-label item))
                     "Back")
                 (slothbar-menu-dbusmenu menu))))
    (slothbar-menu--hide menu)
    (slothbar-menu--show-deferred child
                                  (slothbar-menu-anchor-bar menu)
                                  (slothbar-menu-anchor-x menu)
                                  (slothbar-menu-anchor-y menu))))

(defun slothbar-menu-click (menu x y button)
  "Handle a BUTTON press at X,Y on MENU."
  (ignore x)
  (let* ((index (slothbar-menu--row-index-at-y menu y))
         (row (and index (nth index (slothbar-menu-rows menu))))
         (item (and row (slothbar-menu-row-item row)))
         (dbusmenu (slothbar-menu-dbusmenu menu)))
    (cond
     ((and (memq button '(:left :right))
           (equal "back" (slothbar-menu-row-type row)))
      (when-let* ((parent (slothbar-menu-parent menu)))
        (slothbar-menu--hide menu)
        (slothbar-menu--show-deferred parent
                                      (slothbar-menu-anchor-bar menu)
                                      (slothbar-menu-anchor-x menu)
                                      (slothbar-menu-anchor-y menu))
        t))
     ((and (memq button '(:left :right)) row item dbusmenu
           (slothbar-dbusmenu-item-children item))
      (slothbar-menu--open-submenu menu row)
      t)
     ((and (memq button '(:left :right)) row item dbusmenu
           (slothbar-dbusmenu-item-enabled item)
           (not (equal "separator" (slothbar-dbusmenu-item-type item))))
      (setf (slothbar-menu-closing menu) t)
      (unwind-protect
          (progn
            (slothbar-dbusmenu-click dbusmenu
                                     (slothbar-dbusmenu-item-id item))
            (slothbar-menu-close menu)
            t)
        (setf (slothbar-menu-closing menu) nil)))
     ((eq button :right)
      (slothbar-menu-close menu)
      t)
     (t nil))))

(defun slothbar-menu-show (menu bar x y)
  "Show MENU as a popup on BAR at X,Y.
Return the `slothbar-popup' or nil."
  (let* ((frame (slothbar-menu-render-frame menu))
         (popup (slothbar-popup-create
                 bar x y (slothbar-menu-width menu)
                 (slothbar-menu-height menu))))
    (when popup
      (when (and slothbar-menu--active
                 (not (eq slothbar-menu--active menu)))
        (slothbar-menu-close slothbar-menu--active))
      (setq slothbar-menu--active menu)
      (setf (slothbar-menu-anchor-bar menu) bar
            (slothbar-menu-anchor-x menu) x
            (slothbar-menu-anchor-y menu) y)
      (dolist (row (slothbar-menu-rows menu))
        (slothbar--log-debug* "menu row %s"
                              (slothbar-menu--describe-row row)))
      (slothbar--log-debug* "menu popup rows=%d size=%dx%d at %d,%d configured=%S"
                            (length (slothbar-menu-rows menu))
                            (slothbar-menu-width menu)
                            (slothbar-menu-height menu)
                            (round x) (round y)
                            (slothbar-popup-configured-p popup))
      (setf (slothbar-menu-popup menu) popup
            (slothbar-popup-motion-function popup)
            (lambda (px py) (slothbar-menu-motion menu px py))
            (slothbar-popup-button-function popup)
            (lambda (px py button)
              (slothbar-menu-click menu px py button))
            (slothbar-popup-done-function popup)
            (lambda () (slothbar-menu-close menu))
            (slothbar-popup-redraw-function popup)
            (lambda ()
              (slothbar-popup-present
               popup (slothbar-menu-render-frame menu))))
      (slothbar-menu--watch menu)
      (slothbar-popup-present popup frame)
      popup)))

(add-variable-watcher 'slothbar-menu-font-candidates
                      #'slothbar-menu--watch-font-config)
(add-variable-watcher 'slothbar-font-candidates
                      #'slothbar-menu--watch-font-config)
(add-variable-watcher 'slothbar-font-px-scale
                      #'slothbar-menu--watch-font-config)

(provide 'slothbar-menu)
;;; slothbar-menu.el ends here
