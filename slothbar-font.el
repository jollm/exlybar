;;; slothbar-font.el --- Organize font data for eventual rendering -*- lexical-binding: t -*-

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

;; Support color codes in format strings like those in stumpwm.

;;; Code:

(require 'cl-lib)
(require 'fontsloth)
(require 'seq)

(require 'slothbar-log)

;;; Try to use safe fallback font lists where possible

(defcustom slothbar-font-candidates
  '(("IBM Plex Sans"
     "Noto Sans"
     "Aporetic Sans"
     "IBM Plex Serif"
     "Deja Vu Serif"
     "Cantarell")
    ("Blex Mono Nerd Font Propo"
     "Fira Code Nerd Font Propo"
     "MesloLGL Nerd Font Propo"
     "Font Awesome")
    ("Blex Mono Nerd Font Propo"
     "Fira Code Nerd Font Propo"
     "MesloLGL Nerd Font Propo"
     "Aporetic Sans Mono"
     "IBM Plex Mono"
     "DejaVu Sans Mono:style=Book")
    ("Blex Mono Nerd Font Propo"
     "Fira Code Nerd Font Propo"
     "MesloLGL Nerd Font Propo"
     "all-the-icons")
    ("Blex Mono Nerd Font Propo"
     "Fira Code Nerd Font Propo"
     "MesloLGL Nerd Font Propo"
     "Symbols Nerd Font Mono"))
  "A list of lists of candidate fonts for color codes ^f0-^f9.

Elements of the outer list correspond to ^f0, ^f1, and so on.

Elements of the inner lists are ordered highest preference first.  Each
candidate should be a font name as in `font-family-list'.

In deciding whether a font should be grouped with others or a separate
entry, consider whether the fonts have a similar purpose and cover
similar code-point ranges.  For example, it may make sense to have
separate entries grouping variable pitch and monospace fonts.  Some icon
fonts may make sense to group and others may not depending on their
code-point ranges."
  :type '(repeat (repeat string))
  :group 'slothbar)

(defcustom slothbar-font-candidate-fallbacks nil
  "Optional fallback font names for each `slothbar-font-candidates' slot.
Each element corresponds positionally to ^f0, ^f1, and so on.  An element
is a list of font names used for missing glyphs after the primary font.
Nil or an empty list disables fallback for that slot.  Fallbacks are never
promoted to primary when every primary candidate is missing."
  :type '(repeat (repeat string))
  :group 'slothbar)

(declare-function font-info "font.c" (name &optional frame))

(defun slothbar-font--filename-search (font-name-list)
  "Return a path to the first found in FONT-NAME-LIST or nil if none.
Font lookup requires a window-system frame; on a terminal frame it fails, so
treat that as no match."
  (seq-some
   (lambda (name)
     (let ((info (condition-case nil (font-info name) (error nil))))
       (and info (> (length info) 12) (elt info 12))))
   font-name-list))

(defun slothbar-font-map-candidates (&optional candidates as-list?)
  "Return a vector with file paths to the best matches for CANDIDATES.

CANDIDATES should be a list of lists of font names.  See
`slothbar-font-candidates'.

Typically each element in the result vector would correspond to a color
code ^f0-^f9.

By default, CANDIDATES is the value of `slothbar-font-candidates'.
When AS-LIST? is non-nil, return a list instead of a vector."
  (cl-loop for f-list in (or candidates slothbar-font-candidates)
           for i = 0 then (1+ i)
           for path = (slothbar-font--filename-search f-list)
           with font-map = (and (not as-list?) (make-vector 10 nil))
           when (and path (not as-list?))
           do (aset font-map i path)
           when (and path as-list?)
           collect path into font-list
           finally return (or font-list font-map)))

(defvar slothbar-font--color-code-map
  (make-vector 10 nil)
  "The font map corresponding to color codes ^f0-^f9.")

(defvar slothbar-font--fallback-code-map
  (make-vector 10 nil)
  "Fallback font paths corresponding to color codes ^f0-^f9.")

(defun slothbar-font--fallback-paths (fallbacks)
  "Resolve FALLBACKS to an ordered list of existing font paths."
  (let ((names (cond ((null fallbacks) nil)
                     ((stringp fallbacks) (list fallbacks))
                     (t fallbacks))))
    (delete-dups
     (cl-loop for name in names
              for path = (slothbar-font--filename-search (list name))
              when path collect path))))

(defun slothbar-font-map-candidate-fallbacks (&optional fallbacks)
  "Return a vector of fallback font path lists.
FALLBACKS defaults to `slothbar-font-candidate-fallbacks'."
  (let ((map (make-vector 10 nil)))
    (cl-loop for entry in (or fallbacks slothbar-font-candidate-fallbacks)
             for index from 0
             do (aset map index (slothbar-font--fallback-paths entry)))
    map))

(defun slothbar-font--chain (font-index)
  "Return primary and fallback font paths for FONT-INDEX."
  (when-let* ((primary (aref slothbar-font--color-code-map font-index)))
    (delete-dups
     (cons primary (aref slothbar-font--fallback-code-map font-index)))))

(defun slothbar-font--apply-color-code-map (candidates)
  "Install CANDIDATES and refresh all font-dependent state."
  (setq slothbar-font--color-code-map candidates
        slothbar-font--fallback-code-map
        (slothbar-font-map-candidate-fallbacks))
  (when (and (boundp 'slothbar-height) slothbar-height)
    (setq slothbar-font-px-size
          (slothbar-font--precompute-px-sizes slothbar-height candidates)))
  (when (and (fboundp 'slothbar-refresh-modules)
             (bound-and-true-p slothbar--enabled))
    (run-at-time 0 nil
                 (lambda ()
                   (setq slothbar--geometry-changed? t)
                   (slothbar-refresh-modules)))))

(defun slothbar-font--watch-font-candidates (_ nval oper where)
  "Update `slothbar-font--color-code-map' with NVAL candidates.

Do this only when OPER eq \\='set and WHERE is nil."
  (when (and (not where) (eq 'set oper)
             (not (equal nval slothbar-font-candidates)))
    (let ((candidates (slothbar-font-map-candidates nval)))
      (run-at-time 0 nil
                   #'(lambda (_)
                       (slothbar-font--apply-color-code-map candidates))))))

(cl-defun slothbar-font--precompute-px-sizes (height &optional font-map)
  "Given a HEIGHT, compute pixel sizes for all fonts in the FONT-MAP.

With no FONT-MAP argument, the value of `slothbar-font--color-code-map' is used."
  (slothbar--log-trace* "precompute-px-size called %s %s" height font-map)
  (apply
   #'vector
   (cl-loop for font-path across (or font-map slothbar-font--color-code-map) collect
            (when font-path
              (* slothbar-font-px-scale
	         (fontsloth-font-compute-px (fontsloth-load-font font-path) height))))))

(defvar slothbar-font-px-size nil
  "Precomputed font px size map.

There should be no need to recompute pixel sizes unless either the height or
the fonts change.")

(defcustom slothbar-font-px-scale 1.0
  "A scale factor to apply to `slothbar-font-px-size'.
Changing this recomputes the pixel sizes and refreshes the bar."
  :type 'float
  :group 'slothbar)

(defvar slothbar-height)

(defun slothbar-font--vertical-offset (font px)
  "Return the layout Y offset that centers FONT at PX in the bar.
PX should be the effective pixel size, including any per-font delta."
  (let* ((metrics (fontsloth-scale-horizontal-line-metrics font px))
         (line-height (fontsloth-line-metrics-new-line-size metrics)))
    (- (/ (- slothbar-height line-height) 2.0))))

(defun slothbar-font--watch-px-scale (_ nval oper where)
  "Recompute font pixel sizes when the scale changes.
NVAL is the new `slothbar-font-px-scale' value.
Do this only when OPER eq \\='set and WHERE is nil."
  (when (and (not where)
             (eq 'set oper)
             (not (equal nval slothbar-font-px-scale))
             (boundp 'slothbar-height)
             slothbar-height)
    (let ((slothbar-font-px-scale nval))
      (setq slothbar-font-px-size
            (slothbar-font--precompute-px-sizes slothbar-height)))
    (when (fboundp 'slothbar-refresh-modules)
      (run-at-time 0 nil #'(lambda ()
                             (setq slothbar--geometry-changed? t)
                             (slothbar-refresh-modules))))))

(add-variable-watcher 'slothbar-font-px-scale
                      #'slothbar-font--watch-px-scale)

(defun slothbar-font--watch-px-size (sym nval oper where)
  "Update `slothbar-font-px-size' appropriately for NVAL.

Do this only when OPER eq \\='set and WHERE is nil.

The operation chosen depends on whether SYM is equal to `slothbar-height'
or `slothbar-font--color-code-map'."
  (when (and (not where) (eq 'set oper))
    (let ((height (cl-case sym
                    (slothbar-height (when (/= (symbol-value sym) nval) nval))
                    (slothbar-font--color-code-map nil)))
          (font-map (cl-case sym
                      (slothbar-height nil)
                      (slothbar-font--color-code-map
                       (unless (equal (symbol-value sym) nval)
                         nval)))))
      (when (or height font-map slothbar-height)
        (setq slothbar-font-px-size
              (slothbar-font--precompute-px-sizes
               (or height slothbar-height)
               (or font-map slothbar-font--color-code-map))))
      (when (and (eq sym 'slothbar-height)
                 (fboundp 'slothbar-refresh-modules)
                 (bound-and-true-p slothbar--enabled))
        (when (boundp 'slothbar--geometry-changed?)
          (setq slothbar--geometry-changed? t))
        (run-at-time
         0 nil
         (if (fboundp 'slothbar-refresh)
             #'slothbar-refresh
           #'slothbar-refresh-modules))))))

(defcustom slothbar-font-px-delta
  [0.0
   0.0
   0.0
   6.0
   0.0
   0.0
   0.0
   0.0
   0.0
   0.0]
  "These deltas adjust computed px sizes.
This could be helpful for in the same display area swapping between two fonts
with different metrics."
  :type '(vector float float float float float float float float float float)
  :group 'slothbar)

(defun slothbar-font--compute-y-delta (px-delta)
  "Given a vector of PX-DELTA, compute corresponding Y-DELTA."
  (apply #'vector (cl-loop for pd across px-delta collect (/ pd 3))))

(defvar slothbar-font-y-delta
  (slothbar-font--compute-y-delta slothbar-font-px-delta)
  "These deltas to adjust font y offsets.
This is a companion to `slothbar-font-px-delta'.  Note that
changing this setting does not invalidate existing glyph position
caches.  This is automatically recomputed when
`slothbar-font-px-delta' changes.")

(defun slothbar-font--watch-px-delta (_ nval oper where)
  "Update `slothbar-font-y-delta' computed from NVAL.

Do this only when OPER eq \\='set and WHERE is nil."
  (when (and (not where) (eq 'set oper))
    (setq slothbar-font-y-delta (slothbar-font--compute-y-delta nval))))

(add-variable-watcher 'slothbar-font-px-delta #'slothbar-font--watch-px-delta)

(defun slothbar-font--watch-font-fallbacks (_ nval oper where)
  "Rebuild fallback font state when the fallback option changes.
NVAL is the new value; OPER and WHERE filter for direct sets."
  (when (and (eq 'set oper) (null where)
             (not (equal nval slothbar-font-candidate-fallbacks)))
    (setq slothbar-font--fallback-code-map
          (slothbar-font-map-candidate-fallbacks nval))
    (when (and (fboundp 'slothbar-refresh-modules)
               (bound-and-true-p slothbar--enabled))
      (run-at-time 0 nil
                   (lambda ()
                     (setq slothbar--geometry-changed? t)
                     (slothbar-refresh-modules))))))

(defsubst slothbar-font-find (font-index)
  "Find a font corresponding to color code ^f0-^f9 given FONT-INDEX.

See `slothbar-font-candidates' for information about how fonts are
configured."
  (aref slothbar-font--color-code-map font-index))

(provide 'slothbar-font)
;;; slothbar-font.el ends here
