;;; emureader-fit-content.el --- Fit EmuReader pages to visible content -*- lexical-binding: t; -*-

;; Copyright (C) 2026 EssenMoon

;; Author: EssenMoon <yueqrgg@gmail.com>
;; Maintainer: EssenMoon <yueqrgg@gmail.com>
;; Version: 0.1.7
;; Package-Requires: ((emacs "27.1") (emureader "0.4.1"))
;; Keywords: files, tools
;; URL: https://github.com/EssenSea/emureader-fit-content

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or (at
;; your option) any later version.

;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; This package adds content-aware fitting commands to EmuReader.  It
;; does not change EmuReader's renderer: a separate MuPDF dynamic module
;; measures a page and the Lisp layer applies the resulting scale and
;; position through EmuReader's public commands.
;;
;; Two content scopes are provided:
;;
;;   main        Sioyek's smart-fit density heuristic.  It keeps the
;;               compact main text block and is the compatibility mode.
;;   completion  The envelope of all visible, non-noise content.  It
;;               keeps sparse margin notes and headings that the main
;;               scope can drop, and is the default for automatic fits.
;;
;; Width, height, and both-axis fits are available.  The commands whose
;; names end in "-main" or "-completion" fit the width, matching
;; Sioyek's `fit_to_page_width_smart'; the other axis variants are
;; separate commands.
;;
;; The native module has to be built once:
;;
;;   M-x emureader-fit-content-build
;;
;; Then bind the commands and, optionally, enable automatic refitting:
;;
;;   (with-eval-after-load 'emureader
;;     (define-key emureader-mode-map (kbd "C-c m")
;;       #'emureader-fit-content-main)
;;     (define-key emureader-mode-map (kbd "C-c f")
;;       #'emureader-fit-content-completion)
;;     (add-hook 'emureader-mode-hook #'emureader-fit-content-auto-mode))
;;
;; `emureader-fit-content-auto-mode' repeats the last fit-content command in
;; a buffer after the displayed page or window size changes.  It is
;; buffer-local and is not enabled implicitly by the one-shot fit commands.

;;; History:

;; Version 0.1.0 (2026-12-27)
;; - Initial release with main and completion content scopes.
;; Version 0.1.1 (2026-12-27)
;; - Register fit state with emureader-history when that extension is
;;   available.
;; - Notify history after each fit so automatic refits are saved.
;; Version 0.1.2 (2026-12-27)
;; - Use the current page image and page-relative scrolling when
;;   EmuReader continuous scrolling is active.
;; Version 0.1.3 (2026-12-28)
;; - Update package documentation for the current EmuReader helpers.
;; Version 0.1.4 (2026-12-28)
;; - Document package-vc installation and the current build/test helper
;;   paths.
;; Version 0.1.5 (2026-12-28)
;; - Keep rotation tracking in sync with EmuReader's native per-window
;;   rotation so views restored by emureader-history use the correct
;;   content bounds.
;; Version 0.1.6 (2026-12-28)
;; - Replace the repeating automatic-refit poll with event-driven
;;   one-shot idle checks.
;; - Bound the content-bounds cache with LRU eviction.
;; Version 0.1.7 (2026-12-28)
;; - Subscribe to EmuReader's public page-change hook when available.
;; - Cache several MuPDF documents instead of one.
;; - Preserve the old native module when a rebuild fails.

;;; Code:

(require 'emureader)
(require 'cl-lib)

(defgroup emureader-fit-content nil
  "Fit EmuReader pages to their content."
  :group 'emureader
  :prefix "emureader-fit-content-")

(defcustom emureader-fit-content-default-scope 'completion
  "Content scope used for automatic refitting when no scope was chosen.
The value is either `completion' or `main'."
  :type '(choice (const :tag "Complete visible content" completion)
                 (const :tag "Sioyek main content" main))
  :group 'emureader-fit-content)

(defcustom emureader-fit-content-default-axis 'width
  "Fit axis used for automatic refitting when no axis was chosen.
The value is `width', `height', or `both'."
  :type '(choice (const :tag "Width" width)
                 (const :tag "Height" height)
                 (const :tag "Width and height" both))
  :group 'emureader-fit-content)

(defcustom emureader-fit-content-completion-padding 8.0
  "Padding in points around the complete visible-content envelope.
This applies to the `completion' scope only.  The `main' scope keeps
Sioyek's original ten-pixel border."
  :type 'number
  :group 'emureader-fit-content)

(defcustom emureader-fit-content-bounds-cache-size 1024
  "Maximum number of cached page content boxes.
When the cache exceeds this number, the least recently used entries
are discarded.  A value of 0 disables caching and nil means no limit."
  :type '(choice (const :tag "Unlimited" nil) integer)
  :group 'emureader-fit-content)

(defconst emureader-fit-content-directory
  (file-name-directory
   (or load-file-name buffer-file-name default-directory))
  "Directory from which EmuReader fit-content was loaded.")

(defconst emureader-fit-content-module
  (and module-file-suffix
       (expand-file-name
        (concat "emureader-fit-content-dyn" module-file-suffix)
        emureader-fit-content-directory))
  "File name of the native EmuReader fit-content module.")

(defconst emureader-fit-content--cache-version 1
  "Version of the native content measurement used in cache keys.
Increase this when the algorithm changes in an incompatible way.")

(defconst emureader-fit-content--missing 'emureader-fit-content--missing
  "Cache marker for a page that has not been measured yet.")

(defconst emureader-fit-content--empty 'emureader-fit-content--empty
  "Cache marker for a page without measurable content.")

(defconst emureader-fit-content--full-bounds [0.0 0.0 1.0 1.0]
  "Fallback content box for the complete page.")

(defconst emureader-fit-content--viewport-margin 20.0
  "Viewport margin used by height and both-axis fits.
Sioyek subtracts twenty pixels from the height and from both dimensions
for these fits.  Width-only fits use the full window width.")

(defconst emureader-fit-content--settle-delay 0.05
  "Idle delay used before checking a changed view for automatic fitting.")

(declare-function emureader-fit-content-dyn--bounds
                  "ext:emureader-fit-content-dyn.so"
                  (file page rotation scope padding file-id) t)
(declare-function emureader-dyn--window-rotation "ext:emureader-dyn.so" () t)

(defvar emureader-fit-content--bounds-cache (make-hash-table :test #'equal)
  "Cache of content bounds keyed by file, page, rotation, and scope.")

(defvar emureader-fit-content--bounds-cache-order nil
  "Content-bounds cache keys ordered from least to most recently used.")

(defvar-local emureader-fit-content--last-spec nil
  "Last (SCOPE . AXIS) pair used explicitly in this buffer.")

(defvar-local emureader-fit-content--auto-timer nil
  "Pending one-shot timer owned by `emureader-fit-content-auto-mode'.")

(defvar emureader-fit-content-after-fit-hook nil
  "Hook run after a fit has been applied.
Functions are called with one argument, the window that was fitted.")

(defvar emureader-fit-content-auto-mode)
(defvar emureader-fit-content--module-load-error nil
  "Last error message from loading the native module.")

;;; Native module management

(defun emureader-fit-content--load-module ()
  "Load the native module if its file exists.
Return non-nil when the module function is available."
  (let ((loaded nil))
    (unless (and (featurep 'emureader-fit-content-dyn)
                 (fboundp 'emureader-fit-content-dyn--bounds))
      (when (and emureader-fit-content-module
                 (file-exists-p emureader-fit-content-module))
        (condition-case error
            (let ((load-path (cons emureader-fit-content-directory load-path)))
              (require 'emureader-fit-content-dyn)
              (setq loaded t
                    emureader-fit-content--module-load-error nil))
          (error
           (let ((message-text (error-message-string error)))
             (unless (equal message-text
                            emureader-fit-content--module-load-error)
               (setq emureader-fit-content--module-load-error message-text)
               (message "emureader-fit-content: cannot load native module: %s"
                        message-text)))))))
    (when (and loaded
               (fboundp 'emureader-fit-content--schedule-all-auto-checks))
      (emureader-fit-content--schedule-all-auto-checks)))
  (and (featurep 'emureader-fit-content-dyn)
       (fboundp 'emureader-fit-content-dyn--bounds)))

(defun emureader-fit-content-module-available-p ()
  "Return non-nil if the native module is available.
Load the module when its file exists and it is not loaded yet."
  (emureader-fit-content--load-module))

;;;###autoload
(defun emureader-fit-content-build ()
  "Build EmuReader fit-content's native module, then load it."
  (interactive)
  (unless module-file-suffix
    (user-error "This Emacs was built without dynamic module support"))
  (let ((make (or (executable-find "gmake")
                  (executable-find "make"))))
    (unless make
      (user-error "Neither gmake nor make was found in `exec-path'"))
    (let ((default-directory emureader-fit-content-directory)
          (compilation-buffer-name-function
           (lambda (_name)
             "*emureader-fit-content-module-compilation*")))
      (let ((buffer (compile (concat (shell-quote-argument make)
                                     " -B module"))))
        (with-current-buffer (if (bufferp buffer)
                                 buffer
                               "*emureader-fit-content-module-compilation*")
          (add-hook 'compilation-finish-functions
                    #'emureader-fit-content--post-build nil t))))))

(defun emureader-fit-content--post-build (_buffer status)
  "Load the native module after a successful compilation with STATUS."
  (if (and (stringp status)
           (string-match-p "\\`finished" status)
           (emureader-fit-content-module-available-p))
      (message "emureader-fit-content: native module built and loaded")
    (message "emureader-fit-content: native module build failed")))

(defun emureader-fit-content--require-module ()
  "Ensure that the native module is available.
Offer to build it when it is missing, and signal a user error if it
cannot be used immediately."
  (unless (emureader-fit-content-module-available-p)
    (when (and (not noninteractive)
               (y-or-n-p "Build the emureader-fit-content module now? "))
      (emureader-fit-content-build)
      (user-error "Module build started; retry the command when it finishes"))
    (user-error
     "Native module unavailable; run M-x emureader-fit-content-build")))

;;; Window and overlay helpers

(defun emureader-fit-content--window-overlay (window)
  "Return WINDOW's EmuReader overlay when it belongs to its buffer."
  (with-current-buffer (window-buffer window)
    (when (derived-mode-p 'emureader-mode)
      (let ((overlay (emureader-current-doc-overlay window)))
        (and (overlayp overlay)
             (eq (overlay-buffer overlay) (current-buffer))
             overlay)))))

(defun emureader-fit-content--native-rotation (window)
  "Return WINDOW's native EmuReader rotation in degrees, or nil."
  (when (and (window-live-p window)
             (fboundp 'emureader-dyn--window-rotation))
    (with-selected-window window
      (ignore-errors (emureader-dyn--window-rotation)))))

(defun emureader-fit-content--sync-rotation (window)
  "Synchronise WINDOW's tracked rotation with EmuReader's native state.
Return the updated rotation in degrees when it was available, or nil."
  (let ((rotation (emureader-fit-content--native-rotation window)))
    (when (integerp rotation)
      (setq rotation (mod rotation 360))
      (set-window-parameter window 'emureader-fit-content--rotation rotation)
      rotation)))

(defun emureader-fit-content--window-state (window)
  "Reset per-window state for a new overlay and return its rotation.
The result is the window's tracked rotation in degrees, or nil when
WINDOW does not currently show an EmuReader page.  When EmuReader's
native module provides the current rotation, it replaces the tracked
value so rotations restored by other extensions are respected."
  (let ((overlay (emureader-fit-content--window-overlay window)))
    (unless (eq overlay (window-parameter
                         window 'emureader-fit-content--overlay))
      (set-window-parameter window 'emureader-fit-content--overlay overlay)
      (set-window-parameter window 'emureader-fit-content--rotation 0)
      (set-window-parameter window 'emureader-fit-content--fitted-page nil)
      (set-window-parameter window 'emureader-fit-content--pending-page nil)
      (set-window-parameter window 'emureader-fit-content--window-size nil))
    (when overlay
      (or (emureader-fit-content--sync-rotation window)
          (window-parameter window 'emureader-fit-content--rotation)
          0))))

(defun emureader-fit-content--image-size (window)
  "Return the page image dimensions of WINDOW as (WIDTH . HEIGHT).
The values are floats in Emacs window pixels.  Return nil when the
display property does not expose usable dimensions."
  (let* ((page-size
          (and (fboundp 'emureader--get-current-page-image-size)
               (ignore-errors
                 (emureader--get-current-page-image-size window))))
         (overlay (emureader-fit-content--window-overlay window))
         (display (and overlay (overlay-get overlay 'display)))
         (plist (and (consp display) (cdr display))))
    (cond
     ((and page-size
           (consp page-size)
           (numberp (car page-size))
           (numberp (cdr page-size))
           (> (car page-size) 0)
           (> (cdr page-size) 0))
      (cons (float (car page-size))
            (float (cdr page-size))))
     ((and plist
           (numberp (plist-get plist :width))
           (numberp (plist-get plist :height)))
      (cons (float (plist-get plist :width))
            (float (plist-get plist :height))))
     (display
      (condition-case nil
          (let ((size (image-size display t)))
            (and (consp size)
                 (numberp (car size))
                 (numberp (cdr size))
                 (cons (float (car size)) (float (cdr size)))))
        (error nil))))))

(defun emureader-fit-content--pixel-per-column (window)
  "Return WINDOW's horizontal pixel width per character column."
  (let ((columns (window-body-width window)))
    (and (> columns 0)
         (/ (float (window-body-width window t)) columns))))

;;; Content bounds and fitting calculations

(defun emureader-fit-content--valid-bounds-p (bounds)
  "Return non-nil if BOUNDS is a valid normalized page box."
  (and (vectorp bounds)
       (= (length bounds) 4)
       (let ((x0 (aref bounds 0))
             (y0 (aref bounds 1))
             (x1 (aref bounds 2))
             (y1 (aref bounds 3)))
         (and (numberp x0) (numberp y0) (numberp x1) (numberp y1)
              (<= 0.0 x0) (< x0 x1) (<= x1 1.0)
              (<= 0.0 y0) (< y0 y1) (<= y1 1.0)))))

(defun emureader-fit-content--file-id (file)
  "Return a version string for FILE, or nil when it cannot be read."
  (let ((attributes (file-attributes file)))
    (when attributes
      (format "%S-%S-%S"
              (nth 5 attributes)
              (nth 7 attributes)
              (nth 10 attributes)))))

(defun emureader-fit-content--bounds-cache-trim ()
  "Discard least recently used content bounds above the cache limit."
  (when emureader-fit-content-bounds-cache-size
    (let ((limit (max 0 emureader-fit-content-bounds-cache-size)))
      (while (> (hash-table-count emureader-fit-content--bounds-cache) limit)
        (let ((oldest (pop emureader-fit-content--bounds-cache-order)))
          (if oldest
              (remhash oldest emureader-fit-content--bounds-cache)
            (clrhash emureader-fit-content--bounds-cache)
            (setq emureader-fit-content--bounds-cache-order nil)))))))

(defun emureader-fit-content--bounds-cache-touch (key)
  "Mark KEY as the most recently used content-bounds cache entry."
  (setq emureader-fit-content--bounds-cache-order
        (append (delete key emureader-fit-content--bounds-cache-order)
                (list key)))
  (emureader-fit-content--bounds-cache-trim))

(defun emureader-fit-content--bounds-cache-get (key)
  "Return content bounds cached under KEY, or the missing marker."
  (let ((value (gethash key emureader-fit-content--bounds-cache
                        emureader-fit-content--missing)))
    (unless (eq value emureader-fit-content--missing)
      (emureader-fit-content--bounds-cache-touch key))
    value))

(defun emureader-fit-content--bounds-cache-put (key value)
  "Store VALUE under KEY and enforce the content-bounds cache limit."
  (puthash key value emureader-fit-content--bounds-cache)
  (emureader-fit-content--bounds-cache-touch key))

(defun emureader-fit-content--page-bounds (file page rotation scope)
  "Return normalized content bounds for FILE.
FILE is an absolute file name, PAGE is zero-based, ROTATION is the
window rotation in degrees, and SCOPE is `main' or `completion'.
Results are cached and nil is returned for an empty or unreadable page."
  (let* ((file-id (or (emureader-fit-content--file-id file) ""))
         (padding (if (eq scope 'completion)
                      (float emureader-fit-content-completion-padding)
                    0.0))
         (key (list emureader-fit-content--cache-version file file-id
                    page rotation scope padding))
         (cached (emureader-fit-content--bounds-cache-get key)))
    (cond
     ((eq cached emureader-fit-content--missing)
      (let ((bounds
             (emureader-fit-content-dyn--bounds
              file page rotation
              (if (eq scope 'main) 0 1)
              padding file-id)))
        (if (emureader-fit-content--valid-bounds-p bounds)
            (progn
              (emureader-fit-content--bounds-cache-put key bounds)
              bounds)
          (emureader-fit-content--bounds-cache-put
           key emureader-fit-content--empty)
          nil)))
     ((eq cached emureader-fit-content--empty) nil)
     ((emureader-fit-content--valid-bounds-p cached) cached)
     (t nil))))

(defun emureader-fit-content--target-scale
    (scale image-width image-height bounds window-width window-height axis)
  "Return the absolute scale for fitting BOUNDS into the window.
SCALE is the current absolute scale, IMAGE-WIDTH and IMAGE-HEIGHT are
the current displayed page image size, and WINDOW-WIDTH and
WINDOW-HEIGHT are in pixels.  AXIS is `width', `height', or `both'."
  (let* ((content-width
          (* image-width (- (aref bounds 2) (aref bounds 0))))
         (content-height
          (* image-height (- (aref bounds 3) (aref bounds 1))))
         (margin emureader-fit-content--viewport-margin)
         (width-available
          (pcase axis
            ('width window-width)
            ('height nil)
            ('both (- window-width margin))))
         (height-available
          (pcase axis
            ('width nil)
            ('height (- window-height margin))
            ('both (- window-height margin)))))
    (when (and (> scale 0.0)
               (> content-width 0.0)
               (> content-height 0.0))
      (let ((width-factor
             (when width-available
               (/ width-available content-width)))
            (height-factor
             (when height-available
               (/ height-available content-height))))
        (when (and (or (null width-available) (> width-available 0.0))
                   (or (null height-available) (> height-available 0.0))
                   (or (not (eq axis 'width)) width-factor)
                   (or (not (eq axis 'height)) height-factor)
                   (or width-factor height-factor))
          (let ((factor
                 (cond
                  ((eq axis 'width) width-factor)
                  ((eq axis 'height) height-factor)
                  ((eq axis 'both) (min width-factor height-factor))
                  (t nil))))
            (when factor
              (* scale factor))))))))

(defun emureader-fit-content--horizontal-columns
    (image-width bounds pixel-per-column)
  "Return signed columns to center BOUNDS horizontally in the window.
IMAGE-WIDTH is the current page image width in pixels and
PIXEL-PER-COLUMN is the horizontal pixels per character column.
Positive values scroll right, and negative values scroll left."
  (let ((offset (* image-width
                   (- (/ (+ (aref bounds 0) (aref bounds 2)) 2.0) 0.5))))
    (round (/ offset (float pixel-per-column)))))

(defun emureader-fit-content--vertical-scroll
    (image-height window-height bounds)
  "Return the vertical pixel scroll that centers BOUNDS vertically.
IMAGE-HEIGHT is the page image height in pixels, WINDOW-HEIGHT is the
window body height in pixels, and the result is clamped to the valid
range of EmuReader's image."
  (let* ((center-y
          (* image-height (/ (+ (aref bounds 1) (aref bounds 3)) 2.0)))
         (target (round (- center-y (/ window-height 2.0))))
         (maximum (max 0 (- image-height window-height))))
    (max 0 (min target maximum))))

(defun emureader-fit-content--content-fits-p
    (bounds image-width image-height window-width window-height axis)
  "Return non-nil when fitted BOUNDS fit in the window for AXIS.
IMAGE-WIDTH and IMAGE-HEIGHT describe the scaled page image, while
WINDOW-WIDTH and WINDOW-HEIGHT are in pixels.  A small tolerance
absorbs rounding of the image dimensions."
  (let ((margin emureader-fit-content--viewport-margin)
        (tolerance 2.0))
    (and
     (or (not (memq axis '(width both)))
         (<= (* image-width (- (aref bounds 2) (aref bounds 0)))
             (+ (if (eq axis 'both)
                    (- window-width margin)
                  window-width)
                tolerance)))
     (or (not (memq axis '(height both)))
         (<= (* image-height (- (aref bounds 3) (aref bounds 1)))
             (+ (- window-height margin) tolerance))))))

(defun emureader-fit-content--fit-window (window scope axis)
  "Fit WINDOW's current page to SCOPE along AXIS.
SCOPE is `main' or `completion', and AXIS is `width', `height', or
`both'.  Return non-nil after a scale has been applied.  Signal a user
error when WINDOW cannot be fitted, and show a message when the scale
limit prevents the requested content from fitting."
  (unless (memq scope '(main completion))
    (user-error "Invalid content scope: %S" scope))
  (unless (memq axis '(width height both))
    (user-error "Invalid fit axis: %S" axis))
  (with-current-buffer (window-buffer window)
    (unless (derived-mode-p 'emureader-mode)
      (user-error "Not an EmuReader buffer"))
    (unless (emureader-fit-content--window-overlay window)
      (user-error "EmuReader has not rendered a page in this window"))
    (unless (display-graphic-p (window-frame window))
      (user-error "EmuReader fit-content requires a graphical frame"))
    (let* ((file (buffer-file-name))
           (page (emureader-current-doc-pagenumber window))
           (image (emureader-fit-content--image-size window))
           (scale (emureader-current-doc-scale-value window))
           (window-width (window-body-width window t))
           (window-height (window-body-height window t)))
      (unless (and file (file-readable-p file))
        (user-error "EmuReader buffer is not visiting a readable file"))
      (unless (integerp page)
        (user-error "No current page number for this window"))
      (unless (and image (> (car image) 0.0) (> (cdr image) 0.0))
        (user-error "Cannot determine the displayed page image size"))
      (unless (and (numberp scale) (> scale 0.0))
        (user-error "Cannot determine the current page scale"))
      (let* ((rotation (or (emureader-fit-content--window-state window) 0))
             (file (file-truename file))
             (bounds (or (emureader-fit-content--page-bounds
                          file (1- page) rotation scope)
                         emureader-fit-content--full-bounds))
             (target
              (emureader-fit-content--target-scale
               scale (car image) (cdr image) bounds
               window-width window-height axis)))
        (unless target
          (user-error "Window is too small to fit the selected content"))
        (let ((overlay (emureader-fit-content--window-overlay window)))
          (let ((inhibit-quit t))
            (with-selected-window window
              (emureader-enlarge-size target))
            (let ((scaled-image (emureader-fit-content--image-size window))
                  (scaled-width (window-body-width window t))
                  (scaled-height (window-body-height window t)))
              (unless scaled-image
                (user-error "Cannot determine the fitted page image size"))
              (when (and (memq axis '(width both))
                         (> (car scaled-image) scaled-width))
                (let ((ppc (emureader-fit-content--pixel-per-column window)))
                  (when ppc
                    (let ((columns
                           (emureader-fit-content--horizontal-columns
                            (car scaled-image) bounds ppc)))
                      (cond
                       ((> columns 0)
                        (with-selected-window window
                          (emureader-scroll-right columns)))
                       ((< columns 0)
                        (with-selected-window window
                          (emureader-scroll-left (- columns)))))))))
              (when (memq axis '(height both))
                (let ((vscroll
                       (emureader-fit-content--vertical-scroll
                        (cdr scaled-image) scaled-height bounds)))
                  (if (fboundp 'emureader--set-window-page-vscroll)
                      (emureader--set-window-page-vscroll window vscroll t)
                    (set-window-vscroll window vscroll t))))
              (unless (emureader-fit-content--content-fits-p
                       bounds (car scaled-image) (cdr scaled-image)
                       scaled-width scaled-height axis)
                (message
                 "emureader-fit-content: content exceeds the window after scaling"))))
          (when (eq overlay (emureader-fit-content--window-overlay window))
            (set-window-parameter window
                                  'emureader-fit-content--fitted-page page)
            (set-window-parameter window
                                  'emureader-fit-content--pending-page nil)
            (set-window-parameter
             window 'emureader-fit-content--window-size
             (cons (window-body-width window t)
                   (window-body-height window t))))
          (run-hook-with-args 'emureader-fit-content-after-fit-hook window)
          t)))))

;;; User commands

(defun emureader-fit-content--fit-command (scope axis)
  "Fit the selected window using SCOPE and AXIS and remember the choice."
  (let ((window (selected-window)))
    (with-current-buffer (window-buffer window)
      (unless (derived-mode-p 'emureader-mode)
        (user-error "Not an EmuReader buffer"))
      (unless (emureader-fit-content--window-overlay window)
        (user-error "EmuReader has not rendered a page in this window"))
      (unless (display-graphic-p (window-frame window))
        (user-error "EmuReader fit-content requires a graphical frame")))
    (emureader-fit-content--require-module)
    (unless (emureader-fit-content--fit-window window scope axis)
      (user-error "Could not fit the page"))
    (setq emureader-fit-content--last-spec (cons scope axis))))

;;;###autoload
(defun emureader-fit-content-main ()
  "Fit the current page to the width of its main content.
The content box is computed with Sioyek's smart-fit density heuristic,
including its ten-pixel border.  This is the compatibility scope."
  (interactive)
  (emureader-fit-content--fit-command 'main 'width))

;;;###autoload
(defun emureader-fit-content-completion ()
  "Fit the current page to the width of its complete visible content.
The content box includes sparse margin notes and headings, with padding
controlled by `emureader-fit-content-completion-padding'."
  (interactive)
  (emureader-fit-content--fit-command 'completion 'width))

;;;###autoload
(defun emureader-fit-content-main-height ()
  "Fit the current page to the height of its main content."
  (interactive)
  (emureader-fit-content--fit-command 'main 'height))

;;;###autoload
(defun emureader-fit-content-main-both ()
  "Fit the current page to both dimensions of its main content."
  (interactive)
  (emureader-fit-content--fit-command 'main 'both))

;;;###autoload
(defun emureader-fit-content-completion-height ()
  "Fit the current page to the height of its complete visible content."
  (interactive)
  (emureader-fit-content--fit-command 'completion 'height))

;;;###autoload
(defun emureader-fit-content-completion-both ()
  "Fit the current page to both dimensions of its complete visible content."
  (interactive)
  (emureader-fit-content--fit-command 'completion 'both))

;;; Rotation tracking

(defun emureader-fit-content--record-rotation (step)
  "Update the selected window's tracked rotation after a STEP rotation.
Use the native rotation when available, otherwise advance the tracked
rotation by STEP degrees."
  (let* ((window (selected-window))
         (rotation (emureader-fit-content--window-state window)))
    (when rotation
      (unless (emureader-fit-content--sync-rotation window)
        (set-window-parameter
         window 'emureader-fit-content--rotation
         (mod (+ rotation step) 360)))
      (with-current-buffer (window-buffer window)
        (when emureader-fit-content-auto-mode
          (set-window-parameter
           window 'emureader-fit-content--fitted-page nil)
          (set-window-parameter
           window 'emureader-fit-content--pending-page nil)
          (emureader-fit-content--schedule-auto-check))))))

(defun emureader-fit-content--after-rotate-clockwise (&rest _arguments)
  "Record a clockwise EmuReader rotation."
  (emureader-fit-content--record-rotation 90))

(defun emureader-fit-content--after-rotate-counter-clockwise (&rest _arguments)
  "Record a counter-clockwise EmuReader rotation."
  (emureader-fit-content--record-rotation -90))

(unless (advice-member-p #'emureader-fit-content--after-rotate-clockwise
                         'emureader-rotate-clockwise)
  (advice-add 'emureader-rotate-clockwise :after
              #'emureader-fit-content--after-rotate-clockwise))

(unless (advice-member-p #'emureader-fit-content--after-rotate-counter-clockwise
                         'emureader-rotate-counter-clockwise)
  (advice-add 'emureader-rotate-counter-clockwise :after
              #'emureader-fit-content--after-rotate-counter-clockwise))

;;; Automatic refitting

(defun emureader-fit-content--check-window-page (window)
  "Refit WINDOW when its displayed page has changed.
The page must remain unchanged for two checks before it is fitted, so
a queue of page commands settles first.  A window resize also causes
a refit.  Return non-nil when another check is needed."
  (when (and (window-live-p window)
             (eq (window-buffer window) (current-buffer))
             (display-graphic-p (window-frame window))
             (emureader-fit-content--window-overlay window))
    (let ((page (emureader-current-doc-pagenumber window)))
      (when (integerp page)
        (when (emureader-fit-content--window-state window)
          (let ((size (cons (window-body-width window t)
                            (window-body-height window t)))
                (fitted
                 (window-parameter window
                                   'emureader-fit-content--fitted-page))
                (pending
                 (window-parameter window
                                   'emureader-fit-content--pending-page)))
            (unless (equal size
                           (window-parameter
                            window 'emureader-fit-content--window-size))
              (set-window-parameter
               window 'emureader-fit-content--window-size size)
              (set-window-parameter
               window 'emureader-fit-content--fitted-page nil)
              (set-window-parameter
               window 'emureader-fit-content--pending-page nil)
              (setq fitted nil pending nil))
            (cond
             ((eql page fitted)
              (set-window-parameter
               window 'emureader-fit-content--pending-page nil)
              nil)
             ((eql page pending)
              (let ((spec
                     (or emureader-fit-content--last-spec
                         (cons emureader-fit-content-default-scope
                               emureader-fit-content-default-axis))))
                (condition-case error
                    (emureader-fit-content--fit-window
                     window (car spec) (cdr spec))
                  (error
                   (message "emureader-fit-content: %s"
                            (error-message-string error))))
                ;; Mark the page either way so an unusable page is not
                ;; retried on every check.
                (set-window-parameter
                 window 'emureader-fit-content--fitted-page page)
                (set-window-parameter
                 window 'emureader-fit-content--pending-page nil)
                nil))
             (t
              (set-window-parameter
               window 'emureader-fit-content--pending-page page)
              t))))))))

(defun emureader-fit-content--cancel-auto-timer ()
  "Cancel the buffer's automatic refitting timer."
  (when (timerp emureader-fit-content--auto-timer)
    (cancel-timer emureader-fit-content--auto-timer))
  (setq emureader-fit-content--auto-timer nil))

(defun emureader-fit-content--schedule-auto-check ()
  "Schedule one automatic refit check after activity settles.
A pending check is replaced so a burst of page or window changes is
coalesced into one check."
  (when emureader-fit-content-auto-mode
    (emureader-fit-content--cancel-auto-timer)
    (let ((buffer (current-buffer)))
      (setq emureader-fit-content--auto-timer
            (run-with-idle-timer emureader-fit-content--settle-delay nil
                                 #'emureader-fit-content--auto-check
                                 buffer)))))

(defun emureader-fit-content--auto-check (buffer)
  "Check BUFFER's windows for pending automatic refits."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq emureader-fit-content--auto-timer nil)
      (when (and emureader-fit-content-auto-mode
                 (featurep 'emureader-fit-content-dyn)
                 (fboundp 'emureader-fit-content-dyn--bounds))
        (let (again)
          (dolist (window (get-buffer-window-list buffer nil t))
            (when (emureader-fit-content--check-window-page window)
              (setq again t)))
          (when again
            (emureader-fit-content--schedule-auto-check)))))))

(defun emureader-fit-content--schedule-all-auto-checks ()
  "Schedule a check in every buffer with automatic refitting enabled."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when emureader-fit-content-auto-mode
        (emureader-fit-content--schedule-auto-check)))))

(defun emureader-fit-content--auto-change (&rest _arguments)
  "Schedule an automatic refit check for the current buffer."
  (emureader-fit-content--schedule-auto-check))

(defun emureader-fit-content--auto-window-change (window)
  "Schedule an automatic refit check for WINDOW's buffer."
  (when (window-live-p window)
    (with-current-buffer (window-buffer window)
      (emureader-fit-content--schedule-auto-check))))

(defun emureader-fit-content--auto-page-change (window _page)
  "Schedule an automatic refit check after WINDOW's page changed."
  (when (window-live-p window)
    (with-current-buffer (window-buffer window)
      (emureader-fit-content--schedule-auto-check))))

(if (boundp 'emureader-page-change-hook)
    (add-hook 'emureader-page-change-hook
              #'emureader-fit-content--auto-page-change)
  ;; Compatibility with EmuReader releases that predate the public
  ;; page-change hook.
  (dolist (function
           '(emureader-first-page
             emureader-last-page
             emureader-goto-page
             emureader--non-queue-next-page
             emureader--non-queue-previous-page
             emureader--non-queue-scroll-up-or-prev-page
             emureader--non-queue-scroll-down-or-next-page
             emureader--non-queue-scroll-up-screen-or-prev-page
             emureader--non-queue-scroll-down-screen-or-next-page
             emureader--non-queue-mwheel-scroll-up
             emureader--non-queue-mwheel-scroll-down))
    (when (fboundp function)
      (unless (advice-member-p #'emureader-fit-content--auto-change function)
        (advice-add function :after #'emureader-fit-content--auto-change)))))

(when (boundp 'emureader-window-created-hook)
  (add-hook 'emureader-window-created-hook
            #'emureader-fit-content--auto-window-change))
(when (boundp 'emureader-window-shown-hook)
  (add-hook 'emureader-window-shown-hook
            #'emureader-fit-content--auto-window-change))
(when (boundp 'emureader-after-initial-display-hook)
  (add-hook 'emureader-after-initial-display-hook
            #'emureader-fit-content--auto-change))

(defconst emureader-fit-content--auto-hooks
  '(post-command-hook
    window-size-change-functions
    window-configuration-change-hook)
  "Buffer-local hooks that schedule automatic refit checks.")

(defun emureader-fit-content--install-auto-hooks ()
  "Install buffer-local hooks used by automatic refitting."
  (dolist (hook emureader-fit-content--auto-hooks)
    (add-hook hook #'emureader-fit-content--auto-change nil t)))

(defun emureader-fit-content--remove-auto-hooks ()
  "Remove buffer-local hooks used by automatic refitting."
  (dolist (hook emureader-fit-content--auto-hooks)
    (remove-hook hook #'emureader-fit-content--auto-change t)))

;;;###autoload
(define-minor-mode emureader-fit-content-auto-mode
  "Automatically refit pages when the page or window size changes.
The fit uses the scope and axis of the last explicit fit-content
command in this buffer, or `emureader-fit-content-default-scope' and
`emureader-fit-content-default-axis' when none has been used.  This is
a buffer-local minor mode; the one-shot fit commands do not enable it.
Checks are scheduled as one-shot idle timers after page commands,
window changes, rotation, and display hooks instead of polling, and a
page is fitted once two checks agree that it is stable."
  :init-value nil
  :lighter " FitContent"
  :group 'emureader-fit-content
  (if emureader-fit-content-auto-mode
      (progn
        (emureader-fit-content-module-available-p)
        (add-hook 'kill-buffer-hook
                  #'emureader-fit-content--cancel-auto-timer nil t)
        (dolist (window (get-buffer-window-list (current-buffer) nil t))
          (when (emureader-fit-content--window-overlay window)
            (set-window-parameter
             window 'emureader-fit-content--fitted-page nil)
            (set-window-parameter
             window 'emureader-fit-content--pending-page nil)))
        (emureader-fit-content--install-auto-hooks)
        (emureader-fit-content--schedule-auto-check))
    (emureader-fit-content--remove-auto-hooks)
    (remove-hook 'kill-buffer-hook
                 #'emureader-fit-content--cancel-auto-timer t)
    (emureader-fit-content--cancel-auto-timer)))

;;; Reading-history integration

(defun emureader-fit-content--history-save (window)
  "Return fit-content state for WINDOW as a history extra plist."
  (with-selected-window window
    (when (derived-mode-p 'emureader-mode)
      (list :emureader-fit-content-auto
            emureader-fit-content-auto-mode
            :emureader-fit-content-spec
            (or emureader-fit-content--last-spec
                (cons emureader-fit-content-default-scope
                      emureader-fit-content-default-axis))))))

(defun emureader-fit-content--history-restore (window extra)
  "Restore fit-content state from EXTRA for WINDOW."
  (when (plist-member extra :emureader-fit-content-auto)
    (with-selected-window window
      (when (derived-mode-p 'emureader-mode)
        (let ((auto (plist-get extra :emureader-fit-content-auto))
              (spec (plist-get extra :emureader-fit-content-spec)))
          (setq emureader-fit-content--last-spec
                (or spec
                    (cons emureader-fit-content-default-scope
                          emureader-fit-content-default-axis)))
          (if auto
              (progn
                (unless emureader-fit-content-auto-mode
                  (emureader-fit-content-auto-mode 1))
                (condition-case error
                    (emureader-fit-content--fit-window
                     window
                     (car emureader-fit-content--last-spec)
                     (cdr emureader-fit-content--last-spec))
                  (error
                   (message "emureader-fit-content: %s"
                            (error-message-string error)))))
            (when emureader-fit-content-auto-mode
              (emureader-fit-content-auto-mode -1))))))))

(add-hook 'emureader-history-extra-save-functions
          #'emureader-fit-content--history-save)
(add-hook 'emureader-history-extra-restore-functions
          #'emureader-fit-content--history-restore)

;; Try to make the module usable as soon as this package is loaded.
(when (and emureader-fit-content-module
           (file-exists-p emureader-fit-content-module))
  (emureader-fit-content--load-module))

(provide 'emureader-fit-content)
;;; emureader-fit-content.el ends here
