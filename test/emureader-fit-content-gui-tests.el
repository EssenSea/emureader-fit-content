;;; emureader-fit-content-gui-tests.el --- GUI tests for emureader-fit-content -*- lexical-binding: t; -*-

;; Copyright (C) 2026 EssenMoon

;; This file is part of emureader-fit-content.

;;; Commentary:

;; These tests must be loaded by a graphical Emacs.  The README shows the
;; command line for running them.  The script schedules work on the normal
;; event loop, so page changes and
;; automatic refits are exercised through real timers.  It exits with status
;; zero when all checks pass.  Set EMUREADER_FIT_CONTENT_GUI_LOG to choose the
;; log file; otherwise a file in `temporary-file-directory' is used.

;;; Code:

(setq load-prefer-newer t)

(require 'emureader-fit-content)
(require 'emureader-continuous nil t)

(defconst emureader-fit-content-gui-tests--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing this test file.")

(defconst emureader-fit-content-gui-tests--fixture
  (expand-file-name "fixtures/margin-content.pdf"
                    emureader-fit-content-gui-tests--directory)
  "Fixture used by the GUI checks.")

(defvar emureader-fit-content-gui-tests--log-file
  (or (getenv "EMUREADER_FIT_CONTENT_GUI_LOG")
      (expand-file-name "emureader-fit-content-gui-test.log"
                        temporary-file-directory))
  "File receiving the test log.")

(defvar emureader-fit-content-gui-tests--failures 0
  "Number of failed checks so far.")

(defvar emureader-fit-content-gui-tests--window nil
  "The EmuReader window used by the GUI checks.")

(defun emureader-fit-content-gui-tests--log (format-string &rest args)
  "Append a formatted line to the GUI test log.
FORMAT-STRING and ARGS describe the line."
  (write-region (concat (apply #'format format-string args) "\n")
                nil emureader-fit-content-gui-tests--log-file t))

(defun emureader-fit-content-gui-tests--check (condition format-string &rest args)
  "Record a failed check when CONDITION is nil.
FORMAT-STRING and ARGS describe the check."
  (if condition
      (emureader-fit-content-gui-tests--log
       "ok: %s" (apply #'format format-string args))
    (setq emureader-fit-content-gui-tests--failures
          (1+ emureader-fit-content-gui-tests--failures))
    (emureader-fit-content-gui-tests--log
     "FAIL: %s" (apply #'format format-string args)))
  condition)

(defun emureader-fit-content-gui-tests--approx (left right &optional epsilon)
  "Return non-nil when LEFT and RIGHT differ by at most EPSILON."
  (<= (abs (- left right)) (or epsilon 0.000001)))

(defun emureader-fit-content-gui-tests--abort (error)
  "Log ERROR and terminate with failure status."
  (emureader-fit-content-gui-tests--log "ABORT: %S" error)
  (kill-emacs 2))

(defun emureader-fit-content-gui-tests--finish ()
  "Log the summary and terminate Emacs."
  (emureader-fit-content-gui-tests--log
   "failures=%d" emureader-fit-content-gui-tests--failures)
  (kill-emacs (if (zerop emureader-fit-content-gui-tests--failures) 0 1)))

(defun emureader-fit-content-gui-tests--guard (function)
  "Call FUNCTION and abort the test on an error."
  (condition-case error
      (funcall function)
    (error (emureader-fit-content-gui-tests--abort error))))

(defun emureader-fit-content-gui-tests--schedule (function &optional delay)
  "Schedule FUNCTION after DELAY seconds on the normal event loop."
  (run-at-time (or delay 0.6) nil
               #'emureader-fit-content-gui-tests--guard function))

(defun emureader-fit-content-gui-tests--window ()
  "Select and return the EmuReader window used by the GUI checks."
  (let ((window emureader-fit-content-gui-tests--window))
    (unless (and (window-live-p window)
                 (display-graphic-p (window-frame window))
                 (with-current-buffer (window-buffer window)
                   (derived-mode-p 'emureader-mode)))
      (error "Not in a graphical EmuReader buffer"))
    (select-window window)
    (set-buffer (window-buffer window))
    window))

(defun emureader-fit-content-gui-tests--bounds (scope)
  "Return normalized bounds for the current page, rotation, and SCOPE."
  (let* ((window (emureader-fit-content-gui-tests--window))
         (file (file-truename (or (buffer-file-name)
                                  (error "Buffer has no file"))))
         (page (1- (emureader-current-doc-pagenumber window)))
         (rotation (or (window-parameter
                        window 'emureader-fit-content--rotation)
                       0)))
    (or (emureader-fit-content--page-bounds file page rotation scope)
        emureader-fit-content--full-bounds)))

(defun emureader-fit-content-gui-tests--invoke (scope axis)
  "Invoke the public fit command for SCOPE and AXIS."
  (pcase (cons scope axis)
    ('(main . width) (emureader-fit-content-main))
    ('(main . height) (emureader-fit-content-main-height))
    ('(main . both) (emureader-fit-content-main-both))
    ('(completion . width) (emureader-fit-content-completion))
    ('(completion . height) (emureader-fit-content-completion-height))
    ('(completion . both) (emureader-fit-content-completion-both))
    (_ (error "Unsupported fit %S/%S" scope axis))))

(defun emureader-fit-content-gui-tests--expected-hscroll
    (window bounds image-width)
  "Return the expected hscroll for BOUNDS, or nil when not applicable.
WINDOW's page image has IMAGE-WIDTH pixels.  The estimate mirrors
EmuReader's column-based centering."
  (when (> image-width (window-body-width window t))
    (let* ((ppc (/ (float (window-body-width window t))
                   (window-body-width window)))
           (page-centered
            (round (/ (/ (- image-width (window-body-width window t)) 2.0)
                      ppc)))
           (content-center
            (round (/ (* image-width
                         (- (/ (+ (aref bounds 0) (aref bounds 2)) 2.0)
                            0.5))
                      ppc))))
      (+ page-centered content-center))))

(defun emureader-fit-content-gui-tests--check-result
    (label axis bounds &optional expected-scale)
  "Check the fit labelled LABEL.
AXIS and BOUNDS describe the fit.  EXPECTED-SCALE, when non-nil, is
the absolute scale requested by the fit calculation."
  (let* ((window (emureader-fit-content-gui-tests--window))
         (image (emureader-fit-content--image-size window))
         (window-width (window-body-width window t))
         (window-height (window-body-height window t))
         (scale (emureader-current-doc-scale-value window))
         (page (emureader-current-doc-pagenumber window)))
    (unless image
      (error "No page image size for %s" label))
    (when expected-scale
      (emureader-fit-content-gui-tests--check
       (emureader-fit-content-gui-tests--approx scale expected-scale 0.001)
       "%s scale %.6f expected %.6f" label scale expected-scale))
    (emureader-fit-content-gui-tests--check
     (emureader-fit-content--content-fits-p
      bounds (car image) (cdr image) window-width window-height axis)
     "%s content fits window" label)
    (emureader-fit-content-gui-tests--check
     (eql page (window-parameter window 'emureader-fit-content--fitted-page))
     "%s marks page %S as fitted" label page)
    (when (memq axis '(width both))
      (let ((expected (emureader-fit-content-gui-tests--expected-hscroll
                       window bounds (car image))))
        (when expected
          (emureader-fit-content-gui-tests--check
           (<= (abs (- (window-hscroll window) expected)) 3)
           "%s hscroll %S expected about %S" label
           (window-hscroll window) expected))))
    (when (memq axis '(height both))
      (let ((expected (emureader-fit-content--vertical-scroll
                       (cdr image) window-height bounds)))
        (emureader-fit-content-gui-tests--check
         (<= (abs (- (window-vscroll window t) expected)) 2)
         "%s vscroll %S expected about %S" label
         (window-vscroll window t) expected)))))

(defun emureader-fit-content-gui-tests--fit-and-check (scope axis)
  "Fit the current page with SCOPE and AXIS and check the result."
  (let* ((window (emureader-fit-content-gui-tests--window))
         (bounds (emureader-fit-content-gui-tests--bounds scope))
         (image (emureader-fit-content--image-size window))
         (scale (emureader-current-doc-scale-value window))
         (window-width (window-body-width window t))
         (window-height (window-body-height window t))
         (target (emureader-fit-content--target-scale
                  scale (car image) (cdr image) bounds
                  window-width window-height axis)))
    (unless target
      (error "No target scale for %S/%S" scope axis))
    (emureader-fit-content-gui-tests--invoke scope axis)
    (emureader-fit-content-gui-tests--check-result
     (format "%S/%S" scope axis) axis bounds target)))

(defun emureader-fit-content-gui-tests--step-open ()
  "Open the fixture, exercise the public fits, and enable auto mode."
  (unless (emureader-module-available-p)
    (error "EmuReader's native module is not available; build emureader first"))
  (find-file emureader-fit-content-gui-tests--fixture)
  (setq emureader-fit-content-gui-tests--window (selected-window))
  (redisplay t)
  (emureader-fit-content-gui-tests--check
   (derived-mode-p 'emureader-mode) "fixture opens in EmuReader")
  (emureader-fit-content-gui-tests--check
   (emureader-fit-content--image-size (selected-window))
   "page image is displayed")
  (emureader-fit-content-gui-tests--check
   (emureader-fit-content-module-available-p)
   "native module is available")
  (emureader-fit-content-gui-tests--fit-and-check 'completion 'width)
  (emureader-fit-content-gui-tests--fit-and-check 'main 'width)
  (emureader-fit-content-gui-tests--fit-and-check 'main 'height)
  (emureader-fit-content-gui-tests--fit-and-check 'main 'both)
  (emureader-fit-content-gui-tests--fit-and-check 'completion 'height)
  (emureader-fit-content-gui-tests--fit-and-check 'completion 'both)
  (emureader-fit-content-gui-tests--fit-and-check 'completion 'width)
  (emureader-fit-content-auto-mode 1)
  (emureader-fit-content-gui-tests--check
   emureader-fit-content-auto-mode "auto-refit mode is enabled")
  (emureader-fit-content-gui-tests--schedule
   #'emureader-fit-content-gui-tests--step-auto-1))

(defun emureader-fit-content-gui-tests--step-auto-1 ()
  "Check the first automatic fit and move to the blank page."
  (let ((window (emureader-fit-content-gui-tests--window)))
    (emureader-fit-content-gui-tests--check
     (eql (emureader-current-doc-pagenumber window)
          (window-parameter window 'emureader-fit-content--fitted-page))
     "auto mode fits page 1")
    (emureader-fit-content-gui-tests--check-result
     "auto/completion/width" 'width
     (emureader-fit-content-gui-tests--bounds 'completion))
    (emureader-goto-page 2)
    (emureader-fit-content-gui-tests--log "moved to page 2")
    (emureader-fit-content-gui-tests--schedule
     #'emureader-fit-content-gui-tests--step-auto-2)))

(defun emureader-fit-content-gui-tests--step-auto-2 ()
  "Check the automatic fit on the blank page and return to page 1."
  (let ((window (emureader-fit-content-gui-tests--window)))
    (emureader-fit-content-gui-tests--check
     (= 2 (emureader-current-doc-pagenumber window))
     "page 2 is current")
    (emureader-fit-content-gui-tests--check
     (= 2 (window-parameter window 'emureader-fit-content--fitted-page))
     "auto mode fits blank page 2")
    (emureader-fit-content-gui-tests--check-result
     "auto/blank-page" 'width emureader-fit-content--full-bounds)
    (emureader-goto-page 1)
    (emureader-fit-content-gui-tests--log "moved back to page 1")
    (emureader-fit-content-gui-tests--schedule
     #'emureader-fit-content-gui-tests--step-auto-3)))

(defun emureader-fit-content-gui-tests--step-auto-3 ()
  "Check the automatic fit on page 1 and rotate clockwise."
  (let ((window (emureader-fit-content-gui-tests--window)))
    (emureader-fit-content-gui-tests--check
     (= 1 (window-parameter window 'emureader-fit-content--fitted-page))
     "auto mode refits page 1")
    (emureader-fit-content-gui-tests--check-result
     "auto/return-to-page-1" 'width
     (emureader-fit-content-gui-tests--bounds 'completion))
    (emureader-rotate-clockwise)
    (emureader-fit-content-gui-tests--log "rotated clockwise")
    (emureader-fit-content-gui-tests--schedule
     #'emureader-fit-content-gui-tests--step-auto-4)))

(defun emureader-fit-content-gui-tests--step-auto-4 ()
  "Check the automatic fit after rotation, then test continuous mode."
  (let ((window (emureader-fit-content-gui-tests--window)))
    (emureader-fit-content-gui-tests--check
     (= 90 (window-parameter window 'emureader-fit-content--rotation))
     "rotation 90 is tracked")
    (emureader-fit-content-gui-tests--check
     (= 1 (window-parameter window 'emureader-fit-content--fitted-page))
     "auto mode refits after rotation")
    (emureader-fit-content-gui-tests--check-result
     "auto/rotated-90" 'width
     (emureader-fit-content-gui-tests--bounds 'completion))
    (emureader-fit-content-gui-tests--check
     (null emureader-fit-content--auto-timer)
     "auto mode leaves no pending timer after settling"))
  (if (fboundp 'emureader-continuous-scroll-mode)
      (progn
        (emureader-continuous-scroll-mode 1)
        (emureader-fit-content-gui-tests--schedule
         #'emureader-fit-content-gui-tests--step-continuous))
    (emureader-fit-content-gui-tests--finish)))

(defun emureader-fit-content-gui-tests--step-continuous ()
  "Check fit-content's page metrics while continuous display is active."
  (let ((window (emureader-fit-content-gui-tests--window)))
    (emureader-fit-content-gui-tests--check
     (listp (emureader--get-current-page-info window))
     "continuous scrolling is active")
    (emureader-fit-content-gui-tests--check
     (let ((fit-size (emureader-fit-content--image-size window))
           (page-size (emureader--get-current-page-image-size window)))
       (and (consp fit-size)
            (consp page-size)
            (emureader-fit-content-gui-tests--approx
             (car fit-size) (car page-size) 0.001)
            (emureader-fit-content-gui-tests--approx
             (cdr fit-size) (cdr page-size) 0.001)))
     "fit-content uses the current page size, not the strip size")
    (emureader-continuous-scroll-mode -1)
    (emureader-fit-content-gui-tests--check
     (null (emureader--get-current-page-info window))
     "continuous scrolling can be disabled again"))
  (emureader-fit-content-gui-tests--finish))

(condition-case error
    (progn
      (with-temp-file emureader-fit-content-gui-tests--log-file)
      (emureader-fit-content-gui-tests--log "loading GUI tests")
      (set-frame-size (selected-frame) 110 45)
      (emureader-fit-content-gui-tests--schedule
       #'emureader-fit-content-gui-tests--step-open 0.3))
  (error (emureader-fit-content-gui-tests--abort error)))

(provide 'emureader-fit-content-gui-tests)
;;; emureader-fit-content-gui-tests.el ends here
