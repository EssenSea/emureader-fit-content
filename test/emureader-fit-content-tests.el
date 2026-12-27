;;; emureader-fit-content-tests.el --- Tests for emureader-fit-content -*- lexical-binding: t; -*-

;; Copyright (C) 2026 EssenMoon

;; This file is part of emureader-fit-content.

;;; Commentary:

;; Batch tests for the native content measurement and the pure fitting
;; calculations.  The graphical integration tests live in the companion
;; GUI test script.

;;; Code:

(require 'ert)
(require 'emureader-fit-content)

(defconst emureader-fit-content-tests--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing this test file.")

(defconst emureader-fit-content-tests--fixture
  (expand-file-name "fixtures/margin-content.pdf"
                    emureader-fit-content-tests--directory)
  "Fixture with dense main text and sparse margin content.")

(defconst emureader-fit-content-tests--raster-fixture
  (expand-file-name "fixtures/raster-margin-content.pdf"
                    emureader-fit-content-tests--directory)
  "Fixture whose page is one full-page raster image.")

(defun emureader-fit-content-tests--approx (left right &optional epsilon)
  "Return non-nil when LEFT and RIGHT differ by at most EPSILON."
  (let ((epsilon (or epsilon 0.000001)))
    (<= (abs (- left right)) epsilon)))

(defun emureader-fit-content-tests--bounds
    (page rotation scope padding &optional file)
  "Return module bounds for PAGE, ROTATION, SCOPE, and PADDING.
FILE defaults to the margin-content fixture."
  (emureader-fit-content-dyn--bounds
   (or file emureader-fit-content-tests--fixture)
   page rotation
   (if (eq scope 'main) 0 1)
   padding "emureader-fit-content-test-file-id"))

(defun emureader-fit-content-tests--rotate-box (bounds angle)
  "Rotate normalized BOUNDS clockwise by ANGLE degrees."
  (let ((x0 (aref bounds 0))
        (y0 (aref bounds 1))
        (x1 (aref bounds 2))
        (y1 (aref bounds 3)))
    (pcase angle
      (0 (vector x0 y0 x1 y1))
      (90 (vector (- 1.0 y1) x0 (- 1.0 y0) x1))
      (180 (vector (- 1.0 x1) (- 1.0 y1) (- 1.0 x0) (- 1.0 y0)))
      (270 (vector y0 (- 1.0 x1) y1 (- 1.0 x0)))
      (_ (error "Unsupported rotation: %S" angle)))))

(ert-deftest emureader-fit-content-tests-main-drops-margin-content ()
  "The main scope misses sparse margin content that completion retains."
  (let ((main (emureader-fit-content-tests--bounds 0 0 'main 0.0))
        (complete (emureader-fit-content-tests--bounds 0 0 'completion 0.0)))
    (should (vectorp main))
    (should (vectorp complete))
    (should (< (aref complete 0) (- (aref main 0) 0.02)))
    (should (> (aref complete 2) (+ (aref main 2) 0.05)))
    (should (> (- (aref complete 2) (aref complete 0))
               (- (aref main 2) (aref main 0))))))

(ert-deftest emureader-fit-content-tests-completion-padding ()
  "Completion padding grows the box by the requested physical margin."
  (let ((plain (emureader-fit-content-tests--bounds 0 0 'completion 0.0))
        (padded (emureader-fit-content-tests--bounds 0 0 'completion 8.0)))
    (should (emureader-fit-content-tests--approx
             (- (aref plain 0) (aref padded 0)) (/ 8.0 595.276) 0.002))
    (should (emureader-fit-content-tests--approx
             (- (aref padded 2) (aref plain 2)) (/ 8.0 595.276) 0.002))
    (should (emureader-fit-content-tests--approx
             (- (aref plain 1) (aref padded 1)) (/ 8.0 841.89) 0.002))
    (should (emureader-fit-content-tests--approx
             (- (aref padded 3) (aref plain 3)) (/ 8.0 841.89) 0.002))))

(ert-deftest emureader-fit-content-tests-completion-rotation ()
  "Completion bounds follow the rendered page rotation."
  (let ((base (emureader-fit-content-tests--bounds 0 0 'completion 0.0)))
    (dolist (angle '(90 180 270))
      (let ((actual (emureader-fit-content-tests--bounds
                     0 angle 'completion 0.0))
            (expected (emureader-fit-content-tests--rotate-box base angle)))
        (dotimes (i 4)
          (should (emureader-fit-content-tests--approx
                   (aref actual i) (aref expected i) 0.01)))))))

(ert-deftest emureader-fit-content-tests-blank-and-invalid-pages ()
  "A blank page has no completion box, and invalid pages return nil."
  (should (null (emureader-fit-content-tests--bounds 1 0 'completion 0.0)))
  (should (vectorp (emureader-fit-content-tests--bounds 1 0 'main 0.0)))
  (should (null (emureader-fit-content-tests--bounds 99 0 'completion 0.0)))
  (should (null (emureader-fit-content-tests--bounds -1 0 'main 0.0))))

(ert-deftest emureader-fit-content-tests-raster-page ()
  "Completion also keeps sparse content in a full-page scanned image."
  (let ((main (emureader-fit-content-tests--bounds
               0 0 'main 0.0 emureader-fit-content-tests--raster-fixture))
        (complete (emureader-fit-content-tests--bounds
                   0 0 'completion 0.0
                   emureader-fit-content-tests--raster-fixture)))
    (should (vectorp main))
    (should (vectorp complete))
    (should (< (aref complete 0) (- (aref main 0) 0.05)))
    (should (> (aref complete 2) (+ (aref main 2) 0.05)))))

(ert-deftest emureader-fit-content-tests-fit-calculations ()
  "Width, height, and both-axis target scales use the documented margins."
  (let ((bounds [0.1 0.2 0.9 0.8]))
    (should (emureader-fit-content-tests--approx
             (emureader-fit-content--target-scale
              1.0 1000.0 1400.0 bounds 700 500 'width)
             0.875))
    (should (emureader-fit-content-tests--approx
             (emureader-fit-content--target-scale
              1.0 1000.0 1400.0 bounds 700 500 'height)
             (/ 480.0 840.0)))
    (should (emureader-fit-content-tests--approx
             (emureader-fit-content--target-scale
              1.0 1000.0 1400.0 bounds 700 500 'both)
             (/ 480.0 840.0)))
    (should (null (emureader-fit-content--target-scale
                   1.0 1000.0 1400.0 bounds 700 10 'height)))))

(ert-deftest emureader-fit-content-tests-scroll-calculations ()
  "Horizontal and vertical positions center the content box."
  (should (= 0 (emureader-fit-content--horizontal-columns
                1000.0 [0.1 0.2 0.9 0.8] 10.0)))
  (should (= -10 (emureader-fit-content--horizontal-columns
                  1000.0 [0.0 0.2 0.8 0.8] 10.0)))
  (should (= 10 (emureader-fit-content--horizontal-columns
                 1000.0 [0.2 0.2 1.0 0.8] 10.0)))
  (should (= 400 (emureader-fit-content--vertical-scroll
                  1000.0 600.0 [0.1 0.5 0.9 0.9])))
  (should (= 0 (emureader-fit-content--vertical-scroll
                1000.0 600.0 [0.1 0.0 0.9 0.4])))
  (should (= 400 (emureader-fit-content--vertical-scroll
                  1000.0 600.0 [0.1 0.8 0.9 1.0]))))

(ert-deftest emureader-fit-content-tests-content-fits-p ()
  "The fit check handles width, height, and both-axis margins."
  (let ((image-width 1000.0)
        (image-height 1000.0)
        (wide [0.0 0.2 0.89 0.8])
        (small [0.1 0.2 0.8 0.8]))
    (should (emureader-fit-content--content-fits-p
             wide image-width image-height 900 900 'width))
    (should-not (emureader-fit-content--content-fits-p
                 wide image-width image-height 900 900 'both))
    (should (emureader-fit-content--content-fits-p
             small image-width image-height 900 900 'both))))

(ert-deftest emureader-fit-content-tests-bounds-validation ()
  "Invalid normalized boxes are rejected."
  (should (emureader-fit-content--valid-bounds-p [0.0 0.0 1.0 1.0]))
  (should-not (emureader-fit-content--valid-bounds-p [0.5 0.0 0.5 1.0]))
  (should-not (emureader-fit-content--valid-bounds-p [0.0 0.0 1.1 1.0]))
  (should-not (emureader-fit-content--valid-bounds-p [0.0 0.0 1.0]))
  (should-not (emureader-fit-content--valid-bounds-p nil)))

(ert-deftest emureader-fit-content-tests-commands-and-mode ()
  "Commands are available and the minor mode owns a cancelable timer."
  (should (fboundp 'emureader-fit-content-main))
  (should (fboundp 'emureader-fit-content-completion))
  (should (fboundp 'emureader-fit-content-completion-both))
  (should (advice-member-p
           #'emureader-fit-content--after-rotate-clockwise
           'emureader-rotate-clockwise))
  (should (advice-member-p
           #'emureader-fit-content--after-rotate-counter-clockwise
           'emureader-rotate-counter-clockwise))
  (should-error (with-temp-buffer (emureader-fit-content-main))
                :type 'user-error)
  (let ((buffer (generate-new-buffer " *emureader-fit-content-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (emureader-fit-content-auto-mode 1)
          (should emureader-fit-content-auto-mode)
          (should (timerp emureader-fit-content--auto-timer))
          (emureader-fit-content-auto-mode -1)
          (should-not emureader-fit-content-auto-mode)
          (should-not emureader-fit-content--auto-timer))
      (kill-buffer buffer))))

(provide 'emureader-fit-content-tests)
;;; emureader-fit-content-tests.el ends here
