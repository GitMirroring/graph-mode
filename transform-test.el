;;; transform-test.el --- Tests for affine transformation functions  -*- lexical-binding:t -*-

;; Copyright (C) 2025 John Darrington

;; Author: John Darrington <john@cellform.com>

;; This file is not yet part of GNU Emacs.

;; This software is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This software is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this software.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; Code:

(require 'ert)

(defconst fuzz-factor 1.0e-6)
(defun approx-equal (x y)
  (or (= x y)
      (< (/ (abs (- x y))
            (max (abs x) (abs y)))
         fuzz-factor)))

(defun list-approx-equal (l0 l1)
  "Return non-nil iff all L0 and L1 are lists where each
pair of respective elements are approximagely equal"
  (unless (proper-list-p l0)
    (user-error "%S is not a list" l0))
  (unless (proper-list-p l1)
    (user-error "%S is not a list" l1))
  (unless (eq (length l0) (length l1))
    (user-error "%S and %S are of different length" l0 l1))

  (let ((result t))
    (dotimes (i (length l0))
      (setq result (and result
                        (approx-equal (nth i l0) (nth i l1)))))
    result))

(ert-deftest tx-2dpoint ()
  "Test the 2d-point-p predicate"
  (should (2d-point-p `( 0 . 0)))
  (should-not (2d-point-p `(1 2 3)))
  (should-not (2d-point-p 5))
  (ert-pass))

(ert-deftest tx-3dpoint ()
  "Test the 3d-point-p predicate"
  (should (3d-point-p `(1 2 3)))
  (should-not (3d-point-p `(1 2 3 4)))
  (should-not (3d-point-p `(1 2)))
  (should-not (3d-point-p `(1 "two" 3)))
  (should-not (3d-point-p 3))
  (ert-pass))

(ert-deftest tx-3dmatrix ()
  "Test the 3d-matrix-p predicate"
  (should-not (3d-matrix-p `( 0 . 0)))
  (should-not (3d-matrix-p `(1 2 3)))
  (should-not (3d-matrix-p 5))
  (should-not (3d-matrix-p `(1 2 3 4)))
  (should (3d-matrix-p `(1 2 3 4 5 6 7 8 9)))
  (ert-pass))

(ert-deftest tx-3dmatrix-product ()
  "Test the txf-multiply function"
  (let ((tx-a
         `(2 3 5      7  11 13    17 19 23))
        (tx-b
         `(29 31 37   39 41 43    47 53 57)))

    (should (equal `(       410    450    488
                            1243   1357   1473
                            2315   2525   2757)
                   (txf-multiply tx-a tx-b))))
  (ert-pass))

(ert-deftest tx-translate ()
  (should (equal `(12 25 1)
                 (txf
                  (txf-translate 2 5)
                  `(10 20 1))))
  (ert-pass))

(ert-deftest tx-scale ()
  (should (equal `(50 100 1)
                 (txf
                  (txf-scale 5)
                  `(10 20 1))))
  (ert-pass))

(ert-deftest tx-squeeze ()
  (should (list-approx-equal `(50.0 4.0 1)
                 (txf
                  (txf-squeeze 5)
                  `(10 20 1))))
  (ert-pass))


(ert-deftest tx-rotate ()
  (should (list-approx-equal `(-4.5 10.1 1)
                             (txf
                              (txf-rotate (/ float-pi 2.0))
                              `(10.1 4.5 1))))
  (ert-pass))

(provide 'transform)
