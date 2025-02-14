;;; transform.el --- Affine transformation functions  -*- lexical-binding:t -*-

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

(defun 3d-matrix-p (m)
  "Return non-nil iff M is a 3 dimensional matrix"
  (and (listp m) (eq 9 (proper-list-p m))))

(defun 2d-point-p (p)
  "Return non-nil iff P is a 2 dimensional point.

In this API that means it's a cons containing two numbers."
  (and (consp p) (numberp (car p)) (numberp (cdr p))))

(defun 3d-point-p (p)
  "Return non-nil iff P is a 3 dimensional point.

In this API that means it's a list containing three numbers"
  (and
   (eql 3 (proper-list-p p))
   (seq-reduce (lambda (acc elt) (and acc (numberp elt))) p t)))

(defun 3d-to-cons (p)
  "Convert a position vector to a cons"
  (unless (3d-point-p p)
    (error "Expected 3d vector: %S" p))
  (unless (= 1.0 (nth 2 p))
    (error "Expected unity position vector: %S" p))
  (cons (nth 0 p) (nth 1 p)))

(defun cons-to-3d (c)
  "Convert a cons to a position vector"
  (unless (2d-point-p c)
    (error "Expected a number cons: %S" c))
  (list (car c) (cdr c) 1))

(defun txf (m v)
  "Multiply the \"vector\" V by M"
  (unless (3d-matrix-p m)
    (error "Not a matrix %S" m))

  (unless (3d-point-p v)
    (error "Not a 3vector %S" v))

  (list
   (+ (* (nth 0 m) (nth 0 v))
      (* (nth 1 m) (nth 1 v))
      (* (nth 2 m) (nth 2 v)))

   (+ (* (nth 3 m) (nth 0 v))
      (* (nth 4 m) (nth 1 v))
      (* (nth 5 m) (nth 2 v)))

   (+ (* (nth 6 m) (nth 0 v))
      (* (nth 7 m) (nth 1 v))
      (* (nth 8 m) (nth 2 v)))))


(defun txf-multiply--l (l acc)
  "Post multiply the elements of L"
  (if (not l)
      acc
    (txf-multiply (car l)
                  (txf-multiply--l (cdr l) acc))))

(defconst tx-identity `(1 0 0 0 1 0 0 0 1))

(defun txf-multiply-l (l)
  (txf-multiply--l l tx-identity))

(defun txf-multiply (a b)
  "Post-multiply the matrix A by B"

  (unless (3d-matrix-p a)
    (error "Not a matrix %S" a))

  (unless (3d-matrix-p b)
    (error "Not a matrix %S" b))

  (list
   (+ (* (nth 0 a) (nth 0 b))
      (* (nth 1 a) (nth 3 b))
      (* (nth 2 a) (nth 6 b)))

   (+ (* (nth 0 a) (nth 1 b))
      (* (nth 1 a) (nth 4 b))
      (* (nth 2 a) (nth 7 b)))

   (+ (* (nth 0 a) (nth 2 b))
      (* (nth 1 a) (nth 5 b))
      (* (nth 2 a) (nth 8 b)))


   (+ (* (nth 3 a) (nth 0 b))
      (* (nth 4 a) (nth 3 b))
      (* (nth 5 a) (nth 6 b)))

   (+ (* (nth 3 a) (nth 1 b))
      (* (nth 4 a) (nth 4 b))
      (* (nth 5 a) (nth 7 b)))

   (+ (* (nth 3 a) (nth 2 b))
      (* (nth 4 a) (nth 5 b))
      (* (nth 5 a) (nth 8 b)))


   (+ (* (nth 6 a) (nth 0 b))
      (* (nth 7 a) (nth 3 b))
      (* (nth 8 a) (nth 6 b)))

   (+ (* (nth 6 a) (nth 1 b))
      (* (nth 7 a) (nth 4 b))
      (* (nth 8 a) (nth 7 b)))

   (+ (* (nth 6 a) (nth 2 b))
      (* (nth 7 a) (nth 5 b))
      (* (nth 8 a) (nth 8 b)))))

(defun txf-rotate (alpha)
  "Create a rotation matrix through ALPHA"
  (list (cos alpha) (* -1 (sin alpha))   0
        (sin alpha) (cos alpha)          0
        0               0                1))


(defun txf-scale (f)
  "Create a transformation to scale by a factor of F"
  (list f 0 0  0 f 0  0 0 1))

(defun txf-squeeze (f)
  "Create a transformation to squeeze by a factor of F"
  (list f 0 0  0 (/ 1.0 f) 0  0 0 1))

(defun txf-translate (x y)
  "Create a transformation to translate to X Y"
  (list 1 0 x 0 1 y 0 0 1))

(provide 'transform)
