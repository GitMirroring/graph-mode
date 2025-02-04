;;; bezier.el --- Routines pertaining to bezier curves  -*- lexical-binding:t -*-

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
(eval-when-compile (require 'subr-x))

(defun naive-factorial (x)
  "Naively calculate the factorial of X"
  (if (zerop x)
      1
    (* x (naive-factorial (1- x)))))

(defun partial-factorial (x stop)
  (unless (>= x stop)
    (error "Partial factorial: %S must be less than %S" stop x))
  (named-let prod ((i x)
                   (acc 1))
    (if (= i stop)
        acc
      (prod (1- i) (* acc i)))))

(defun factorial (x)
  "Return the factorial of X"
  (partial-factorial x 0))

;; n! / (k! / (n-k) !)
(defun naive-binomial (n k)
  "Return the binomial coefficient (N,K), or in other words:

N! / (K! (N-K)!)"
  (/
   (partial-factorial n k)
   (factorial (- n k))))

(defun binomial (n k)
  "Choose K from N items."
   (named-let prod ((i k) (numerator 1) (denominator 1))
     (if (zerop i)
         (/ numerator denominator)
       (prod
        (1- i)
        (* numerator (+ n 1 (- i)))
        (* denominator i)))))

;; B(t) = \sum_{i=0}^{n} (n,i) (1-t)^{n-i} t^i P_i
;; Where n is the number of control points and P_i is the ith control point

(defun bezier-to-cartesian (T bz)
  "Return a cons which is the cartesian coordinates of the Bezier curve defined
by BZ at the parametric position T."
  (let ((i 0)
        (sumx 0.0)
        (sumy 0.0)
        (n (1- (length bz))))
    (dolist (p bz)
      (let ((coeff (* (binomial n i) (expt (- 1 T) (- n i)) (expt T i))))
        (setq sumx (+ sumx (* (car p) coeff)))
        (setq sumy (+ sumy (* (cdr p) coeff)))
        (setq i (1+ i))))
    (cons sumx sumy)))

(defun l-to-lcons-x (l acc)
  ""
  (if l
      (l-to-lcons-x (cddr l)
          (cons (cons (car l) (cadr l)) acc))
    acc))

(defun l-to-lcons (l)
  "Convert a list L having 2X elements into a list of X cons"
  (reverse (l-to-lcons-x l nil)))

(provide 'bezier)



(require 'ert)

(ert-deftest bt-naive-factorial ()
  (should (eql 1 (naive-factorial 0)))
  (should (eql 1 (naive-factorial 1)))
  (should (eql 120 (naive-factorial 5)))
  (ert-pass))

(ert-deftest bt-factorial ()
  (should (eql 1 (factorial 0)))
  (should (eql 1 (factorial 1)))
  (should (eql 120 (factorial 5)))

  (dolist (x `(190 60 29 98 3 309 123 49))
    (should (eql (naive-factorial x)
                 (factorial x))))
  (ert-pass))

(ert-deftest bt-partial-factorial ()
  (should (eql 1 (partial-factorial 1 0)))
  (should (eql 20 (partial-factorial 5 3)))

  (dolist (x `((90 .  42) (34 . 18) (6 . 3)))
    (should (eql (partial-factorial (car x) (cdr x))
                 (/ (naive-factorial (car x))
                    (naive-factorial (cdr x))))))
  (ert-pass))

(ert-deftest bt-binomial ()
  (should (eql 3 (binomial 3 2)))
  (should (eql 1 (binomial 5 5)))

  (dolist (x `((3 . 2) (5 .  2) (5 . 3) (16 . 5) (123 . 34) (456 . 342)))
    (eql (binomial (car x) (cdr x))
         (naive-binomial (car x) (cdr x))))
  (ert-pass))
