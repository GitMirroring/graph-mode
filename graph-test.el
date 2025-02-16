;;; graph-test.el --- tests for Graph  -*- lexical-binding:t -*-
;; Copyright (C) 2025 John Darrington

;; Author: John Darrington <john@cellform.com>
;; Maintainer: John Darrington <john@cellform.com>
;; Package-Requires: ((emacs "28.2"))
;; Keywords:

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

(require 'ert)

(ert-deftest gt-graph-make-id ()
  "Test the graph-make-id function"
  (should (string= (graph--make-id "fred")  "fred"))
  (should (string= (graph--make-id "fr!ed") "fr_0021ed"))
  (should (string= (graph--make-id "fr_ed")  "fr__ed"))
  (ert-pass))

;; For reference, graph--xml-name-p passes if the string matches:
;; [[:word:]:_][[:word:]:_.0-9·̀-ͯ‿⁀-]*


(ert-deftest gt-xml-name-p ()
  "Test the xml-name-p predicate"
  (should (graph--xml-name-p "this"))
  (should-not (graph--xml-name-p "th^is"))
  (should-not (graph--xml-name-p "th!is"))
  (should (graph--xml-name-p "th_is"))
  (should-not (graph--xml-name-p "th'is"))
  (should-not (graph--xml-name-p "-th_is"))
  (should (graph--xml-name-p "x-th_s"))
  (ert-pass))

(defun random-string ()
  "Generate a random string 30 chars long"
  (let ((s ""))
    (dotimes (_ 30)
      (setq s (concat s (char-to-string (mod (random) #xffff)))))
    s))

(ert-deftest gt-graph-make-id1 ()
  "Test the graph-make-id function over many randomly generated strings"
  (random "")
  (dotimes (_ 10000)
    (let ((in (random-string)))
      (should (graph--xml-name-p (graph--make-id in)))))
  (ert-pass))

(ert-deftest gt-graphp ()
  "Test the graphp predicate"
  (should-not (graphp nil))
  (should-not (graphp (cons nil nil)))
  (should-not (graphp (cons (make-hash-table) nil)))
  (should-not (graphp (cons nil (make-hash-table))))
  (should (graphp (cons (make-hash-table) (make-hash-table))))
  (ert-pass))

(ert-deftest gt-graph-create ()
  "Test the graph-create function"
  (let ((g (graph-create)))
    ;; A freshly created graph should be correct and empty
    (should (graphp g))
    (should (zerop (hash-table-count (car g))))
    (should (zerop (hash-table-count (cdr g)))))
  (ert-pass))

(ert-deftest gt-graph-consistent-p ()
  "Test the graph-consistent-p predicate"
  (should-not (graph-consistent-p nil))


  (let ((g (graph-create)))
    (should (graph-consistent-p g))

    (puthash 'junk 12 (car g))
    (should-not (graph-consistent-p g))
    (remhash 'junk (car g))

    (puthash 'v0 `(:edges (loop0 loop0)) (car g))
    (should-not (graph-consistent-p g))

    (puthash 'loop0 `(:vertices (v0)) (cdr g))
    (should-not (graph-consistent-p g))

    (puthash 'loop0 `(:vertices (v0 . v0)) (cdr g))
    (should (graph-consistent-p g))
    (puthash 'loop1 `(:vertices (v0 . v0)) (cdr g))
    (should-not (graph-consistent-p g))

    (puthash 'v0 `(:edges (loop0 loop0 loop1)) (car g))
    (should-not (graph-consistent-p g))

    (puthash 'v0 `(:edges (loop0 loop0 loop1 loop1)) (car g))
    (should (graph-consistent-p g))
    (puthash 'v1 `(:edges ()) (car g))
    (should (graph-consistent-p g))
    (puthash 'e0 `(:vertices (v0 . v1)) (cdr g))
    (should-not (graph-consistent-p g))

    (puthash 'v1 `(:edges (e0)) (car g))
    (should-not (graph-consistent-p g))
    (puthash 'v0 `(:edges (loop0 loop0 loop1 loop1 e0)) (car g))
    (should (graph-consistent-p g)))
  (ert-pass))
