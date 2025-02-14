;;; xcss-test.el --- Tests for CSS related functions  -*- lexical-binding:t -*-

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

(ert-deftest css-do-css-val ()
  "Test the do-css-val function"
  ;; Strings
  (should (string= "hello" (do-css-val "hello")))
  (should (string=  "\"he llo\"" (do-css-val "he llo")))
  (should (string=  "" (do-css-val "")))

  ;; Numbers and symbols
  (should (string=  "34.3" (do-css-val 34.3)))
  (should (string=  "fred" (do-css-val 'fred)))

  ;; These kind of symbols are not allowed
  (should-error (do-css-val :fred))
  (ert-pass))

(ert-deftest css-do-css-val-sequence ()
  "Test the do-css-val function including lists and vectors"
  (should (string= "one two 3" (do-css-val `(one "two" 3))))
  (should (string= "one, two, 3" (do-css-val [one "two" 3])))

  (should (string= "Arial, Helvetica, sans-serif"
                   (do-css-val  ["Arial" "Helvetica" sans-serif])))

  (should-error (do-css-val `(one two [three four (1 2)] five six)))
  (should-error (do-css-val `[one two (1 2 3) three]))
  (should-error (do-css-val `[one two [1 2 3] three]))
  (should-error (do-css-val `[one two (1 2 3) three]))
  (ert-pass))

(ert-deftest css-css-property ()
  ""
  (should (string= "this: that;" (css-property :this "that")))
  (should-error (css-property 'this "that"))

  (should (string= "margin: 0, auto;" (css-property :margin [0 auto])))
  (should (string= "margin: 0 auto;" (css-property :margin `(0 auto))))

  (should (string= "font-family: \"Times New Roman\", Times, serif;"
                   (css-property :font-family
                                 ["Times New Roman" "Times" "serif"])))

  (should (string= "font-family: Arial, Helvetica, sans-serif;"
                   (css-property :font-family
                                 ["Arial" "Helvetica" sans-serif])))
  (ert-pass))

(ert-deftest css-css-properties ()
  ""
  (should (string= "font-family: Arial, Helvetica, sans-serif;"
                   (css-properties-inline (list :font-family
                                         ["Arial" "Helvetica" sans-serif]))))

  (should (string= "font-size: 35; font-family: sans-serif;"
                   (css-properties-inline (list
                                    :font-size 35
                                    :font-family 'sans-serif))))
  (ert-pass))
