;;; xcss.el --- CSS related functions  -*- lexical-binding:t -*-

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

;; This list comes from https://www.w3.org/TR/css-color-3/
(defconst css-recognised-colors
  '("aliceblue" "antiquewhite" "aqua" "aquamarine" "azure" "beige"
    "bisque" "black" "blanchedalmond" "blue" "blueviolet" "brown"
    "burlywood" "cadetblue" "chartreuse" "chocolate" "coral"
    "cornflowerblue" "cornsilk" "crimson" "cyan" "darkblue" "darkcyan"
    "darkgoldenrod" "darkgray" "darkgreen" "darkgrey" "darkkhaki"
    "darkmagenta" "darkolivegreen" "darkorange" "darkorchid" "darkred"
    "darksalmon" "darkseagreen" "darkslateblue" "darkslategray"
    "darkslategrey" "darkturquoise" "darkviolet" "deeppink"
    "deepskyblue" "dimgray" "dimgrey" "dodgerblue" "firebrick"
    "floralwhite" "forestgreen" "fuchsia" "gainsboro" "ghostwhite"
    "gold" "goldenrod" "gray" "green" "greenyellow" "grey" "honeydew"
    "hotpink" "indianred" "indigo" "ivory" "khaki" "lavender"
    "lavenderblush" "lawngreen" "lemonchiffon" "lightblue" "lightcoral"
    "lightcyan" "lightgoldenrodyellow" "lightgray" "lightgreen"
    "lightgrey" "lightpink" "lightsalmon" "lightseagreen" "lightskyblue"
    "lightslategray" "lightslategrey" "lightsteelblue" "lightyellow"
    "lime" "limegreen" "linen" "magenta" "maroon" "mediumaquamarine"
    "mediumblue" "mediumorchid" "mediumpurple" "mediumseagreen"
    "mediumslateblue" "mediumspringgreen" "mediumturquoise"
    "mediumvioletred" "midnightblue" "mintcream" "mistyrose" "moccasin"
    "navajowhite" "navy" "oldlace" "olive" "olivedrab" "orange"
    "orangered" "orchid" "palegoldenrod" "palegreen" "paleturquoise"
    "palevioletred" "papayawhip" "peachpuff" "peru" "pink" "plum"
    "powderblue" "purple" "red" "rosybrown" "royalblue" "saddlebrown"
    "salmon" "sandybrown" "seagreen" "seashell" "sienna" "silver"
    "skyblue" "slateblue" "slategray" "slategrey" "snow" "springgreen"
    "steelblue" "tan" "teal" "thistle" "tomato" "turquoise" "violet"
    "wheat" "white" "whitesmoke" "yellow" "yellowgreen"))

(defun color-numeric (name)
  "Convert a colour name to a numeric value that SVG will understand"
  (let ((col (color-values name)))
    (when col
      (format "#%02x%02x%02x"
              (/ (nth 0 col) #x100)
              (/ (nth 1 col) #x100)
              (/ (nth 2 col) #x100)))))

(defun munge-colour (name)
  "Munge the case and spacing of NAME to make it more acceptable to CSS"
  ;; Remove all spaces and convert to CamelCase
  (string-replace
   " " ""
   (seq-reduce
    (lambda (res char)
      (let ((nchar (if (or (zerop (length res))
                           (equal " " (substring res -1 nil)))
                       (upcase char)
                     char)))
        (format "%s%s" res (string nchar))))
    name "")))


(defun css-colour (col)
  "Convert COL (which emacs understands) to something CSS/SVG understands"
  (let ((mc (munge-colour col)))
    (if
    ;; Use a case insensitive compare to see if COL
    ;; is in the list of known CSS colours
    (seq-some (lambda (x)
                    (string-equal (downcase x)
                  (downcase mc)))
          css-recognised-colors)
    mc
      ;; If it isn't then we must use the numeric representation
      (color-numeric col))))



(defun do-css-val (x)
  "Return a string representing the value X in a form that CSS likes"
  (cond
   ((and (symbolp x)
         (eql ?: (string-to-char (symbol-name x))))
    (error "CSS value may not be a colon symbol: %S" x))
   ((symbolp x)
    (format "%s" (symbol-name x)))
   ((and (stringp x)
         (seq-some (lambda (c) (eq c ?\s)) x))
    ;; If it's a string containing spaces, it must be quoted
    (format "\"%s\"" x))
   ((listp x)
    ;; If it's a list, then do each element separately
    (seq-reduce (lambda (acc e)
                  (when (and e
                             (sequencep e)
                             (not (stringp e)))
                    (error "CSS sequences may not be nested: %S" e))
                  (concat
                   acc
                   (cond ((zerop (length acc)) "")
                         (" "))
                   (do-css-val e)))
                x ""))
   ((vectorp x)
    ;; If it's a vector, then do each element separately delimiting with a comma
    (seq-reduce (lambda (acc e)
                  (when (and e (sequencep e)
                             (not (stringp e)))
                    (error "CSS sequences may not be nested: %S" e))
                  (concat
                   acc
                   (cond ((zerop (length acc)) "")
                         (", "))
                   (do-css-val e)))
                x ""))
   ((format "%s" x))))

(defun css-property (key value)
  "Return a string of the form PROPERTY : VALUE ;"
  (unless (eq ?:
              (string-to-char (symbol-name key)))
    (error "Property symbols must be of :this form"))

  (let ((prop
         (symbol-name key)))
    (format "%s: %s;"
            (if (eq ?: (string-to-char prop))
                (substring prop 1)
              prop)
            (do-css-val value))))

(defun css-properties-x (pl acc delim indent)
  ""
  (if pl
      (css-properties-x (cddr pl)
                        (concat acc
                                (if (zerop (length acc))
                                    ""
                                  delim)
                (make-string indent ?\s)
                                (css-property (car pl) (cadr pl)))
                        delim
            indent)
    acc))

(defun css-properties (pl)
  "Format PL for CSS (typically within a selector)"
  (css-properties-x pl "" "\n" 4))

(defun css-properties-inline (pl)
  "Format PL for inline CSS"
  (let ((r (css-properties-x pl "" " " 0)))
    (if (zerop (length r)) nil r)))

(provide 'xcss)
