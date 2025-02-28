;;; settings.el --- Custom settings and other variables for Graph  -*- lexical-binding:t -*-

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

(setq-local edge-count 0)
(setq-local vertex-count 0)

(defgroup graph nil
  "Create and edit discrete element graph diagrams."
  :group 'applications)

(defgroup vertex nil
  "Vertex related settings."
  :group 'graph)

(defgroup edge nil
  "Edge related settings."
  :group 'graph)

(defgroup grid nil
  "Grid related settings."
  :group 'graph)

(define-widget 'posint 'number
  "A positive integer."
  :tag "Positive Integer"
  :value 1
  :type-error "This field should contain a positive integer"
  :match-alternatives '((lambda (x) (and (not (zerop x)) (natnump x)))))

(define-widget 'posnum 'number
  "A positive number."
  :tag "Positive Number"
  :value 1
  :type-error "This field should contain a positive number"
  :match-alternatives '((lambda (x) (and (numberp x) (> x 0)))))

(defcustom graph-debug nil
  "Enable this option to assist debugging Graph mode."
  :group 'graph
  :type `(boolean))

(defcustom graph-grid-spacing 50
  "The distance in pixels between positions on the grid."
  :group 'grid
  :type `(posint))

(defcustom graph-grid-visible t
  "Draw a background grid to assist positioning objects."
  :group 'grid
  :type `(boolean))

(defcustom graph-snap-to-grid t
  "When placing objects automatically gravitate to a grid boundary."
  :group 'grid
  :type `(boolean))

(defcustom graph-directed nil
  "True if graphs are directed."
  :group 'graph
  :type `(boolean))

(defcustom graph-default-vertex-color "red"
  "The colour in which vertices will be rendered by default."
  :group 'vertex
  :type `(color))

(defcustom graph-auto-edge-name t
  "True if the name of a new edge should be automatically chosen."
  :group 'edge
  :type `(boolean))

(defcustom graph-default-edge-color "green"
  "The colour in which edges will be rendered by default."
  :group 'edge
  :type `(color))

(defcustom graph-default-vertex-shape 'ellipse
  "The default shape for vertices."
  :group 'vertex
  :type `(choice (const ellipse)
         (const rectangle)))

(defcustom graph-default-vertex-stroke-width 1
  "The default stroke width for vertices."
  :group 'vertex
  :type `(posint))

(defcustom graph-default-vertex-size 50
  "The default size of vertices."
  :group 'vertex
  :type `(posint))

(defcustom graph-default-vertex-aspect 1.0
  "The default aspect ratio of vertices."
  :group 'vertex
  :type `(posnum))

(defcustom graph-default-vertex-font-size 30
  "The default font size for vertex labels in pixels."
  :group 'vertex
  :type `(posint))

(defcustom graph-default-vertex-font-family 'sans-serif
  "The default font family for vertex labels."
  :group 'vertex
  :type `(choice (const serif)
         (const sans-serif)
         (const monospace)
         (const cursive)
         (const fantasy)))

(defcustom graph-default-vertex-font-style 'normal
  "The default font style for vertex labels."
  :group 'vertex
  :type `(choice (const normal)
         (const italic)
         (const oblique)))


(defcustom graph-default-edge-font-size 25
  "The default font size for edge labels in pixels."
  :group 'edge
  :type `(posint))

(defcustom graph-default-edge-font-family 'sans-serif
  "The default font family for edge labels."
  :group 'edge
  :type `(choice (const serif)
         (const sans-serif)
         (const monospace)
         (const cursive)
         (const fantasy)))

(defcustom graph-default-edge-font-style 'normal
  "The default font style for edge labels."
  :group 'edge
  :type `(choice (const normal)
         (const italic)
         (const oblique)))



(defun default-edge-color (defaults)
  "Return the default edge color for this graph, or the global default if none
has been set"
  (or
   (plist-get defaults :edge-color)
   graph-default-edge-color))

(defun default-vertex-color (defaults)
  "Return the default vertex color for this graph, or the global default if none
 has been set"
  (or
   (plist-get defaults :vertex-color)
   graph-default-vertex-color))

(defun default-vertex-width (defaults)
  "Return the default vertex width for this graph, or the global default if none
 has been set"
  (or
   (plist-get defaults :vertex-width)
   graph-default-vertex-stroke-width))


(provide 'graph-settings)
