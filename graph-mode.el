;;; graph-mode.el --- Rendering algorithms for Graph  -*- lexical-binding:t -*-
;; Copyright (C) 2025 John Darrington

(defconst the-version "0.0.1"
  "The version of this package")

;; Author: John Darrington <john@cellform.com>
;; Version: 0.0.1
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

;;; Commentary:

;;; Code:

(require 'xmltok)
(require 'svg)
(require 'dom)
(require 'image-mode)
(require 'graph-element-form)
(require 'graph-settings)
(require 'bezier)
(require 'xcss)
(require 'color)

(make-local-variable 'the-graph)
(make-local-variable 'the-defaults)

;; This is a plist of the containing (:x :y :width :height)
(make-local-variable 'the-selection)

(defun graph-toggle-display ()
  "Toggle between graph mode and xml mode"
  (interactive)
  (if (eq major-mode 'graph-mode)
      (progn
        (major-mode-suspend)
        (xml-mode)
        (local-set-key (kbd "C-c C-c") 'graph-toggle-display))
    (major-mode-restore)))

(defun graph--stringify (s)
  "Create a string out of S if it isn't already a string"
  (if (stringp s)
      s
    (format "%S" s)))

(defun graph--stringify-svg (elt)
  (cond
   ((graph--true-consp elt) (cons (car elt) (graph--stringify (cdr elt))))
   ((and elt (listp elt))
    (mapcar 'graph--stringify-svg elt))
   (elt)))

(defun graph--true-consp (c)
  "Return t if C is a cons but (cdr C) is not"
  (and (consp c) (cdr c) (not (consp (cdr c)))))

(defun graph--svg-create-group (svg xy &optional id &rest args)
  "Create a group.  If XY must be a cons specifying the relative position
 of the elements in the group, or nil"
  (let* ((attr0 (svg--arguments svg args))
         (attr1 (if xy (cons
                        (cons 'transform (format "translate(%S,%S)"
                                                 (car xy) (cdr xy)))
                        attr0)
                  attr0))
         (attr2 (if id (cons (cons 'id id)  attr1) attr1)))
    (dom-node 'g attr2)))

(defun graph-ellipse (svg x-radius y-radius &rest args)
  "Create an ellipse of X-RADIUS/Y-RADIUS on SVG.
The centre of the ellipse is 0/0"
  (svg--append
   svg
   (dom-node 'ellipse
         `((rx . ,x-radius)
           (ry . ,y-radius)
           ,@(svg--arguments svg args)))))

(defun graph--render-vertex (svg key props)
  "Render a vertex with its label and other information"
  (svg--append
   svg
   (let* ((xy (graph--vertex-property-fetch props :coords))
          (height (graph--vertex-property-fetch props :size))
          (aspect (graph--vertex-property-fetch props :aspect))
          (shape (graph--vertex-property-fetch props :shape))
          (colour (graph--vertex-property-fetch props :color))
          (label (or (plist-get props :label)
                     (symbol-name key)))
          (group (graph--svg-create-group svg xy
                                          (format "vertex-%s"
                                                  (symbol-name key))
                                          :class "graph-vertex"))
          (width (round (* aspect height)))
          (stroke-width (graph--vertex-property-fetch props :stroke-width))
          (args (if colour (list :stroke colour
                                 :style
                                 (concat
                                 "stroke-width: "
                                 (format "%d" stroke-width)
                                 "px;"))
                  nil))
          (style (graph--extract-style props))
          (font (if style
                    (list :style style)
                  nil)))
     (cond ((eq shape 'rectangle)
            (apply 'svg-rectangle
                   (append
                    (list group (- width) (- height)
                          (* 2 width) (* 2 height))
                    args)))
           ((apply 'graph-ellipse
                   (append
                    (list group width height)
                    args))))
     (apply 'svg-text (append (list group label) font))
     group)))

(defun graph--render-edge
    (svg grph key label edge handle colour cadence terminals style)
  "Render an edge between two nodes"
  (let* ((v0 (car edge))
         (v1 (cdr edge)))

    (let ((ve0 (gethash v0 (graph--vtable grph)))
          (ve1 (gethash v1 (graph--vtable grph))))

      (when (and ve0 ve1)
        (svg--append
         svg
         (let ((group (graph--svg-create-group
                       svg
                       (graph--fetch-vertex-position grph v0)
                       (format "edge-%s"
                               (symbol-name key))
                       :class "graph-edge")))
           (if (eq v0 v1)
               (graph--render-loop group label)
             (graph--render-connection group grph label v0 v1 handle colour cadence
                terminals style))
           group))))))

(defun graph--fetch-vertex-position (grph v)
  "Return a cons (X . Y) which contains the coordinates of vertex V"
  (plist-get (gethash v (graph--vtable grph)) :coords))

(defun graph--render-loop (svg label)
  "Render a loop (and edge with only one vertex) with LABEL and ANGLE angle"
  (let ((size 80))
    (svg-path svg
              `((moveto ((0 . 0)) :relative nil)
                (curveto (,(list 0     (* 4 size)
                                 (* 4 size)     0
                                 0          0))))
              :relative t)

    (svg-text svg label
              :x (* 1.3 size)
              :y (* 1.3 size))
    svg))

(defun graph--ellipse-perimeter (radius0 radius1 theta)
  "Return a cons containing the coordinates of the point where an ellipse
of radii RADIUS0, RADIUS1 intersects with a line though its centre at an
angle THETA."
  (let* ((r (/ (* radius1 radius0)
               (sqrt (+ (graph--sqr (* radius0 (sin theta)))
                        (graph--sqr (* radius1 (cos theta)))))))
         (x (* r (cos theta)))
         (y (* r (sin theta))))
    (cons x y)))

(defun graph--rectangle-perimeter (h-extent v-extent theta)
  "Return a cons containing the coordinates of the point where rectangle
of (* 2 H-EXTENT), (*2 V-EXTENT) intersects with a line though its centre at
an angle THETA."
  (let ((corner-angle (atan v-extent h-extent))
        (tan-theta (tan theta)))
    (cond
     ((and
       (<= theta corner-angle)
       (> theta (- corner-angle)))
      (cons
       h-extent
       (* h-extent tan-theta)))
     ((and
       (<= theta (- corner-angle))
       (> theta (- corner-angle float-pi)))
      (cons
       (/ v-extent (- tan-theta))
       (- v-extent)))
     ((or (<= theta (- corner-angle float-pi))
      (> theta (- float-pi  corner-angle)))
      (cons
       (- h-extent)
       (* h-extent (- tan-theta))))
     ((and
       (> theta (- corner-angle))
       (<= theta (- float-pi corner-angle)))
      (cons
       (/ v-extent tan-theta)
       v-extent))
     (t (error "No quadrant found")))))

(defun graph--edge-curve (grph vx0 vx1 handle)
  "Return a cons (INTERTECTION . CURVE) which is the curve of the edge defined
by VX0, VX1 and HANDLE"
  (let* ((pos0 (graph--fetch-vertex-position grph vx0))
         (pos1 (graph--fetch-vertex-position grph vx1))
         (angle (atan (- (cdr pos1) (cdr pos0))
                      (- (car pos1) (car pos0))))
         (magnitude (graph--cartesian-distance pos1 pos0))
         (dest (cons
                (- (car pos1) (car pos0))
                (- (cdr pos1) (cdr pos0))))
         (hp (or handle (cons 0.5 0.0)))
         (hangle (atan (cdr hp) (car hp)))
         (handlepos (cons (*
                           (cos (+ angle hangle))
                           (car hp)
                           (/ magnitude (cos hangle)))
                          (*
                           (sin (+ angle hangle))
                           (car hp)
                           (/ magnitude (cos hangle)))))
         (alpha0 (atan (cdr handlepos) (car handlepos)))
         (alpha1 (atan
                  (- (cdr pos1) (cdr pos0) (cdr handlepos))
                  (- (car pos1) (car pos0) (car handlepos))))

         (dim0y (or (plist-get (gethash vx0 (graph--vtable grph)) :size) graph-default-vertex-size))
         (dim0x (* dim0y (or (plist-get (gethash vx0 (graph--vtable grph)) :aspect)
                             graph-default-vertex-aspect)))
         (shape0 (or (plist-get (gethash vx0 (graph--vtable grph)) :shape) 'ellipse))

         (dim1y (or (plist-get (gethash vx1 (graph--vtable grph)) :size) graph-default-vertex-size))
         (dim1x (* dim1y (or (plist-get (gethash vx1 (graph--vtable grph)) :aspect)
                             graph-default-vertex-aspect)))
         (shape1 (or (plist-get (gethash vx1 (graph--vtable grph)) :shape) 'ellipse))
         (intersection0 (funcall (if (eq shape0 'rectangle)
                                     'graph--rectangle-perimeter
                                   'graph--ellipse-perimeter)
                                 dim0x dim0y alpha0))

         (intersection1 (funcall (if (eq shape1 'rectangle)
                                     'graph--rectangle-perimeter
                                   'graph--ellipse-perimeter)
                                 dim1x dim1y alpha1))

         (curve (list
                 (car  handlepos)
                 (cdr  handlepos)
                 (- (car dest) (car intersection1))
                 (- (cdr dest) (cdr intersection1)))))

    (cons intersection0 curve)))

(defun graph-edge-subdivide (name)
  "Delete the edge called NAME"
  (interactive (list
                (or (car
                     (graph--find-selected-edges the-graph the-selection))
                    (intern (graph--completing-read-edges
                             "Enter name of edge to subdivide: "
                             (selected-window))))))

  (unless (derived-mode-p 'graph-mode)
    (error "The buffer is not in Graph mode"))

  (graph--edge-subdivide the-graph name
                         (intern
                          (graph--make-unique-id "nv" the-graph))
                         (intern
                          (graph--make-unique-id "ne" the-graph)))

  (graph--draw-scene (selected-window)))

(defun graph--edge-subdivide (grph id new-vertex new-edge)
  "Add a new vertex which subdivides EDGE using NEW-VERTEX and NEW-EDGE"
  (let* ((edge (gethash id (graph--etable grph)))
         (vertices (plist-get edge :vertices))
         (end0 (plist-get (gethash (car vertices) (graph--vtable grph)) :coords))
         (handle (plist-get edge :handle))
         (hp (or handle (cons 0.5 0.0)))
         (edge-locus (graph--edge-curve grph
                                        (car vertices)
                                        (cdr vertices)
                                        handle))
         (intersection0 (car edge-locus))
         (curve (cdr edge-locus))
         (xy (bezier-to-cartesian (car hp)
                                  (l-to-lcons (append (list (car intersection0)
                                                            (cdr intersection0))
                                                      curve)))))
    (graph--vertex-add grph new-vertex
                       (cons
                        (+ (car end0)
                           (car xy))
                        (+ (cdr end0)
                           (cdr xy))))

    (graph--edge-move-end grph id
                          (car vertices) new-vertex)

    (graph--edge-add grph
                     new-vertex (car vertices) new-edge)))

(defun graph--render-connection (svg grph label vx0 vx1 handle colour cadence
                                     terminals style)
  "Render a true edge (one with distinct vertices) between VX0 and VX1.

HANDLE is a cons (in cartesian coordinates) showing the relative position
 of the handle.  The string LABEL is displayed on the edge."
  (let* ((hp (or handle (cons 0.5 0.0)))
         (edge-locus (graph--edge-curve grph vx0 vx1 handle))
         (intersection0 (car edge-locus))
         (curve (cdr edge-locus))
         (xy (bezier-to-cartesian (car hp)
                                  (l-to-lcons (append (list (car intersection0)
                                                            (cdr intersection0))
                                                      curve)))))
      ;; Render the edge's location
      (apply 'svg-path
             (append
              (list svg
                    `((moveto (,intersection0) :relative nil)
                      (quadratic-bezier-curveto (,curve))))
              (if colour (list :stroke colour) nil)
              (if (plist-get the-defaults :directed)
                  (list :marker-end "url(#arrow)")
                (append
                 (if (car terminals)
                     (list :marker-start (format "url(#%s)" (symbol-name (car terminals)))) nil)
                 (if (cdr terminals)
                     (list :marker-end (format "url(#%s)" (symbol-name (cdr terminals)))) nil)))
              (if cadence (list :stroke-dasharray
                                (substring (seq-reduce (lambda (acc e) (format "%s %s" acc e)) cadence "") 1))
                nil)))

        ;; Render the label of the edge
        (apply 'svg-text
               (append
                (list
                 svg label :x (car xy) :y (cdr xy))
                (if style (list :style style) nil)))
      svg))

(defun graph--serialize-hashtable (table &optional pretty)
  "Return a string representation of TABLE."
  (if pretty
      (with-output-to-string
        (pp (graph--table-to-list table)))
    (format "%S" (graph--table-to-list table))))

(defun graph--table-to-list (table)
  "Return a list where each member is a cons of all TABLE's keys and values"
  (let ((ll nil))
    (maphash (lambda (key value)
               (setq ll (cons (cons key value) ll)))
             table)
    ll))

(defun graph-centroid (grph)
  "Return the centroid of all the vertices in GRPH"
  (let ((x 0)
        (y 0))
    (maphash
     (lambda (_ value)
       (setq x (+ x (car (plist-get value :coords))))
       (setq y (+ y (cdr (plist-get value :coords)))))
     (graph--vtable grph))
    (cons
     (setq x (/ x (hash-table-count (graph--vtable grph))))
     (setq y (/ y (hash-table-count (graph--vtable grph)))))))

(defun graph-redraw ()
  "Redraw the scene in the active window"
  (interactive)
  (unless (derived-mode-p 'graph-mode)
    (error "The buffer is not in Graph mode"))
  (graph--draw-scene (selected-window)))

(defconst xml-comment-start "<!--")
(defconst xml-comment-end "-->")

(defconst magic-string "embedded-graph: "
  "The magic string which identifies the comment containing the graph data")

(defun graph--extract-style (pl)
  "Return the font- parameters in P as a CSS style string"
  (css-properties-inline
   (iterate-plist
    pl
    (lambda (k v)
      (if (and (> (length (symbol-name k)) 5)
           (string=
        (substring (symbol-name k) 0 6)
        ":font-"))
      (cons k v)
    nil)))))

(defun graph--vertex-property-fetch (vp-list prop-key)
  "Return the property indexed by PROP-KEY in the plist VP-LIST, or the
default for that property if nil"
  (let ((p (plist-get vp-list prop-key)))
     (or p (symbol-value
                   (intern (concat "graph-default-vertex-"
                                   (substring (symbol-name prop-key) 1)))))))

(defun graph--grid-color (frame)
  "Return the colour of the grid lines"
  (let ((cc
         (color-complement
          (frame-parameter frame
                           'background-color))))

    (color-rgb-to-hex (nth 0 cc)
                      (nth 1 cc)
                      (nth 2 cc) 2)))

(defun graph--draw-scene (window)
  "Redraw the scene in WINDOW."
  (when (and (windowp window)
             (buffer-local-boundp 'the-graph (window-buffer window))
             the-graph)
    (let ((grph (buffer-local-value 'the-graph (window-buffer window))))
      ;; (when graph-debug
      ;;   (unless (graph-consistent-p grph)
      ;;     (message "Graph is inconsistent.  Entering debug.")
      ;;     (debug)))
      (with-current-buffer (window-buffer window)
        (let ((inhibit-read-only t)
              (saved-point (point)))
          (erase-buffer)
          (insert "<?xml version=\"1.0\" encoding=\"utf-8\"?>")
          (insert (concat xml-comment-start " -*-graph-*- " xml-comment-end "\n"))
          (let* ((scale (if (and image-transform-resize
                                 (not (eq image-transform-resize t)))
                            image-transform-resize 1.0))
                 (width (/ (window-body-width window t) scale))
                 (height (/ (window-body-height window t) scale))
                 (svg (svg-create width height
                                  :fill "green" :stroke "green")))

            (when graph-debug
              (svg--append
               svg
               (let ((group (graph--svg-create-group svg `(10 . 30)
                                              "graph-debug-info"
                                              :font-size "xx-small"
                                              :class "graph-debug")))
                 (svg-text group  (graph--serialize-hashtable (graph--vtable grph)) :x "0" :y "0")
                 (svg-text group  (graph--serialize-hashtable (graph--etable grph)) :x "0" :y "30")
                 group)))

            ;; Set some defs.
            (svg--append
             svg
             (dom-node
              'defs  nil
              (dom-node 'pattern
                        `((id . "VerticalGrid")
                          (width . ,(format "%dpx" graph-grid-spacing))
                          (height . 1)
                          (patternUnits . "userSpaceOnUse"))
                        (dom-node
                         'line
                         `((y1 . "0%")
                           (y2 . "100%")
                           (stroke . ,(graph--grid-color (window-frame window)))
                           (opacity . "0.3"))))

              (dom-node 'pattern
                        `((id . "HorizontalGrid")
                          (height . ,(format "%dpx" graph-grid-spacing))
                          (width . 1)
                          (patternUnits . "userSpaceOnUse"))
                        (dom-node
                         'line
                         `((x1 . "0%")
                           (x2 . "100%")
                           (stroke . ,(graph--grid-color (window-frame window)))
                           (opacity . "0.3"))))

              (dom-node 'marker
                        `((id . "zero-or-one")
                          (viewBox . "-40 -15 40 30")
                          (refX . "0")
                          (refY . "0")
                          (markerWidth . "40")
                          (markerHeight . "30")
                          (stroke . "context-stroke")
                          (orient . "auto-start-reverse"))
                        (dom-node 'circle
                                  `((r . "10")
                                    (cx . "-30")
                                    (fill . "none")))
                        (dom-node 'line
                                  `((x1 .  "-11")
                                    (y1 .  "-12")
                                    (x2 .  "-11")
                                    (y2 .  "12")
                                    (stroke-width . "2"))))

              (dom-node 'marker
                        `((id . "exactly-one")
                          (viewBox . "-40 -15 40 30")
                          (refX . "0")
                          (refY . "0")
                          (markerWidth . "40")
                          (markerHeight . "30")
                          (stroke . "context-stroke")
                          (orient . "auto-start-reverse"))
                        (dom-node 'line
                                  `((x1 .  "-17")
                                    (y1 .  "-12")
                                    (x2 .  "-17")
                                    (y2 .  "12")
                                    (stroke-width . "2")))
                        (dom-node 'line
                                  `((x1 .  "-11")
                                    (y1 .  "-12")
                                    (x2 .  "-11")
                                    (y2 .  "12")
                                    (stroke-width . "2"))))

              (dom-node 'marker
                        `((id . "many")
                          (viewBox . "-20 -15 40 30")
                          (refX . "1")
                          (refY . "0")
                          (markerWidth . "40")
                          (markerHeight . "30")
                          (stroke . "context-stroke")
                          (orient . "auto-start-reverse"))
                        (dom-node 'path `((d . "M 2 10 L -20 0 L 2 -10")
                                          (fill . "none"))))

              (dom-node 'marker
                        `((id . "many-or-one")
                          (viewBox . "-26 -15 40 30")
                          (refX . "1")
                          (refY . "0")
                          (markerWidth . "40")
                          (markerHeight . "30")
                          (stroke . "context-stroke")
                          (orient . "auto-start-reverse"))
                        (dom-node 'line
                                  `((x1 .  "-26")
                                    (y1 .  "-12")
                                    (x2 .  "-26")
                                    (y2 .  "12")
                                    (stroke-width . "2")))
                        (dom-node 'path `((d . "M 2 10 L -20 0 L 2 -10")
                                          (fill . "none"))))

              (dom-node 'marker
                        `((id . "zero-or-many")
                          (viewBox . "-40 -15 40 30")
                          (refX . "1")
                          (refY . "0")
                          (markerWidth . "40")
                          (markerHeight . "30")
                          (stroke . "context-stroke")
                          (orient . "auto-start-reverse"))
                        (dom-node 'circle
                                  `((r . "10")
                                    (cx . "-30")
                                    (fill . "none")))
                        (dom-node 'path `((d . "M 2 10 L -20 0 L 2 -10")
                                          (fill . "none"))))

              (dom-node 'marker
                        `((id . "arrow")
                          (viewBox . "-20 -15 40 30")
                          (refX . "1")
                          (refY . "0")
                          (markerWidth . "40")
                          (markerHeight . "30")
                          (stroke . "context-stroke")
                          (orient . "auto-start-reverse"))
                        (dom-node 'path `((d . "M 0 0 L -20 10 L -20 -10 z"))))))

            (svg--append
             svg
             (dom-node 'g `((id . "graticle")
                            (stroke . "none")
                            (visibility . ,(if graph-grid-visible "visible" "hidden")))
                       (dom-node 'rect
                                 `((fill . "url(#VerticalGrid)")
                                   (width . "100%")
                                   (height . "100%")))
                       (dom-node 'rect
                                 `((fill . "url(#HorizontalGrid)")
                                   (width . "100%")
                                   (height . "100%")))))


            (when the-selection
              (svg--append
               svg
               (dom-node 'g `((id . "selection")
                              (stroke . "none")
                              ,(cons 'transform (format "translate(%S,%S)"
                                                        (plist-get the-selection :x)
                                                        (plist-get the-selection :y))))
                         (dom-node 'rect
                                   `((fill . "cyan")
                                     (opacity . "20%")
                                     (width .
                                            ,(format "%S"
                                                     (plist-get the-selection :width)))
                                     (height .
                                             ,(format "%S"
                                                      (plist-get the-selection :height))))))))

            ;; Set some styles.  Users can change these if they wish.
            (svg--append
             svg
             (dom-node
              'style  nil  (svg--encode-text
                            (concat
                             "\n"
                             ".graph-edge {\n"
                             (css-properties `(:fill none
                                                     :stroke ,(css-colour (default-edge-color the-defaults))))
                             "\n}\n"
                             ".graph-edge > text {\n"
                             (css-properties `(:stroke green
                                                       :stroke-width "1px"
                                                       :fill green
                                                       :font-size  ,(concat (number-to-string graph-default-edge-font-size) "px")
                                                       :font-family ,(symbol-name graph-default-edge-font-family)
                                                       :font-style ,(symbol-name graph-default-edge-font-style)
                                                       :transform ,(format "translate(0,%d)" (* 0.35 graph-default-edge-font-size))))
                             "\n}\n"
                             ".graph-vertex {\n"
                             (css-properties `(:fill none
                                                     :stroke-width ,(concat (number-to-string graph-default-vertex-stroke-width) "px")
                                                     :stroke ,(css-colour (default-vertex-color the-defaults))))
                             "\n}\n"
                             ".graph-vertex > text {\n"
                             (css-properties
                              `(:stroke "green"
                                        :stroke-width "1px"
                                        :fill "green"
                                        :text-anchor "middle"
                                        :font-size ,(concat (number-to-string graph-default-vertex-font-size) "px")
                                        :font-family ,(symbol-name graph-default-vertex-font-family)
                                        :font-style ,(symbol-name graph-default-vertex-font-style)
                                        :transform ,(format "translate(0,%d)" (* 0.35 graph-default-vertex-font-size))))
                             "\n}\n"))))

            ;; Render the vertices
            (maphash (lambda (key value)
                       (graph--render-vertex
                        svg
                        key value))
                     (graph--vtable grph))

            ;; Render the edges
            (maphash (lambda (key value)
                       (let ((label (plist-get value :label))
                             (style (graph--extract-style value)))
                         (graph--render-edge svg
                                             grph
                                             key
                                             (or label (symbol-name key))
                                             (plist-get value :vertices)
                                             (plist-get value :handle)
                                             (plist-get value :color)
                                             (plist-get value :cadence)
                                             (plist-get value :terminals)
                                             style)))
                     (graph--etable grph))

            (dom-print (graph--stringify-svg svg) t t))

          (insert (concat "\n" xml-comment-start " " magic-string))
          (insert "(")
          (insert (format "(version . \"%s\")\n" the-version))
          (insert (format "(defaults . %S)\n" the-defaults))
          (insert "(vertices . ")
          (insert (graph--serialize-hashtable (graph--vtable grph) t))
          (insert ")\n(edges . ")
          (insert (graph--serialize-hashtable (graph--etable grph) t))
          (insert "))")
          (insert (concat " " xml-comment-end "\n"))
          ;; Restore point to (approxiamately) its previous position
          ;; We cannot use save-excursion here, because the whole
          ;; buffer has been erased and rewritten.
          (goto-char saved-point))
        (image-toggle-display-image)))))

(defun graph--sqr (x)
  "Return the square of X"
  (* x x))

(defun graph--cartesian-distance (c0 c1)
  "Return the distance between two points C0 and C1"
  (sqrt (+
         (graph--sqr (- (car c0) (car c1)))
         (graph--sqr (- (cdr c0) (cdr c1))))))

(defun graph--enclosed-by-circle (centre radius coord)
  "Return t if the circle encloses coord"
  (< (graph--cartesian-distance coord centre)
     radius))

(defun graph--find-first-hit (grph posn)
  "Find the object at POSN"
  (let ((hit nil))
    (maphash
     (lambda (key value)
       (let ((centre (plist-get value :coords)))
         (when (graph--enclosed-by-circle centre graph-default-vertex-size posn)
           (setq hit key))))
     (graph--vtable grph))
    hit))

(defun graph--find-selected-vertices (grph selection)
  "Return a list containing all vertices in GRAPH enclosed by SELECTION"
  (when selection
    (let ((vv nil))
      (maphash (lambda (key value)
                 (let ((centre (plist-get value :coords)))
                   (when (and (>= (car centre) (plist-get selection :x))
                              (>= (cdr centre) (plist-get selection :y))
                              (< (car centre) (+ (plist-get selection :x)
                                                 (plist-get selection :width)))
                              (< (cdr centre) (+ (plist-get selection :y)
                                                 (plist-get selection :height))))
                     (setq vv (cons key vv)))))
               (graph--vtable grph))
      vv)))


(defun graph--find-selected-edges (grph selection)
  "Find all edges enclosed by the selection"
  (let ((vertices (graph--find-selected-vertices grph selection))
        (complete-edges nil)
        (edges nil))
    ;; Create a alist EDGES which keyed by the id of the edge and
    ;; whose value is the number of times it appears
    (mapc (lambda (v)
            (let ((ee (plist-get (gethash v (graph--vtable grph)) :edges)))
              (mapc (lambda (e)
                      (let ((x (assq e edges)))
                        (setq edges
                              (cons
                               (cons e
                                     (if x
                                         (1+ (cdr x))
                                     1))
                               edges))))
                    ee)))
          vertices)

    ;; Iterate the alist taking all those members whose count > 1
    (mapc (lambda (x)
            (when (> (cdr x) 1)
              (setq complete-edges
                    (cons (car x) complete-edges))))
          edges)
    complete-edges))

(defun graph--snap-to-grid (mouse-pos)
  "Like snap-to-grid-scalar but takes and returns a cons."
  (cons (graph--snap-to-grid-scalar (car mouse-pos))
    (graph--snap-to-grid-scalar (cdr mouse-pos))))

(defun graph--snap-to-grid-scalar (mouse-pos)
  "Do the snap-to-grid thing when appropriate.

If 'graph-snap-to-grid' is nil, then return MOUSE-POS. Otherwise
if MOUSE-POS is close to a multiple of the grid spacing, then return a
rounded number to that value.  Otherwise return MOUSE-POS"
  (if (not graph-snap-to-grid)
      mouse-pos
    (let* ((graticle graph-grid-spacing)
       (floor (* (truncate (/ mouse-pos graticle)) graticle))
           (diff (- mouse-pos floor))
           (nearest (if (> diff (/ graticle 2))
            (+ floor graticle)
                      floor)))
      (if (> (abs (- nearest mouse-pos)) (/ graticle 4))
          mouse-pos
    nearest))))

(defun graph-vertex-align-horizontally (vertices)
  "Align vertices horizontally"
  (interactive (list (if the-selection
                         (graph--find-selected-vertices the-graph the-selection)
                       (read-from-minibuffer "Enter a list of vertices: "
                                             "(" nil t))))
  (let* ((sum
          (seq-reduce (lambda (acc x)
                        (+ acc (cdr
                                (plist-get
                                 (gethash x (graph--vtable the-graph))
                                 :coords))))
                      vertices 0))
         (mean (/ sum (length vertices))))

    (mapc
     (lambda (x)
       (let* ((vv (gethash x (graph--vtable the-graph)))
              (pos (plist-get vv :coords)))
         (puthash x
                  (plist-put vv :coords (cons (car pos)
                                              (graph--snap-to-grid-scalar mean)))
                  (graph--vtable the-graph))))
     vertices)
    (setq the-selection nil)
    (graph--draw-scene (selected-window))))


(defun graph-vertex-align-vertically (vertices)
  "Align vertices vertically"
  (interactive (list (if the-selection
                         (graph--find-selected-vertices the-graph the-selection)
                       (read-from-minibuffer "Enter a list of vertices: "
                                             "(" nil t))))
  (let* ((sum
          (seq-reduce (lambda (acc x)
                        (+ acc (car
                                (plist-get
                                 (gethash x (graph--vtable the-graph))
                                 :coords))))
                      vertices 0))
         (mean (/ sum (length vertices))))

    (mapc
     (lambda (x)
       (let* ((vv (gethash x (graph--vtable the-graph)))
              (pos (plist-get vv :coords)))
         (puthash x
                  (plist-put vv :coords (cons
                                         (graph--snap-to-grid-scalar mean)
                                         (cdr pos)))
                  (graph--vtable the-graph))))
     vertices)
    (setq the-selection nil)
    (graph--draw-scene (selected-window))))

(defun graph--posn-x-y-scaled (sp)
  "Call posn-x-y on SP and scale the result."
  (let ((scale (if (and image-transform-resize
            (not (eq image-transform-resize t)))
           image-transform-resize 1.0))
    (c (posn-x-y sp)))
    (cons (/ (car c) scale)
      (/ (cdr c) scale))))

(defun graph-vertex-drag (evt)
  "Drag a vertex to a new position"
  (interactive "e")
  (let* ((sp (event-start evt))
         (repeat t)
         (selection nil)
         (start-posn (graph--posn-x-y-scaled sp))
         (start-time (posn-timestamp sp))
         (hit (graph--find-first-hit the-graph start-posn)))

    (track-mouse
      (while repeat
        (let ((mods (event-modifiers evt))
              (etype (event-basic-type evt)))

          (cond
            ((and selection
                  (memq 'drag mods))
              ;; Cancel any selection if there is one
              (setq selection nil)
              (setq the-selection nil)
              (graph--draw-scene (posn-window (event-start evt))))

           ((and (memq 'double mods)
                 (eq etype 'mouse-1))
            (when hit
              (graph--vertex-edit hit))
            (setq repeat nil))

           ((memq (car mods) `(click double triple drag))
            (setq repeat nil))

           (t
            ;; Set the selection on button down
            (when (memq (car mods) `(down))
              (setq selection (graph--find-selected-vertices the-graph the-selection))
              (setq the-selection nil))

            (let* ((psn-list (event-start evt))
                   (now (posn-timestamp psn-list))
                   (current-posn (graph--posn-x-y-scaled psn-list)))
              (if hit
                  (if (memq hit selection)
                      ;; Drag all selected vertices
                      (when (> (- now start-time) 100)
                        (mapc (lambda (v)
                                (let* ((vprops (gethash v (graph--vtable the-graph)))
                                       (posn (plist-get vprops :coords)))
                                  (puthash v
                                           (plist-put vprops
                                                      :coords
                                                      (cons
                                                       (+ (car posn)
                                                          (- (car current-posn)
                                                             (car start-posn)))
                                                       (+ (cdr posn)
                                                          (- (cdr current-posn)
                                                             (cdr start-posn)))))
                                           (graph--vtable the-graph))))
                              selection)
                        (setq start-posn current-posn))
                    ;; Drag the single selected vertex
                    (let ((vertex-properties (gethash hit (graph--vtable the-graph))))
                      (when (and (> (- now start-time) 100) hit)
                        (puthash hit
                                 (plist-put vertex-properties :coords
                                            (graph--snap-to-grid current-posn))
                                 (graph--vtable the-graph)))))
                (setq-local the-selection
                            `(:x ,(if (> (car start-posn) (car current-posn))
                                      (car current-posn) (car start-posn))
                                 :y ,(if (> (cdr start-posn) (cdr current-posn))
                                         (cdr current-posn) (cdr start-posn))
                                 :width  ,(abs (- (car current-posn) (car start-posn)))
                                 :height ,(abs (- (cdr current-posn) (cdr start-posn))))))
              (graph--draw-scene (posn-window psn-list)))
            (setq evt (read-event)))))))))

(defun graph--vertex-list (grph)
  "Return a list of vertex ids"
  (let ((l nil))
    (maphash (lambda (key _) (setq l (cons (symbol-name key) l)))
             (graph--vtable grph))
    l))

(defun graph--edge-list (grph)
  "Return a list of edge ids"
  (let ((l nil))
    (maphash (lambda (key _) (setq l (cons (symbol-name key) l)))
             (graph--etable grph))
    l))

(defun graph--edge-add (grph v0 v1 id)
  "Add an edge between V0 and V1 with the id ID"
  ;; First update the edge references of the endpoints
  (let* ((vertex0 (gethash v0 (graph--vtable grph)))
         (edgelist0 (plist-get vertex0 :edges))
         (new-el0 (cons id edgelist0)))
    (puthash v0 (plist-put vertex0 :edges new-el0) (graph--vtable grph)))

  (let* ((vertex1 (gethash v1 (graph--vtable grph)))
         (edgelist1 (plist-get vertex1 :edges))
         (new-el1 (cons id edgelist1)))
    (puthash v1 (plist-put vertex1 :edges new-el1) (graph--vtable grph)))

  ;; Now add the edge itself
  (let* ((pl (list :vertices (cons v0 v1)))
     (pl (if graph-directed (plist-put pl :directed t) pl)))
    (puthash id pl (graph--etable grph)))

  (graph--bend-edges grph v0 v1))

(defun graph--bend-edges (grph v0 v1)
  "Bend all the edges between the vertices V0 and V1 so that parallel ones
aren't just superimposed on top of each other"
  (let* ((vertex0 (gethash v0 (graph--vtable grph)))
         (edgelist0 (plist-get vertex0 :edges))
         (vertex1 (gethash v1 (graph--vtable grph)))
         (edgelist1 (plist-get vertex1 :edges))
         (parallel-edges
          (seq-intersection edgelist0 edgelist1))
         (bow (* 0.5 (1- (length parallel-edges)))))
    (mapc
     (lambda (elt)
       (let* ((edge (gethash elt (graph--etable grph)))
          (vstart (car (plist-get edge :vertices)))
          (sign (if (eq v1 vstart) +1 -1)))
         (puthash elt
                  (plist-put edge :handle (cons 0.5 (* sign bow 0.1)))
                  (graph--etable grph)))
       (setq bow (1- bow)))
     parallel-edges)))

(defun graph--remove-edge-from-vertex (grph edge-id v)
  "Update vertex V in GRPH such that EDGE-ID is no longer an edge of it."
  (let* ((vertex (gethash v (graph--vtable grph)))
         (edgelist (plist-get vertex :edges))
         (new-el (delq edge-id edgelist)))
    (puthash v (plist-put vertex :edges new-el) (graph--vtable grph))))


(defun graph--edge-delete (grph id)
  "Delete the edge with the ID id"
  (let* ((edge (gethash id (graph--etable grph)))
         (endpoints (plist-get edge :vertices)))

    ;; Update the vertex entry of both ends
    (graph--remove-edge-from-vertex grph id (car endpoints))
    (graph--remove-edge-from-vertex grph id (cdr endpoints))
    (remhash id (graph--etable grph))))

(defun graph-clear ()
  "Delete all edges and vertices"
  (interactive)
  (mapc (lambda (e)
          (remhash (intern e) (graph--etable the-graph)))
        (graph--edge-list the-graph))
  (mapc (lambda (v)
          (remhash (intern v) (graph--vtable the-graph)))
        (graph--vertex-list the-graph))
  (graph-redraw))

(defun graph--vertex-add (grph id where)
  "Add a new vertex with ID.  WHERE should be nil or a cons describing
where to put the vertex."
  (if (gethash id (graph--vtable grph))
      nil
    (puthash id `(:coords ,(or where (cons 60 75))
                          :shape ,graph-default-vertex-shape)
             (graph--vtable grph))))

(defun graph--xml-name-p (str)
  "Return non nil if str is acceptable as a name in XML"
  (string-match-p (concat "^" xml-name-re "$") str))

(defun graph--make-id (str)
  "Make a name, based upon STR which is acceptable as an id"
  (seq-reduce (lambda (acc e)
                (concat acc
                        (if (string-match "[[:word:]:_-]"
                                          (char-to-string e))
                            ;; Stuff all instances of _
                            (make-string (if (eq ?_ e) 2 1) e)
                          (format "_%04x" e))))
              str ""))

(defun graph--make-unique-id (str grph)
  "Make an id based upon STR which does not already exist within GRAPH"
  (let ((s (graph--make-id str)))
    (if (or (gethash (intern s) (graph--vtable grph))
            (gethash (intern s) (graph--etable grph)))
        (graph--make-unique-id (concat str "x") grph)
      s)))

(defun graph--n-hspaced (n window)
  "Return the optimal number of vertices to place horizontally
in WINDOW when finding room for N vertices"
  (let* ((width (window-body-width window t))
         (height (window-body-height window t))
         (block-width (float (/ width (* graph-default-vertex-size
                                  graph-default-vertex-aspect))))
         (block-height (float (/ height graph-default-vertex-size)))
         (block-ratio (float (/ block-width block-height)))
         (bv (sqrt (/ n block-ratio)))
         (bh (* block-ratio bv)))

    (if (< (- (fceiling bh) bh) (- (fceiling bv) bv))
        (truncate (fceiling bh))
      (truncate (fceiling (/ n bv))))))

(defun graph-vertex-add (prefix name)
  "Add a new vertex to be called NAME.  When a prefix (n) is given then add n
new vertices."
  (interactive "P\nsEnter name of new vertex: ")
  (unless (derived-mode-p 'graph-mode)
    (error "The buffer is not in Graph mode"))

  (unless (graph--xml-name-p name)
    (user-error "%S is not a valid vertex name" name))

  (let* ((n (or prefix 1))
     (xdim (graph--n-hspaced n (selected-window))))
    (dotimes (i n)
      (let* ((v-name (if prefix (format "%s%d" name i) name))
             (id (intern v-name)))
    (unless (graph--vertex-add the-graph id
                   (cons (+ (* graph-default-vertex-size graph-default-vertex-aspect)
                        (* 3  graph-default-vertex-size graph-default-vertex-aspect (mod i xdim)))
                     (+ graph-default-vertex-size (* 3 graph-default-vertex-size (/ i xdim)))))
          (user-error "A vertex called %s already exists" v-name))))
    (graph--draw-scene (selected-window))))

(defun graph--edge-move-end (grph edge vertex-from vertex-to)
  "Move the end of EDGE from VERTEX-FROM to VERTEX-TO"
  (let* ((et (graph--etable grph))
         (vt (graph--vtable grph))
         (vertex-ids (plist-get (gethash edge et) :vertices)))

    (unless vertex-ids
      (error "Edge %S has no vertices" edge))

    ;; Disconnect the edge from the "from" vertex
    (plist-put (gethash vertex-from vt)
               :edges
               (delq edge (plist-get (gethash vertex-from vt) :edges)))

    ;; Connect the edge to the "to" vertex
    (plist-put (gethash vertex-to vt)
               :edges
               (cons edge (plist-get (gethash vertex-to vt) :edges)))

    ;; Swap the edge terminal from the "from" to the "to"
    (let ((new-terminals
           (cond
            ((eq (car vertex-ids) vertex-from) (cons vertex-to (cdr vertex-ids)))
            ((eq (cdr vertex-ids) vertex-from) (cons (car vertex-ids) vertex-to))
            (t (error "Where's the edge terminal?")))))
      (plist-put (gethash edge et) :vertices
                 new-terminals))))

(defun graph--edge-contract (id grph)
  "Contract the edge with the ID id"
  (let* ((et (graph--etable grph))
         (vt (graph--vtable grph))
         (vertex-ids (plist-get (gethash id et) :vertices))
         (vertex-to-elide (cdr vertex-ids))
         (vertex-to-resolve (car vertex-ids))
         (v-elide (gethash vertex-to-elide vt))
         (v-resolve (gethash vertex-to-resolve vt))
         (orphans (plist-get v-resolve :edges))
         (new-edges (remq id
                          (append
                           (plist-get v-elide :edges)
                           orphans)))
         (dangling-ends nil)
         (doubled-edges (delq id
                              (plist-get
                               v-elide
                               :edges))))

    (graph--edge-delete grph id)
    (remhash vertex-to-resolve vt)
    (puthash vertex-to-elide (plist-put v-elide :edges new-edges) vt)

    ;; A vertex has been deleted.  So the edges which used to connect to this
    ;; vertex must be accounted for.  These we put temporarily into the list
    ;; dangling-ends
    (maphash (lambda (k v)
               (let ((vv (plist-get v :vertices)))
                 (setq dangling-ends
                       (cond ((eq (car vv) vertex-to-resolve)
                              (cons (cons k (cons vertex-to-elide (cdr vv)))
                                    dangling-ends))

                             ((eq (cdr vv) vertex-to-resolve)
                              (cons (cons k (cons (car vv) vertex-to-elide))
                                    dangling-ends))
                             (dangling-ends)))))
             et)

    ;; Now all the dangling vertex-ids must be connected to a vertex
    (mapc
     (lambda (end)
       (puthash (car end)
                (plist-put (gethash (car end) et)
                           :vertices (cdr end))
                et))
     dangling-ends)

    ;; Bend all the edges touching the consolidated vertex
    (mapc (lambda (pr)
            (graph--bend-edges grph (car pr) (cdr pr)))
             (mapcar (lambda (x)
                                (plist-get
                                 (gethash x et)
                                 :vertices))
                              doubled-edges))))

(defun graph-edge-contract (name)
  "Remove the edge called NAME and merge its terminating vertices into one"
  (interactive (list
                (or (car
                     (graph--find-selected-edges the-graph the-selection))
                    (intern (graph--completing-read-edges
                     "Enter name of edge to remove: "
                     (selected-window))))))

  (unless (derived-mode-p 'graph-mode)
    (error "The buffer is not in Graph mode"))

  (graph--edge-contract name the-graph)
  (graph--draw-scene (selected-window)))

(defun graph-edge-delete (name)
  "Delete the edge called NAME"
  (interactive (list
                (or (car
                     (graph--find-selected-edges the-graph the-selection))
                    (intern (graph--completing-read-edges
                             "Enter name of edge to delete: "
                             (selected-window))))))

  (unless (derived-mode-p 'graph-mode)
    (error "The buffer is not in Graph mode"))

  (when name
    (graph--edge-delete the-graph name)
    (graph--draw-scene (selected-window))))


(defun graph--vertex-edit (vid)
  "Edit the vertex VID"

  (defun graph--on-save (vertex-id new-vertex)
    "Update the graph with new vertex information"

    (puthash vertex-id new-vertex (graph--vtable the-graph))
    (graph--draw-scene (selected-window)))

  (let* ((vertex (gethash vid (graph--vtable the-graph))))
    (do-vertex (cons vid vertex) 'graph--on-save the-defaults)))


(defun graph--edge-edit (vid)
  "Edit the edge VID"

  (defun graph--on-save (edge-id new-edge)
    "Update the graph with new edge information"

    (puthash edge-id new-edge (graph--etable the-graph))
    (graph--draw-scene (selected-window)))

  (let* ((edge (gethash vid (graph--etable the-graph))))
    (do-edge (cons vid edge) 'graph--on-save the-defaults)))


(defun graph--completing-read-vertices (prompt window)
  "Complete on vertex names"
  (let ((gph (buffer-local-value 'the-graph (window-buffer window))))

    (defun my-affixation-function (comp-list)
      "Append the label to the vertex name"
      (mapcar (lambda (x)
                (let ((lbl (plist-get (gethash (intern x) (graph--vtable gph)) :label)))
                  (list x "" (format " [%s]" lbl))))
              comp-list))

    (let* ((completion-extra-properties `(:affixation-function
                                          my-affixation-function)))
      (graph--completing-read-insist prompt
                              (graph--vertex-list the-graph)))))

(defun graph--completing-read-edges (prompt window)
  "Complete on edge names"
  (let ((gph (buffer-local-value 'the-graph (window-buffer window))))

    (defun graph--label-affixation-function (comp-list)
      "Append the label to the edge name"
      (mapcar (lambda (x)
                (let ((lbl (plist-get (gethash (intern x) (graph--etable gph)) :label)))
                  (list x "" (format " [%s]" lbl))))
              comp-list))

    (let* ((completion-extra-properties `(:affixation-function
                                          graph--label-affixation-function)))
      (graph--completing-read-insist prompt
                              (graph--edge-list the-graph)))))

(defun graph-vertex-edit (name)
  "Edit an existing vertex"
  (interactive (list (graph--completing-read-vertices
                      "Enter name of vertex to modify: "
                      (selected-window))))

  (unless (derived-mode-p 'graph-mode)
    (error "The buffer is not in Graph mode"))

  (graph--vertex-edit (intern name)))

(defun graph-edge-edit (name)
  "Edit an existing edge"
  (interactive (list (graph--completing-read-edges
                      "Enter name of edge to edit: "
                      (selected-window))))

  (unless (derived-mode-p 'graph-mode)
    (error "The buffer is not in Graph mode"))

  (graph--edge-edit (intern name)))


(defun graph--vertex-delete (grph v)
  "Delete the vertex V"
  (let* ((vertex (gethash v (graph--vtable grph)))
         (edges (plist-get vertex :edges)))

    ;; Delete all the edges which connect to this vertex
    (mapc (lambda (e)
            (graph--edge-delete grph e))
          edges)

    (remhash v (graph--vtable grph))))

(defun graph-vertex-delete (name)
  "Delete the vertex called NAME."
  (interactive (list
                (let ((vv
                       (graph--find-selected-vertices the-graph
                                                      the-selection)))
                  (or vv
                    (graph--completing-read-vertices
                     "Enter name of vertex to delete: "
                     (selected-window))))))

  (unless (derived-mode-p 'graph-mode)
    (error "The buffer is not in Graph mode"))

  (if (listp name)
      (mapc (lambda (x)
              (graph--vertex-delete the-graph x))
            name)
      (graph--vertex-delete the-graph (intern name)))

  (graph--draw-scene (selected-window)))

(defun graph--completing-read-insist (prompt collection &optional criteria)
  "Read a string in the minibuffer, with completion and insist on a response.

  Behaves very much like `completing-read' but will not give up until
an acceptable string has been entered. PROMPT and COLLECTION behave the
same as in `completing-read'.  CRITERIA is a predicate used to test what
is an acceptable answer.  If CRITERIA is nil, then it defaults
to `string-empty-p'."
  (let ((result ""))
    (while (funcall (or criteria 'string-empty-p)
                    (setq result
                          (completing-read prompt collection nil t))))
    result))

(require 'transform)

(defun graph-rotate (&optional angle)
  "Rotate the graph under point by ANGLE degrees clockwise.
If nil, ANGLE defaults to 90.  Interactively, rotate the image 90
degrees clockwise with no prefix argument, and counter-clockwise
with a prefix argument."
  (interactive (if (and current-prefix-arg (numberp current-prefix-arg))
                   (list current-prefix-arg)
                 '(90)))
  (unless (derived-mode-p 'graph-mode)
    (error "The buffer is not in Graph mode"))

  (let* ((window (selected-window))
         (width (float (window-body-width window t)))
         (height (float (window-body-height window t)))
         (centroid (graph-centroid the-graph))
         (centre (txf-translate (* -1 (car centroid)) (* -1 (cdr centroid))))
         (rot (txf-rotate (* angle degrees-to-radians)))
         (ncentre (txf-translate (car centroid) (cdr centroid)))
         (squeeze (txf-squeeze (/ width height)))
         (tx (txf-multiply-l (list ncentre squeeze rot centre))))

    (maphash (lambda (key value)
               (let* ((coords (plist-get value :coords))
                      (vec (cons-to-3d coords))
                      (ww (txf tx vec)))
                 (puthash key
                          (plist-put value :coords
                                     (3d-to-cons ww))
                          (graph--vtable the-graph))))
             (graph--vtable the-graph))
    (graph--draw-scene window)))

(defun graph-scale (factor)
  (interactive "nEnter scale factor: ")
  (unless (derived-mode-p 'graph-mode)
    (error "The buffer is not in Graph mode"))

  (let* ((window (selected-window))
         (width (float (window-body-width window t)))
         (height (float (window-body-height window t)))
         (centroid (graph-centroid the-graph))
         (centre (txf-translate (- (car centroid)) (- (cdr centroid))))
         (ncentre (txf-translate (/ width 2.0) (/ height 2.0)))
         (shrink (txf-scale factor))
         (tx (txf-multiply-l (list ncentre shrink centre))))

    (maphash (lambda (key value)
               (let* ((coords (plist-get value :coords))
                      (vec (cons-to-3d coords))
                      (ww (txf tx vec)))
                 (puthash key
                          (plist-put value :coords
                                     (3d-to-cons ww))
                          (graph--vtable the-graph))))
             (graph--vtable the-graph))
    (graph--draw-scene window)))


(defun graph--get-edge-name ()
  "Acquire the name of an edge to be created"
  (if graph-auto-edge-name
      ""
    (let ((ename ""))
      (while (not (graph--xml-name-p ename))
        (setq ename (read-string "Enter name of new edge: ")))
      ename)))

(defun graph-edge-add (vn0 vn1 name)
  "Add a new edge between VN0 and VN1 called NAME."
  (interactive
   (let ((vv
          (graph--find-selected-vertices the-graph the-selection)))
     (if (eq (length vv) 2)
         (list (symbol-name (car vv)) (symbol-name (cadr vv))
               (graph--get-edge-name))

       (list (graph--completing-read-vertices "Enter name of vertex 0: "
                                              (selected-window))
             (graph--completing-read-vertices "Enter name of vertex 1: "
                                              (selected-window))
             (graph--get-edge-name)))))

  (when (string-equal "" name)
    (setq name (graph--make-unique-id (format "e-%s-%s" vn0 vn1) the-graph)))

  (unless (derived-mode-p 'graph-mode)
    (error "The buffer is not in Graph mode"))

  (when (gethash (intern name) (graph--etable the-graph))
    (user-error "An edge called %s already exists" name))

  (let ((id (intern name))
        (vx0 (intern vn0))
        (vx1 (intern vn1)))

    (graph--edge-add the-graph vx0 vx1 id)
    (when graph-auto-edge-name
      (graph--edge-set-property the-graph id :label ""))
    (graph--draw-scene (selected-window))))


(defun graph-insert-complete (n)
  "Create a complete graph (K_n) with N vertices"
  (interactive "NHow many vertices? ")
  (unless (derived-mode-p 'graph-mode)
    (error "The buffer is not in Graph mode"))

  (let ((xdim (graph--n-hspaced n (selected-window)))
        (vertex-vector (make-vector 0 nil)))

    (dotimes (i n)
      (setq vertex-vector (vconcat vertex-vector
                                   (list
                                    (graph--make-unique-id
                                     (format "v%d" i)
                                     the-graph))))

      (graph--vertex-add
       the-graph (intern (aref vertex-vector i))
       (cons (+ (* graph-default-vertex-size graph-default-vertex-aspect)
                (* 3  graph-default-vertex-size graph-default-vertex-aspect
                   (mod i xdim)))
             (+ graph-default-vertex-size (* 3 graph-default-vertex-size
                                             (/ i xdim)))))
      (dotimes (j i)
        (graph--edge-add the-graph
                         (intern (aref vertex-vector i))
                         (intern (aref vertex-vector j))
                         (intern (graph--make-unique-id
                                  (format "e%d-%d" i j) the-graph))))))

  (graph--draw-scene (selected-window)))

(defun graph-insert-k-3-3 ()
  "Create and insert the k_3_3 graph"
  (interactive)
  (unless (derived-mode-p 'graph-mode)
    (error "The buffer is not in Graph mode"))

  (let ((xdim (graph--n-hspaced 6 (selected-window)))
        (vertex-vector (make-vector 0 nil)))

    (dotimes (i 6)
      (setq vertex-vector (vconcat vertex-vector
                                   (list
                                    (graph--make-unique-id
                                     (format "v%d" i)
                                     the-graph))))

      (graph--vertex-add
       the-graph (intern (aref vertex-vector i))
       (cons (+ (* graph-default-vertex-size graph-default-vertex-aspect)
                (* 3  graph-default-vertex-size graph-default-vertex-aspect
                   (mod i xdim)))
             (+ graph-default-vertex-size (* 3 graph-default-vertex-size
                                             (/ i xdim))))))

    (dotimes (i 3)
      (dotimes (j 3)
        (graph--edge-add the-graph
                         (intern (aref vertex-vector (* i 2)))
                         (intern (aref vertex-vector (1+ (* j 2))))
                         (intern (graph--make-unique-id
                                  (format "e%d-%d" (* i 2) (1+ (* j 2)))
                                  the-graph)))))

    ;; Colour the two subsets
    (dotimes (i 6)
      (let* ((v (intern (aref vertex-vector i)))
             (vv (gethash v (graph--vtable the-graph))))

        (puthash v
                 (plist-put vv :color (if (zerop (mod i 2))  "blue" "red"))
                 (graph--vtable the-graph))))

    (graph--draw-scene (selected-window))))

(defun graph-insert-petersen ()
  "Create the Petersen graph"
  (interactive)
  (unless (derived-mode-p 'graph-mode)
    (error "The buffer is not in Graph mode"))

  (let ((xdim (graph--n-hspaced 10 (selected-window)))
        (vertex-vector (make-vector 0 nil)))
    (dotimes (i 10)
      (setq vertex-vector (vconcat vertex-vector
                                   (list
                                    (graph--make-unique-id
                                     (format "c%d" i)
                                     the-graph))))

      (graph--vertex-add the-graph (intern (aref vertex-vector i))
                         (cons (+ (* graph-default-vertex-size
                                     graph-default-vertex-aspect)
                                  (* 3  graph-default-vertex-size
                                     graph-default-vertex-aspect (mod i xdim)))
                               (+ graph-default-vertex-size
                                  (* 3 graph-default-vertex-size (/ i xdim))))))


    (dotimes (i 5)
      (graph--edge-add the-graph
                       (intern (aref vertex-vector (mod i 5)))
                       (intern (aref vertex-vector (mod (1+ i) 5)))
                       (intern
                        (graph--make-unique-id
                         (format "e%d" i) the-graph))))

    (dotimes (i 5)
      (let ((x (+ 5 (mod i 5))))
        (graph--edge-add the-graph
                         (intern (aref vertex-vector x))
                         (intern (aref vertex-vector (mod (+ 2 x) 5) ))
                         (intern
                          (graph--make-unique-id
                           (format "e%d" x) the-graph)))))

    (dotimes (i 5)
      (let ((x (+ 5 (mod i 5))))
        (graph--edge-add the-graph
                         (intern (aref vertex-vector x))
                         (intern (aref vertex-vector (+ 5(mod (+ 2 x) 5) )))
                         (intern
                          (graph--make-unique-id
                           (format "e%d" (+ 10 x)) the-graph)))))


    ;; Position the verteces in an elegent formation
    (let* ((h (window-pixel-height (selected-window)))
           (w (window-pixel-width (selected-window)))
           (r (- (/ (min h w) 2) graph-default-vertex-size))
           (centroid (cons (/ w 2) (/ h 2))))

      (dotimes (i 5)
        (let* ((v (intern (aref vertex-vector i)))
               (rads (- (* i 2 (/ float-pi 5)) (/ float-pi 2.0)  ))
               (x (+ (car centroid) (* r (cos rads))))
               (y (+ (cdr centroid) (* r (sin rads)))))

          (graph--vertex-relocate the-graph v x y)))

      (dotimes (j 5)
        (let* ((i (+ 5 (mod (+ j 2) 5 )))
               (v (intern (aref vertex-vector (+ 5 j))))
               (rads (- (* i 2 (/ float-pi 5)) (/ float-pi 2.0)  ))
               (x (+ (car centroid) (* 0.5 r (cos rads))))
               (y (+ (cdr centroid) (* 0.5 r (sin rads)))))

          (graph--vertex-relocate the-graph v x y)))))

  (graph--draw-scene (selected-window)))

(defun graph--vertex-relocate (graph v x y)
  "Move vertex V  in GRAPH to position X, Y"
  (graph--vertex-set-property graph v :coords (cons x y)))

(defun graph--vertex-set-property (graph v prop value)
  "Set the property PROP of vertex V in GRAPH to VALUE"
  (let* ((vv (gethash v (graph--vtable graph))))
    (puthash v
             (plist-put vv prop value)
             (graph--vtable graph))))

(defun graph--edge-set-property (graph e prop value)
  "Set the property PROP of edge E in GRAPH to VALUE"
  (let* ((ee (gethash e (graph--etable graph))))
    (puthash e
             (plist-put ee  prop value)
             (graph--etable graph))))

(defun graph-insert-circuit (n)
  "Create a circuit graph (C_n) with N vertices"
  (interactive "NHow many vertices: ")
  (unless (derived-mode-p 'graph-mode)
    (error "The buffer is not in Graph mode"))

  (let ((xdim (graph--n-hspaced n (selected-window)))
        (vertex-vector (make-vector 0 nil)))
    (dotimes (i n)
      (setq vertex-vector (vconcat vertex-vector
                                   (list
                                    (graph--make-unique-id
                                     (format "c%d" i)
                                     the-graph))))

      (graph--vertex-add the-graph (intern (aref vertex-vector i))
                         (cons (+ (* graph-default-vertex-size
                                     graph-default-vertex-aspect)
                                  (* 3  graph-default-vertex-size
                                     graph-default-vertex-aspect (mod i xdim)))
                               (+ graph-default-vertex-size
                                  (* 3 graph-default-vertex-size (/ i xdim))))))
    (dotimes (i n)
      (let ((j (if (eq i (1- n)) 0 (1+ i))))
        (graph--edge-add the-graph
                         (intern (aref vertex-vector i))
                         (intern (aref vertex-vector j))
                         (intern (graph--make-unique-id
                                  (format "e%d" i) the-graph))))))

  (graph--draw-scene (selected-window)))



(defun graph--strip-magic (str)
  "Strip the leading magic string from a spec line"
  (replace-regexp-in-string (concat "^ *" magic-string) ""
                            str))

(defun graph--find-xml-comments ()
  "Find all potential XML comments in the current buffer

The return value is a list"
  (save-excursion
    (let ((prev 1)
          (l nil))
      (goto-char 1)
      (while (< (point) (1+ (buffer-size)))
        (let ((elt (xmltok-forward)))
          (when (eq elt 'comment)
            (setq l (cons `(,prev . ,(point)) l))))
        (setq prev (point)))
      l)))

(defun graph--get-graph-spec (buffer)
  "If buffer appears to be a valid graph file with an embedded graph string,
then return that string.  Otherwise return nil."
  (with-current-buffer buffer
    (and
     (ignore-errors
       (xml-parse-region))
     (let ((ll (seq-reduce
                (lambda (acc elt)
                  (let* ((str (buffer-substring-no-properties (car elt)
                                                              (cdr elt)))
                         (bare-str (graph--strip-xml-comment-delimiters str)))
                    (if (string-match (concat "^ *" magic-string) bare-str)
                        (cons (graph--strip-magic bare-str) acc)
                      acc)))
                (graph--find-xml-comments) nil)))
       (if (eq (length ll) 1)
           (car ll)
         nil)))))

(defun graph--strip-xml-comment-delimiters (str)
  "Strip the leading <!-- and trailing --> from a string"
  (replace-regexp-in-string
   (concat xml-comment-end "$") ""
   (replace-regexp-in-string
    (concat "^" xml-comment-start) ""
    str)))

(defun graph--vtable (g)
  "Return the vertex table"
  (car g))

(defun graph--etable (g)
  "Return the edge table"
  (cdr g))

(defun graph--import-table (l table)
  "Import the elements of L into the hash-table TABLE.

Each element of L should be a cons of the form (KEY . VALUE)"
  (mapc (lambda (x)
          (puthash (car x) (cdr x) table))
        l))

(defun graph-mode-customize ()
  "Customize the appearance and behaviour of Graph Mode"
  (interactive)
  (customize-mode 'graph-mode))

;; Associate the suffix ".gph" with this mode
(setq auto-mode-alist (cons `("\\.gph\\'" . graph-mode) auto-mode-alist))

(defun graph-mode-info ()
  "Enter the documentation for Graph Mode"
  (interactive)
  (info "(graph-mode)Top"))

;; Override image-transform-set-scale
;; (using advice seems to cause problems)
(defun graph-transform-set-scale (scale)
  "Prompt for a number, and resize the current image by that amount."
  (interactive "nScale: ")
  (setq image-transform-resize scale)
  (image-toggle-display-image)
  (graph--draw-scene (selected-window)))

(defun graph--import-graph (&rest _)
  "Attempt to read from the current buffer a graph specification and set the
 current graph and defaults from it.  Returns non-nil if successful."
  (setq-local the-graph (graph-create))
  (let ((spec-str (graph--get-graph-spec (current-buffer))))
    (when spec-str
      ;; If there is a saved graph in the buffer, populate our empty graph
      ;; from the saved one
      (let ((spec (car (read-from-string spec-str))))
        (setq-local the-defaults (alist-get 'defaults spec))
        (graph--import-table (alist-get 'vertices spec) (graph--vtable the-graph))
        (graph--import-table (alist-get 'edges spec) (graph--etable the-graph))
        spec))))

(defun graph-not-empty (grph)
  "Return non-nil if there is at least one vertex in GRPH"
  (< 0 (hash-table-count (graph--vtable grph))))

(defun graph-has-edges (grph)
  "Return non-nil if there is at least one edge in GRPH"
  (< 0 (hash-table-count (graph--etable grph))))

;;;###autoload
(define-derived-mode graph-mode image-mode "Graph"
  "A major mode to create, edit and display discrete element graph diagrams.

You can use \\<graph-mode-map>\\[graph-vertex-add] to create vertices, and \\<graph-mode-map>\\[graph-vertex-edit] to adjust their properties.
Edges are added with \\<graph-mode-map>\\[graph-edge-add].

Key bindings:
\\{graph-mode-map}"
  (when (eq major-mode 'graph-mode)
    ;; After a revert, make sure everything is properly displayed
    (add-hook 'after-revert-hook 'graph-redraw 0 t)

    (setq-local the-defaults nil)
    (setq-local the-selection nil)

    (unless (graph--import-graph)
      (unless (zerop (buffer-size))
        ;; If the buffer is not empty, then rather than
        ;; operate on this buffer, create a new one and work there.
        (normal-mode)
        (let* ((name (generate-new-buffer-name "graph.gph"))
               (outbuf (get-buffer-create name)))
          (lwarn 'graph :debug "Buffer is not empty. Created new buffer \"%s\"."
                 name)
          (switch-to-buffer outbuf)
          (graph-mode))))

    ;; Set the mouse cursor to a NW arrow
    (setq x-pointer-shape x-pointer-arrow)
    (set-mouse-color (frame-parameter nil 'mouse-color))

    (advice-add 'undo :after #'graph--import-graph)
    (advice-add 'keyboard-quit :before (lambda ()
                                         (when (derived-mode-p 'graph-mode)
                                           (setq the-selection nil)
                                           (graph-redraw))))

    (define-key graph-mode-map (kbd "s s") 'graph-transform-set-scale)

    (define-key graph-mode-map (kbd "S-<down-mouse-1>") 'undefined)

    (define-key graph-mode-map (kbd "k") 'graph-insert-complete)
    (define-key graph-mode-map (kbd "c") 'graph-insert-circuit)

    (define-key graph-mode-map (kbd "z") 'graph-mode-customize)
    (define-key graph-mode-map (kbd "i") 'graph-mode-info)

    (define-key graph-mode-map (kbd "C") 'graph-clear)

    (define-key graph-mode-map (kbd "?") 'describe-mode)

    (define-key graph-mode-map (kbd "<down-mouse-1>")
      'graph-vertex-drag)

    (defun 2+selected ()
      "Return non-nil iff two or more vertices are selected"
      (< 1 (length (graph--find-selected-vertices the-graph
                                                  the-selection))))

    (easy-menu-define nil graph-mode-map
      "A menu for many common commands in Graph Mode"
      '("Graph-Mode"
        ["Vertex Add" graph-vertex-add t]
        ["Edge Add" graph-edge-add
         (graph-not-empty the-graph)]
        ["Vertex Delete" graph-vertex-delete
         (graph-not-empty the-graph)]
        ["Edge Delete" graph-edge-delete
         (graph-has-edges the-graph)]
        ["Edge Subdivide" graph-edge-subdivide
         (graph-has-edges the-graph)]
        ["Edge Contract" graph-edge-contract
         (graph-has-edges the-graph)]
        "--"
        ["Insert K_n" graph-insert-complete t]
        ["Insert C_n" graph-insert-circuit t]
        ["Insert K_3,3" graph-insert-k-3-3 t]
        ["Insert Petersen" graph-insert-petersen t]
        "--"
        ["Align Horizontally" graph-vertex-align-horizontally
         (2+selected)]

        ["Align Vertically" graph-vertex-align-vertically
         (2+selected)]
        "--"
        ["Clear" graph-clear
         (graph-not-empty the-graph)]))

    ;; Since down-mouse-1 will always swallow any click events, this
    ;; binding has no effect, except to provide appropriate
    ;; information for describe-mode
    (define-key graph-mode-map (kbd "<double-mouse-1>")
      'graph-vertex-edit)

    (dolist (n `(0 1 2 3 4 5 6 7 8 9))
      (define-key graph-mode-map (kbd (number-to-string n))
    'digit-argument))

    (define-key graph-mode-map (kbd "v d")
      'graph-vertex-delete)

    (define-key graph-mode-map (kbd "v a")
      'graph-vertex-add)

    (define-key graph-mode-map (kbd "v e")
      'graph-vertex-edit)

    (define-key graph-mode-map (kbd "e d")
      'graph-edge-delete)

    (define-key graph-mode-map (kbd "e a")
      'graph-edge-add)

    (define-key graph-mode-map (kbd "e e")
      'graph-edge-edit)

    (define-key graph-mode-map (kbd "C-l")
      'graph-redraw)

    (define-key graph-mode-map (kbd "r")
      'graph-rotate)

    (define-key graph-mode-map (kbd "C-c C-c")
      'graph-toggle-display)

    ;; Undefine some keys which make no sense for us
    (define-key graph-mode-map (kbd "+") 'undefined)
    (define-key graph-mode-map (kbd "-") 'undefined)
    (define-key graph-mode-map (kbd "<") 'undefined)
    (define-key graph-mode-map (kbd "<mouse-1>") 'undefined)
    (define-key graph-mode-map (kbd ">") 'undefined)
    (define-key graph-mode-map (kbd "C-<mouse-4>") 'undefined)
    (define-key graph-mode-map (kbd "C-<mouse-5>") 'undefined)
    (define-key graph-mode-map (kbd "C-<wheel-down>") 'undefined)
    (define-key graph-mode-map (kbd "C-<wheel-up>") 'undefined)
    (define-key graph-mode-map (kbd "C-M-x") 'undefined)
    (define-key graph-mode-map (kbd "DEL") 'undefined)
    (define-key graph-mode-map (kbd "F") 'undefined)
    (define-key graph-mode-map (kbd "RET") 'undefined)
    (define-key graph-mode-map (kbd "S-SPC") 'undefined)
    (define-key graph-mode-map (kbd "SPC") 'undefined)
    (define-key graph-mode-map (kbd "b") 'undefined)
    (define-key graph-mode-map (kbd "f") 'undefined)
    (define-key graph-mode-map [menu-bar lisp-interaction] 'undefined)

    (setq-local image-type 'svg)
    (setq-local window-size-change-functions
                (cons 'draw-scene window-size-change-functions))
    (graph-redraw)))



(defun graphp (g)
  "Return non-nill if G is a graph."
  (and (consp g)
       (hash-table-p (car g))
       (hash-table-p (cdr g))))

(defun graph--ninstances (e l)
  "Return the number of times that E appears in the list L"
  (seq-reduce (lambda (acc elt) (if (eq elt e) (1+ acc) acc)) l 0))

(defun graph-consistent-p (grph)
  "Return non-nil if GRAPH is self consistent"
  (and (graphp grph)
       (let ((result t))
         ;; For each vertex, check that the list of edges exists and has the
         ;; vertex stated as an endpoint.
         (maphash (lambda (key value)
                    (if (listp value)
                        (let ((edges (plist-get value :edges)))
                          (mapcar
                           (lambda (elt)
                             (let ((verts (plist-get (gethash elt (graph--etable grph)) :vertices)))
                             (unless
                                 (or (eq key (car verts))
                                     (eq key (cdr verts)))
                               (setq result nil))))
                           edges))
                      (setq result nil)))
                  (graph--vtable grph))
         result)
       (let ((result t))
         ;; For each edge, check that the list of vertices exists and has the
         ;; edge stated as a exit/entry
         (maphash
          (lambda (key value)
            (let ((vertices (plist-get value :vertices)))
              (setq result t)
              (let* ((vertex0 (gethash (car vertices) (graph--vtable grph)))
                     (edges0 (plist-get vertex0 :edges))
                     (vertex1 (gethash (cdr vertices) (graph--vtable grph)))
                     (edges1 (plist-get vertex1 :edges)))
                (if (eq vertex0 vertex1)
                    (progn
                      (unless (eq edges0 edges1)
                        (error
                         "The vertices are non-distinct so the edges must also be."))
                      ;; When the edge is a loop, then it should appear in the
                      ;; node's edge list exactly twice
                      (setq result (and result
                                        (eq 2 (graph--ninstances key edges0)))))

                  ;; When it's not a loop, it should appear in the edge list
                  ;; of BOTH terminating nodes exactly once
                  (setq result (and
                                (eq 1 (graph--ninstances key edges0))
                                (eq 1 (graph--ninstances key edges1))))))))
          (graph--etable grph))
         result)))

(defun graph-create ()
  "Create an empty graph"
  (cons (make-hash-table) (make-hash-table)))

(defun graph-k-5-p (grph)
  "Return non-nil if GRAPH is isometric to k-5"
  (and (eq (hash-table-count (graph--vtable grph)) 5)
       (eq (hash-table-count (graph--etable grph)) 10)
       (zerop (graph--n-strange-pairs grph))
       ;; All vertices must have degree 4
       (let ((ok t))
         (maphash
          (lambda (_ v)
            (setq ok
                  (and
                   ok
                   (eq 4
                       (length (plist-get v :edges))))))
          (graph--vtable grph))
         ok)))

(defun graph-k-3-3-p (grph)
  "Return non-nil if GRAPH is isometric to k-3-3"
  (and (eq (hash-table-count (graph--vtable grph)) 6)
       (eq (hash-table-count (graph--etable grph)) 9)
       (eq 2 (graph--n-strange-triples grph))))

(defun graph--combine2 (n)
  "Return a list of n!/2!(n-2)! integer pairs which are 2 combinations of [0,n)"
  (let ((r nil))
  (dotimes (j n)
    (dotimes (i (1- (- n j)))
      (setq r (cons (list j (+ 1 j i)) r))))
  r))

(defun graph--xx ()
  (interactive)
  (princ (format "%S" (graph-k-5-p the-graph))))

(defconst c-6-2 `((0 1)
                  (0 2)
                  (0 3)
                  (0 4)
                  (0 5)
                  (1 2)
                  (1 3)
                  (1 4)
                  (1 5)
                  (2 3)
                  (2 4)
                  (2 5)
                  (3 4)
                  (3 5)
                  (4 5)))

(defconst c-6-3 `((0 1 2)
                  (0 1 3)
                  (0 1 4)
                  (0 1 5)
                  (0 2 3)
                  (0 2 4)
                  (0 2 5)
                  (0 3 4)
                  (0 3 5)
                  (0 4 5)
                  (1 2 3)
                  (1 2 4)
                  (1 2 5)
                  (1 3 4)
                  (1 3 5)
                  (1 4 5)
                  (2 3 4)
                  (2 3 5)
                  (2 4 5)
                  (3 4 5)))

(defun graph--choose (combination lv)
  "Choose COMBINATION of LV"
  (mapcar (lambda (e) (elt lv e)) combination))

(defun graph--cons-contains (cell a b)
  "Return non-nil if cell eq (a . b) or (b . a)"
  (or
   (and (eq (car cell) a) (eq (cdr cell) b))
   (and (eq (car cell) b) (eq (cdr cell) a))))

(defun graph--neighbours (a b graph)
  "Return t iff a and b are immediate neighbours in graph"
  (let ((join nil))
    (maphash (lambda (_ v)
               (let ((vv (plist-get v :vertices)))
                 (when (graph--cons-contains vv a b)
                   (setq join t))))
             (graph--etable graph))
    join))

(defun graph--strangers3 (a b c graph)
  "Return t if A B and C are not immediate neighbours in graph"
  (and (not (graph--neighbours a b graph))
       (not (graph--neighbours a c graph))
       (not (graph--neighbours b c graph))))

(defun graph--strangers-l3 (graph l)
  (graph--strangers3
   (elt l 0)
   (elt l 1)
   (elt l 2) graph))

(defun graph--n-strange-triples (graph)
  "Return the number of estranged triples in GRAPH"
  ;; Set vv to a list containing all vertex ids
  (let ((vv nil)
        (strangers 0))
    (maphash
     (lambda (k _)
       (setq vv (cons k vv)))
     (graph--vtable graph))

    ;; Now search for triples which are estranged from each other
    (dolist (c c-6-3)
      (let ((triple (mapcar (lambda (x) (elt vv x)) c)))
        (when (graph--strangers-l3 graph triple)
          (setq strangers (1+ strangers)))))
    strangers))

(defun graph--n-strange-pairs (graph)
  "Return the number of estranged pairs in GRAPH"
  ;; Set vv to a list containing all vertex ids
  (let ((vv nil)
        (strangers 0))
    (maphash
     (lambda (k _)
       (setq vv (cons k vv)))
     (graph--vtable graph))

    ;; Now search for pairs which are estranged from each other
    (dolist (c (graph--combine2 5))
      (let ((pair (mapcar (lambda (x) (elt vv x)) c)))
        (when (not (graph--neighbours (car pair) (cadr pair) graph))
          (setq strangers (1+ strangers)))))
    strangers))
