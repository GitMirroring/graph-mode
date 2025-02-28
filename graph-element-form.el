;;; graph-element-form.el --- Forms used in Graph mode  -*- lexical-binding:t -*-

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


(require 'graph-settings)
(require 'info)
(require 'wid-edit)
(require 'xcss)

(define-widget 'edge-terminal 'menu-choice
  "A menu choice widget from which the style of edge terminals can be chosen."
  :value-create 'widget-edge-terminal-value-create
  :tag "Choose")

(defun widget-edge-terminal-value-create (widget)
  (widget-put widget :args
              `((item :tag "None" :value nil)
                (item :tag "Many" :value many )
                (item :tag "Zero Or One" :value zero-or-one)
                (item :tag "Zero Or Many" :value zero-or-many)
                (item :tag "Many Or One" :value many-or-one)
                (item :tag "One" :value exactly-one)
                (item :tag "Arrow" :value arrow)))
  (widget-choice-value-create widget))

(define-widget 'font-style 'radio-button-choice
  "A widget to select font styles recognised by CSS"
  :format "Font Style:\t%v"
  :value-create 'widget-font-style-value-create)

(defun widget-font-style-value-create (widget)
  (widget-put widget :args
              `((item :value normal)
                (item :value italic)
                (item :value oblique)))
  (widget-radio-value-create widget))

(define-widget 'font-family 'menu-choice
  "A menu choice widget from which a font family can be chosen."
  :format "Font Family:\t%[[ %t %]] %v"
  :value-create 'widget-font-family-value-create
  :tag "Choose")

(defun widget-font-family-value-create (widget)
  (widget-choice-value-create widget)
  (widget-put widget :args
              `((item :tag "Serif" :value serif)
                (item :tag "Sans Serif" :value sans-serif)
                (item :tag "Monospace" :value monospace)
                (item :tag "Cursive" :value cursive)
                (item :tag "Fantasy" :value fantasy))))

(define-widget 'font-size 'natnum
  "A widget to select a font size."
  :value-to-external (lambda (_w val) (string-to-number val))
  :value-to-internal (lambda (_w val) (format "%d" val))
  :format "Font Size:\t%v"
  :tag "size"
  :valid-regexp "^[1-9][0-9]*$"
  :action (lambda (wid &rest _)
            (let ((err (widget-apply wid :validate)))
              (if err (user-error "The font size is not valid: %s!"
                                  (widget-get err :error))
                  (widget-field-action wid)))))

(define-widget 'css-color 'color
  "A colour selection widget to choose colours for CSS"
  :value-to-internal (lambda (w val)
                       (if (or (not val) (string-equal val ""))
                           (funcall (widget-get w :default-color))
                         val))
  :value-to-external (lambda (w val)
                       (if (or (not val)
                               (string-equal val "")
                               (string-equal
                                (downcase val)
                                (downcase (funcall
                                           (widget-get w :default-color)))))
                           ""
                         (css-colour val)))
  :format "Colour:\t\t%v (%{sample%})\n"
  :tag "colour")

(setq-local save-button nil)

(defun graph-menu-goto-save ()
  (interactive)
  (goto-char (marker-position save-button)))

(defvar graph-menu-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map widget-keymap)
    map)
  "Keymap to use in *form* buffer.")

(define-derived-mode graph-menu-mode nil "Graph Menu"
  "Graph Menu Mode"
  (define-key graph-menu-mode-map (kbd "M-s") 'graph-menu-goto-save))

(defun buffer-exists (name)
  "Return non-nil if a buffer called NAME exists"
  (let ((r nil))
    (dolist (b (buffer-list) r)
      (setq r (or r (equal (buffer-name b) name))))))

(defun get-vprop (vpropl prop defaults)
  "Get the property PROP of a vertex from the plist VPROPL,
providing the default value if PROP is not set, and if that
fails lookup a default in the plist DEFAULTS."
  (unless (symbolp prop)
    (error "Expecting a symbol: %S" prop))
  (let ((p (plist-get vpropl prop)))
    (or p
        (cond
         ((eq prop :color) (default-vertex-color defaults))
         ((eq prop :shape) 'ellipse)
         ((eq prop :size) graph-default-vertex-size)
         ((eq prop :stroke-width) (default-vertex-width defaults))
         ((eq prop :aspect) graph-default-vertex-aspect)
         ((eq prop :label) nil)
         ((eq prop :font-family) graph-default-vertex-font-family)
         ((eq prop :font-size) graph-default-vertex-font-size)
         ((eq prop :font-style) graph-default-vertex-font-style)
         (t (error "Unknown vertex property %S" prop))))))

(defun get-eprop (epropl prop defaults)
  "Get the property PROP of a edge from the plist EPROPL,
providing the default value if PROP is not set, and if that
fails lookup a default in the plist DEFAULTS."
  (unless (symbolp prop)
    (error "Expecting a symbol: %S" prop))
  (cond ((eq prop :proximal-terminal)
         (car (plist-get epropl :terminals)))
        ((eq prop :distal-terminal)
         (cdr (plist-get epropl :terminals)))
        ((let ((p (plist-get epropl prop)))
           (or p
               (cond
                ((eq prop :color) (default-edge-color defaults))
                ((eq prop :handle) `(0.5 . 0.0))
                ((eq prop :label) nil)
                ((eq prop :cadence) nil)
                ((eq prop :font-family) graph-default-edge-font-family)
                ((eq prop :font-size) graph-default-edge-font-size)
                ((eq prop :font-style) graph-default-edge-font-style)
                (t (error "Unknown edge property %S" prop))))))))

(setq-local the-edge-id nil)
(setq-local the-vertex-id nil)
(setq-local save-callback nil)
(setq-local initial-value nil)

(defun reset-edge-form (widgets defaults)
  ""
  (iterate-plist
   widgets
   (lambda (key val)
     (widget-value-set
      val
      (get-eprop initial-value key defaults))
     ;; return a cons to keep iterate-plist happy
     (cons nil nil))))

(defun reset-vertex-form (widgets defaults)
  ""
  (iterate-plist
   widgets
   (lambda (key val)
     (widget-value-set
      val
      (get-vprop initial-value key defaults))
     ;; return a cons to keep iterate-plist happy
     (cons nil nil))))

(defun cleanup-properties (props)
  "Do some post processing of the property list PROPS"
  (iterate-plist
   (purge-plist props)
   (lambda (k v)
     ;; KLUDGE: Due to a limitation in the color widget, it cannot return
     ;; a color of nil. Instead it returns "".  We mutate it here.
     (if (and (eq k :color)
              (string-equal "" v))
         nil
       (cons k v)))))

(defun do-edge (edge on-save-callback defaults)
  "Create a form for editing edge properties"
  (let ((buffer (get-buffer-create "*form*"))
        (props (cdr edge))
        (edge-name (car edge))
        (tab-stop 16)
        (all-edge-widgets nil))

    (switch-to-buffer buffer)
    (erase-buffer)
    (graph-menu-mode)
    ;;    (remove-overlays)
    (widget-insert
     (propertize
      (format "Editing Edge:\t%s\n" edge-name)
      'face 'info-title-1))
    (widget-insert
     (propertize
      (format "Connects %s with %s"
              (car (plist-get props :vertices))
              (cdr (plist-get props :vertices)))
      'face 'info-title-2))
    (widget-insert "\n\n")

    (setq the-edge-id edge-name)
    (setq save-callback on-save-callback)
    (setq initial-value props)

    (setq all-edge-widgets
          (append
           `(:color
             ,(widget-create 'css-color
                             :default-color (lambda () (default-edge-color defaults))
                             :value (get-eprop initial-value :color defaults))
             :handle
             ,(widget-create 'sexp
                             :format "Handle:\t\t%v"
                             :value (get-eprop initial-value :handle defaults)
                             :tag "handle")
             :font-size
             ,(progn (widget-insert "\n")
                     (widget-create 'font-size
                                    :value (get-eprop initial-value :font-size defaults)))
             :font-family
             ,(widget-create 'font-family
                             :value (get-eprop initial-value :font-family defaults))
             :font-style
             ,(widget-create 'font-style
                             :indent tab-stop
                             :value (get-eprop initial-value :font-style defaults))
             :cadence
             ,(progn (widget-insert "\n")
                     (widget-create 'sexp
                                    :format "Cadence:\t%v"
                                    :value (get-eprop initial-value :cadence defaults)
                                    :tag "cadence")))
           (if (plist-get defaults :directed)
               nil
             `(:proximal-terminal
               ,(progn (widget-insert "\n")
                       (widget-create 'edge-terminal
                                      :format "Proximal End:\t%[[ %t %]] %v"
                                      :value (get-eprop initial-value :proximal-terminal defaults)))
               :distal-terminal
               ,(widget-create 'edge-terminal
                               :format "Distal End:\t%[[ %t %]] %v"
                               :value (get-eprop initial-value :distal-terminal defaults))))
           `(:label
             ,(progn  (widget-insert "\n")
                      (widget-create 'editable-field
                                     :value (plist-get props :label)
                                     ;; If the label property is nil, then use the edge id
                                     :value-to-internal (lambda (_w val)
                                                          (or val
                                                              (symbol-name edge-name)))
                                     ;; Similarly, if the label is identical to the id, then
                                     ;; set the label property to nil
                                     :value-to-external (lambda (_w val)
                                                          (if (equal
                                                               (symbol-name edge-name) val)
                                                              nil
                                                            val))
                                     :format "Label:\t\t%v"
                                     :tag "label")))))

    (widget-insert "\n")
    (setq save-button (make-marker))
    (set-marker save-button (point))
    (widget-create
     'push-button
     :tag "Save"
     :notify (lambda (&rest _)
               (let ((result (append
                              (if (plist-get defaults :directed)
                                  nil
                                (let ((tt
                                       (cons
                                        (widget-value (plist-get all-edge-widgets :proximal-terminal))
                                        (widget-value (plist-get all-edge-widgets :distal-terminal)))))
                                  (list :terminals tt)))
                              (iterate-plist
                               all-edge-widgets
                               (lambda (key value)
                                 (cond
                                  ((eq key :distal-terminal)
                                   nil)
                                  ((eq key :proximal-terminal)
                                   nil)
                                  ((cons key
                                         (widget-value value)))))))))
                 (kill-buffer)
                 (funcall
                  save-callback the-edge-id
                  (cleanup-properties
                   (append result initial-value))))))
    (widget-insert "  ")
    (widget-create 'push-button :tag "Cancel"
                   :notify (lambda (&rest _) (kill-buffer)))
    (widget-insert "  ")
    (widget-create 'push-button
                   :tag "Reset"
                   :notify (lambda (&rest _) (reset-edge-form all-edge-widgets defaults)))
    (widget-setup)
    (reset-edge-form all-edge-widgets defaults)
    (use-local-map graph-menu-mode-map)
    (goto-char (point-min))
    (widget-forward 1)))


(defun do-vertex (vertex on-save-callback defaults)
  "Create a form for editing vertex properties"
  (let ((buffer (get-buffer-create "*form*"))
        (props (cdr vertex))
        (vertex-name (car vertex))
        (tab-stop 16)
        (all-vertex-widgets nil))

    (switch-to-buffer buffer)
    (erase-buffer)
    (graph-menu-mode)
    ;;    (remove-overlays)
    (widget-insert
     (propertize
      (format "Editing Vertex:\t%s" vertex-name)
      'face 'info-title-1))
    (widget-insert "\n\n")

    (setq the-vertex-id vertex-name)
    (setq save-callback on-save-callback)
    (setq initial-value props)

    (setq all-vertex-widgets
          `(:color
            ,(widget-create 'css-color
                            :default-color (lambda () (default-vertex-color defaults))
                            :value (get-eprop initial-value :color defaults))
            :size
            ,(widget-create 'natnum
                            :value (get-vprop initial-value :size defaults)
                            :value-to-external (lambda (_w val)
                                                 (string-to-number val))
                            :value-to-internal (lambda (_w val) (format "%d" val))
                            :format "Size:\t\t%v"
                            :tag "size"
                            :error "Please enter an integral number of pixels"
                            :action (lambda (wid &rest _)
                                      (if (widget-apply wid :validate)
                                          (user-error "The size is not valid: %s!"
                                                      (widget-get wid :error))
                                        (widget-field-action wid))))
            :shape
            ,(widget-create 'radio-button-choice
                            :format "Shape:\t\t%v"
                            :indent tab-stop
                            :value (get-vprop initial-value :shape defaults)
                            `(item ellipse)
                            `(item rectangle))
            :aspect
            ,(widget-create 'float
                            :value (get-vprop initial-value :aspect defaults)
                            :value-to-external (lambda (_w val)
                                                 (string-to-number val))
                            :value-to-internal (lambda (_w val) (format "%.2f" val))
                            :format "Aspect:\t\t%v"
                            :tag "aspect"
                            :action (lambda (wid &rest _)
                                      (if (widget-apply wid :validate)
                                          (user-error "The aspect ratio is not valid: %s!"
                                                      (widget-get wid :error))
                                        (widget-field-action wid))))
            :stroke-width
            ,(widget-create 'natnum
                            :value (get-vprop initial-value :stroke-width defaults)
                            :value-to-external (lambda (_w val)
                                                 (string-to-number val))
                            :value-to-internal (lambda (_w val) (format "%d" val))
                            :format "Stroke Width:\t%v"
                            :tag "stroke-width"
                            :error "Please enter an integral number of pixels"
                            :action (lambda (wid &rest _)
                                      (if (widget-apply wid :validate)
                                          (user-error "The stroke width is not valid: %s!"
                                                      (widget-get wid :error))
                                        (widget-field-action wid))))
            :font-size
            ,(progn (widget-insert "\n")
                    (widget-create 'font-size
                                   :value (get-vprop initial-value :font-size defaults)))
            :font-family
            ,(widget-create 'font-family
                            :value (get-vprop initial-value :font-family defaults))
            :font-style
            ,(widget-create 'font-style
                            :indent tab-stop
                            :value (get-vprop initial-value :font-style defaults))
            :label
            ,(progn  (widget-insert "\n")
                     (widget-create 'editable-field
                                    :value (plist-get props :label)
                                    ;; If the label property is nil, then use the vertex id
                                    :value-to-internal (lambda (_w val)
                                                         (or val
                                                             (symbol-name vertex-name)))
                                    ;; Similarly, if the label is identical to the id, then
                                    ;; set the label property to nil
                                    :value-to-external (lambda (_w val)
                                                         (if (equal
                                                              (symbol-name vertex-name) val)
                                                             nil
                                                           val))
                                    :format "Label:\t\t%v"
                                    :tag "label"))))
    (widget-insert "\n")
    (setq save-button (make-marker))
    (set-marker save-button (point))
    (widget-create 'push-button
                   :tag "Save"
                   :notify (lambda (&rest _)
                             (let ((result (iterate-plist
                                            all-vertex-widgets
                                            (lambda (key value)
                                              (cons key
                                                    (widget-value value))))))
                               (kill-buffer)
                               (funcall save-callback the-vertex-id
                                        (cleanup-properties
                                         (append result initial-value))))))
    (widget-insert "  ")
    (widget-create 'push-button :tag "Cancel"
                   :notify (lambda (&rest _) (kill-buffer)))
    (widget-insert "  ")
    (widget-create 'push-button
                   :tag "Reset"
                   :notify (lambda (&rest _) (reset-vertex-form all-vertex-widgets defaults)))
    (widget-setup)
    (reset-vertex-form all-vertex-widgets defaults)
    (use-local-map graph-menu-mode-map)
    (goto-char (point-min))
    (widget-forward 1)))

(defun iterate-plist-x (p function acc)
  (if p
      (iterate-plist-x (cddr p) function
                       (let ((r (funcall function (car p) (cadr p))))
                         (if r
                             (cons (car r)
                                   (cons (cdr r)
                                         acc))
                           acc)))
    acc))

(defun iterate-plist (p function)
  "Iterate a plist P applying FUNCTION on each pair of items.

Return a new plist.  FUNCTION must accept two arguments and return either
a cons or nil.  If it returns nil, then the item will be skipped.  If it returns
a cons, then the car and cdr will be appended to the returned plist."
  (iterate-plist-x p function nil))

(defun purge-plist (p)
  "Purge any duplicated entries in the plist P"
  (let ((history nil))
    (iterate-plist p (lambda (k v)
                       (if (memq k history)
                           nil
                         (progn
                           (setq history (cons k history))
                           (cons k v)))))))

(provide 'graph-element-form)
