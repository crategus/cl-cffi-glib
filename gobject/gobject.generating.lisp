;;; ----------------------------------------------------------------------------
;;; gobject.generating.lisp
;;;
;;; Copyright (C) 2011 - 2026 Dieter Kaiser
;;;
;;; Permission is hereby granted, free of charge, to any person obtaining a
;;; copy of this software and associated documentation files (the "Software"),
;;; to deal in the Software without restriction, including without limitation
;;; the rights to use, copy, modify, merge, publish, distribute, sublicense,
;;; and/or sell copies of the Software, and to permit persons to whom the
;;; Software is furnished to do so, subject to the following conditions:
;;;
;;; The above copyright notice and this permission notice shall be included in
;;; all copies or substantial portions of the Software.
;;;
;;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
;;; IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
;;; THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
;;; FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
;;; DEALINGS IN THE SOFTWARE.
;;; ----------------------------------------------------------------------------

(in-package :gobject)

;;; ----------------------------------------------------------------------------

(defstruct property
  name
  accessor
  readable
  writable)

(defstruct (gobject-property (:include property))
  gname
  gtype)

(defstruct (cl-property (:include property))
  args)

(defstruct (cffi-property (:include property))
  gtype
  reader
  writer)

;;; ----------------------------------------------------------------------------

(defmethod make-load-form ((object gobject-property) &optional env)
  (declare (ignore env))
  `(make-gobject-property :name ',(property-name object)
                          :accessor ',(property-accessor object)
                          :readable ',(property-readable object)
                          :writable ',(property-writable object)
                          :gname ',(gobject-property-gname object)
                          :gtype ',(gobject-property-gtype object)))

(defmethod make-load-form ((object cl-property) &optional env)
  (declare (ignore env))
  `(make-cl-property :name `,(property-name object)
                     :args `,(cl-property-args)))

(defmethod make-load-form ((object cffi-property) &optional env)
  (declare (ignore env))
  `(make-cffi-property :name ',(property-name object)
                       :accessor ',(property-accessor object)
                       :readable ',(property-readable object)
                       :writable ',(property-writable object)
                       :gtype ',(cffi-property-gtype object)
                       :reader ',(cffi-property-reader object)
                       :writer ',(cffi-property-writer object)))

;;; ----------------------------------------------------------------------------

(defun parse-gobject-property (spec)
  (destructuring-bind (name accessor gname gtype readable writable) spec
    (make-gobject-property :name name
                           :accessor accessor
                           :gname gname
                           :gtype gtype
                           :readable readable
                           :writable writable)))

(defun parse-cl-property (spec)
  (destructuring-bind (name &rest args) spec
    (make-cl-property :name name
                      :args args)))

(defun parse-cffi-property (spec)
  (destructuring-bind (name accessor gtype reader writer) spec
    (make-cffi-property :name name
                        :accessor accessor
                        :gtype gtype
                        :reader reader
                        :writer writer
                        :readable (not (null reader))
                        :writable (not (null writer)))))

(defun parse-property (spec)
  (cond ((eq :cffi (first spec))
         (parse-cffi-property (rest spec)))
        ((eq :cl (first spec))
         (parse-cl-property (rest spec)))
        (t
         (parse-gobject-property spec))))

;;; ----------------------------------------------------------------------------

(defun property-to-slot (property)
  (cond ((gobject-property-p property)
         `(,(property-name property)
           :allocation :gobject-property
           :prop-type ,(gobject-property-gtype property)
           :accessor ,(property-accessor property)
           :initarg ,(intern (string-upcase (property-name property))
                             (find-package :keyword))
           :prop-name ,(gobject-property-gname property)))
        ((cffi-property-p property)
         `(,(property-name property)
           :allocation :gobject-fn
           :prop-type ,(cffi-property-gtype property)
           :accessor ,(property-accessor property)
           ,@(when (not (null (cffi-property-writer property)))
               `(:initarg
                 ,(intern (string-upcase (property-name property))
                          (find-package :keyword))))
           :getter ,(cffi-property-reader property)
           :setter ,(cffi-property-writer property)))
        ((cl-property-p property)
         `(,(property-name property)
           ,@(cl-property-args property)))))

;;; ----------------------------------------------------------------------------

(defmacro define-gobject (gname name
                          (&key (superclass 'object)
                                (export t)
                                interfaces
                                type-initializer)
                          (&rest properties))
  (let ((properties (mapcar #'parse-property properties)))
    `(progn
       (defclass ,name (,@(when (and superclass
                                     (not (eq superclass 'object)))
                            (list superclass))
                        ,@(mapcar #'glib:symbol-for-gtype interfaces))
         (,@(mapcar (lambda (property)
                       (property-to-slot property))
                     properties))
         (:gname . ,gname)
         ,@(when type-initializer
             (list `(:initializer . ,type-initializer)))
         (:metaclass gobject-class))
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setf (glib:symbol-for-gtype ,gname) ',name))
       ,@(when export
           (cons `(export ',name
                          (find-package ,(package-name (symbol-package name))))
                 (mapcar (lambda (property)
                           `(export ',(intern
                                        (symbol-name (property-accessor property))
                                        (symbol-package name))
                                    (find-package
                                      ,(package-name (symbol-package name)))))
                         properties))))))

;;; ----------------------------------------------------------------------------

(defmacro define-ginterface (gname name
                             (&key (superclass 'object)
                                   (export t)
                                   type-initializer)
                             (&rest properties))
  (let ((properties (mapcar #'parse-property properties)))
    `(progn
       (defclass ,name (,@(when (and superclass
                                     (not (eq superclass 'object)))
                            (list superclass)))
         (,@(mapcar (lambda (property)
                      (property-to-slot property))
                    properties))
         (:gname . ,gname)
         ,@(when type-initializer
             (list `(:initializer . ,type-initializer)))
         (:interface-p . t)
         (:metaclass gobject-class))
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setf (glib:symbol-for-gtype ,gname) ',name))
       ,@(when export
           (cons `(export ',name
                          (find-package ,(package-name (symbol-package name))))
                 (mapcar (lambda (property)
                           `(export ',(intern
                                        (symbol-name (property-accessor property))
                                        (symbol-package name))
                                    (find-package
                                      ,(package-name (symbol-package name)))))
                         properties))))))

;;; --- gobject.generating.lisp ------------------------------------------------
