;;; ----------------------------------------------------------------------------
;;; gobject.base.lisp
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

(defvar *current-creating-object* nil)
(defvar *current-object-from-pointer* nil)
(defvar *currently-making-object-p* nil)

;;; ----------------------------------------------------------------------------

;; The implementation of two hashtables to store foreign pointers and the
;; corresponding Lisp objects.

(let ((gobjects-strong-table (make-hash-table :test 'equal))
      (gobjects-weak-table (tg:make-weak-hash-table :test 'equal
                                                    :weakness :value)))

  (glib-init:at-finalize ()
    (clrhash gobjects-weak-table)
    (clrhash gobjects-strong-table)
    (setf *current-creating-object* nil
          *current-object-from-pointer* nil
          *currently-making-object-p* nil))

  ;; Access the hashtables with functions

  (defun get-gobject-for-pointer-strong (ptr)
    (gethash (cffi:pointer-address ptr) gobjects-strong-table))
  (defun (setf get-gobject-for-pointer-strong) (value ptr)
    (setf (gethash (cffi:pointer-address ptr) gobjects-strong-table) value))
  (defun rem-gobject-for-pointer-strong (ptr)
    (remhash (cffi:pointer-address ptr) gobjects-strong-table))

  (defun list-gobject-for-pointer-strong ()
    (iter (for (nil value) in-hashtable gobjects-strong-table)
          (collect value)))

  (defun get-gobject-for-pointer-weak (ptr)
    (gethash (cffi:pointer-address ptr) gobjects-weak-table))
  (defun (setf get-gobject-for-pointer-weak) (value ptr)
    (setf (gethash (cffi:pointer-address ptr) gobjects-weak-table) value))
  (defun rem-gobject-for-pointer-weak (ptr)
    (remhash (cffi:pointer-address ptr) gobjects-weak-table))

  (defun list-gobject-for-pointer-weak ()
    (iter (for (nil value) in-hashtable gobjects-weak-table)
          (collect value)))

  (defun get-gobject-for-pointer (ptr)
    (or (gethash (cffi:pointer-address ptr) gobjects-strong-table)
        (gethash (cffi:pointer-address ptr) gobjects-weak-table)))

  (defun list-gobject-for-pointer ()
    (let ((weak (list-gobject-for-pointer-weak))
          (strong (list-gobject-for-pointer-strong)))
      (values (append strong weak)
              (length strong)
              (length weak)))))

;;; ----------------------------------------------------------------------------
;;; GObjectClass
;;; ----------------------------------------------------------------------------

(cffi:defcstruct object-class
  ;; Class type
  (type-class (:struct type-class))
  ;; Virtual functions
  (construct-properties :pointer)
  (constructor :pointer)
  (set-property :pointer)
  (get-property :pointer)
  (dispose :pointer)
  (finalize :pointer)
  (dispatch-properties-changed :pointer)
  (notify :pointer)
  (constructed :pointer)
  ;; Private
  (pdummy :pointer :count 7))

;;; ----------------------------------------------------------------------------
;;; GObject
;;; ----------------------------------------------------------------------------

(defclass object ()
  ((pointer
    :type (or null cffi:foreign-pointer)
    :initarg :pointer
    :accessor object-pointer
    :initform nil)))

(export 'object)
(export 'object-pointer)

;; Add OBJECT to the global hash table for registered types
(glib-init:at-init ()
  (setf (glib:symbol-for-gtype "GObject") 'object))

;; Abbreviation POINTER for the OBJECT-POINTER slot access function
(defmethod glib:pointer ((instance object))
  (object-pointer instance))

;;; ----------------------------------------------------------------------------

;; GC for weak pointers

(let ((gobject-gc-hooks nil)
      (gobject-gc-hooks-lock (bt:make-recursive-lock "gobject-gc-hooks-lock")))

  (defun activate-gc-hooks ()
    (bt:with-recursive-lock-held (gobject-gc-hooks-lock)
      (when gobject-gc-hooks
        (iter (for pointer in gobject-gc-hooks)
              (%object-remove-toggle-ref pointer
                                         (cffi:callback toggle-notify)
                                         (cffi:null-pointer)))
        (setf gobject-gc-hooks nil)))
    nil)

  (defun register-gobject-for-gc (pointer)
    (bt:with-recursive-lock-held (gobject-gc-hooks-lock)
      (let ((locks-were-present (not (null gobject-gc-hooks))))
        (push pointer gobject-gc-hooks)
        (unless locks-were-present
          (glib:idle-add #'activate-gc-hooks)))))

  (defun dispose-carefully (pointer)
    (let ((out *standard-output*))
      (handler-case
        (register-gobject-for-gc pointer)
        (error (err)
          (format out "Error in DISPOSE-CAREFULLY: ~a~%" err)))))

  (defun get-gobject-gc-hooks ()
   "Returns the list of foreign pointers that have been registered for
    finalization. This function is intended for debugging purposes."
    gobject-gc-hooks))

;;; ----------------------------------------------------------------------------

;; These functions are intended for debugging purposes, but not thorougly
;; tested. Consider to remove these functions!?

(defgeneric release (object)
  (:documentation
   "Manually disposes of the connection between the Lisp OBJECT and the foreign
    pointer. Warning: This function is not thoroughly tested andand may cause
    the code to crash."))

(defmethod release ((object null)))
(defmethod release ((obj object))
  (tg:cancel-finalization obj)
  (let ((ptr (object-pointer obj)))
    (setf (object-pointer obj) nil)
    (dispose-carefully ptr)))

(defun release* (&rest objects)
 "Calls RELEASE on all instances in OBJECTS."
  (declare (dynamic-extent objects))
  (iter (for object in objects)
        (release object)))

(defmacro using ((var &optional (expr var)) &body body)
  `(let ((,var ,expr))
     (unwind-protect
       (progn ,@body)
       (release ,var))))

(defun using-expand (bindings body)
  (if bindings
      (destructuring-bind (var &optional (expr var))
          (glib-sys:mklist (first bindings))
       `(let ((,var ,expr))
          (unwind-protect
            ,(using-expand (rest bindings) body)
            (release ,var))))
      `(progn ,@body)))

(defmacro using* ((&rest bindings) &body body)
  (using-expand bindings body))

;;; ----------------------------------------------------------------------------

;; Functions for converting foreign pointers into Lisp objects.

(defun create-gobject-from-pointer (pointer)
 "Create a Lisp object from POINTER, which is a foreign pointer to the C
  object. This function retrieves the GType from the C instance and determines
  the corresponding Lisp type, which may be a parent type of the C GType."
  (declare (type cffi:foreign-pointer pointer))
  (flet ((get-gobject-cltype (gtype)
             (iter (unless (null gtype))
                   (for cltype = (glib:symbol-for-gtype gtype))
                   (when cltype (return cltype))
                   (setf gtype (type-parent gtype)))))
    (let* ((gtype (type-from-instance pointer))
           (cltype (get-gobject-cltype gtype)))
      (unless cltype
        (error "Type ~a is not a registered Lisp type" (glib:gtype-name gtype)))
      (let ((*current-object-from-pointer* pointer))
        (make-instance cltype :pointer pointer)))))

(defun get-or-create-gobject-for-pointer (pointer)
 "Translate the foreign pointer POINTER into the corresponding Lisp object. If
  no such object exists, create a new Lisp instance. The NULL pointer is
  translated to NIL."
  (declare (type cffi:foreign-pointer pointer))
  (unless (cffi:null-pointer-p pointer)
    (or (get-gobject-for-pointer pointer)
        (create-gobject-from-pointer pointer))))

;;; ----------------------------------------------------------------------------

;; The implementation of the type specifier and parse method for the type
;; transformation between Lisp objects and the corresponding C objects.

(cffi:define-foreign-type foreign-gobject-type ()
  ((subtype :reader foreign-gobject-type-subtype
             :initarg :subtype
             :initform 'object)
   (returnp :reader foreign-gobject-type-returnp
            :initarg :returnp
            :initform nil))
  (:actual-type :pointer))

;; Checks for the :RETURN keyword in the list of ARGS and stores its occurrence
;; in the RETURNP slot of the type specifier. This flag is used for the type
;; specifier of the return value in cases, where the calling function takes
;; ownership of the GObject instance and is responsible for freeing it.
(cffi:define-parse-method object (&rest args)
  (let* ((subtype (first (remove-if #'keywordp args)))
         (flags (remove-if-not #'keywordp args))
         (returnp (not (null (find :return flags)))))
    (make-instance 'foreign-gobject-type
                   :subtype subtype
                   :returnp returnp)))

;; Translates a Lisp object into the foreign pointer that is stored on the
;; object. If OBJECT is already a foreign pointer, the pointer is passed
;; through. Tranlates a NIL value to a NULL pointer. Signals an error if no
;; pointer can be determined.
(defmethod cffi:translate-to-foreign (object (ftype foreign-gobject-type))
  (let (pointer)
    (cond ((null object)
           (cffi:null-pointer))
          ((cffi:pointerp object)
           object)
          ((null (setf pointer (object-pointer object)))
           (error "TRANSLATE-TO-FOREIGN: Object ~a has been disposed" object))
          ((typep object 'object)
           (when (foreign-gobject-type-subtype ftype)
             (assert (typep object (foreign-gobject-type-subtype ftype))
                     nil
                     "TRANSLATE-TO-FOREIGN: Object ~a is not a subtype of ~a"
                     object
                     (foreign-gobject-type-subtype ftype)))
           pointer)
          (t (error "TRANSLATE-TO-FOREIGN: ~a is not translatable as GObject"
                    object)))))

;; Gets the Lisp object for the foreign pointer POINTER from the hashtables of
;; weak or strong pointers. Creates the corresponding Lisp object if it is not
;; available. Checks for the :RETURN flag and,if present, decreases the
;; reference count of the returned object. Returns NIL if POINTER cannot be
;; translated into a Lisp object.
(defmethod cffi:translate-from-foreign (pointer (ftype foreign-gobject-type))
  (declare (type cffi:foreign-pointer pointer))
  (let ((object (get-or-create-gobject-for-pointer pointer)))
    (when (and object
               (foreign-gobject-type-returnp ftype))
      (object-unref (object-pointer object)))
    object))

;;; ----------------------------------------------------------------------------

(defun class-property-type (gtype name &key assert-readable assert-writable)
 "Get the value type for a property NAME for a class of type GTYPE. Using the
  keyword aguments ASSERT-READABLE and ASSERT-WRITABLE, this function checks
  whether the property is readable or writable. It signals an error if this is
  not the case. If these checks are not required, this function is equivalent to
  the call (G:PARAM-SPEC-VALUE-TYPE (G:OBJECT-CLASS-FIND-PROPERTY GTYPE NAME))."
  (let ((pspec (object-class-find-property gtype name)))
    (when pspec
      (let ((flags (cffi:foreign-slot-value pspec '(:struct param-spec) :flags)))
        (when (and assert-readable
                   (null (member :readable flags)))
          (error 'property-unreadable-error
                 :property-name name
                 :class-name (type-name gtype)))
        (when (and assert-writable
                   (not (eq (not (null (member :writable flags)))
                            (null (member :construct-only flags)))))
          (error 'property-unwritable-error
                 :property-name name
                 :class-name (type-name gtype)))
      (param-spec-value-type pspec)))))

;;; ----------------------------------------------------------------------------

(defun call-gobject-constructor (gtype names values &optional types)
 "Calls the g_object_new_with_properties() function to create an instance of
  an object of type GTYPE. The NAMES and VALUES lists contain the names and
  the values of the properties, that are initialized. The optional list TYPES
  contains the value types for the properties."
  (unless types
    (setf types
          (mapcar (lambda (name)
                    (param-spec-value-type
                      (object-class-find-property gtype name)))
                  names)))
  (let ((cnt (length names)))
    (cffi:with-foreign-object (aptr-values '(:struct value) cnt)
      (iter (for i from 0 below cnt)
            (for name in names)
            (for value in values)
            (for type in types)
            ;; FIXME: Workaround because TYPES is filled with NIL values if
            ;; called from CREATE-GOBJECT-FROM-CLASS
            (for type1 = (or type
                             (param-spec-value-type
                               (object-class-find-property gtype name))))
            (for gvalue = (cffi:mem-aptr aptr-values '(:struct value) i))
            (set-gvalue gvalue value type1))
      (unwind-protect
        (glib-sys:with-foreign-string-array (aptr-names names)
          (%object-new-with-properties gtype
                                       cnt
                                       aptr-names
                                       aptr-values))
        (iter (for i from 0 below cnt)
              (for gvalue = (cffi:mem-aptr aptr-values '(:struct value) i))
              (value-unset gvalue))))))

(defun create-gobject-from-class (class initargs)
  (when (gobject-class-interface-p class)
    (error "Trying to create instance of GInterface '~a' (class '~a')"
           (gobject-class-gname class)
           (class-name class)))
  (let (arg-names arg-values arg-types nc-setters nc-arg-values)
    (declare (dynamic-extent arg-names arg-values arg-types
                             nc-setters nc-arg-values))
    (iter (for (arg-name arg-value) on initargs by #'cddr)
          (for slot = (find arg-name
                            (class-slots class)
                            :key 'slot-definition-initargs
                            :test 'member))
          (when (and slot (typep slot 'gobject-effective-slot-definition))
            (typecase slot
              (gobject-prop-effective-slot-definition
                (push (gobject-prop-effective-slot-definition-prop-name slot)
                      arg-names)
                (push arg-value arg-values)
                ;; FIXME: The ARG-TYPES list is always filled with NIL values.
                ;; Because of this, we need a workaround in the
                ;; CALL-GOBJECT-CONSTRUCTOR function
                (push (gobject-effective-slot-definition-prop-type slot)
                      arg-types))
              (gobject-func-effective-slot-definition
                (push (gobject-func-effective-slot-definition-setter-func slot)
                      nc-setters)
                (push arg-value nc-arg-values)))))
    (let ((object (call-gobject-constructor (gobject-class-gname class)
                                            arg-names
                                            arg-values
                                            arg-types)))
      (iter (for fn in nc-setters)
            (for value in nc-arg-values)
            (funcall fn object value))
      object)))

(defmethod make-instance ((class gobject-class) &rest initargs &key pointer)
  (ensure-finalized class)
  (let ((*currently-making-object-p* t))
    (if pointer
        (progn
          (assert (= (length initargs) 2)
                  nil
                  "POINTER can not be combined with other initargs (~A)"
                  initargs)
          (call-next-method))
        (let* ((default-initargs
                (iter (for (arg value) in (class-default-initargs class))
                      (nconcing (list arg value))))
               (effective-initargs (append initargs default-initargs))
               (pointer (create-gobject-from-class class effective-initargs)))
          (apply #'call-next-method class
                 :pointer pointer
                 effective-initargs)))))

;;; ----------------------------------------------------------------------------

;; If object was not created from lisp-side, we should ref it
;; If an object is regular object, we should not ref-sink it
;; If an object is GInitiallyUnowned, then it is created with a floating
;; reference, we should ref-sink it
;; A special case is GtkWindow: we should ref-sink it anyway

(defun should-ref-sink-at-creation (object)
  (let ((result (cond ;; not new objects should be ref_sunk
                      ((equal *current-object-from-pointer*
                              (object-pointer object))
                       t)
                      ;; g_object_new returns objects with ref=1,
                      ;; we should save this ref
                      ((eq object *current-creating-object*)
                       ;; but GInitiallyUnowned objects should be ref_sunk
                       (typep object 'initially-unowned))
                      (t t))))
    result))

(defun register-gobject (object)
  (let ((pointer (object-pointer object)))
    (when (should-ref-sink-at-creation object)
      (%object-ref-sink pointer))
    (setf (get-gobject-for-pointer-strong pointer) object)
    (%object-add-toggle-ref pointer
                            (cffi:callback toggle-notify)
                            (cffi:null-pointer))
    (object-unref pointer)))

;;; ----------------------------------------------------------------------------

(defmethod initialize-instance :around ((obj object) &key)
  (when *currently-making-object-p*
    (setf *currently-making-object-p* t))
  (let ((*current-creating-object* obj))
    (call-next-method)))

(defmethod initialize-instance ((obj object) &rest initargs
                                             &key &allow-other-keys)
  (let ((filtered-initargs (filter-initargs-by-class (class-of obj) initargs)))
    (apply #'call-next-method obj filtered-initargs)))

(defmethod initialize-instance :after ((obj object) &key &allow-other-keys)
  (unless (slot-boundp obj 'pointer)
    (error "INITIALIZE-INIT: Pointer slot is not initialized for ~a" obj))
  (let* ((pointer (object-pointer obj))
         (str (format nil "~a" obj)))
    (tg:finalize obj
                 (lambda ()
                   (handler-case
                     (dispose-carefully pointer)
                     (error (err)
                       (format t "Error in finalizer for ~a: ~a~%" str err))))))
  (register-gobject obj)
  (activate-gc-hooks))

;;; --- End of file gobject.base.lisp ------------------------------------------
