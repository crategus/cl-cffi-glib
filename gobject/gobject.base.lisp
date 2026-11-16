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

(defvar *debug-gobject* nil)

(defvar *current-creating-object* nil)
(defvar *current-object-from-pointer* nil)
(defvar *currently-making-object-p* nil)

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
    (glib-sys:log-for :gobject "in ACTIVATE-GC-HOOKS~%")
    (bt:with-recursive-lock-held (gobject-gc-hooks-lock)
      (when gobject-gc-hooks
        (iter (for pointer in gobject-gc-hooks)
              (%object-remove-toggle-ref pointer
                                         (cffi:callback toggle-notify)
                                         (cffi:null-pointer)))
        (setf gobject-gc-hooks nil)))
    nil)

  (defun register-gobject-for-gc (pointer)
    (glib-sys:log-for :gobject "in REGISTER-GOBJECT-FOR-GC for ~a~%" pointer)
    (bt:with-recursive-lock-held (gobject-gc-hooks-lock)
      (let ((locks-were-present (not (null gobject-gc-hooks))))
        (push pointer gobject-gc-hooks)
        (unless locks-were-present
          (glib:idle-add #'activate-gc-hooks)))))

  (defun dispose-carefully (pointer)
    (glib-sys:log-for :gobject "in DISPOSE-CAREFULLY for ~a~%" pointer)
    (let ((out *standard-output*))
      (handler-case
        (register-gobject-for-gc pointer)
        (error (err)
          (format out "Error in DISPOSE-CAREFULLY: ~a~%" err)))))

  (defgeneric release (object))
  (defmethod release ((object null)))

  (defmethod release ((obj object))
    (glib-sys:log-for :gobject "in RELEASE for ~a~%" obj)
    (tg:cancel-finalization obj)
    (let ((ptr (object-pointer obj)))
      (setf (object-pointer obj) nil)
      (dispose-carefully ptr)))

  (defun get-gobject-gc-hooks ()
    gobject-gc-hooks))

;;; ----------------------------------------------------------------------------

;; Manually frees the Lisp reference to the object. Probably should not be
;; called. object is an instance of g:object

;; Calls release on all objects in objects.
;; objects is a list of instances of g:object

(defun release* (&rest objects)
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

;; If object was not created from lisp-side, we should ref it
;; If an object is regular object, we should not ref-sink it
;; If an object is GInitiallyUnowned, then it is created with a floating
;; reference, we should ref-sink it
;; A special case is GtkWindow: we should ref-sink it anyway

(defun should-ref-sink-at-creation (object)
  (glib-sys:log-for :gobject "in SHOULD-REF-SINK-AT-CREATION ~a~%" object)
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
  (glib-sys:log-for :gobject "in REGISTER-GOBJECT for ~a~%" object)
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
  (glib-sys:log-for :gobject "in INITIALIZE-INSTANCE :around for ~a~%" obj)
  (when *currently-making-object-p*
    (setf *currently-making-object-p* t))
  (let ((*current-creating-object* obj))
    (call-next-method)))

(defmethod initialize-instance ((obj object) &rest initargs
                                             &key &allow-other-keys)
  (glib-sys:log-for :gobject "in INITIALIZE-INSTANCE for ~a (~a)~%" obj initargs)
  (let ((filtered-initargs (filter-initargs-by-class (class-of obj) initargs)))
    (glib-sys:log-for :gobject "   initargs : ~a~%" initargs)
    (glib-sys:log-for :gobject "   filtered : ~a~%" filtered-initargs)
    (apply #'call-next-method obj filtered-initargs)))

(defmethod initialize-instance :after ((obj object) &key &allow-other-keys)
  (glib-sys:log-for :gobject "in INITIALIZE-INSTANCE :after for ~a~%" obj)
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

;;; ----------------------------------------------------------------------------

;; TODO: This function is not used.

(cffi:defcallback gobject-weak-ref-finalized :void
    ((data :pointer) (pointer :pointer))
  (declare (ignore data))
  (rem-gobject-for-pointer-weak pointer)
  (when (get-gobject-for-pointer-strong pointer)
    (warn "GObject at ~A was weak-ref-finalized while still holding lisp-side ~
           strong reference to it"
          pointer))
   (rem-gobject-for-pointer-strong pointer))

;;; ----------------------------------------------------------------------------

;; Create a Lisp object from a C pointer to an existing C object.

(defun create-gobject-from-pointer (pointer)
  (declare (type cffi:foreign-pointer pointer))
  (flet (;; Get the corresponing lisp type for a GType
         (get-gobject-cltype (gtype)
            (iter (unless (null gtype))
                  (for cltype = (glib:symbol-for-gtype gtype))
                  (when cltype (return cltype))
                  (setf gtype (type-parent gtype)))))
    (glib-sys:log-for :gobject "in CREATE-GOBJECT-FROM-POINTER for ~a~%" pointer)
    (let* ((gtype (type-from-instance pointer))
           (cltype (get-gobject-cltype gtype)))
      (unless cltype
        (error "Type ~a is not registered with REGISTER-OBJECT-TYPE"
               (glib:gtype-name gtype)))
      (let ((*current-object-from-pointer* pointer))
        (make-instance cltype :pointer pointer)))))

;; Translate a pointer to the corresponding Lisp object. If a Lisp object does
;; not exist, create the Lisp object.
(defun get-or-create-gobject-for-pointer (pointer)
  (declare (type cffi:foreign-pointer pointer))
  (glib-sys:log-for :gobject "in GET-OR-CREATE-GOBJECT-FOR-POINTER for ~a~%" pointer)
  (unless (cffi:null-pointer-p pointer)
    (or (get-gobject-for-pointer pointer)
        (create-gobject-from-pointer pointer))))

;;; ----------------------------------------------------------------------------

;; Define the type foreign-gobject-type and the type transformation rules.

(cffi:define-foreign-type foreign-gobject-type ()
  ((subtype :reader subtype
             :initarg :subtype
             :initform 'object)
   (returnp :reader foreign-gobject-type-returnp
            :initarg :returnp
            :initform nil))
  (:actual-type :pointer))

(cffi:define-parse-method object (&rest args)
  (let* ((subtype (first (remove-if #'keywordp args)))
         (flags (remove-if-not #'keywordp args))
         (returnp (not (null (find :return flags)))))
    (make-instance 'foreign-gobject-type
                   :subtype subtype
                   :returnp returnp)))

(defmethod cffi:translate-to-foreign (object (type foreign-gobject-type))
  (glib-sys:log-for :gobject "in TRANSLATE-TO-FOREIGN for ~a (~a)~%" object type)
  (let (pointer)
    (cond ((null object)
           (cffi:null-pointer))
          ((cffi:pointerp object)
           object)
          ((null (setf pointer (object-pointer object)))
           (error "TRANSLATE-TO-FOREIGN: Object ~a has been disposed" object))
          ((typep object 'object)
           (when (subtype type)
             (assert (typep object (subtype type))
                     nil
                     "TRANSLATE-TO-FOREIGN: Object ~a is not a subtype of ~a"
                     object
                     (subtype type)))
           pointer)
          (t (error "TRANSLATE-TO-OBJECT: ~a is not translatable as GObject"
                    object)))))

(defmethod cffi:translate-from-foreign (pointer (type foreign-gobject-type))
  (declare (type cffi:foreign-pointer pointer))
  (glib-sys:log-for :gobject "in TRANSLATE-FROM-FOREIGN for ~a (~a)~%" pointer type)
  (let ((object (get-or-create-gobject-for-pointer pointer)))
    (when (and object
               (foreign-gobject-type-returnp type))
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
  (glib-sys:log-for :gobject "in CALL-GOBJECT-CONSTRUCTOR for ~a~%" gtype)
  (unless types
    (setf types
          (mapcar (lambda (name)
                    (param-spec-value-type
                      (object-class-find-property gtype name)))
                  names)))

    (glib-sys:log-for :gobject "    names : ~a~%" names)
    (glib-sys:log-for :gobject "   values : ~a~%" values)
    (glib-sys:log-for :gobject "    types : ~a~%" types)

  (let ((count (length names)))
    (cffi:with-foreign-object (aptr-values '(:struct value) count)
      (iter (for i from 0 below count)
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
                                       count
                                       aptr-names
                                       aptr-values))
        (iter (for i from 0 below count)
              (for gvalue = (cffi:mem-aptr aptr-values '(:struct value) i))
              (value-unset gvalue))))))

(defun create-gobject-from-class (class initargs)
  (glib-sys:log-for :gobject "in CREATE-GOBJECT-FROM-CLASS for ~a (~a)~%" class initargs)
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
            (glib-sys:log-for :gobject "   slot : ~a~%" slot)
            (typecase slot
              (gobject-prop-effective-slot-definition
                (glib-sys:log-for :gobject "    name : ~a~%"
                                  (gobject-prop-effective-slot-definition-prop-name slot))
                (push (gobject-prop-effective-slot-definition-prop-name slot)
                      arg-names)
                (push arg-value arg-values)
                ;; FIXME: The ARG-TYPES list is always filled with NIL values.
                ;; Because of this, we need a workaround in the
                ;; CALL-GOBJECT-CONSTRUCTOR function
                (glib-sys:log-for :gobject "   gtype : ~a~%"
                                  (gobject-effective-slot-definition-prop-type slot))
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
  (glib-sys:log-for :gobject "in MAKE-INSTANCE for ~a (~a)~%" class initargs)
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

;;; --- End of file gobject.base.lisp ------------------------------------------
