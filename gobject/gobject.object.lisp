;;; ----------------------------------------------------------------------------
;;; gobject.object.lisp
;;;
;;; The documentation in this file is taken from the GObject Reference Manual
;;; version 2.90 and modified to document the Lisp binding to the GObject
;;; library, see <http://www.gtk.org>. The API documentation for the Lisp
;;; binding is available at <http://www.crategus.com/books/cl-cffi-gtk4/>.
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
;;;
;;; GObject
;;;
;;;     The base object type
;;;
;;; Types and Values
;;;
;;;     GObject
;;;     GObjectClass
;;;     GInitiallyUnowned
;;;
;;;     GObjectConstructParam                              not implemented
;;;     GParameter                                         not implemented
;;;
;;;     GCallback
;;;     GToggleNotify
;;;     GDestroyNotify
;;;
;;;     G_TYPE_IS_OBJECT
;;;     G_IS_OBJECT
;;;
;;; Constructors
;;;
;;;     g_object_new
;;;     g_object_new_valist                                 not implemented
;;;     g_object_new_with_properties                        not exported
;;;     g_object_newv                                       not implemented
;;;
;;; Instance methods
;;;
;;;     g_object_ref
;;;     g:object-ref-count                                  Lisp extension
;;;     g_object_unref
;;;     g_object_ref_sink                                   not exported
;;;     g_object_take_ref                                   not implemented
;;;
;;;     g_object_is_floating                                not implemented
;;;     g_object_force_floating                             not implemented
;;;
;;;     g_object_add_toggle_ref                             not exported
;;;     g_object_remove_toggle_ref                          not exported
;;;
;;;     g_object_notify
;;;     g_object_notify_by_pspec                            not implemented
;;;     g_object_freeze_notify
;;;     g_object_thaw_notify
;;;
;;;     g_object_get_data
;;;     g_object_set_data
;;;     g_object_dup_data                                   not implemented
;;;     g_object_steal_data                                 not implemented
;;;     g_object_set_data_full
;;;     g_object_replace_data                               not implemented
;;;
;;;     g_object_get_qdata                                  not implemented
;;;     g_object_set_qdata                                  not implemented
;;;     g_object_dup_qdata                                  not implemented
;;;     g_object_steal_qdata                                not implemented
;;;     g_object_set_qdata_full                             not implemented
;;;     g_object_replace_qdata                              not implemented
;;;
;;;     g_object_set_property
;;;     g_object_get_property
;;;
;;;     g_object_weak_ref                                   not implemented
;;;     g_object_weak_unref                                 not implemented
;;;     g_object_add_weak_pointer                           not implemented
;;;     g_object_remove_weak_pointer                        not implemented
;;;
;;;     g_object_connect                                    not implemented
;;;     g_object_disconect                                  not implemented
;;;
;;;     g_object_get                                        not implemented
;;;     g_object_set                                        not implemented
;;;     g_object_getv                                       not implemented
;;;     g_object_setv                                       not implemented
;;;     g_object_get_valist                                 not implemented
;;;     g_object_set_valist                                 not implemented
;;;
;;;     g_object_run_dispose                                not implemented
;;;     g_object_watch_closure                              not implemented
;;;
;;; Class methods
;;;
;;;     g_object_class_install_property                     not exported
;;;     g_object_class_install_properties                   not implemented
;;;     g_object_class_find_property
;;;     g_object_class_list_properties
;;;     g_object_class_override_property                    not implemented
;;;
;;; Functions
;;;
;;;     g_object_interface_install_property                 not implemented
;;;     g_object_interface_find_property
;;;     g_object_interface_list_properties
;;;
;;;     g_object_compat_control                             not implemented
;;;
;;; Signals
;;;
;;;     notify
;;;
;;; Object Hierarchy
;;;
;;;     GObject
;;;     ├── GBinding
;;;     ├── GInitiallyUnowned
;;;     ╰── GTypeModule
;;; ----------------------------------------------------------------------------

(in-package :gobject)

;;; ----------------------------------------------------------------------------
;;; GObject
;;; ----------------------------------------------------------------------------

;; The definition is contained in gobject.base.lisp

#+liber-documentation
(setf (documentation 'object 'type)
 "@version{2026-11-15}
  @begin{short}
    The @class{g:object} class is the fundamental type providing the common
    attributes and methods for all object types in GTK, Pango and other
    libraries.
  @end{short}
  The @class{g:object} class provides methods for object construction and
  destruction, property access methods, and signal support.
  @begin[Lisp Implementation]{dictionary}
    In the Lisp implementation the @slot[g:object]{pointer} slot holds the
    foreign pointer to the C instance of the object.
  @end{dictionary}
  @begin[Signal Details]{dictionary}
    @begin[object::notify]{signal}
      @begin{pre}
lambda (object pspec)    :no-hooks
      @end{pre}
      @begin[code]{simple-table}
        @entry[object]{The @class{g:object} instance that received the signal.}
        @entry[pspec]{The @symbol{g:param-spec} instance for the property that
          has changed.}
      @end{simple-table}
      The signal is emitted on an object when one of its properties has been
      changed. Note that getting this signal does not guarantee that the
      value of the property has actually changed, it may also be emitted when
      the setter for the property is called to reinstate the previous value.
      This signal is typically used to obtain change notification for a single
      property, by specifying the property name as a detail in the
      @fun{g:signal-connect} function call, like this:
      @begin{pre}
(g:signal-connect switch \"notify::active\"
   (lambda (widget pspec)
     (declare (ignore pspec))
     (if (gtk:switch-active widget)
         (setf (gtk:label-label label) \"The Switch is ON\")
         (setf (gtk:label-label label) \"The Switch is OFF\"))))
      @end{pre}
      It is important to note that you must use canonical parameter names as
      detail strings for the notify signal.
    @end{signal}
  @end{dictionary}
  @see-constructor{g:object-new}
  @see-slot{g:object-pointer}
  @see-symbol{g:object-class}
  @see-macro{gobject:define-gobject-subclassing}")

;;; ----------------------------------------------------------------------------
;;; Property and Accessor details
;;; ----------------------------------------------------------------------------

;;; --- g:object-pointer -------------------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "pointer" 'object) t)
 "Holds a foreign pointer to the C instance of a @code{GObject}.")

#+liber-documentation
(setf (liber:alias-for-function 'object-pointer)
      "Accessor"
      (documentation 'object-pointer 'function)
 "@version{2026-11-15}
  @syntax{(g:object-pointer object) => pointer}
  @argument[object]{a @class{g:object} instance}
  @argument[pointer]{a foreign pointer to the C instance of @arg{object}}
  @begin{short}
    The accessor for the @slot[g:object]{pointer} slot of the @class{g:object}
    class returns the foreign C pointer of a @class{g:object} instance.
  @end{short}
  @begin[Examples]{dictionary}
    @begin{pre}
(setq label (make-instance 'gtk:label)) => #<GTK:LABEL {E2DB181@}>
(g:object-pointer label) => #.(SB-SYS:INT-SAP #X081BDAE0)
    @end{pre}
  @end{dictionary}
  @see-class{g:object}")

;;; ----------------------------------------------------------------------------
;;; GObjectClass
;;; ----------------------------------------------------------------------------

;; The defintion is contained in gobject.base.lisp

#+liber-documentation
(setf (liber:alias-for-symbol 'object-class)
      "CStruct"
      (liber:symbol-documentation 'object-class)
 "@version{2026-11-01}
  @begin{declaration}
(cffi:defcstruct object-class
  ;; Class type
  (type-class (:struct type-class))
  ;; Private
  (construct-properties :pointer)
  ;; Virtual methods
  (constructor  (g:object
                 (type g:type-t)
                 (n-construct-properties :uint)
                 (construct-properties :pointer)))
  (set-property (:void
                 (object g:object)
                 (property-id :uint)
                 (value (:pointer (:struct g:value)))
                 (pspec g:param-spec)))
  (get-property (:void
                 (object g:object)
                 (property-id :uint)
                 (value (:pointer (:struct g:value)))
                 (pspec g:param-spec)))
  (dispose      (:void (object g:object)))
  (finalize     (:void (object g:object)))
  (dispatch-properties-changed
                (:void
                 (object g:object)
                 (n-pspecs :uint)
                 (pspecs (:pointer g:param-spec))))
  (notify       (:void (object g:object) (pspec g:param-spec)))
  (constructed  (:void (object g:object))))
  ;; Private
  (pdummy :pointer :count 7))
  @end{declaration}
  @begin{values}
    @begin[code]{simple-table}
      @entry[type-class]{The parent class.}
      @entry[constructor]{The @code{constructor} virtual method is called to
        complete the object initialization after all the construction properties
        are set. The first thing a method implementation must do is chain up to
        the @code{constructor} method of the parent class. Overriding the
        @code{constructor} method should be rarely needed, for example, to
        handle construct properties, or to implement singletons.}
      @entry[set-property]{The generic setter for all properties of this type.
        Should be overridden for every type with properties. If implementations
        of the @code{set-property} method do not emit property change
        notification explicitly, this will be done implicitly by the type
        system. However, if the notify signal is emitted explicitly, the type
        system will not emit it a second time.}
      @entry[get-property]{The generic getter for all properties of this type.
        Should be overridden for every type with properties.}
      @entry[dispose]{The @code{dispose} virtual method is supposed to drop all
        references to other objects, but keep the instance otherwise intact, so
        that client method invocations still work. It may be run multiple times
        (due to reference loops). Before returning, the @code{dispose} method
        should chain up to the dispose method of the parent class.}
      @entry[finalize]{Instance finalization function, should finish the
        finalization of the instance begun in the @code{dispose} method and
        chain up to the @code{finalize} method of the parent class.}
      @entry[dispatch-properties-changed]{Emits property change notification
        for a bunch of properties. Overriding the
        @code{dispatch-properties-changed} method should be rarely needed.}
      @entry[notify]{The class closure for the @sig[g:object]{notify} signal.}
      @entry[constructed]{The @code{constructed} virtual method is called as the
        final step of the object creation process. At the point of the call, all
        construction properties have been set on the object. The purpose of this
        call is to allow for object initialisation steps that can only be
        performed after construction properties have been set. Implementors of
        the @code{constructed} method should chain up to the @code{constructed}
        method of their parent class to allow it to complete its
        initialisation.}
    @end{simple-table}
  @end{values}
  @begin{short}
    The class structure for the @class{g:object} class.
  @end{short}
  @begin[Notes]{dictionary}
    The @symbol{g:object-class} structure is used internally to implement the
    Lisp API. The main purpose for the Lisp API user is to use the size of the
    @symbol{g:object-class} structure and the documentation to implement virtual
    method tables for subclasses of the @class{g:object} class.
  @end{dictionary}
  @begin[Examples]{dictionary}
    This is the installation of a virtual method table for an object class.
    The @code{dispose} and @code{finalize} virtual methods are overridden with
    the @code{my-object-dispose-impl} and @code{my-object-finalize-impl}
    methods, respectively. The @code{:after} keyword means that the new methods
    are chained up and called after the default implementation.
    @begin{pre}
(gobject:define-gobject-subclass \"MyObject\" my-object
  (:superclass g:object
   :export nil
   :interfaces ())
  nil)

(gobject:define-vtable (\"MyObject\" my-object)
  ;; Class type
  (:skip type-class (:pointer (:struct g:type-class)))
  ;; Private
  (:skip construct-properties :pointer)
  ;; Virtual functions
  (:skip constructor :pointer)
  (:skip set-property :pointer)
  (:skip get-property :pointer)
  (dispose (:void (object (g:object my-object))) :chained :after)
  (finalize (:void (object (g:object my-object))) :chained :after)
  (:skip dispatch-properties-changed :pointer)
  (:skip notify :pointer)
  (:skip constructed :pointer))

(defmethod my-object-dispose-impl ((object my-object))
  ... )

(defmethod my-object-finalize-impl ((object my-object))
  ... )
    @end{pre}
  @end{dictionary}
  @see-class{g:object}
  @see-macro{gobject:define-gobject-subclass}
  @see-macro{gobject:define-vtable}")

(export 'object-class)

;;; ----------------------------------------------------------------------------
;;; GInitiallyUnowned
;;; ----------------------------------------------------------------------------

(define-gobject "GInitiallyUnowned" initially-unowned
  (:superclass object
   :export t
   :interfaces ()
   :type-initializer "g_initially_unowned_get_type")
  nil)

#+liber-documentation
(setf (documentation 'initially-unowned 'type)
 "@version{2025-12-21}
  @begin{short}
    Base class that has initial \"floating\" reference.
  @end{short}
  The only difference between the @class{g:object} class and this class is that
  the initial reference of a GInitiallyUnowned instance is flagged as a
  \"floating\" reference. This means that it is not specifically claimed to be
  \"owned\" by any code portion. The main motivation for providing floating
  references is C convenience.

  Since floating references are useful almost exclusively for C convenience,
  language bindings that provide automated reference and memory ownership
  maintenance (such as smart pointers or garbage collection) should not expose
  floating references in their API.

  The Lisp API does not provide any functionality for GInitiallyUnowned
  instances. This class is only provided for internal use and to document the
  class hierarchy.
  @see-class{g:object}")

(export 'initially-unowned)

;;; ----------------------------------------------------------------------------
;;; G_TYPE_IS_OBJECT
;;; ----------------------------------------------------------------------------

(defun type-is-object (gtype)
 #+liber-documentation
 "@version{2024-12-14}
  @argument[gtype]{a @class{g:type-t} type ID to check}
  @begin{return}
    @em{False} or @em{true}, indicating whether the @arg{gtype} argument is a
    @code{\"GObject\"} type.
  @end{return}
  @begin{short}
    Checks if the passed in type ID is a @code{\"GObject\"} type or derived
    from it.
  @end{short}
  @begin[Examples]{dictionary}
    @begin{pre}
(g:type-is-object \"GtkLabel\") => T
(g:type-is-object \"GtkActionable\") => NIL
(g:type-is-object \"gboolean\") => NIL
(g:type-is-object \"unknown\") => NIL
(g:type-is-object nil) => NIL
    @end{pre}
  @end{dictionary}
  @see-class{g:type-t}"
  (and (not (type-is-a gtype (glib:gtype "GInterface")))
       (type-is-a gtype (glib:gtype "GObject"))))

(export 'type-is-object)

;;; ----------------------------------------------------------------------------
;;; G_IS_OBJECT
;;; ----------------------------------------------------------------------------

(defun is-object (object)
 #+liber-documentation
 "@version{2024-12-14}
  @argument[object]{a valid @symbol{g:type-instance} instance to check}
  @begin{short}
    Checks whether the @arg{object} argument is of @code{\"GObject\"} type
    or derived from it.
  @end{short}
  @begin[Examples]{dictionary}
    @begin{pre}
(g:is-object (make-instance 'gtk-button)) => T
    @end{pre}
  @end{dictionary}
  @see-class{g:object}
  @see-symbol{g:type-instance}"
  (type-check-instance-type object (glib:gtype "GObject")))

(export 'is-object)

;;; ----------------------------------------------------------------------------
;;; g_object_new
;;; ----------------------------------------------------------------------------

(defun object-new (gtype &rest args)
 #+liber-documentation
 "@version{2025-06-21}
  @argument[gtype]{a @class{g:type-t} type ID for the @class{g:object} subtype
    to instantiate}
  @argument[args]{pairs of a property keyword and value}
  @begin{short}
    Creates a new instance of a @class{g:object} subtype and sets its
    properties.
  @end{short}
  Construction parameters which are not explicitly specified are set to their
  default values.
  @begin[Note]{dictionary}
    In the Lisp implementation this function calls the @code{make-instance}
    method to create the new instance.
  @end{dictionary}
  @begin[Examples]{dictionary}
    @begin{pre}
(g:object-new \"GtkButton\" :label \"text\" :margin 6)
=> #<GTK:BUTTON {D941381@}>
    @end{pre}
    This is equivalent to:
    @begin{pre}
(make-instance 'gtk:button :label \"text\" :margin 6)
=> #<GTK:BUTTON {D947381@}>
    @end{pre}
  @end{dictionary}
  @see-class{g:object}
  @see-class{g:type-t}"
  (let ((symbol (glib:symbol-for-gtype gtype)))
    (apply 'make-instance symbol args)))

(export 'object-new)

;;; ----------------------------------------------------------------------------
;;; g_object_new_with_properties                            not exported
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("g_object_new_with_properties" %object-new-with-properties)
    :pointer
  (gtype type-t)
  (n-properties :uint)
  (names :pointer)
  (values :pointer))

;;; ----------------------------------------------------------------------------
;;; g_object_ref
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("g_object_ref" object-ref) object
 #+liber-documentation
 "@version{2024-12-14}
  @argument[object]{a @class{g:object} instance}
  @return{The same @class{g:object} instance.}
  @short{Increases the reference count of @arg{object}.}
  @see-class{g:object}
  @see-function{g:object-ref-count}
  @see-function{g:object-unref}"
  (object object))

(export 'object-ref)

;;; ----------------------------------------------------------------------------
;;; g:object-ref-count
;;; ----------------------------------------------------------------------------

;; Only used for the g:object-ref-count implementation
(cffi:defcstruct %object
  (:type-instance (:pointer (:struct type-instance)))
  (:ref-count :uint)
  (:data :pointer))

(defun object-ref-count (object)
 #+liber-documentation
 "@version{2025-09-27}
  @argument[object]{a @class{g:object} instance}
  @return{The integer for the reference count of @arg{object}.}
  @short{Returns the reference count of the object.}
  @begin[Notes]{dictionary}
    This function is a Lisp extension. It can be used in test files to check
    the number of references for objects.
  @end{dictionary}
  @see-class{g:object}
  @see-function{g:object-ref}"
  (let ((pointer (if (cffi:pointerp object)
                     object
                     (object-pointer object))))
    (cffi:foreign-slot-value pointer '(:struct %object) :ref-count)))

(export 'object-ref-count)

;;; ----------------------------------------------------------------------------
;;; g_object_unref
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("g_object_unref" object-unref) :void
 #+liber-documentation
 "@version{2024-12-14}
  @argument[object]{a @class{g:object} instance}
  @begin{short}
    Decreases the reference count of @arg{object}.
  @end{short}
  When its reference count drops to 0, the object is finalized.
  @see-class{g:object}
  @see-function{g:object-ref}"
  (object object))

(export 'object-unref)

;;; ----------------------------------------------------------------------------
;;; g_object_ref_sink                                       not exported
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("g_object_ref_sink" %object-ref-sink) :pointer
  (object :pointer))

;;; ----------------------------------------------------------------------------
;;; GToggleNotify                                           not exported
;;; ----------------------------------------------------------------------------

(cffi:defcallback toggle-notify :void
    ((data :pointer)
     (object :pointer)
     (is-last-ref :boolean))
  (declare (ignore data))
  (glib-sys:log-for :gobject "in TOGGLE-NOTIFY for ~a (~a)~%" object is-last-ref)
  (if is-last-ref
      (let ((obj (get-gobject-for-pointer-strong object)))
        (glib-sys:log-for :gobject "   obj : ~a~%" obj)
        (if obj
            (progn
              (rem-gobject-for-pointer-strong object)
              (setf (get-gobject-for-pointer-weak object) obj))
            (warn "G:TOGGLE-NOTIFY - ~a at ~a has no Lisp side (strong) reference"
                  (type-name (type-from-instance object))
                  object)))
      (let ((obj (get-gobject-for-pointer-weak object)))
        (glib-sys:log-for :gobject "   obj : ~a~%" obj)
        (unless obj
          (warn "G:TOGGLE-NOTIFY - ~a at ~a has no Lisp side (weak) reference"
                (type-name (type-from-instance object))
                object))
        (rem-gobject-for-pointer-weak object)
        (setf (get-gobject-for-pointer-strong object) obj))))

;;; ----------------------------------------------------------------------------
;;; g_object_add_toggle_ref                                 not exported
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("g_object_add_toggle_ref" %object-add-toggle-ref) :void
  (object :pointer)
  (notify :pointer)
  (data :pointer))

;;; ----------------------------------------------------------------------------
;;; g_object_remove_toggle_ref                              not exported
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("g_object_remove_toggle_ref" %object-remove-toggle-ref) :void
  (object :pointer)
  (notify :pointer)
  (data :pointer))

;;; ----------------------------------------------------------------------------
;;; g_object_notify
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("g_object_notify" object-notify) :void
 #+liber-documentation
 "@version{2025-06-22}
  @argument[object]{a @class{g:object} instance}
  @argument[name]{a string for the name of a property installed on the class
    of @arg{object}}
  @begin{short}
    Emits a @sig[g:object]{notify} signal for the property on the object.
  @end{short}
  @see-class{g:object}"
  (object object)
  (name :string))

(export 'object-notify)

;;; ----------------------------------------------------------------------------
;;; g_object_freeze_notify
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("g_object_freeze_notify" object-freeze-notify) :void
 #+liber-documentation
 "@version{2025-06-22}
  @argument[object]{a @class{g:object} instance}
  @begin{short}
    Increases the freeze count on the object.
  @end{short}
  If the freeze count is non-zero, the emission of @sig[g:object]{notify}
  signals on the object is stopped. The signals are queued until the freeze
  count is decreased to zero. This is necessary for accessors that modify
  multiple properties to prevent premature notification while the object is
  still being modified.
  @see-class{g:object}
  @see-function{g:object-thaw-notify}"
  (object object))

(export 'object-freeze-notify)

;;; ----------------------------------------------------------------------------
;;; g_object_thaw_notify
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("g_object_thaw_notify" object-thaw-notify) :void
 #+liber-documentation
 "@version{2025-06-22}
  @argument[object]{a @class{g:object} instance}
  @begin{short}
    Reverts the effect of a previous call to the @fun{g:object-freeze-notify}
    function.
  @end{short}
  The freeze count is decreased on the object and when it reaches zero, all
  queued @sig[g:object]{notify} signals are emitted. It is an error to call
  this function when the freeze count is zero.
  @see-class{g:object}
  @see-function{g:object-freeze-notify}"
  (object object))

(export 'object-thaw-notify)

;;; ----------------------------------------------------------------------------
;;; g_object_get_data
;;; g_object_set_data
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("g_object_set_data" %object-set-data) :void
  (object object)
  (key :string)
  (data :pointer))

(defun (setf object-data) (data object key)
  (let ((ptr (%object-get-data object key)))
    (cond ((null data)
           ;; Remove data and free the stable-poiner
           (%object-set-data object key (cffi:null-pointer))
           (when (not (cffi:null-pointer-p ptr))
             (glib:free-stable-pointer ptr)))
          ((cffi:null-pointer-p ptr)
           (setf ptr (glib:allocate-stable-pointer data))
           (%object-set-data object key ptr))
          (t
           (setf (glib:get-stable-pointer-value ptr) data)
           (%object-set-data object key ptr)))
    data))

(cffi:defcfun ("g_object_get_data" %object-get-data) :pointer
  (object object)
  (key :string))

(defun object-data (object key)
 #+liber-documentation
 "@version{2025-06-21}
  @syntax{(g:object-data object key) => data}
  @syntax{(setf (g:object-data object key) data)}
  @argument[object]{a @class{g:object} instance containing the associations}
  @argument[key]{a string for the name of the key}
  @argument[data]{any Lisp object as data to associate with that key}
  @begin{short}
    Each object carries around a table of associations from strings to pointers.
  @end{short}
  The @fun{g:object-data} function gets a named field from the objects table of
  associations. The @setf{g:object-data} function sets an association. If the
  object already had an association with that name, the old association will be
  destroyed.
  @begin[Examples]{dictionary}
    @begin{pre}
(defvar item (make-instance 'g:menu-item)) => ITEM
;; Set an integer
(setf (g:object-data item \"prop\") 123) => 123
(g:object-data item \"prop\") => 123
;; Set a Lisp list
(setf (g:object-data item \"prop\") '(a b c)) => (A B C)
(g:object-data item \"prop\") => (A B C)
;; Set a GObject
(setf (g:object-data item \"prop\") (make-instance 'g:menu-item))
=> #<GIO:MENU-ITEM {1001AAA263@}>
(g:object-data item \"prop\")
=> #<GIO:MENU-ITEM {1001AAA263@}>
;; Clear the association
(setf (g:object-data item \"prop\") nil) => nil
(g:object-data item \"prop\") => nil
    @end{pre}
  @end{dictionary}
  @see-class{g:object}"
  (let ((ptr (%object-get-data object key)))
    (when (not (cffi:null-pointer-p ptr))
      (glib:get-stable-pointer-value ptr))))

(export 'object-data)

;;; ----------------------------------------------------------------------------
;;; GDestroyNotify
;;; ----------------------------------------------------------------------------

(cffi:defcallback destroy-notify :void
    ((data :pointer))
  (let ((func (glib:get-stable-pointer-value data)))
    (declare (type function func))
    (unwind-protect
      (funcall func)
      (glib:free-stable-pointer data))))

#+liber-documentation
(setf (liber:alias-for-symbol 'destroy-notify)
      "Callback"
      (liber:symbol-documentation 'destroy-notify)
 "@version{2024-12-14}
  @syntax{lambda ()}
  @begin{short}
    Specifies the type of function which is called when a data element is
    destroyed.
  @end{short}
  The callback function takes no argument and has no return value.
  See the @fun{g:object-set-data-full} function for an example.
  @see-function{g:object-set-data-full}")

(export 'destroy-notify)

;;; ----------------------------------------------------------------------------
;;; g_object_set_data_full
;;; ----------------------------------------------------------------------------

;; TODO: Improve the documentation. We dot not store data, but a pointer
;; to a callback function.

(cffi:defcfun ("g_object_set_data_full" %object-set-data-full) :void
  (object object)
  (key :string)
  (data :pointer)
  (destroy :pointer))

(defun object-set-data-full (object key func)
 #+liber-documentation
 "@version{2025-03-01}
  @argument[object]{a @class{g:object} instance containing the associations}
  @argument[key]{a string for the name of the key}
  @argument[func]{a @symbol{g:destroy-notify} callback function}
  @begin{short}
    Like the @fun{g:object-data} function except it adds notification for
    when the association is destroyed, either by setting it to a different
    value or when the object is destroyed.
  @end{short}
  @begin[Examples]{dictionary}
    Set a destroy notify callback function for a window. This function is
    called when the window is destroyed or when the data is set to @code{nil}.
    @begin{pre}
(g:object-set-data-full window \"about\"
                        (lambda ()
                          (gtk:window-destroy about)))
    @end{pre}
  @end{dictionary}
  @see-class{g:object}
  @see-symbol{g:destroy-notify}
  @see-function{g:object-data}"
  (%object-set-data-full object
                         key
                         (glib:allocate-stable-pointer func)
                         (cffi:callback destroy-notify)))

(export 'object-set-data-full)

;;; ----------------------------------------------------------------------------
;;; g_object_set_property
;;; g_object_get_property
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("g_object_set_property" %object-set-property) :void
  (object object)
  (name :string)
  (value (:pointer (:struct value))))

(defun (setf object-property) (value object name &optional gtype)
  (unless gtype
    (setf gtype
          (class-property-type (type-from-instance object)
                               name
                               :assert-writable t)))
  (with-value (gvalue gtype value)
    (%object-set-property object name gvalue))
  value)

(cffi:defcfun ("g_object_get_property" %object-get-property) :void
  (object object)
  (name :string)
  (value (:pointer (:struct value))))

(defun object-property (object name &optional gtype)
 #+liber-documentation
 "@version{2025-09-27}
  @syntax{(g:object-property object name gtype) => value}
  @syntax{(setf (g:object-property object name gtype) value)}
  @argument[object]{a @class{g:object} instance}
  @argument[name]{a string for the name of the property}
  @argument[gtype]{an optional @class{g:type-t} type ID for the property}
  @argument[value]{a value for the property}
  @short{Gets or sets the property of an object.}
  @begin[Examples]{dictionary}
    Setting and retrieving the
    @slot[gtk:settings]{gtk-application-prefer-dark-theme} setting.
    @begin{pre}
(defvar settings (gtk:settings-default))
=> SETTINGS
(setf (g:object-property settings \"gtk-application-prefer-dark-theme\") t)
=> T
(g:object-property settings \"gtk-application-prefer-dark-theme\")
=> T
    @end{pre}
  @end{dictionary}
  @see-class{g:object}
  @see-class{g:type-t}"
  (restart-case
    (unless gtype
      (setf gtype
            (class-property-type (type-from-instance object)
                                 name
                                 :assert-readable t)))
    (return-nil () (return-from object-property nil)))
  (with-value (gvalue gtype)
    (%object-get-property object name gvalue)
    (get-gvalue gvalue gtype)))

(export 'object-property)

;;; ----------------------------------------------------------------------------
;;; g_object_class_install_property                         not exported
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("g_object_class_install_property" %object-class-install-property)
    :void
  (class (:pointer (:struct object-class)))
  (property-id :uint)
  (pspec (:pointer (:struct param-spec))))

;;; ----------------------------------------------------------------------------
;;; g_object_class_find_property
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("g_object_class_find_property" %object-class-find-property)
    (:pointer (:struct param-spec))
  (class (:pointer (:struct object-class)))
  (name :string))

(defun object-class-find-property (gtype name)
 #+liber-documentation
 "@version{2026-11-14}
  @argument[gtype]{a @class{g:type-t} type ID for an object class type}
  @argument[name]{a string for the name of the property to look up}
  @begin{return}
    The @symbol{g:param-spec} instance for the property, or @code{nil} if
    the object class does not have a property of that name or @arg{gtype} type
    ID is not a @code{\"GObject\"} type.
  @end{return}
  @begin{short}
    Looks up the @symbol{g:param-spec} instance for a property of an object
    class type.
  @end{short}
  Returns @code{nil} if the @arg{gtype} type ID is not a @code{\"GObject\"}
  type.
  @begin[Examples]{dictionary}
    Get the @symbol{g:param-spec} instance for the @slot[g:simple-action]{name}
    property of the @class{g:simple-action} object.
    @begin{pre}
(setq pspec (g:object-class-find-property \"GSimpleAction\" \"name\"))
=> #.(SB-SYS:INT-SAP #X560E17A46220)
(g:param-spec-name pspec) => \"name\"
(g:param-spec-type pspec) => #<GTYPE :name \"GParamString\" :id 94618525293072>
(g:param-spec-value-type pspec) => #<GTYPE :name \"gchararray\" :id 64>
    @end{pre}
  @end{dictionary}
  @see-class{g:object}
  @see-class{g:type-t}
  @see-symbol{g:param-spec}
  @see-function{g:object-class-list-properties}"
  (when (type-is-object gtype)
    (let ((class (type-class-ref gtype)))
      (unwind-protect
        (let ((pspec (%object-class-find-property class name)))
          (unless (cffi:null-pointer-p pspec)
             pspec))
        (type-class-unref class)))))

(export 'object-class-find-property)

;;; ----------------------------------------------------------------------------
;;; g_object_class_list_properties
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("g_object_class_list_properties" %object-class-list-properties)
    (:pointer (:pointer (:struct param-spec)))
  (class (:pointer (:struct object-class)))
  (n-props (:pointer :uint)))

(defun object-class-list-properties (gtype)
 #+liber-documentation
 "@version{2024-12-14}
  @argument[gtype]{a @class{g:type-t} type ID of an object class}
  @return{The list of @symbol{g:param-spec} instances.}
  @begin{short}
    Gets a list of @symbol{g:param-spec} instances for all properties of an
    object class type.
  @end{short}
  Signals an error if the @arg{gtype} type ID is not a @code{\"GObject\"} type.
  @begin[Examples]{dictionary}
    @begin{pre}
(mapcar #'g:param-spec-name
        (g:object-class-list-properties \"GApplication\"))
=> (\"application-id\" \"flags\" \"resource-base-path\" \"is-registered\"
    \"is-remote\" \"inactivity-timeout\" \"action-group\" \"is-busy\")
    @end{pre}
  @end{dictionary}
  @see-class{g:object}
  @see-class{g:type-t}
  @see-symbol{g:param-spec}
  @see-function{g:object-class-find-property}"
  (assert (type-is-object gtype)
          nil
          "G:OBJECT-CLASS-LIST-PROPERTIES: ~a is not a GObject" gtype)
  (let ((class (type-class-ref gtype)))
    (unwind-protect
      (cffi:with-foreign-object (n-props :uint)
        (let ((pspecs (%object-class-list-properties class n-props)))
          (unwind-protect
            (iter (for count from 0 below (cffi:mem-ref n-props :uint))
                  (for pspec = (cffi:mem-aref pspecs :pointer count))
                  (collect pspec))
          (glib:free pspecs))))
      (type-class-unref class))))

(export 'object-class-list-properties)

;;; ----------------------------------------------------------------------------
;;; g_object_interface_find_property
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("g_object_interface_find_property"
               %object-interface-find-property) (:pointer (:struct param-spec))
  (iface (:pointer (:struct type-interface)))
  (name :string))

(defun object-interface-find-property (gtype name)
 #+liber-documentation
 "@version{2025-06-21}
  @argument[gtype]{a @class{g:type-t} type ID for an interface type}
  @argument[name]{a string for the name of a property to lookup}
  @begin{return}
    The @symbol{g:param-spec} instance for the property of the interface type
    with, or @code{nil} if no such property exists.
  @end{return}
  @begin{short}
    Find the @symbol{g:param-spec} instance with the given property name for
    an interface type.
  @end{short}
  Signals an error if the @arg{gtype} type ID is not an @code{\"GInterface\"}
  type.
  @begin[Examples]{dictionary}
    @begin{pre}
(g:object-interface-find-property \"GAction\" \"name\")
=> #.(SB-SYS:INT-SAP #X55A6D24988C0)
(g:param-spec-name *)
=> \"name\"
(g:object-interface-find-property \"GAction\" \"unknown\")
=> NIL
    @end{pre}
  @end{dictionary}
  @see-class{g:type-t}
  @see-symbol{g:param-spec}"
  (assert (type-is-interface gtype)
          nil
          "G:OBJECT-INTERFACE-FIND-PROPERTY: ~a is not a GInterface type"
          gtype)
  (let ((iface (type-default-interface-ref gtype)))
    (unwind-protect
      (let ((pspec (%object-interface-find-property iface name)))
        (unless (cffi:null-pointer-p pspec)
          pspec))
      (type-default-interface-unref iface))))

(export 'object-interface-find-property)

;;; ----------------------------------------------------------------------------
;;; g_object_interface_list_properties
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("g_object_interface_list_properties"
               %object-interface-list-properties)
    (:pointer (:struct param-spec))
  (iface (:pointer (:struct type-interface)))
  (n-props (:pointer :uint)))

(defun object-interface-list-properties (gtype)
 #+liber-documentation
 "@version{2025-06-21}
  @argument[gtype]{a @class{g:type-t} type ID for an interface type}
  @begin{return}
    The list of @symbol{g:param-spec} instances for all properties of an
    interface type.
  @end{return}
  @begin{short}
    Lists the properties of an interface type.
  @end{short}
  Signals an error if the @arg{gtype} type ID is not an @code{\"GInterface\"}
  type.
  @begin[Examples]{dictionary}
    @begin{pre}
(mapcar #'g:param-spec-name
        (g:object-interface-list-properties \"GAction\"))
=> (\"enabled\" \"name\" \"parameter-type\" \"state\" \"state-type\")
    @end{pre}
  @end{dictionary}
  @see-class{g:type-t}
  @see-symbol{g:param-spec}"
  (assert (type-is-interface gtype)
          nil
          "G:OBJECT-INTERFACE-LIST-PROPERTIES: ~a is not a GInterface type"
          gtype)
  (let ((iface (type-default-interface-ref gtype)))
    (unwind-protect
      (cffi:with-foreign-object (n-props :uint)
        (let ((pspecs (%object-interface-list-properties iface n-props)))
          (unwind-protect
            (iter (for count from 0 below (cffi:mem-ref n-props :uint))
                  (for pspec = (cffi:mem-aref pspecs :pointer count))
                  (collect pspec))
            (glib:free pspecs))))
      (type-default-interface-unref iface))))

(export 'object-interface-list-properties)

;;; --- End of file gobject.object.lisp ----------------------------------------
