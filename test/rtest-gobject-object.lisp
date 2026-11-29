(in-package :glib-test)

(def-suite gobject-object :in gobject-suite)
(in-suite gobject-object)

;;; --- Types and Values -------------------------------------------------------

;;;     GObjectClass

(test g-object-class-cstruct
  (is (= 136 (cffi:foreign-type-size '(:struct g:object-class))))
  (is (equal '(GOBJECT:TYPE-CLASS
               GOBJECT::CONSTRUCT-PROPERTIES
               GOBJECT::CONSTRUCTOR
               GOBJECT::SET-PROPERTY
               GOBJECT::GET-PROPERTY
               GOBJECT::DISPOSE
               GOBJECT::FINALIZE
               GOBJECT::DISPATCH-PROPERTIES-CHANGED
               GOBJECT::NOTIFY
               GOBJECT::CONSTRUCTED
               GOBJECT::PDUMMY)
             (cffi:foreign-slot-names '(:struct g:object-class)))))

;;; ----------------------------------------------------------------------------

;;;     GInitiallyUnowned

(test g-initially-unowned-class
  ;; Check type
  (is (g:type-is-object "GInitiallyUnowned"))
  ;; Check registered symbol
  (is (eq 'g:initially-unowned
          (glib:symbol-for-gtype "GInitiallyUnowned")))
  ;; Check type initializer
  (is (eq (g:gtype "GInitiallyUnowned")
          (g:gtype (cffi:foreign-funcall "g_initially_unowned_get_type" :size))))
  ;; Check parent
  (is (eq (g:gtype "GObject")
          (g:type-parent "GInitiallyUnowned")))
  ;; Check children
  (is (equal '()
             (glib-test:list-children "GInitiallyUnowned")))
  ;; Check interfaces
  (is (equal '()
             (glib-test:list-interfaces "GInitiallyUnowned")))
  ;; Check class properties
  (is (equal '()
             (glib-test:list-properties "GInitiallyUnowned")))
  ;; Check signals
  (is (equal '()
             (glib-test:list-signals "GInitiallyUnowned")))
  ;; Check class definition
  (is (equal '(GOBJECT:DEFINE-GOBJECT "GInitiallyUnowned" GOBJECT:INITIALLY-UNOWNED
                      (:SUPERCLASS GOBJECT:OBJECT
                       :EXPORT T
                       :INTERFACES NIL
                       :TYPE-INITIALIZER "g_initially_unowned_get_type")
                      NIL)
             (gobject:get-gtype-definition "GInitiallyUnowned"))))

;;; ----------------------------------------------------------------------------

;;;     GObject

(test g-object-class
  ;; Check type
  (is (g:type-is-object "GObject"))
  ;; Check registered symbol
  (is (eq 'g:object
          (glib:symbol-for-gtype "GObject")))
  ;; Check type initializer
  (is (eq (g:gtype "GObject")
          (g:gtype (cffi:foreign-funcall "g_object_get_type" :size))))
  ;; Check signals
  (is (equal '("notify")
             (glib-test:list-signals "GObject"))))

;;; --- Signals ----------------------------------------------------------------

(test g-object-notify-signal
  (let* ((name "notify")
         (gtype (g:gtype "GObject"))
         (query (g:signal-query (g:signal-lookup name gtype))))
    ;; Retrieve name and gtype
    (is (string= name (g:signal-query-signal-name query)))
    (is (eq gtype (g:signal-query-owner-type query)))
    ;; Check flags
    (is (equal '(:ACTION :DETAILED :NO-HOOKS :NO-RECURSE :RUN-FIRST)
               (sort (g:signal-query-signal-flags query) #'string<)))
    ;; Check return type
    (is (eq (g:gtype "void") (g:signal-query-return-type query)))
    ;; Check parameter types
    (is (equal '("GParam")
               (mapcar #'g:type-name (g:signal-query-param-types query))))))

;;; --- Properties -------------------------------------------------------------

(test g-object-properties
  (glib-test:with-check-memory (object)
    (is (typep (setf object
                     (g:simple-action-new "action" nil)) 'g:simple-action))
    (is (cffi:pointerp (g:object-pointer object)))
    (is (cffi:pointerp (glib:pointer object)))
    ;; Convert an OBJECT to the foreign pointer and vice versa
    (is (cffi:pointer-eq (g:object-pointer object)
                         (cffi:convert-to-foreign object 'g:object)))
    (is (eq object
            (cffi:convert-from-foreign (g:object-pointer object) 'g:object)))))

;;; --- Functions --------------------------------------------------------------

;;;     g_type_is_object

(test g-type-is-object
  ;; Check for the fundamental types
  (is-false (g:type-is-object "gboolean"))
  (is-false (g:type-is-object "GResource"))
  (is-false (g:type-is-object "gchar"))
  (is-false (g:type-is-object "GChecksum"))
  (is-false (g:type-is-object "gdouble"))
  (is-false (g:type-is-object "GEmblemOrigin"))
  (is-false (g:type-is-object "GApplicationFlags"))
  (is-false (g:type-is-object "gfloat"))
  (is-false (g:type-is-object "GType"))
  (is-false (g:type-is-object "gint"))
  (is-false (g:type-is-object "gint64"))
  (is-false (g:type-is-object "GAction"))
  (is-false (g:type-is-object "unknown"))
  (is-false (g:type-is-object "glong"))
  (is-false (g:type-is-object "void"))
  (is-true  (g:type-is-object "GApplication"))
  (is-false (g:type-is-object "GParamBoolean"))
  (is-false (g:type-is-object "gpointer"))
  (is-false (g:type-is-object "gchararray"))
  (is-false (g:type-is-object "guchar"))
  (is-false (g:type-is-object "guint"))
  (is-false (g:type-is-object "guint64"))
  (is-false (g:type-is-object "gulong"))
  (is-false (g:type-is-object "GVariant"))
  ;; Some more types
  (is-true  (g:type-is-object "GObject"))
  ;; Check for NIL
  (is-false (g:type-is-object nil)))

;;;     g_is_object

(test g-is-object
  (glib-test:with-check-memory (action)
    (is-true  (g:is-object (setf action (g:simple-action-new "action" nil))))
    (is-true  (g:is-object (g:object-pointer action)))
    (is-false (g:is-object (g:param-spec-boolean "new" "nick" "blurb" nil nil)))))

;;;     g_object_new

(test g-object-new
  (glib-test:with-check-memory (action)
    (is (eq (g:gtype "GSimpleAction")
            (g:type-from-instance (g:object-new "GSimpleAction"))))
    (is (eq (g:gtype "GSimpleAction")
            (g:type-from-instance (setf action
                                        (g:object-new "GSimpleAction"
                                                      :name "action"
                                                      :enabled nil)))))
    (is (string= "action" (g:simple-action-name action)))
    (is-false (g:simple-action-enabled action))))

;;;     g_object_ref
;;;     g:object-ref-count
;;;     g_object_unref

(test g-object-ref/unref.1
  (glib-test:with-check-memory (action)
    (setf action (g:simple-action-new "action"))
    (is (= 1 (g:object-ref-count action)))
    (is (eq action (g:object-ref action)))
    (is (= 2 (g:object-ref-count action)))
    (is-false (g:object-unref action))
    (is (= 1 (g:object-ref-count action)))))

(test g-object-ref/unref.2
  (glib-test:with-check-memory (action)
    (setf action (g:simple-action-new "action"))
    (let ((pointer (g:object-pointer action)))
      (is (= 1 (g:object-ref-count pointer)))
      (is (eq action (g:object-ref pointer)))
      (is (= 2 (g:object-ref-count pointer)))
      (is-false (g:object-unref pointer))
      (is (= 1 (g:object-ref-count pointer))))))

;;;     g_object_notify

(test g-object-notify
  (glib-test:with-check-memory (action)
    (setf action (g:simple-action-new "action"))
    (let* (message
           (handler-id (g:signal-connect action "notify::name"
                           (lambda (object pspec)
                             (setf message
                                   "Signal notify::name emitted")
                             (is (eq (g:gtype "GSimpleAction")
                                     (g:type-from-instance object)))
                             (is (g:is-param-spec pspec))
                             (is (string= "name" (g:param-spec-name pspec)))))))
      (is (integerp handler-id))
      ;; Notify action
      (is-false (g:object-notify action "name"))
      (is (string= "Signal notify::name emitted" message)))))

;;;     g_object_freeze_notify
;;;     g_object_thaw_notify

(test g-object-freeze-notify.1
  (glib-test:with-check-memory ((action (g:simple-action-new "action")))
    (let* (message
           (handler-id (g:signal-connect action "notify::name"
                           (lambda (object pspec)
                             (setf message
                                   (append message (list "notify::name")))
                             (is (eq (g:gtype "GSimpleAction")
                                     (g:type-from-instance object)))
                             (is (g:is-param-spec pspec))))))
      (is (integerp handler-id))
      ;; Freeze the notify signal
      (is-false (g:object-freeze-notify action))
      (setf message (append message (list "freeze")))
      ;; Notify button
      (is-false (g:object-notify action "name"))
      ;; Thaw the notify signal
      (setf message (append message (list "thaw")))
      (is-false (g:object-thaw-notify action))
      ;; Check order of the execution
      (is (equal '("freeze" "thaw" "notify::name") message)))))

;; Counter sample without g-object-freeze-notify

(test g-object-freeze-notify.2
  (glib-test:with-check-memory ((action (g:simple-action-new "action")))
    (let* (message
           (handler-id (g:signal-connect action "notify::name"
                           (lambda (object pspec)
                             (setf message
                                   (append message (list "notify::name")))
                             (is (eq (g:gtype "GSimpleAction")
                                     (g:type-from-instance object)))
                             (is (g:is-param-spec pspec))))))
      (is (integerp handler-id))
      ;; Freeze the notify signal
;     (g-object-freeze-notify button)
      (setf message (append message (list "freeze")))
      ;; Notify button
      (g:object-notify action "name")
      ;; Thaw the notify signal
      (setf message (append message (list "thaw")))
;     (g-object-thaw-notify button)
      ;; Check order of the execution
      (is (equal '("freeze" "notify::name" "thaw") message)))))

;;;     g_object_data

(test g-object-data
  (glib-test:with-check-memory ((item (make-instance 'g:menu-item)))
    ;; no property
    (is-false (g:object-data item "prop"))
    ;; set integer property
    (is (= 999 (setf (g:object-data item "prop") 999)))
    (is (= 999 (g:object-data item "prop")))
    ;; set Lisp list
    (is (equal '(a b c) (setf (g:object-data item "prop") '(a b c))))
    (is (equal '(a b c) (g:object-data item "prop")))
    ;; set g:object
    (is (eq item (setf (g:object-data item "prop") item)))
    (is (eq item (g:object-data item "prop")))
    ;; remove the association
    (is-false (setf (g:object-data item "prop") nil))
    (is-false (g:object-data item "prop"))))

;;;     g_object_set_data_full

(test g-object-set-data-full
  (glib-test:with-check-memory ((action (g:simple-action-new "action")))
    (let (msg)
      ;; Set a destroy notify callback on the object
      (is-false (g:object-set-data-full action
                                        "property"
                                        (lambda ()
                                          (setf msg "destroy-notify-cb"))))
      ;; Destroy the data, the callback will be executed
      (is-false (setf (g:object-data action "property") nil))
      ;; Check status
      (is (string= "destroy-notify-cb" msg)))))

;;;     g_object_property

(test g-object-property
  (glib-test:with-check-memory ((obj (g:simple-action-new "action" "s")))
    ;; Get the property NAME of GSimpleAction
    (is (string= "action" (g:object-property obj "name")))
    ;; We do not pass the object itself, but the pointer
    (is (string= "action" (g:object-property (g:object-pointer obj) "name")))
    ;; Set and get the property ENABLED of GSimpleAction
    (is-false (setf (g:object-property obj "enabled") nil))
    (is-false (g:object-property obj "enabled"))
    ;; We do not pass the object itself, but the pointer
    (is-true (setf (g:object-property (g:object-pointer obj) "enabled") t))
    (is-true (g:object-property (g:object-pointer obj) "enabled"))))

;;;     g_object_class_find_property

(test g-object-class-find-property
  (is (g:is-param-spec (g:object-class-find-property "GSimpleAction" "name")))
  (is (g:is-param-spec
          (g:object-class-find-property (g:gtype "GSimpleAction") "name")))
  ;; Returns NIL if the class does not have the property
  (is-false (g:object-class-find-property "GSimpleAction" "xxx"))
  ;; Returns NIL if gtype is not a GObject type
  (is-false (g:object-class-find-property "GAction" "name"))
  (is-false (g:object-class-find-property "unknown" "xxx")))

;;;     g_object_class_list_properties

(test g-object-class-list-properties
  (is (equal '("name" "parameter-type" "enabled" "state-type" "state")
             (mapcar #'g:param-spec-name
                     (g:object-class-list-properties "GSimpleAction"))))
  ;; Returns NIL if gtype is not GObject type
  (is-false (g:object-class-list-properties "GAction"))
  (is-false (g:object-class-list-properties "unknown")))

;;;     g_object_interface_find_property

(test g-object-interface-find-property
  (is (g:is-param-spec (g:object-interface-find-property "GAction" "enabled")))
  (is (g:is-param-spec
          (g:object-interface-find-property (g:gtype "GAction") "enabled")))
  (is-false (g:object-interface-find-property "GAction" "xxx"))
  ;; Returns NIL if gtype is not a GInterface type
  (is-false (g:object-interface-find-property "GSimpleAction" "name"))
  (is-false (g:object-interface-find-property "unknown" "xxx")))

;;;     g_object_interface_list_properties

(test g-object-interface-list-properties
  (is (equal '("enabled" "name" "parameter-type" "state" "state-type")
             (mapcar #'g:param-spec-name
                     (g:object-interface-list-properties "GAction"))))
  (is (equal '()
             (mapcar #'g:param-spec-name
                     (g:object-interface-list-properties "GActionMap"))))
  ;; Returns NIL if GType is not an GInterface type
  (is-false (g:object-interface-list-properties "unknown")))

;;; 2026-11-17
