(in-package :glib-test)

(def-suite gobject-generating :in gobject-suite)
(in-suite gobject-generating)

;;; --- gobject::parse-property ------------------------------------------------

(test parse-object-property
  (let ((property (gobject::parse-property '(use-header-bar
                                             dialog-use-header-bar
                                             "use-header-bar" "gint" t t))))
    (is (eq 'use-header-bar (gobject::gobject-property-name property)))
    (is (eq 'dialog-use-header-bar (gobject::gobject-property-accessor property)))
    (is-true (gobject::gobject-property-writable property))
    (is-true (gobject::gobject-property-readable property))
    (is (string= "use-header-bar" (gobject::gobject-property-gname property)))
    (is (string= "gint" (gobject::gobject-property-gtype property)))))

(test parse-cffi-property
  (let ((property (gobject::parse-property '(:cffi filename
                                             file-chooser-filename
                                             (:string :free-from-foreign t
                                              :free-to-foreign t)
                                              "gtk_file_chooser_get_filename"
                                              "gtk_file_chooser_set_filename"))))
    (is (eq 'filename (gobject::property-name property)))
    (is (eq 'file-chooser-filename (gobject::property-accessor property)))
    (is-true (gobject::property-writable property))
    (is-true (gobject::property-readable property))
    (is (string= "gtk_file_chooser_get_filename"
                 (gobject::cffi-property-reader property)))
    (is (string= "gtk_file_chooser_set_filename"
                 (gobject::cffi-property-writer property)))))

(test parse-cl-property
  (let ((property (gobject::parse-property '(:cl position
                                            :initform :bottom
                                            :initarg position))))
    (is (eq 'position (gobject::property-name property)))
    (is (equal '(:INITFORM :BOTTOM :INITARG POSITION)
               (gobject::cl-property-args property)))))

;;; --- property-to-slot -------------------------------------------------------

(test property-to-slot.1
  (let ((property (gobject::parse-property '(use-header-bar
                                             dialog-use-header-bar
                                             "use-header-bar" "gint" t t))))
    (is (equal '(USE-HEADER-BAR
                 :ALLOCATION :GOBJECT-PROPERTY
                 :PROP-TYPE "gint"
                 :ACCESSOR DIALOG-USE-HEADER-BAR
                 :INITARG :USE-HEADER-BAR
                 :PROP-NAME "use-header-bar")
               (gobject::property-to-slot property)))))

(test property-to-slot.2
  (let ((property (gobject::parse-property '(use-header-bar
                                             dialog-use-header-bar
                                             "use-header-bar" "gint" t nil))))
    (is (equal '(USE-HEADER-BAR
                 :ALLOCATION :GOBJECT-PROPERTY
                 :PROP-TYPE "gint"
                 :ACCESSOR DIALOG-USE-HEADER-BAR
                 :INITARG :USE-HEADER-BAR
                 :PROP-NAME "use-header-bar")
               (gobject::property-to-slot property)))))

(test property-to-slot.3
  (let ((property (gobject::parse-property '(use-header-bar
                                             dialog-use-header-bar
                                             "use-header-bar" "gfloat" t t))))
    (is (equal '(USE-HEADER-BAR
                 :ALLOCATION :GOBJECT-PROPERTY
                 :PROP-TYPE "gfloat"
                 :ACCESSOR DIALOG-USE-HEADER-BAR
                 :INITARG :USE-HEADER-BAR
                 :PROP-NAME "use-header-bar")
               (gobject::property-to-slot property)))))

(test property-to-slot.4
  (let ((property (gobject::parse-property '(use-header-bar
                                             dialog-use-header-bar
                                             "use-header-bar" "gdouble" t t))))
    (is (equal '(USE-HEADER-BAR
                 :ALLOCATION :GOBJECT-PROPERTY
                 :PROP-TYPE "gdouble"
                 :ACCESSOR DIALOG-USE-HEADER-BAR
                 :INITARG :USE-HEADER-BAR
                 :PROP-NAME "use-header-bar")
               (gobject::property-to-slot property)))))

(test property-to-slot.5
  (let ((property (gobject::parse-property '(:cffi filename
                                             file-chooser-filename
                                             (:string :free-from-foreign t
                                                      :free-to-foreign t)
                                             "gtk_file_chooser_get_filename"
                                             "gtk_file_chooser_set_filename"))))
    (is (equal '(FILENAME
                 :ALLOCATION :GOBJECT-FN
                 :PROP-TYPE (:STRING :FREE-FROM-FOREIGN T
                                     :FREE-TO-FOREIGN T)
                 :ACCESSOR FILE-CHOOSER-FILENAME
                 :INITARG :FILENAME
                 :GETTER "gtk_file_chooser_get_filename"
                 :SETTER "gtk_file_chooser_set_filename")
               (gobject::property-to-slot property)))))

(test property-to-slot.6
  (let ((property (gobject::parse-property '(:cl position
                                            :initform :bottom
                                            :initarg position))))
    (is (equal '(POSITION :INITFORM :BOTTOM :INITARG POSITION)
               (gobject::property-to-slot property)))))

;;; --- define-gobject ---------------------------------------------------------

(test define-gobject-macro.1
  (is (equal '(PROGN
 (DEFCLASS SIMPLE-ACTION (GIO:ACTION)
           ((ENABLED :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE "gboolean"
             :ACCESSOR SIMPLE-ACTION-ENABLED :INITARG :ENABLED :PROP-NAME
             "enabled")
            (NAME :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE "gchararray"
             :ACCESSOR SIMPLE-ACTION-NAME :INITARG :NAME :PROP-NAME "name")
            (PARAMETER-TYPE :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE
             "GVariantType" :ACCESSOR SIMPLE-ACTION-PARAMETER-TYPE :INITARG
             :PARAMETER-TYPE :PROP-NAME "parameter-type")
            (STATE :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE "GVariant"
             :ACCESSOR SIMPLE-ACTION-STATE :INITARG :STATE :PROP-NAME "state")
            (STATE-TYPE :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE "GVariantType"
             :ACCESSOR SIMPLE-ACTION-STATE-TYPE :INITARG :STATE-TYPE :PROP-NAME
             "state-type"))
           (:GNAME . "GSimpleAction")
           (:INITIALIZER . "g_simple_action_get_type")
           (:METACLASS GOBJECT:GOBJECT-CLASS))
 (EVAL-WHEN (:COMPILE-TOPLEVEL :LOAD-TOPLEVEL :EXECUTE)
   (SETF (GLIB:SYMBOL-FOR-GTYPE "GSimpleAction") 'SIMPLE-ACTION))
 (EXPORT 'SIMPLE-ACTION (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT 'SIMPLE-ACTION-ENABLED (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT 'SIMPLE-ACTION-NAME (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT 'SIMPLE-ACTION-PARAMETER-TYPE (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT 'SIMPLE-ACTION-STATE (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT 'SIMPLE-ACTION-STATE-TYPE (FIND-PACKAGE "GLIB-TEST")))
             (macroexpand
               '(gobject:define-gobject "GSimpleAction" simple-action
                         (:superclass gobject:object
                          :export t
                          :interfaces ("GAction")
                          :type-initializer "g_simple_action_get_type")
                         ((enabled simple-action-enabled
                           "enabled" "gboolean" t t)
                          (name simple-action-name
                           "name" "gchararray" t nil)
                          (parameter-type simple-action-parameter-type
                           "parameter-type" "GVariantType" t nil)
                          (state simple-action-state
                           "state" "GVariant" t t)
                          (state-type simple-action-state-type
                           "state-type" "GVariantType" t nil)))))))

;; Add slots of type :cffi and :cl
(test define-gobject-macro.3
  (is (equal '(PROGN
 (DEFCLASS SIMPLE-ACTION (GIO:ACTION)
           ((ENABLED :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE "gboolean"
             :ACCESSOR SIMPLE-ACTION-ENABLED :INITARG :ENABLED :PROP-NAME
             "enabled")
            (NAME :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE "gchararray"
             :ACCESSOR SIMPLE-ACTION-NAME :INITARG :NAME :PROP-NAME "name")
            (PARAMETER-TYPE :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE
             "GVariantType" :ACCESSOR SIMPLE-ACTION-PARAMETER-TYPE :INITARG
             :PARAMETER-TYPE :PROP-NAME "parameter-type")
            (STATE :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE "GVariant"
             :ACCESSOR SIMPLE-ACTION-STATE :INITARG :STATE :PROP-NAME "state")
            (STATE-TYPE :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE "GVariantType"
             :ACCESSOR SIMPLE-ACTION-STATE-TYPE :INITARG :STATE-TYPE :PROP-NAME
             "state-type")
            (STATE-HINT :ALLOCATION :GOBJECT-FN :PROP-TYPE GLIB:VARIANT
             :ACCESSOR SIMPLE-ACTION-STATE-HINT :INITARG :STATE-HINT :GETTER
             NIL :SETTER "g_simple_action_set_state_hint")
            (ROTATION :ACCESSOR SIMPLE-ACTION-ROTATION :INITARG ROTATION
             :INITFROM 0.0d0))
           (:GNAME . "GSimpleAction")
           (:INITIALIZER . "g_simple_action_get_type")
           (:METACLASS GOBJECT:GOBJECT-CLASS))
 (EVAL-WHEN (:COMPILE-TOPLEVEL :LOAD-TOPLEVEL :EXECUTE)
   (SETF (GLIB:SYMBOL-FOR-GTYPE "GSimpleAction") 'SIMPLE-ACTION))
 (EXPORT 'SIMPLE-ACTION (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT 'SIMPLE-ACTION-ENABLED (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT 'SIMPLE-ACTION-NAME (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT 'SIMPLE-ACTION-PARAMETER-TYPE (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT 'SIMPLE-ACTION-STATE (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT 'SIMPLE-ACTION-STATE-TYPE (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT 'SIMPLE-ACTION-STATE-HINT (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT 'NIL (FIND-PACKAGE "GLIB-TEST")))
             (macroexpand
               '(gobject:define-gobject "GSimpleAction" simple-action
                         (:superclass gobject:object
                          :export t
                          :interfaces ("GAction")
                          :type-initializer "g_simple_action_get_type")
                         ((enabled simple-action-enabled
                           "enabled" "gboolean" t t)
                          (name simple-action-name
                           "name" "gchararray" t nil)
                          (parameter-type simple-action-parameter-type
                           "parameter-type" "GVariantType" t nil)
                          (state simple-action-state
                           "state" "GVariant" t t)
                          (state-type simple-action-state-type
                           "state-type" "GVariantType" t nil)
                          (:cffi
                           state-hint simple-action-state-hint
                           glib:variant nil "g_simple_action_set_state_hint")
                          (:cl
                           rotation
                           :accessor simple-action-rotation
                           :initarg rotation
                           :initfrom 0.0d0)
                           ))))))

(test define-gobject-macro.4
  (is (equal '(PROGN
 (DEFCLASS SIMPLE-ACTION (GIO:ACTION)
           ((ENABLED :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE "gboolean"
             :ACCESSOR %SIMPLE-ACTION-ENABLED :INITARG :ENABLED :PROP-NAME
             "enabled")
            (NAME :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE "gchararray"
             :ACCESSOR %SIMPLE-ACTION-NAME :INITARG :NAME :PROP-NAME "name")
            (PARAMETER-TYPE :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE
             "GVariantType" :ACCESSOR %SIMPLE-ACTION-PARAMETER-TYPE :INITARG
             :PARAMETER-TYPE :PROP-NAME "parameter-type")
            (STATE :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE "GVariant"
             :ACCESSOR %SIMPLE-ACTION-STATE :INITARG :STATE :PROP-NAME "state")
            (STATE-TYPE :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE "GVariantType"
             :ACCESSOR %SIMPLE-ACTION-STATE-TYPE :INITARG :STATE-TYPE
             :PROP-NAME "state-type"))
           (:GNAME . "GSimpleAction")
           (:INITIALIZER . "g_simple_action_get_type")
           (:METACLASS GOBJECT:GOBJECT-CLASS))
 (EVAL-WHEN (:COMPILE-TOPLEVEL :LOAD-TOPLEVEL :EXECUTE)
   (SETF (GLIB:SYMBOL-FOR-GTYPE "GSimpleAction") 'SIMPLE-ACTION))
 (EXPORT 'SIMPLE-ACTION (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT '%SIMPLE-ACTION-ENABLED (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT '%SIMPLE-ACTION-NAME (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT '%SIMPLE-ACTION-PARAMETER-TYPE (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT '%SIMPLE-ACTION-STATE (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT '%SIMPLE-ACTION-STATE-TYPE (FIND-PACKAGE "GLIB-TEST")))
             (macroexpand
               '(gobject:define-gobject "GSimpleAction" simple-action
                         (:superclass gobject:object
                          :export t
                          :interfaces ("GAction")
                          :type-initializer "g_simple_action_get_type")
                         ((enabled
                           %simple-action-enabled
                           "enabled" "gboolean" t t)
                          (name
                           %simple-action-name
                           "name" "gchararray" t nil)
                          (parameter-type
                           %simple-action-parameter-type
                           "parameter-type" "GVariantType" t nil)
                          (state
                           %simple-action-state
                           "state" "GVariant" t t)
                          (state-type
                           %simple-action-state-type
                           "state-type" "GVariantType" t nil)))))))

(test define-ginterface-macro.1
  (is (equal '(PROGN
 (DEFCLASS ACTION NIL
           ((ENABLED :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE "gboolean"
             :ACCESSOR ACTION-ENABLED :INITARG :ENABLED :PROP-NAME "enabled")
            (NAME :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE "gchararray"
             :ACCESSOR ACTION-NAME :INITARG :NAME :PROP-NAME "name")
            (PARAMETER-TYPE :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE
             "GVariantType" :ACCESSOR ACTION-PARAMETER-TYPE :INITARG
             :PARAMETER-TYPE :PROP-NAME "parameter-type")
            (STATE :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE "GVariant"
             :ACCESSOR ACTION-STATE :INITARG :STATE :PROP-NAME "state")
            (STATE-TYPE :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE "GVariantType"
             :ACCESSOR ACTION-STATE-TYPE :INITARG :STATE-TYPE :PROP-NAME
             "state-type"))
           (:GNAME . "GAction") (:INITIALIZER . "g_action_get_type")
           (:INTERFACE-P . T) (:METACLASS GOBJECT:GOBJECT-CLASS))
 (EVAL-WHEN (:COMPILE-TOPLEVEL :LOAD-TOPLEVEL :EXECUTE)
   (SETF (GLIB:SYMBOL-FOR-GTYPE "GAction") 'ACTION))
 (EXPORT 'ACTION (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT 'ACTION-ENABLED (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT 'ACTION-NAME (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT 'ACTION-PARAMETER-TYPE (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT 'ACTION-STATE (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT 'ACTION-STATE-TYPE (FIND-PACKAGE "GLIB-TEST")))
             (macroexpand '(gobject:define-ginterface "GAction" action
                                    (:export t
                                     :type-initializer "g_action_get_type")
                                    ((enabled action-enabled
                                      "enabled" "gboolean" t nil)
                                     (name action-name
                                      "name" "gchararray" t nil)
                                     (parameter-type action-parameter-type
                                      "parameter-type" "GVariantType" t nil)
                                     (state action-state
                                      "state" "GVariant" t nil)
                                     (state-type action-state-type
                                      "state-type" "GVariantType" t nil)))))))

(test define-ginterface-macro.2
  (is (equal '(PROGN
 (DEFCLASS ACTION NIL
           ((ENABLED :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE "gboolean"
             :ACCESSOR %ACTION-ENABLED :INITARG :ENABLED :PROP-NAME "enabled")
            (NAME :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE "gchararray"
             :ACCESSOR %ACTION-NAME :INITARG :NAME :PROP-NAME "name")
            (PARAMETER-TYPE :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE
             "GVariantType" :ACCESSOR %ACTION-PARAMETER-TYPE :INITARG
             :PARAMETER-TYPE :PROP-NAME "parameter-type")
            (STATE :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE "GVariant"
             :ACCESSOR %ACTION-STATE :INITARG :STATE :PROP-NAME "state")
            (STATE-TYPE :ALLOCATION :GOBJECT-PROPERTY :PROP-TYPE "GVariantType"
             :ACCESSOR $ACTION-STATE-TYPE :INITARG :STATE-TYPE :PROP-NAME
             "state-type"))
           (:GNAME . "GAction") (:INITIALIZER . "g_action_get_type")
           (:INTERFACE-P . T) (:METACLASS GOBJECT:GOBJECT-CLASS))
 (EVAL-WHEN (:COMPILE-TOPLEVEL :LOAD-TOPLEVEL :EXECUTE)
   (SETF (GLIB:SYMBOL-FOR-GTYPE "GAction") 'ACTION))
 (EXPORT 'ACTION (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT '%ACTION-ENABLED (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT '%ACTION-NAME (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT '%ACTION-PARAMETER-TYPE (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT '%ACTION-STATE (FIND-PACKAGE "GLIB-TEST"))
 (EXPORT '$ACTION-STATE-TYPE (FIND-PACKAGE "GLIB-TEST")))
             (macroexpand '(gobject:define-ginterface "GAction" action
                                    (:export t
                                     :type-initializer "g_action_get_type")
                                    ((enabled
                                      %action-enabled
                                      "enabled" "gboolean" t nil)
                                     (name
                                      %action-name
                                      "name" "gchararray" t nil)
                                     (parameter-type
                                      %action-parameter-type
                                      "parameter-type" "GVariantType" t nil)
                                     (state
                                      %action-state
                                      "state" "GVariant" t nil)
                                     (state-type
                                      $action-state-type
                                      "state-type" "GVariantType" t nil)))))))

;;; 2026-11-07
