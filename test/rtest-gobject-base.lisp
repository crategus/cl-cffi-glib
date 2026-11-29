(in-package :glib-test)

(def-suite gobject-base :in gobject-suite)
(in-suite gobject-base)

;;; --- API implementation -----------------------------------------------------

(test get-gobject-for-pointer
  (glib-test:with-check-memory (action)
    (let (pointer)
      (is (typep (setf action (g:simple-action-new "action")) 'g:simple-action))
      (is (cffi:pointerp (setf pointer (g:object-pointer action))))
      (is (eq action (gobject::get-gobject-for-pointer pointer)))
      (is-false (gobject::get-gobject-for-pointer-strong pointer))
      (is (eq action (gobject::get-gobject-for-pointer-weak pointer)))
      (is (= 2 (g:object-ref-count (g:object-ref action))))
      (is (eq action (gobject::get-gobject-for-pointer-strong pointer)))
      (is-false (g:object-unref action))
      (is (= 1 (g:object-ref-count action)))
      (is (eq action (gobject::get-gobject-for-pointer-weak pointer))))))

;;;     class-property-type

(test class-property-type
  (is (eq (g:gtype "GApplicationFlags")
          (gobject::class-property-type "GApplication" "flags")))
  (is (eq (g:gtype "GApplicationFlags")
          (gobject::class-property-type "GApplication"
                                        "flags"
                                        :assert-readable t
                                        :assert-writable t)))
  (is (eq (g:gtype "gboolean")
          (gobject::class-property-type "GApplication" "is-busy")))
  (is (eq (g:gtype "gboolean")
          (gobject::class-property-type "GApplication"
                                        "is-busy"
                                        :assert-readable t)))
  ;; Property is not readable

  (let* ((pspec (g:object-class-find-property "GApplication" "action-group"))
         (flags (cffi:foreign-slot-value pspec '(:struct g:param-spec) :flags)))
    (is (equal '(:WRITABLE :STATIC-NAME :STATIC-NICK :STATIC-BLURB :DEPRECATED) flags))
    (signals (error) (gobject::class-property-type "GApplication"
                                                   "action-group"
                                                   :assert-readable t)))

  ;; Property is not writable
  (let* ((pspec (g:object-class-find-property "GApplication" "is-busy"))
         (flags (cffi:foreign-slot-value pspec '(:struct g:param-spec) :flags)))
    (is (equal '(:READABLE :STATIC-NAME :STATIC-NICK :STATIC-BLURB) flags))
    (signals (error) (gobject::class-property-type "GApplication"
                                                   "is-busy"
                                                   :assert-writable t)))
  ;; Property is construct only
  (let* ((pspec (g:object-class-find-property "GSimpleAction" "parameter-type"))
         (flags (cffi:foreign-slot-value pspec '(:struct g:param-spec) :flags)))
    (is (equal '(:READABLE :WRITABLE :CONSTRUCT-ONLY :STATIC-NAME :STATIC-NICK :STATIC-BLURB) flags))
    (signals (error) (gobject::class-property-type "GSimpleAction"
                                                   "parameter-type"
                                                   :assert-writable t)))
  ;; Invalid property
  (is-false (gobject::class-property-type "GApplication" "unknown"))
  (is-false (gobject::class-property-type "unknown" "unknown")))


;;; 2026-11-15
