(in-package :glib-test)

(def-suite glib-check-memory :in glib-suite)
(in-suite glib-check-memory)

(test with-ref-count-object.1
  (is (equal '(LET ((OBJECT NIL))
                (PROGN
                  (SETF OBJECT (GIO:SIMPLE-ACTION-NEW "action")))
                (WHEN OBJECT
                  (IS (= 1 (GOBJECT:OBJECT-REF-COUNT OBJECT))
                      "~a holds ~a reference(s) (expected ~a)"
                      OBJECT
                      (GOBJECT:OBJECT-REF-COUNT OBJECT)
                      1)))
             (macroexpand '(glib-test::with-ref-count-object (object)
                             (setf object (g:simple-action-new "action")))))))

(test with-ref-count-object.2
  (is (equal '(LET ((OBJECT (GIO:SIMPLE-ACTION-NEW "name")))
                (PROGN OBJECT)
                (WHEN OBJECT
                  (IS (= 1 (GOBJECT:OBJECT-REF-COUNT OBJECT))
                      "~a holds ~a reference(s) (expected ~a)"
                      OBJECT
                      (GOBJECT:OBJECT-REF-COUNT OBJECT) 1)))
             (macroexpand
               '(glib-test::with-ref-count-object (object (g:simple-action-new "name"))
                  object)))))

(test with-ref-count-object.3
  (is (equal '(LET ((OBJECT NIL))
                (PROGN OBJECT)
                (WHEN OBJECT
                  (IS (= 5 (GOBJECT:OBJECT-REF-COUNT OBJECT))
                      "~a holds ~a reference(s) (expected ~a)"
                      OBJECT
                      (GOBJECT:OBJECT-REF-COUNT OBJECT) 5)))
             (macroexpand
               '(glib-test::with-ref-count-object (object :ref 5) object)))))

(test with-ref-count-object.4
  (is (equal '(LET ((OBJECT (MAKE-INSTANCE 'GIO:SIMPLE-ACTION)))
                (PROGN OBJECT)
                (WHEN OBJECT
                  (IS (= 5 (GOBJECT:OBJECT-REF-COUNT OBJECT))
                      "~a holds ~a reference(s) (expected ~a)" OBJECT
                      (GOBJECT:OBJECT-REF-COUNT OBJECT) 5)))
             (macroexpand
               '(glib-test::with-ref-count-object
                    (object (make-instance 'g:simple-action) :ref 5) object)))))

(test with-ref-count-object.5
  (is (equal '(LET ((OBJECT1 NIL))
                (PROGN
                  (WITH-REF-COUNT-OBJECTS (OBJECT2)
                    BODY))
                (WHEN OBJECT1
                  (IS (= 1 (GOBJECT:OBJECT-REF-COUNT OBJECT1))
                      "~a holds ~a reference(s) (expected ~a)" OBJECT1
                      (GOBJECT:OBJECT-REF-COUNT OBJECT1) 1)))
             (macroexpand
               '(glib-test::with-ref-count-objects (object1 object2) body)))))

;;; ----------------------------------------------------------------------------

(test with-check-memory.1
  (glib-test:with-check-memory (object)
    (setf object (make-instance 'g:simple-action))))

(test with-check-memory.2
  (glib-test:with-check-memory ((object (make-instance 'g:simple-action)))
    object))

(test with-check-memory.3
  (glib-test:with-check-memory (object :strong 0)
    (setf object (make-instance 'g:simple-action))))

(test with-check-memory.4
  (glib-test:with-check-memory ((object (make-instance 'g:simple-action)) :strong 2)
    object))

(test with-check-memory.5
  (glib-test:with-check-memory (object :strong 2)
    object))

;;; 2026-11-16
