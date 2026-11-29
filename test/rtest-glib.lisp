(defpackage :glib-test
  (:use :fiveam :iterate :common-lisp)
  (:import-from :glib)
  (:import-from :gobject)
  (:import-from :gio)
  (:import-from :glib-sys)
  (:export #:run*
           #:list-children
           #:list-interfaces
           #:list-properties
           #:list-param-flags
           #:list-interface-prerequisites
           #:list-interface-properties
           #:list-signals
           #:list-enum-item-names
           #:list-enum-item-values
           #:list-enum-item-nicks
           #:list-flags-item-names
           #:list-flags-item-values
           #:list-flags-item-nicks
           #:profile #:unprofile #:report #:reset
           #:with-check-memory
           #:with-check-memory*
           #:*first-run-testsuite*
           #:get-strong-pointer
           #:get-weak-pointer
           #:count-strong-pointer
           #:count-weak-pointer))

(in-package :glib-test)

(defvar *first-run-testsuite* t)

(def-suite glib-test)
(def-suite glib-suite :in glib-test)
(def-suite gobject-suite :in glib-test)
(def-suite gio-suite :in glib-test)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; Set the current package for the testsuite
  (setf (glib-sys:get-current-package) "cl-cffi-glib")
  ;; Set a PRGNAME to avoid side effects when running the tests a second time
  (setf (glib:prgname) "glib-test")
  ;; Ensure directory for the output of test results
  (ensure-directories-exist
      (asdf:system-relative-pathname :cl-cffi-glib "test/out/")))

;;; ----------------------------------------------------------------------------

(defun get-strong-pointer ()
  (gobject::list-gobject-for-pointer-strong))

(defun count-strong-pointer ()
  (length (get-strong-pointer)))

(defun get-weak-pointer ()
  (gobject::list-gobject-for-pointer-weak))

(defun count-weak-pointer ()
  (length (get-weak-pointer)))

(defun get-dynamic-usage ()
  (let ((space 0))
    #+sbcl
    (setf space (truncate (/ (sb-kernel:dynamic-usage) (* 1014 1024))))
    space))

(defun run* (tests &key (count 1) (on-error nil) (linecount 50) (force nil))
  (let ((fiveam:*on-error* on-error)
        (tests (glib-sys:flatten tests))
        (count (if (> count 0) (1- count) 0))
        (starttime (get-internal-run-time))
        (savestrong (count-strong-pointer))
        (maxstrong 0) (minstrong 9999) (maxweak 0) (minweak 9999)
        (maxspace 0) (minspace 9999))
    (when (> count 0)
      (format t "~&~%Running test suite ~a times:~%" (1+ count))
      (format t "~6d " linecount)
      (let ((*test-dribble* nil)
            (*first-run-testsuite* force))  ; Do not repeat tests for single run
        (dotimes (i count)
          (if (= 0 (mod (1+ i) linecount))
              (let ((strong (count-strong-pointer))
                    (weak (count-weak-pointer))
                    (space (get-dynamic-usage)))
                (setf maxstrong (max maxstrong strong)
                      minstrong (min minstrong strong))
                (setf maxweak (max maxweak weak)
                      minweak (min minweak weak))
                (setf minspace (min minspace space)
                      maxspace (max maxspace space))
                (format t ". ~3d MB / ~a / ~a~%" space strong weak)
                (format t "~6d " (+ 1 i linecount)))
              (format t "."))
          (fiveam:run tests)))
      (let ((strong (count-strong-pointer))
            (weak (count-weak-pointer))
            (space (get-dynamic-usage)))
        (setf maxstrong (max maxstrong strong)
              minstrong (min minstrong strong))
        (setf maxweak (max maxweak weak)
              minweak (min minweak weak))
        (setf minspace (min minspace space)
              maxspace (max maxspace space))
        (format t ".")
        (format t "~a"
                  (make-string (- linecount (mod count linecount))
                  :initial-element #\space))
        (format t "~3d MB / ~a / ~a~%" space strong weak)))
    ;; Perform and explain the last run
    (let ((*first-run-testsuite* t)) ; Do all tests
      (fiveam:explain! (fiveam:run tests))
      ;; Print strong and weak references for Gobject instances
      (let ((strong (count-strong-pointer))
            (weak (count-weak-pointer))
            (space (get-dynamic-usage)))
        (setf maxstrong (max maxstrong strong)
              minstrong (min minstrong strong))
        (setf maxweak (max maxweak weak)
              minweak (min minweak weak))
        (setf minspace (min minspace space)
              maxspace (max maxspace space))
        (format t "~&")
        (format t " Internal run time : ~7,2f seconds~%"
                  (float (/ (- (get-internal-run-time) starttime)
                            internal-time-units-per-second)))
        (format t " Strong references : ~4,@d (~d / ~d)~%"
                  (- strong savestrong) minstrong maxstrong)
        (format t " Weak references   : ~4d (~d / ~d)~%"
                  weak minweak maxweak)
        (format t " Memory usage      : ~4d MB (~d MB / ~d MB)~%"
                  space minspace maxspace)
        (format t "~%")))))

;;; ----------------------------------------------------------------------------

;; See https://www.embeddeduse.com/2019/08/26/qt-compare-two-floats/
(defun approx-equal (x y &optional (eps 1.0d-5))
  (or (< (abs (- x y)) eps)
      (< (abs (- x y)) (* eps (max (abs x) (abs y))))))

;;; ----------------------------------------------------------------------------

#+sbcl
(defun profile (&rest args)
  (let ((symbols (glib-sys:flatten args)))
    (if symbols
        (dolist (sym symbols)
          (eval `(sb-profile:profile ,sym)))
        (sb-profile:profile))))

#+sbcl
(defun report ()
  (sb-profile:report))

#+sbcl
(defun unprofile (&rest args)
  (let ((symbols (glib-sys:flatten args)))
    (if symbols
        (dolist (sym symbols)
          (eval `(sb-profile:unprofile ,sym)))
        (sb-profile:unprofile))))

#+sbcl
(defun reset ()
  (sb-profile:reset))

;;; ----------------------------------------------------------------------------

(defun list-children (gtype)
  (sort (mapcar #'g:type-name (g:type-children gtype)) #'string<))

(defun list-interfaces (gtype)
  (mapcar #'g:type-name (g:type-interfaces gtype)))

;; A sorted list of the class property names without inherited properties
(defun list-properties (gtype)
  (sort (set-difference (mapcar #'g:param-spec-name
                                (g:object-class-list-properties gtype))
                        (mapcar #'g:param-spec-name
                                (g:object-class-list-properties
                                  (g:type-parent gtype)))
                        :test #'string=)
        #'string<))

(defun list-param-flags (gtype name)
  (let ((pspec (g:object-class-find-property gtype name)))
    (sort (set-difference
              (cffi:foreign-slot-value pspec '(:struct g:param-spec) :flags)
              (list :lax-validation :static-name :static-nick :static-blurb))
          (lambda (x y) (string< (symbol-name x) (symbol-name y))))))

(defun list-interface-prerequisites (gtype)
  (mapcar #'g:type-name
          (g:type-interface-prerequisites gtype)))

(defun list-interface-properties (gtype)
  (mapcar #'g:param-spec-name
          (g:object-interface-list-properties gtype)))

;; A sorted list of the signal names of a class
(defun list-signals (gtype)
  (sort (mapcar #'g:signal-name
                (g:signal-list-ids gtype)) #'string<))

;;; ----------------------------------------------------------------------------

(defun list-flags-item-values (gtype)
  (mapcar #'gobject:flags-item-value
          (gobject:get-flags-items gtype)))

(defun list-flags-item-names (gtype)
  (mapcar #'gobject:flags-item-name
          (gobject:get-flags-items gtype)))

(defun list-flags-item-nicks (gtype)
  (mapcar #'gobject:flags-item-nick
          (gobject:get-flags-items gtype)))

(defun list-enum-item-values (gtype)
  (mapcar #'gobject:enum-item-value
          (gobject:get-enum-items gtype)))

(defun list-enum-item-names (gtype)
  (mapcar #'gobject:enum-item-name
          (gobject:get-enum-items gtype)))

(defun list-enum-item-nicks (gtype)
  (mapcar #'gobject:enum-item-nick
          (gobject:get-enum-items gtype)))

;;; ----------------------------------------------------------------------------

(defmacro with-ref-count-object (args &body body)
  (let* ((keys (member-if #'keywordp args))
         (vars (ldiff args keys))
         (refcount (if keys (if (eq :ref (first keys)) (second keys) 1) 1)))
    (destructuring-bind (var &optional expr) vars
      `(let ((,var ,expr))
         (progn ,@body)
         (when ,var
           (is (= ,refcount (g:object-ref-count ,var))
               "~a holds ~a reference(s) (expected ~a)"
               ,var
               (g:object-ref-count ,var)
               ,refcount))))))

(defmacro with-ref-count-objects (args &body body)
  (if args
      (let ((arg (glib-sys:mklist (first args))))
        `(with-ref-count-object ,arg
           (with-ref-count-objects ,(rest args)
             ,@body)))
      `(progn ,@body)))

(defmacro with-check-memory (args &body body)
  (let* ((keys (member-if #'keywordp args))
         (vars (ldiff args keys))
         (strong (if keys (second keys) 0))
         (nptr1 (gensym))
         (lptr1 (gensym))
         (nptr2 (gensym))
         (lptr2 (gensym)))
    (if vars
        `(let* ((,lptr1 (get-strong-pointer))
                (,nptr1 (length ,lptr1)))
           (with-ref-count-objects ,vars
              ,@body)
           (let* ((,lptr2 (get-strong-pointer))
                  (,nptr2 (length ,lptr2)))
             (is (>= ,strong (- ,nptr2 ,nptr1))
                 "The test added ~a (expected ~a) strong references:~%     ~a"
                 (- ,nptr2 ,nptr1)
                 ,strong
                 (set-difference ,lptr2 ,lptr1 :test #'eq))))
        `(let* ((,lptr1 (get-strong-pointer))
                (,nptr1 (length ,lptr1)))
           (progn ,@body)
           (let* ((,lptr2 (get-strong-pointer))
                  (,nptr2 (length ,lptr2)))
             (is (>= ,strong (- ,nptr2 ,nptr1))
                 "The test added ~a (expected ~a) strong references:~%     ~a"
                 (- ,nptr2 ,nptr1)
                 ,strong
                 (set-difference ,lptr2 ,lptr1 :test #'eq)))))))

;;; 2026-11-16
