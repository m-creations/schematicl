;;; SPDX-FileCopyrightText: © 2024 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema/test)

(defvar *cache-directory*)
(defvar *cache-number*)

(defun call-with-cache-directory (function)
  "Call FUNCTION with *CACHE-DIRECTORY* bound to a new directory, which
is deleted afterwards."
  (let ((*cache-directory*
          (uiop:ensure-directory-pathname
           (merge-pathnames
            (format nil "schematicl-test-~36r/"
                    (random (expt 36 10) (make-random-state t)))
            (uiop:temporary-directory)))))
    (ensure-directories-exist *cache-directory*)
    (unwind-protect (funcall function)
      (uiop:delete-directory-tree *cache-directory* :validate t))))

(defun cache-path (name)
  (merge-pathnames (format nil "~a.fasl" name) *cache-directory*))

(defun cache-engine (schema dialect resolver)
  (let ((jsonschema::*unit-limit* 0)
        (jsonschema::*eager-limit* 0))
    (jsonschema::compiled-validator
     schema dialect resolver :cache (cache-path (incf *cache-number*)))))

(defun run-cached-suite (directory)
  "Run the required tests with caches in DIRECTORY; true when all pass.
Second value: the number of units this compiled."
  (let ((*cache-directory* (uiop:ensure-directory-pathname directory))
        (*cache-number* 0)
        (*engines* (list (cons "cache" 'cache-engine)))
        (before jsonschema::**compiled-units**)
        (passed t))
    (loop for (name . dialect) in *suite-dialects*
          do (let ((tally (run-suite-directory name dialect)))
               (report-tally (format nil "cache ~a" name) tally :details 20)
               (unless (and (plusp (tally-run tally))
                            (= (tally-run tally) (tally-passed tally)))
                 (setf passed nil))))
    (values passed (- jsonschema::**compiled-units** before))))

(defun run-second-process (directory)
  "Run the required tests in a new process that finds the caches of
DIRECTORY; returns its exit code and its output."
  (let* ((registry (remove-duplicates
                    (loop for name in (asdf:already-loaded-systems)
                          for source = (asdf:system-source-directory name)
                          when source collect (namestring source))
                    :test #'string=))
         (output (make-string-output-stream))
         (process
           (sb-ext:run-program
            sb-ext:*runtime-pathname*
            (list "--core" (namestring sb-ext:*core-pathname*)
                  "--dynamic-space-size"
                  (format nil "~dMB" (floor (sb-ext:dynamic-space-size)
                                            (* 1024 1024)))
                  "--non-interactive" "--no-sysinit" "--no-userinit"
                  "--eval" "(require \"asdf\")"
                  "--eval" (format nil "(setf asdf:*central-registry* '~s)"
                                   registry)
                  "--eval" "(asdf:load-system \"schematicl-jsonschema/test\")"
                  "--eval"
                  (format nil "(multiple-value-bind (passed compiled)
                                   (schematicl-jsonschema/test::run-cached-suite ~s)
                                 (format t \"~~&compiled units: ~~d~~%\" compiled)
                                 (sb-ext:exit :code (if (and passed (zerop compiled)) 0 1)))"
                          (namestring directory)))
            :output output :error nil)))
    (values (sb-ext:process-exit-code process)
            (get-output-stream-string output))))

(deftest test-suite-from-caches ()
  (call-with-cache-directory
   (lambda ()
     (multiple-value-bind (passed compiled)
         (run-cached-suite *cache-directory*)
       (is passed)
       (is (plusp compiled)))
     (multiple-value-bind (code output)
         (run-second-process *cache-directory*)
       (with-input-from-string (stream output)
         (loop for line = (read-line stream nil)
               while line
               do (when (or (eql 0 (search "cache " line))
                            (eql 0 (search "compiled units" line))
                            (eql 0 (search "  " line)))
                    (format t "~&second process: ~a~%" line))))
       (is (eql 0 code))))))

(defun compiled-for (thunk)
  "The number of units compiled while THUNK runs, and its value."
  (let* ((before jsonschema::**compiled-units**)
         (value (funcall thunk)))
    (values (- jsonschema::**compiled-units** before) value)))

(defun cached-validator (path &rest options)
  (let ((jsonschema::*unit-limit* 0)
        (jsonschema::*eager-limit* 0))
    (apply #'jsonschema:compile-schema *thread-schema* :cache path options)))

(deftest test-cache-is-replaced-when-it-does-not-fit ()
  (call-with-cache-directory
   (lambda ()
     (let ((path (cache-path "stale")))
       (flet ((compiled (&rest options)
                (multiple-value-bind (count validator)
                    (compiled-for (lambda ()
                                    (apply #'cached-validator path options)))
                  (is (zerop (check-instances validator 1)))
                  (is (null (jsonschema:missing-units validator)))
                  count))
              (overwrite (octets)
                (with-open-file (stream path :direction :output
                                             :if-exists :supersede
                                             :element-type '(unsigned-byte 8))
                  (write-sequence octets stream))))
         (is (plusp (compiled)))
         (is (zerop (compiled)))
         ;; the stamp beside the cache is text
         (is (search "schematicl-jsonschema"
                     (uiop:read-file-string
                      (make-pathname :type "stamp" :defaults path))))
         ;; other lines of the caller
         (is (plusp (compiled :stamp-lines '("tenant 7"))))
         (is (zerop (compiled :stamp-lines '("tenant 7"))))
         (is (plusp (compiled)))
         ;; cut short
         (let ((octets (read-file-octets path)))
           (overwrite (subseq octets 0 (floor (length octets) 2))))
         (is (plusp (compiled)))
         (is (zerop (compiled)))
         ;; no compiled file
         (overwrite (sb-ext:string-to-octets "(error \"not loaded\")"))
         (is (plusp (compiled)))
         (is (zerop (compiled)))
         ;; a schema of one form
         (let ((single (cache-path "single")))
           (flet ((compile-single ()
                    (compiled-for
                     (lambda ()
                       (jsonschema:compile-schema *thread-schema*
                                                  :cache single)))))
             (is (= 1 (compile-single)))
             (multiple-value-bind (count validator) (compile-single)
               (is (zerop count))
               (is (zerop (check-instances validator 1)))))))))))

(deftest test-cache-with-a-second-pattern-engine ()
  ;; the matcher of the second engine is asked for again when the cache
  ;; is loaded
  (call-with-cache-directory
   (lambda ()
     (let ((tape:*second-pattern-engine*
             (lambda (source)
               (and (string= source "^(a+)\\1$")
                    (lambda (octets start end)
                      (declare (ignore octets))
                      (evenp (- end start))))))
           (path (cache-path "second")))
       (flet ((check ()
                (let ((validator (jsonschema:compile-schema
                                  "{\"pattern\":\"^(a+)\\\\1$\"}"
                                  :cache path)))
                  (is (valid-p validator "\"aaaa\""))
                  (is (not (valid-p validator "\"aaa\""))))))
         (is (= 1 (compiled-for #'check)))
         (is (zerop (compiled-for #'check))))))))

(deftest test-two-writers-of-one-cache ()
  (call-with-cache-directory
   (lambda ()
     (let ((path (cache-path "shared")))
       (dotimes (attempt 3)
         (is (equal '(0 0 0 0)
                    (run-threads 4 (lambda (i)
                                     (declare (ignore i))
                                     (check-instances (cached-validator path)
                                                      1)))))
         (is (zerop (compiled-for (lambda () (cached-validator path)))))
         (delete-file path))
       ;; nothing but the stamp of the last round is left
       (is (equal '("stamp")
                  (mapcar #'pathname-type
                          (directory (merge-pathnames "*.*"
                                                      *cache-directory*)))))))))

(deftest test-interpreted-while-units-are-missing ()
  (call-with-cache-directory
   (lambda ()
     (let* ((path (cache-path "interpreted"))
            (reported '())
            (lock (sb-thread:make-mutex))
            (validator
              (cached-validator
               path :missing-units :interpret
                    :report-missing (lambda (validator unit)
                                      (is (jsonschema:validator-p validator))
                                      (sb-thread:with-mutex (lock)
                                        (push unit reported))))))
       (multiple-value-bind (missing count)
           (jsonschema:missing-units validator)
         (is (> count 1))
         (is (= count (length missing))))
       ;; no unit compiled: every verdict is the interpreter's
       (is (zerop (compiled-for
                   (lambda ()
                     (is (equal '(0 0 0 0)
                                (run-threads
                                 4 (lambda (i)
                                     (declare (ignore i))
                                     (check-instances validator 200)))))))))
       (is (= 1 (length reported)))
       (is (not (probe-file path)))
       ;; one thread compiles what is reported while the others validate
       (let ((compiler
               (sb-thread:make-thread
                (lambda ()
                  (loop while (jsonschema:missing-units validator)
                        do (let ((unit (sb-thread:with-mutex (lock)
                                         (pop reported))))
                             (if unit
                                 (jsonschema:compile-units validator
                                                           (list unit))
                                 (sb-thread:thread-yield))))))))
         (is (equal '(0 0 0 0)
                    (run-threads
                     4 (lambda (i)
                         (declare (ignore i))
                         (loop for wrong = (check-instances validator 20)
                               while (and (zerop wrong)
                                          (jsonschema:missing-units validator))
                               finally (return wrong))))))
         (sb-thread:join-thread compiler))
       (is (null (jsonschema:missing-units validator)))
       (is (zerop (check-instances validator 1)))
       ;; the last unit wrote the cache
       (is (zerop (compiled-for (lambda () (cached-validator path)))))))))

(deftest test-compile-units-without-a-cache ()
  (let ((validator (let ((jsonschema::*unit-limit* 0)
                         (jsonschema::*eager-limit* 0))
                     (jsonschema:compile-schema *thread-schema*
                                                :missing-units :interpret))))
    (is (zerop (check-instances validator 1)))
    (is (jsonschema:missing-units validator))
    (jsonschema:compile-units validator)
    (is (null (jsonschema:missing-units validator)))
    (is (zerop (check-instances validator 1)))
    (signals error (jsonschema:write-units validator "nowhere.fasl"))))
