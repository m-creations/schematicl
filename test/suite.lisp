;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema/test)

(defparameter *suite-directory*
  (asdf:system-relative-pathname "schematicl-jsonschema"
                                 "vendor/JSON-Schema-Test-Suite/"))

(defparameter *suite-dialects*
  '(("draft4" . :draft4) ("draft6" . :draft6) ("draft7" . :draft7)
    ("draft2019-09" . :draft2019-09) ("draft2020-12" . :draft2020-12)))

(defparameter *engines*
  (list (cons "interpreter" 'jsonschema::interpreter-validator)
        (cons "checked"
              (lambda (schema dialect resolver)
                (jsonschema::compiled-validator schema dialect resolver
                                                :variant :checked)))
        (cons "fast" 'jsonschema::compiled-validator)
        ;; every function in a unit of its own, compiled on first use
        (cons "units"
              (lambda (schema dialect resolver)
                (let ((jsonschema::*unit-limit* 0)
                      (jsonschema::*eager-limit* 0))
                  (jsonschema::compiled-validator schema dialect resolver)))))
  "The engines every test runs through: (label . function), the function
taking a schema as a value tree, the default dialect and a resolver and
returning a validator.")

(defparameter *skipped-files* '()
  "Test files that are not run: (dialect file reason). Empty when the
work is finished.")

(defun suite-resolver (uri)
  (let ((prefix "http://localhost:1234/"))
    (when (eql 0 (search prefix uri))
      (probe-file (merge-pathnames
                   (concatenate 'string "remotes/" (subseq uri (length prefix)))
                   *suite-directory*)))))

(defun read-file-octets (pathname)
  (with-open-file (stream pathname :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length stream)
                              :element-type '(unsigned-byte 8))))
      (read-sequence octets stream)
      octets)))

(defstruct tally
  (run 0)
  (passed 0)
  (failures '())       ; (file group test problems)
  (fallbacks '())      ; (file . count) for files whose tests fell back
  (not-runnable '()))  ; (file reason)

(defun member-index (words strings object name)
  "The index of the value of the member NAME of the object at OBJECT."
  (let ((octets (tape:utf-8-octets name)))
    (tape:do-members (member value words object)
      (when (tape:string-word= strings member octets)
        (return value)))))

(defun run-suite-file (pathname dialect tally)
  (let* ((file (file-namestring pathname))
         (tape (handler-case (jaysimd:build-tape (read-file-octets pathname))
                 (jaysimd:json-parse-error (condition)
                   (push (list file (princ-to-string condition))
                         (tally-not-runnable tally))
                   (return-from run-suite-file))))
         (words (jaysimd:tape-words tape))
         (strings (jaysimd:tape-strings tape)))
    (flet ((text (object name)
             (jsonschema::read-value words strings
                                     (member-index words strings object name))))
      (tape:do-elements (group words 1)
        (let* ((schema (jsonschema::read-value
                        words strings
                        (member-index words strings group "schema")))
               (validators
                 (loop for (label . make) in *engines*
                       collect (cons label
                                     (handler-case
                                         (funcall make schema dialect
                                                  #'suite-resolver)
                                       (error (condition) condition))))))
          (tape:do-elements (test words (member-index words strings group "tests"))
            (let* ((data (member-index words strings test "data"))
                   (expected (tape:true-p
                              (tape:word words (member-index words strings
                                                             test "valid"))))
                   (problems
                     (loop for (label . validator) in validators
                           for outcome
                             = (if (typep validator 'condition)
                                   validator
                                   (handler-case
                                       (and (funcall
                                             (jsonschema::validator-function
                                              validator)
                                             words strings data)
                                            t)
                                     (error (condition) condition)))
                           unless (eq outcome expected)
                             collect (list label outcome))))
              (incf (tally-run tally))
              (if problems
                  (push (list file (text group "description")
                              (text test "description") problems)
                        (tally-failures tally))
                  (incf (tally-passed tally))))))))))

(defun run-suite-directory (directory dialect &key optional)
  "Run the test files of DIRECTORY, a name below tests/ of the suite;
with OPTIONAL those of its optional subdirectory. Returns a TALLY."
  (let ((tally (make-tally)))
    (dolist (pathname (sort (directory
                             (merge-pathnames
                              (format nil "tests/~a/~:[~;optional/**/~]*.json"
                                      directory optional)
                              *suite-directory*))
                            #'string< :key #'namestring))
      (if (find-if (lambda (entry)
                     (and (string= (first entry) directory)
                          (string= (second entry) (file-namestring pathname))))
                   *skipped-files*)
          (push (list (file-namestring pathname) "skipped")
                (tally-not-runnable tally))
          (let ((before jsonschema::**fallback-count**))
            (run-suite-file pathname dialect tally)
            (when (> jsonschema::**fallback-count** before)
              (push (cons (file-namestring pathname)
                          (- jsonschema::**fallback-count** before))
                    (tally-fallbacks tally))))))
    tally))

(defun report-tally (label tally &key (details 0))
  (format t "~&~14a ~5d run ~5d passed ~5d failed~%" label (tally-run tally)
          (tally-passed tally) (length (tally-failures tally)))
  (when (tally-fallbacks tally)
    (format t "~&  fallbacks:~:{ ~a ~d~:^,~}~%"
            (loop for (file . count) in (reverse (tally-fallbacks tally))
                  collect (list file count))))
  (loop for (file reason) in (reverse (tally-not-runnable tally))
        do (format t "~&  not runnable: ~a: ~a~%" file reason))
  (loop for (file group test problems) in (reverse (tally-failures tally))
        repeat details
        do (format t "~&  ~a: ~a / ~a:~{ ~{~a gave ~a~}~^;~}~%"
                   file group test problems)))

(deftest test-suite ()
  (is (probe-file *suite-directory*)
      "The test suite is missing; run script/fetch-test-suite.sh.")
  (dolist (entry *skipped-files*)
    (is (and (stringp (third entry)) (plusp (length (third entry))))))
  (loop for (directory . dialect) in *suite-dialects*
        do (let ((required (run-suite-directory directory dialect))
                 (optional (run-suite-directory directory dialect :optional t)))
             (report-tally directory required :details 50)
             (report-tally (format nil "  optional") optional)
             (is (plusp (tally-run required)))
             (is (null (tally-not-runnable required)))
             (is (null (tally-fallbacks required)))
             (is (= (tally-run required) (tally-passed required))))))
