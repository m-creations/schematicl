;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema/test)

(defun run-threads (count function)
  "Call FUNCTION with a thread number in COUNT threads that start
together; returns their results."
  (let* ((gate (sb-thread:make-semaphore))
         (threads (loop for i from 0 below count
                        collect (let ((i i))
                                  (sb-thread:make-thread
                                   (lambda ()
                                     (sb-thread:wait-on-semaphore gate)
                                     (handler-case (funcall function i)
                                       (error (condition) condition))))))))
    (sb-thread:signal-semaphore gate count)
    (mapcar #'sb-thread:join-thread threads)))

(defparameter *thread-schema*
  "{\"$ref\":\"#/$defs/node\",
    \"$defs\":{\"node\":{\"type\":\"object\",\"required\":[\"id\"],
      \"properties\":{\"id\":{\"type\":\"integer\",\"minimum\":0},
                      \"tag\":{\"type\":\"string\",\"pattern\":\"^[a-z]+(-[a-z]+)*$\"},
                      \"kids\":{\"type\":\"array\",\"items\":{\"$ref\":\"#/$defs/node\"}}},
      \"unevaluatedProperties\":false}}}")

(defparameter *thread-instances*
  '(("{\"id\":1,\"tag\":\"a-b\",\"kids\":[{\"id\":2},{\"id\":3,\"kids\":[]}]}" . t)
    ("{\"id\":1,\"kids\":[{\"id\":2},{\"id\":-3}]}" . nil)
    ("{\"id\":1,\"tag\":\"A\"}" . nil)
    ("{\"id\":1,\"kids\":[{\"id\":2,\"extra\":true}]}" . nil)
    ("{\"id\":1}" . t)))

(defun check-instances (validator rounds)
  "The number of wrong verdicts of VALIDATOR over ROUNDS passes."
  (let ((documents (loop for (json . expected) in *thread-instances*
                         collect (cons (jaysimd:parse-document json) expected)))
        (wrong 0))
    (dotimes (i rounds wrong)
      (loop for (document . expected) in documents
            do (unless (eq expected (jsonschema:validate validator document))
                 (incf wrong))))))

(deftest test-shared-validator ()
  (let ((validator (jsonschema:compile-schema *thread-schema*)))
    (is (equal (make-list 8 :initial-element 0)
               (run-threads 8 (lambda (i)
                                (declare (ignore i))
                                (check-instances validator 5000)))))))

(deftest test-units-on-first-use-in-threads ()
  ;; every function in a unit of its own, none compiled yet: the threads
  ;; race for the first use
  (dotimes (attempt 5)
    (let ((validator (let ((jsonschema::*unit-limit* 0)
                           (jsonschema::*eager-limit* 0))
                       (jsonschema:compile-schema *thread-schema*))))
      (is (equal (make-list 8 :initial-element 0)
                 (run-threads 8 (lambda (i)
                                  (declare (ignore i))
                                  (check-instances validator 200))))))))

(deftest test-concurrent-compilation ()
  (is (equal
       (make-list 8 :initial-element 0)
       (run-threads
        8
        (lambda (i)
          (let ((wrong 0))
            (dotimes (round 10 wrong)
              ;; a schema of its own per thread and round
              (let* ((limit (+ i round))
                     (validator
                       (jsonschema:compile-schema
                        (format nil "{\"type\":\"array\",\"maxItems\":~d,
                                      \"items\":{\"type\":\"string\",
                                                 \"pattern\":\"^t~d-[a-z]+$\"}}"
                                limit i))))
                (flet ((check (json expected)
                         (unless (eq expected (valid-p validator json))
                           (incf wrong))))
                  (check (format nil "[~{\"t~d-ab\"~^,~}]"
                                 (make-list limit :initial-element i))
                         t)
                  (check (format nil "[~{\"t~d-ab\"~^,~}]"
                                 (make-list (1+ limit) :initial-element i))
                         nil)
                  ;; another thread's prefix
                  (check (format nil "[\"t~d-ab\"]" (1+ i)) nil))))))))))

(deftest test-recursion-ends-in-a-condition ()
  (let ((schema (raw-of "{\"anyOf\":[{\"anyOf\":[{\"$ref\":\"#\"},{\"type\":\"null\"}]},
                                     {\"type\":\"boolean\"}]}")))
    (loop for (label . make) in *engines*
          do (let ((validator (funcall make schema :draft2020-12
                                       (lambda (uri) (declare (ignore uri)) nil))))
               (is (equal '(:condition)
                          (run-threads
                           1
                           (lambda (i)
                             (declare (ignore i))
                             (handler-case (progn (valid-p validator "7") :verdict)
                               (jsonschema:recursion-limit-exceeded ()
                                 :condition)
                               (storage-condition () :stack)))))
                   "engine ~a" label)))))
