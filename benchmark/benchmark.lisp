;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema/benchmark)

(defun workload-file (name)
  (asdf:system-relative-pathname "schematicl-jsonschema"
                                 (format nil "benchmark/workloads/~a" name)))

(defun file-octets (pathname)
  (with-open-file (stream pathname :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length stream)
                              :element-type '(unsigned-byte 8))))
      (read-sequence octets stream)
      octets)))

(defun scaling-instance (count)
  "An array of COUNT objects of the flat kind, as JSON text."
  (with-output-to-string (out)
    (write-char #\[ out)
    (dotimes (i count)
      (unless (zerop i) (write-char #\, out))
      (format out "{\"values\":[~{~d~^,~}],\"name\":\"item ~d\",\"active\":~a}"
              (loop for k from 0 below 10 collect (mod (* (+ i k) 37) 100))
              i (if (evenp i) "true" "false")))
    (write-char #\] out)))

(defun scaling-schema ()
  "The schema of an array of objects of the flat kind."
  (format nil "{\"type\":\"array\",\"items\":~a}"
          (sb-ext:octets-to-string (file-octets (workload-file "flat.schema.json"))
                                   :external-format :utf-8)))

(defstruct workload
  name          ; printed
  target        ; nanoseconds per call, or NIL
  instance      ; JSON text or bytes of the instance that is timed
  (expected t)  ; the verdict on that instance
  invalid       ; list of JSON texts that must be rejected
  contenders    ; list of (label . validator)
  (unit 1))     ; elements per call, for a cost per element

(defun specimen (function)
  (cons "specimen" (jsonschema::%make-validator function)))

(defun compiled (schema)
  "A contender compiled from SCHEMA, the name of a schema file of the
workloads or JSON text."
  (cons "compiled"
        (jsonschema:compile-schema
         (if (char= (char schema 0) #\{)
             schema
             (workload-file schema)))))

(defun closed-schema (count)
  "An object schema with COUNT properties of mixed types, three of them
required, that accepts no other member."
  (with-output-to-string (out)
    (format out "{\"type\":\"object\",\"additionalProperties\":false,")
    (format out "\"required\":[\"field0\",\"field1\",\"field2\"],\"properties\":{")
    (dotimes (i count)
      (format out "~:[,~;~]\"field~d\":{\"type\":\"~a\"}" (zerop i) i
              (nth (mod i 4) '("integer" "string" "boolean" "number"))))
    (format out "}}")))

(defun closed-instance (count &key extra wrong-first)
  "An instance for CLOSED-SCHEMA with every property; EXTRA appends a
member the schema does not know, WRONG-FIRST gives the first a wrong
type."
  (with-output-to-string (out)
    (write-char #\{ out)
    (dotimes (i count)
      (format out "~:[,~;~]\"field~d\":~a" (zerop i) i
              (if (and wrong-first (zerop i))
                  "\"x\""
                  (nth (mod i 4) '("17" "\"text\"" "true" "2.5")))))
    (when extra (format out ",\"other\":1"))
    (write-char #\} out)))

(defparameter *kinds* '("circle" "square" "triangle" "polygon" "ellipse" "line"))

(defun tagged-schema ()
  "A oneOf over object schemas that differ in the constant of one
member."
  (format nil "{\"oneOf\":[~{~a~^,~}]}"
          (loop for kind in *kinds*
                for i from 0
                collect (format nil "{\"type\":\"object\",\"properties\":{\"kind\":{\"const\":\"~a\"},\"size~d\":{\"type\":\"number\",\"minimum\":0},\"label\":{\"type\":\"string\"}},\"required\":[\"kind\",\"size~d\"]}"
                                kind i i))))

(defun large-schema (count)
  "A schema with COUNT definitions of six keywords and properties each,
which refer to each other, in the manner of an interface description."
  (with-output-to-string (out)
    (format out "{\"$ref\":\"#/$defs/type0\",\"$defs\":{")
    (dotimes (i count)
      (format out "~:[,~;~]\"type~d\":{\"type\":\"object\",\"required\":[\"id\"],\"properties\":{\"id\":{\"type\":\"integer\",\"minimum\":0},\"name\":{\"type\":\"string\",\"maxLength\":40},\"tags\":{\"type\":\"array\",\"items\":{\"type\":\"string\"}},\"next\":{\"$ref\":\"#/$defs/type~d\"},\"other\":{\"$ref\":\"#/$defs/type~d\"}}}"
              (zerop i) i (mod (1+ i) count) (mod (* 7 (1+ i)) count)))
    (format out "}}")))

(defun large-instance (depth)
  (if (zerop depth)
      "{\"id\":1,\"name\":\"leaf\",\"tags\":[\"a\",\"b\"]}"
      (format nil "{\"id\":~d,\"name\":\"node\",\"tags\":[\"x\"],\"next\":~a,\"other\":~a}"
              depth (large-instance (1- depth)) (large-instance (1- depth)))))

(defun fhir-file (name)
  (probe-file (asdf:system-relative-pathname
               "schematicl-jsonschema" (format nil "vendor/fhir-r4/~a" name))))

(defun fhir-workloads ()
  "The workloads on the FHIR schema, when script/fetch-fhir.sh has
fetched it."
  (let ((schema (fhir-file "fhir.schema.json")))
    (if (null schema)
        (progn (format t "~&FHIR workloads skipped: run script/fetch-fhir.sh ~
to fetch the schema.~%")
               '())
        (let ((contender (cons "compiled" (jsonschema:compile-schema schema))))
          (loop for example in '("patient-example" "observation-example"
                                 "bundle-example")
                collect (make-workload
                         :name (format nil "fhir/~a"
                                       (subseq example 0 (position #\- example)))
                         :instance (file-octets
                                    (fhir-file (format nil "~a.json" example)))
                         :contenders (list contender)))))))

(defun workloads ()
  (flet ((file (name) (file-octets (workload-file name))))
    (list
     (make-workload :name "floor"
                    :instance "null"
                    :contenders (list (specimen #'floor-specimen)))
     (make-workload :name "enum" :target 20
                    :instance (file "enum.instance.json")
                    :invalid '("\"coppex\"" "\"coppe\"" "\"coppers\"" "\"xopper\""
                               "\"\"" "7" "null" "[\"copper\"]")
                    :contenders (list (compiled "enum.schema.json")
                                      (specimen #'enum-specimen)))
     (make-workload :name "flat" :target 100
                    :instance (file "flat.instance.json")
                    :invalid '("[]" "{}" "{\"values\":[1]}" "{\"name\":\"n\"}"
                               "{\"values\":[1,2.5],\"name\":\"n\"}"
                               "{\"values\":{},\"name\":\"n\"}"
                               "{\"values\":[],\"name\":1}"
                               "{\"values\":[],\"name\":\"n\",\"active\":0}"
                               "{\"values\":[],\"values\":[\"x\"],\"name\":\"n\"}")
                    :contenders (list (compiled "flat.schema.json")
                                      (specimen #'flat-specimen)))
     (make-workload :name "numbers" :target 700
                    :instance (file "numbers.instance.json")
                    :invalid '("{}" "[1,2,-1]" "[1,-0.5]" "[\"1\"]" "[1,null]"
                               "[-1e-999999]" "[5,-9223372036854775808]")
                    :contenders (list (compiled "numbers.schema.json")
                                      (specimen #'numbers-specimen)))
     (make-workload :name "recursive" :target 450
                    :instance (file "recursive.instance.json")
                    :invalid '("[]" "{}" "{\"id\":1.5}" "{\"id\":1,\"kids\":{}}"
                               "{\"id\":1,\"kids\":[{\"id\":2},{}]}"
                               "{\"id\":1,\"kids\":[{\"id\":2,\"kids\":[{\"id\":\"3\"}]}]}")
                    :contenders (list (compiled "recursive.schema.json")
                                      (specimen #'recursive-specimen)))
     (make-workload :name "strings" :target 1700
                    :instance (file "strings.instance.json")
                    :invalid '("{}" "[\"a\"]" "[\"ab\",\"aB\"]" "[\"ab\",7]"
                               "[\"abcdefghijklmnopqrstu\"]" "[\"ab\",\"a-b\"]"
                               "[\"gr\\u00fcn\"]")
                    :contenders (list (compiled "strings.schema.json")
                                      (specimen #'strings-specimen)))
     ;; the same workloads on instances that fail early and late
     (make-workload :name "flat/early" :expected nil
                    :instance "{\"values\":\"x\",\"name\":\"benchmark flat\",\"active\":true}"
                    :contenders (list (compiled "flat.schema.json")))
     (make-workload :name "flat/late" :expected nil
                    :instance "{\"values\":[3,14,15,92,65,35,89,79,32,38],\"name\":\"benchmark flat\",\"active\":1}"
                    :contenders (list (compiled "flat.schema.json")))
     (make-workload :name "numbers/early" :expected nil
                    :instance (format nil "[-1~{,~d~}]" (loop for i from 1 below 100 collect i))
                    :contenders (list (compiled "numbers.schema.json")))
     (make-workload :name "numbers/late" :expected nil
                    :instance (format nil "[~{~d,~}-1]" (loop for i from 1 below 100 collect i))
                    :contenders (list (compiled "numbers.schema.json")))
     (make-workload :name "numbers/bound"
                    :instance (format nil "[~{~a~^,~}]" (loop repeat 100 collect "0.0"))
                    :contenders (list (compiled "numbers.schema.json")))
     ;; further shapes
     (make-workload :name "closed"
                    :instance (closed-instance 24)
                    :invalid (list (closed-instance 24 :extra t)
                                   (closed-instance 24 :wrong-first t) "{}")
                    :contenders (list (compiled (closed-schema 24))))
     (make-workload :name "closed/early" :expected nil
                    :instance (closed-instance 24 :wrong-first t)
                    :contenders (list (compiled (closed-schema 24))))
     (make-workload :name "closed/late" :expected nil
                    :instance (closed-instance 24 :extra t)
                    :contenders (list (compiled (closed-schema 24))))
     (make-workload :name "tagged"
                    :instance "{\"kind\":\"ellipse\",\"size4\":2.5,\"label\":\"e\"}"
                    :invalid '("{\"kind\":\"ellipse\",\"size3\":1}"
                               "{\"kind\":\"oval\",\"size4\":1}" "{\"size4\":1}"
                               "{\"kind\":\"line\",\"size5\":-1}")
                    :contenders (list (compiled (tagged-schema))))
     (make-workload :name "large"
                    :instance (large-instance 4)
                    :invalid (list "{}" "{\"id\":1,\"next\":{\"id\":-1}}")
                    :contenders (list (compiled (large-schema 60))))
     (make-workload :name "scaling/100" :unit 100
                    :instance (scaling-instance 100)
                    :invalid '("[{}]")
                    :contenders (list (compiled (scaling-schema))
                                      (specimen #'scaling-specimen)))
     (make-workload :name "scaling/1000" :unit 1000
                    :instance (scaling-instance 1000)
                    :contenders (list (compiled (scaling-schema))
                                      (specimen #'scaling-specimen)))
     (make-workload :name "scaling/10000" :unit 10000
                    :instance (scaling-instance 10000)
                    :contenders (list (compiled (scaling-schema))
                                      (specimen #'scaling-specimen))))))

(defun check-verdicts (workload)
  "Signal an error unless every contender accepts the instance of
WORKLOAD and rejects its invalid instances."
  (loop for (label . validator) in (workload-contenders workload)
        do (unless (eq (workload-expected workload)
                       (jsonschema:validate
                        validator
                        (jaysimd:parse-document (workload-instance workload))))
             (error "~a/~a gives the wrong verdict on its instance."
                    (workload-name workload) label))
           (dolist (json (workload-invalid workload))
             (when (jsonschema:validate validator (jaysimd:parse-document json))
               (error "~a/~a accepts ~a." (workload-name workload) label json)))))

(defun time-calls (validator document calls)
  "Nanoseconds per call, bytes allocated per call and the number of
true verdicts over CALLS validations."
  (declare (type fixnum calls))
  (let ((valid 0)
        (bytes (sb-ext:get-bytes-consed))
        (start (get-internal-real-time)))
    (declare (type fixnum valid))
    (dotimes (i calls)
      (when (jsonschema:validate validator document)
        (incf valid)))
    (let ((ticks (- (get-internal-real-time) start))
          (consed (- (sb-ext:get-bytes-consed) bytes)))
      (values (/ (* ticks (/ 1d9 internal-time-units-per-second)) calls)
              (/ consed (float calls 1d0))
              valid))))

(defun measure (validator document calls repetitions expected)
  "The minimum and the maximum of the nanoseconds per call over
REPETITIONS runs, the largest allocation per call, and true when every
verdict was EXPECTED."
  (dotimes (i 10000)
    (jsonschema:validate validator document))
  (sb-ext:gc :full t)
  (let ((fastest nil) (slowest 0) (allocated 0) (valid t))
    (dotimes (i repetitions)
      (multiple-value-bind (time bytes count)
          (time-calls validator document calls)
        (setf fastest (if fastest (min fastest time) time)
              slowest (max slowest time)
              allocated (max allocated bytes))
        (unless (= count (if expected calls 0))
          (setf valid nil))))
    (values fastest slowest allocated valid)))

(defun run (&key (calls 2000000) (repetitions 5) only)
  "Run the benchmark and print one line per workload and contender:
the minimum time per validation over REPETITIONS runs of CALLS
validations each, the spread of the runs, the bytes allocated per
validation and the target. ONLY, a list of names, restricts the run to
those workloads. Returns true unless a verdict was wrong or a workload
with a target allocated."
  (let ((success t))
    (format t "~&~14a ~10a ~12a ~8a ~8a ~10a~%"
            "workload" "contender" "ns" "spread" "bytes" "target")
    (dolist (workload (append (workloads) (fhir-workloads)))
      (when (or (null only) (member (workload-name workload) only
                                    :test #'string=))
        (check-verdicts workload)
        (let ((document (jaysimd:parse-document (workload-instance workload)))
              (unit (workload-unit workload))
              (target (workload-target workload)))
          (loop for (label . validator) in (workload-contenders workload)
                do (multiple-value-bind (fastest slowest allocated valid)
                       (measure validator document
                                (max 20 (floor calls unit)) repetitions
                                (workload-expected workload))
                     (let ((allocates (>= allocated 0.5d0)))
                       (when (or (not valid) (and target allocates))
                         (setf success nil))
                       (format t "~14a ~10a ~12,1f ~7,0f% ~8,1f ~10a~@[ ~a~]~%"
                               (workload-name workload) label
                               (/ fastest unit)
                               (* 100 (/ (- slowest fastest) fastest))
                               allocated
                               (cond ((null target) "")
                                     ((<= fastest target)
                                      (format nil "~d met" target))
                                     (t (format nil "~d MISSED" target)))
                               (cond ((not valid) "WRONG VERDICT")
                                     ((and target allocates) "ALLOCATES")))))))))
    (report-compilation)
    success))

(defun report-compilation ()
  (format t "~&~%~32a ~10a~%" "compile-schema" "ms")
  (flet ((report (name schema &rest arguments)
           (let ((start (get-internal-real-time)))
             (apply #'jsonschema:compile-schema schema arguments)
             (format t "~32a ~10,1f~%" name
                     (/ (* 1000.0 (- (get-internal-real-time) start))
                        internal-time-units-per-second)))))
    (loop for (name uri dialect)
            in '(("metaschema draft 4" "http://json-schema.org/draft-04/schema" :draft4)
                 ("metaschema draft 6" "http://json-schema.org/draft-06/schema" :draft6)
                 ("metaschema draft 7" "http://json-schema.org/draft-07/schema" :draft7)
                 ("metaschema 2019-09" "https://json-schema.org/draft/2019-09/schema" :draft2019-09)
                 ("metaschema 2020-12" "https://json-schema.org/draft/2020-12/schema" :draft2020-12))
          do (report name (format nil "{\"$ref\":\"~a\"}" uri)
                     :default-dialect dialect))
    (report "large (60 definitions)" (large-schema 60))
    (report "closed (24 properties)" (closed-schema 24))
    (let ((fhir (fhir-file "fhir.schema.json")))
      (when fhir
        (report "fhir, units on first use" fhir)
        ;; the first run of the benchmark on a machine writes the cache
        (let ((cache (merge-pathnames "schematicl-benchmark-fhir.fasl"
                                      (uiop:temporary-directory))))
          (report (if (probe-file cache)
                      "fhir, from its cache"
                      "fhir, all units into a cache")
                  fhir :cache cache))
        (report-interpreted fhir)))))

(defun report-interpreted (schema)
  "Print the time of a validation that is answered by the interpreter
because no unit of SCHEMA is compiled."
  (let ((validator (jsonschema:compile-schema schema
                                              :missing-units :interpret)))
    (format t "~&~%~32a ~10a~%" "no unit compiled" "ms")
    (dolist (example '("patient-example" "observation-example"
                       "bundle-example"))
      (let ((document (jaysimd:parse-document
                       (file-octets (fhir-file (format nil "~a.json"
                                                       example)))))
            (fastest nil))
        (dotimes (repetition 5)
          (let ((start (get-internal-real-time)))
            (dotimes (i 200)
              (jsonschema:validate validator document))
            (let ((elapsed (- (get-internal-real-time) start)))
              (setf fastest (if fastest (min fastest elapsed) elapsed)))))
        (format t "~32a ~10,3f~%" (format nil "fhir/~a" example)
                (/ (* 1000.0 fastest)
                   (* 200 internal-time-units-per-second)))))))
