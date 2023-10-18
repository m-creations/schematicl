;;;; SPDX-License-Identifier: AGPL-3.0-or-later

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

(defstruct workload
  name          ; printed
  target        ; nanoseconds per call, or NIL
  instance      ; JSON text or bytes of the valid instance
  invalid       ; list of JSON texts that must be rejected
  contenders    ; list of (label . validator)
  (unit 1))     ; elements per call, for a cost per element

(defun specimen (function)
  (cons "specimen" (jsonschema::%make-validator function)))

(defun compiled (schema-file)
  (cons "compiled" (jsonschema:compile-schema (workload-file schema-file))))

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
     (make-workload :name "scaling/100" :unit 100
                    :instance (scaling-instance 100)
                    :invalid '("[{}]")
                    :contenders (list (specimen #'scaling-specimen)))
     (make-workload :name "scaling/1000" :unit 1000
                    :instance (scaling-instance 1000)
                    :contenders (list (specimen #'scaling-specimen)))
     (make-workload :name "scaling/10000" :unit 10000
                    :instance (scaling-instance 10000)
                    :contenders (list (specimen #'scaling-specimen))))))

(defun check-verdicts (workload)
  "Signal an error unless every contender accepts the instance of
WORKLOAD and rejects its invalid instances."
  (loop for (label . validator) in (workload-contenders workload)
        do (unless (jsonschema:validate
                    validator (jaysimd:parse-document (workload-instance workload)))
             (error "~a/~a rejects its instance."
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

(defun measure (validator document calls repetitions)
  "The minimum and the maximum of the nanoseconds per call over
REPETITIONS runs, the largest allocation per call, and true when every
verdict was true."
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
        (unless (= count calls)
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
    (dolist (workload (workloads))
      (when (or (null only) (member (workload-name workload) only
                                    :test #'string=))
        (check-verdicts workload)
        (let ((document (jaysimd:parse-document (workload-instance workload)))
              (unit (workload-unit workload))
              (target (workload-target workload)))
          (loop for (label . validator) in (workload-contenders workload)
                do (multiple-value-bind (fastest slowest allocated valid)
                       (measure validator document
                                (max 20 (floor calls unit)) repetitions)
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
    success))
