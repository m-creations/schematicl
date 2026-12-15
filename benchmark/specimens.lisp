;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:schematicl-jsonschema/benchmark)

(defmacro define-specimen (name &body body)
  "Define NAME as a validator function over WORDS, STRINGS and AT."
  `(defun ,name (words strings at)
     ,(tape:validator-declarations 'words 'strings 'at)
     ,@body))

(define-specimen floor-specimen
  t)

(define-specimen enum-specimen
  (tape:name-case (strings (tape:word words at))
    (("lamp" "river" "candle" "orchard" "window" "stone" "harbour" "meadow"
      "lantern" "bridge" "copper" "violet" "timber" "mountain" "garden"
      "pebble" "thunder" "willow" "anchor" "blossoms")
     t)
    (otherwise nil)))

(declaim (inline flat-p))
(define-specimen flat-p
  (let ((seen 0))
    (declare (type (unsigned-byte 2) seen))
    (block check
      (unless (tape:object-p (tape:word words at))
        (return-from check nil))
      (tape:do-members (name value words at)
        (tape:name-case (strings name)
          ("values"
           (unless (tape:array-p (tape:word words value))
             (return-from check nil))
           (tape:do-elements (element words value)
             (unless (tape:integral-number-p words strings element)
               (return-from check nil)))
           (setf seen (logior seen 1)))
          ("name"
           (unless (tape:string-p (tape:word words value))
             (return-from check nil))
           (setf seen (logior seen 2)))
          ("active"
           (unless (tape:boolean-p (tape:word words value))
             (return-from check nil)))
          (otherwise nil)))
      (= seen 3))))

(define-specimen flat-specimen
  (flat-p words strings at))

(define-specimen numbers-specimen
  (block check
    (unless (tape:array-p (tape:word words at))
      (return-from check nil))
    (tape:do-elements (element words at)
      (let ((tag (tape:tag (tape:word words element))))
        (cond ((= tag tape:+signed+)
               (when (minusp (tape:signed-value words element))
                 (return-from check nil)))
              ((= tag tape:+double+)
               (let ((double (tape:double-value words element)))
                 (cond ((> double 0d0))
                       ((< double 0d0) (return-from check nil))
                       ((minusp (tape:exact-compare
                                 (tape:exact-value words strings element) 0))
                        (return-from check nil)))))
              ((= tag tape:+unsigned+))
              (t (return-from check nil)))))
    t))

(define-specimen recursive-specimen
  (labels ((node (at)
             (declare (type tape:index at))
             (let ((seen 0))
               (declare (type bit seen))
               (unless (tape:object-p (tape:word words at))
                 (return-from node nil))
               (tape:do-members (name value words at)
                 (tape:name-case (strings name)
                   ("id"
                    (unless (tape:integral-number-p words strings value)
                      (return-from node nil))
                    (setf seen 1))
                   ("kids"
                    (unless (tape:array-p (tape:word words value))
                      (return-from node nil))
                    (tape:do-elements (element words value)
                      (unless (node element)
                        (return-from node nil))))
                   (otherwise nil)))
               (= seen 1))))
    (node at)))

(define-specimen strings-specimen
  (block check
    (unless (tape:array-p (tape:word words at))
      (return-from check nil))
    (tape:do-elements (element words at)
      (let ((word (tape:word words element)))
        (unless (tape:short-string-p word)
          (return-from check nil))
        (let ((length (tape:short-length word))
              (offset (tape:string-offset word)))
          (unless (<= 2 length 20)
            (return-from check nil))
          (loop for i of-type tape:offset from offset below (+ offset length)
                do (unless (<= 97 (tape:load-8 strings i) 122)
                     (return-from check nil))))))
    t))

(define-specimen scaling-specimen
  (block check
    (unless (tape:array-p (tape:word words at))
      (return-from check nil))
    (tape:do-elements (element words at)
      (unless (flat-p words strings element)
        (return-from check nil)))
    t))
