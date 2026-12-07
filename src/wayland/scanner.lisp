;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Florian Marrero Liestmann <f.m.liestmann@fx-ttr.de>

(in-package #:nucleotide.wayland)

(defun lisp-name (wire-name)
  (substitute #\- #\_ (string-upcase wire-name)))

(defun lispify (wire-name)
  (intern (lisp-name wire-name)))

(defun lispify-keyword (wire-name)
  (intern (lisp-name wire-name) '#:keyword))

(defun enum-constant-string (interface enum entry)
  (format nil "+~A-~A-~A+" (lisp-name interface) (lisp-name enum) (lisp-name entry)))

(defun enum-constant-name (interface enum entry)
  (intern (enum-constant-string interface enum entry)))

(defun parse-enum-value (string)
  (if (and (> (length string) 2) (string-equal "0x" string :end2 2))
      (parse-integer string :start 2 :radix 16)
      (parse-integer string)))

(defparameter *wire-types*
  '(("uint" . :uint) ("int" . :int) ("fixed" . :fixed)
    ("string" . :string) ("array" . :array)))

(defun wire-type (type)
  (or (cdr (assoc type *wire-types* :test #'string=))
      (nucleotide-error "unknown arg type ~S" type)))

(defun request-arg-spec (arg)
  (let ((type (xml:attribute arg "type"))
        (interface (xml:attribute arg "interface")))
    (list (lispify (xml:attribute arg "name"))
          (cond ((string= type "new_id")
                 (if interface (list :new-id (lispify interface)) :new-id))
                ((string= type "object") '(:object))
                (t (wire-type type))))))

(defun event-arg-spec (arg)
  (let ((type (xml:attribute arg "type"))
        (interface (xml:attribute arg "interface")))
    (list (lispify (xml:attribute arg "name"))
          (cond ((string= type "new_id") (list :new-id (lispify interface)))
                ((string= type "object") '(:object))
                (t (wire-type type))))))

(defun enum-forms (interface-name enum)
  (loop :for entry :in (xml:children-named enum "entry")
        :collect `(defconstant ,(enum-constant-name interface-name
                                                    (xml:attribute enum "name")
                                                    (xml:attribute entry "name"))
                    ,(parse-enum-value (xml:attribute entry "value")))))

(defun request-form (class request opcode)
  (let ((since (xml:attribute request "since"))
        (destructor (equal (xml:attribute request "type") "destructor")))
    `(define-request (,class ,(lispify (xml:attribute request "name")) ,opcode
                             ,@(when destructor '(:destructor t))
                             ,@(when since `(:since ,(parse-integer since))))
       ,@(mapcar #'request-arg-spec (xml:children-named request "arg")))))

(defun event-form (class event opcode)
  `(define-event (,class ,(lispify-keyword (xml:attribute event "name")) ,opcode)
     ,@(mapcar #'event-arg-spec (xml:children-named event "arg"))))

(defun interface-forms (interface &optional omit-requests)
  (let* ((wire-name (xml:attribute interface "name"))
         (class (lispify wire-name)))
    (append
     (loop :for request :in (xml:children-named interface "request")
           :for opcode :from 0
           :unless (member (format nil "~A.~A" wire-name (xml:attribute request "name"))
                           omit-requests :test #'equal)
           :collect (request-form class request opcode))
     (loop :for event :in (xml:children-named interface "event")
           :for opcode :from 0
           :collect (event-form class event opcode))
     (loop :for enum :in (xml:children-named interface "enum")
           :append (enum-forms wire-name enum)))))

(defun protocol-forms (root &optional omit-requests)
  (unless (string= "protocol" (xml:node-name root))
    (nucleotide-error "not a Wayland protocol: root element is <~A>"
                      (xml:node-name root)))
  (let ((interfaces (xml:children-named root "interface")))
    (append
     (mapcar (lambda (interface)
               `(define-interface ,(lispify (xml:attribute interface "name"))
                    ,(xml:attribute interface "name")))
             interfaces)
     (loop :for interface :in interfaces :append (interface-forms interface omit-requests)))))

(defun protocol-file-forms (pathname &optional omit-requests)
  (protocol-forms (xml:parse (uiop:read-file-string pathname)) omit-requests))

(defmacro define-protocol (file &key omit-requests)
  "Define the classes, requests, events and enum constants of the Wayland
protocol in protocol/FILE at compile time, named in the current package.
OMIT-REQUESTS names interface.request pairs to leave undefined without changing
wire opcodes, for requests the client cannot send yet."
  `(progn
     ,@(protocol-file-forms
        (merge-pathnames file (asdf:system-relative-pathname
                               "nucleotide" "protocol/"))
        omit-requests)))
