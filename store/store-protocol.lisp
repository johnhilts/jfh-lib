(in-package #:jfh-store)

;; TODO - come back and add documentation; we can grab from the files in the "old" directory

(defvar *app-data-path* ".")

(defclass database () ()) ;; unused ATM
(defclass flat-file () ())

(defclass reader-entry ()
  ((%reader-name :reader reader-name :initarg :reader-name)
   (%slot-boundp-check :reader slot-boundp-check :initarg :slot-boundp-check)))

(defclass user-index (flat-file)
  ((%user-id :reader user-id :initarg :user-id))) ;; index file in the users folder
(defclass non-unique-user-index (user-index) ()) ;; index file in the users folder that can have multiple entries for the same USER-ID.
(defclass user-settings (flat-file)
  ((%user-id :reader user-id :initarg :user-id))) ;; user settings in users/{user-id}/ sub-folder
(defclass user-data (flat-file)
  ((%data-id :reader data-id :initarg :data-id :documentation "To auto-generate a GUID for %DATA-ID, use an empty string argument for :DATA-ID when making an instance of USER-DATA or a sub-class.")
   (%user-id :reader user-id :initarg :user-id))) ;; data in users/{user-id}/ sub-folder
(defclass user-data-large (user-data) ()) ;; unused for now, but meant to handle large datasets that are difficult to just READ
(defclass config-data (flat-file) ()) ;; configuration data in app root folder

;; TODO - should these be defined here? Do they have to be ??
(defclass user-login-index (user-index)
  ((%user-login :reader user-login :initarg :user-login)))
(defclass user-fingerprint-index (user-index)
  ((%user-fingerprint :reader user-fingerprint :initarg :user-fingerprint)))
(defclass user-api-key-index (user-index)
  ((%user-api-key :reader user-api-key :initarg :user-api-key)))

(defvar *non-serialized-fields* ())

(define-condition no-data-match (condition)
  ((%the-class-name :accessor the-class-name :initarg :the-class-name)
   (%user-id :accessor user-id :initarg :user-id :initform nil)
   (%where :accessor where :initarg :where :initform nil)))

(defgeneric make-instance* (class-name &key where user-id))
(defgeneric serialize-object->list (object))
(defgeneric save-object (object &key save-name))
(defgeneric delete-object (object &key save-name))
(defgeneric save-index (index &key save-name))
(defgeneric update-data (object save-name))
(defgeneric delete-data (object save-name))
(defgeneric get-direct-readers (class))
(defgeneric user-exists (object)
  (:documentation "Input: a user-* object. Output: t if a directory exits for that user, otherwise nil."))
