(in-package #:jfh-security)

(defparameter *chasi-encryption-keys* (make-hash-table :test #'equalp))

(defparameter *encryption-key* nil)

(defparameter *cache-encryption-key* nil)

(defparameter *user-api-key* nil)

(defparameter *fetch-key-fallback* (make-hash-table :test #'equalp))

(defun generate-random-iv ()
  "Generate a random initialization vector (IV) for AES."
  (ironclad:random-data 16))

(defun fetch-key ()
  "Fetch key from cache"
  (or
   *encryption-key*
   (let ((encryption-key (funcall (gethash *user-api-key* *fetch-key-fallback*))))
     (when *cache-encryption-key*
       (setf *encryption-key* encryption-key))
     encryption-key)))
