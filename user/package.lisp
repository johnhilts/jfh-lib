(in-package #:cl-user)

(defpackage #:jfh-user
  (:use #:common-lisp)
  (:export
   #:application-user
   #:application-meta-user
   #:application-secure-user
   #:application-user-id
   #:application-user-login
   #:application-user-api-key
   #:application-user-fingerprint
   #:application-user-identifier
   #:user-id
   #:user-login
   #:user-password
   #:user-api-key
   #:user-fingerprint
   #:user-index-entry
   #:user-login-index-entry
   #:user-api-key-index-entry
   #:user-fingerprint-index-entry
   #:make-user-login-index-entry
   #:make-application-user
   #:read-user-info
   #:get-secure-user-info
   #:save-index
   #:save-new-application-user
   #:save-application-user
   #:get-user-info
   #:get-secure-user-info
   #:hash-password))
