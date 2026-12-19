(in-package #:cl-user)

(defpackage #:jfh-security
  (:use #:common-lisp)
  (:export
   #:aes
   #:get-encryption-key
   #:cache-encryption-key
   #:encrypt
   #:decrypt
   #:generate-random-iv
   #:fetch-key
   #:cipher
   #:*encryption-key*
   #:*user-api-key*
   #:*cache-encryption-key*
   #:*fetch-key-fallback*))
