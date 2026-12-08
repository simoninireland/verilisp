;;;; Package definition for utilities
;;;;
;;;; Copyright (C) 2023--2026 Simon Dobson
;;;;
;;;; This file is part of verilisp, a very Lisp approach to hardware synthesis
;;;;
;;;; verilisp is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU General Public License as published by
;;;; the Free Software Foundation, either version 3 of the License, or
;;;; (at your option) any later version.
;;;;
;;;; verilisp is distributed in the hope that it will be useful,
;;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;;; GNU General Public License for more details.
;;;;
;;;; You should have received a copy of the GNU General Public License
;;;; along with verilisp. If not, see <http://www.gnu.org/licenses/gpl.html>.

(in-package :common-lisp-user)

;;; Assorted string and list utility functions.

(defpackage verilisp/utils
  (:use :cl :alexandria)

  (:export
   ;; list utilities
   #:index-non-nil
   #:non-nil-subseq
   #:uniquify
   #:listify
   #:delistify
   #:flatten1
   #:zip
   #:zip-without-null
   #:remove-nulls
   #:set-p
   #:duplicates
   #:union-all
   #:set-differencef
   #:pairwise
   #:union2
   #:foldl
   #:foldr
   #:foldr-over-null
   #:max-null
   #:min-null
   #:mapn
   #:n-copies
   #:filter
   #:filter-by-predicates
   #:sublist
   #:find-if-list
   #:alist-keys
   #:alist-values
   #:successive-pairs
   #:adjacent-pairs

   ;; data structure manipulations
   #:safe-car
   #:safe-cdr
   #:safe-cadr
   #:safe-car-cdr
   #:safe-list
   #:assoc-decls
   #:mapappend
   #:merge-alists
   #:associatef

   ;; string functions
   #:string-times

   ;; maths functions
   #:bit-array-to-integer
   #:bits-for-integer
   #:integer-to-bit-array
   ))
