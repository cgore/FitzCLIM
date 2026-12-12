;;;; Copyright (c) 2026, Christopher Mark Gore,
;;;; Soli Deo Gloria,
;;;; All rights reserved.
;;;;
;;;; 22 Forest Glade Court, Saint Charles, Missouri 63304 USA.
;;;; Web: http://cgore.com
;;;; Email: cgore@cgore.com
;;;;
;;;; Redistribution and use in source and binary forms, with or without
;;;; modification, are permitted provided that the following conditions are met:
;;;;
;;;;     * Redistributions of source code must retain the above copyright
;;;;       notice, this list of conditions and the following disclaimer.
;;;;
;;;;     * Redistributions in binary form must reproduce the above copyright
;;;;       notice, this list of conditions and the following disclaimer in the
;;;;       documentation and/or other materials provided with the distribution.
;;;;
;;;;     * Neither the name of Christopher Mark Gore nor the names of other
;;;;       contributors may be used to endorse or promote products derived from
;;;;       this software without specific prior written permission.
;;;;
;;;; THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
;;;; AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
;;;; IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
;;;; ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE
;;;; LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
;;;; CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF
;;;; SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS
;;;; INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN
;;;; CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)
;;;; ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
;;;; POSSIBILITY OF SUCH DAMAGE.

(in-package :FitzCLIM/graphics/design)

(defclass pattern (design)
  ()
  (:documentation
   "A design made of colored cells.  The first array dimension is the
height.  The second is the width.  Each entry is an index into the
pattern's designs."))

(defclass indexed-pattern (pattern)
  ((array
    :initarg :array
    :reader pattern-array
    :documentation "A two-dimensional array of design indexes.")
   (designs
    :initarg :designs
    :reader pattern-designs
    :documentation "A vector of the designs the array indexes."))
  (:documentation "A pattern stored as an index array and a design vector."))

(defun patternp (object)
  "Return true if OBJECT is a pattern."
  (typep object 'pattern))

(defun make-pattern (array designs)
  "Return a pattern whose cells are indexes into DESIGNS.
ARRAY is a two-dimensional array.  Its first dimension is the height
and its second is the width."
  (assert (= (array-rank array) 2) (array)
          "A pattern array has two dimensions.")
  (let ((design-vector (coerce designs 'vector)))
    (assert (plusp (length design-vector)) (designs)
            "A pattern needs at least one design.")
    (assert (every #'designp design-vector) (designs)
            "Every entry of a pattern's designs must be a design.")
    (dotimes (y (array-dimension array 0))
      (dotimes (x (array-dimension array 1))
        (let ((index (aref array y x)))
          (assert (and (integerp index)
                       (<= 0 index (1- (length design-vector))))
                  (array)
                  "A pattern index must name one of the designs."))))
    (make-instance 'indexed-pattern :array array :designs design-vector)))

(defgeneric pattern-width (pattern)
  (:documentation "Return the width of PATTERN, in cells."))

(defmethod pattern-width ((pattern indexed-pattern))
  (array-dimension (pattern-array pattern) 1))

(defgeneric pattern-height (pattern)
  (:documentation "Return the height of PATTERN, in cells."))

(defmethod pattern-height ((pattern indexed-pattern))
  (array-dimension (pattern-array pattern) 0))

(defun pattern-design (pattern x y)
  "Return the design of the cell at column X and row Y."
  (elt (pattern-designs pattern) (aref (pattern-array pattern) y x)))

(defclass rectangular-tile (design)
  ()
  (:documentation
   "A design that repeats another design.  The repeat is WIDTH wide
and HEIGHT tall."))

(defclass standard-rectangular-tile (rectangular-tile)
  ((design
    :initarg :design
    :reader rectangular-tile-design
    :documentation "The design that is repeated.")
   (width
    :initarg :width
    :reader rectangular-tile-width
    :type real
    :documentation "The width of one repeat.")
   (height
    :initarg :height
    :reader rectangular-tile-height
    :type real
    :documentation "The height of one repeat."))
  (:documentation "A rectangular tile stored as a design and a size."))

(defun rectangular-tile-p (object)
  "Return true if OBJECT is a rectangular tile."
  (typep object 'rectangular-tile))

(defun make-rectangular-tile (design width height)
  "Return a design that repeats DESIGN every WIDTH and HEIGHT."
  (assert (designp design) (design)
          "A rectangular tile repeats a design.")
  (assert (and (realp width) (plusp width)) (width)
          "A rectangular tile's width must be positive.")
  (assert (and (realp height) (plusp height)) (height)
          "A rectangular tile's height must be positive.")
  (make-instance 'standard-rectangular-tile
                 :design design
                 :width width
                 :height height))

(export '(indexed-pattern
          make-pattern
          make-rectangular-tile
          pattern
          pattern-array
          pattern-design
          pattern-designs
          pattern-height
          pattern-width
          patternp
          rectangular-tile
          rectangular-tile-design
          rectangular-tile-height
          rectangular-tile-p
          rectangular-tile-width
          standard-rectangular-tile)
        :FitzCLIM/graphics/design)

(behavior 'make-pattern
  (let ((pattern (make-pattern (make-array '(2 3)
                                           :initial-contents '((0 1 0)
                                                               (1 0 1)))
                               (list +foreground-ink+ +background-ink+))))
    (should-be-true (patternp pattern))
    (should-be-true (designp pattern))
    (should= 3 (pattern-width pattern))
    (should= 2 (pattern-height pattern))
    (should-eq +foreground-ink+ (pattern-design pattern 0 0))
    (should-eq +background-ink+ (pattern-design pattern 1 0))
    (should-eq +foreground-ink+ (pattern-design pattern 2 0))
    (should-eq +background-ink+ (pattern-design pattern 2 1))
    (let ((tile (make-rectangular-tile pattern 3 2)))
      (should-be-true (rectangular-tile-p tile))
      (should-be-true (designp tile))
      (should-eq pattern (rectangular-tile-design tile))
      (should= 3 (rectangular-tile-width tile))
      (should= 2 (rectangular-tile-height tile)))))
