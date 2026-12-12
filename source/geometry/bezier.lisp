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

(in-package :FitzCLIM/geometry)

(defclass bezier-curve (path)
  ()
  (:documentation
   "A cubic Bezier curve.  The curve runs from the first control point
to the fourth.  The middle two points pull the curve.  They need not
lie on it."))

(defclass standard-bezier-curve (bezier-curve)
  ((points
    :initarg :points
    :reader bezier-curve-points
    :type list
    :documentation "The four control points, in order."))
  (:documentation "A cubic Bezier curve stored as four points."))

(defun bezier-curve-p (object)
  "Return true if OBJECT is a Bezier curve."
  (typep object 'bezier-curve))

(defun make-bezier-curve (points)
  "Return a cubic Bezier curve through the four points in POINTS."
  (let ((point-list (coerce points 'list)))
    (assert (= (length point-list) 4) (points)
            "A cubic Bezier curve needs four control points.")
    (assert (every #'pointp point-list) (points)
            "Every control point of a Bezier curve must be a point.")
    (make-instance 'standard-bezier-curve :points point-list)))

(defun make-bezier-curve* (x0 y0 x1 y1 x2 y2 x3 y3)
  "Return a cubic Bezier curve from (X0, Y0) to (X3, Y3).
(X1, Y1) and (X2, Y2) are the control points."
  (make-bezier-curve (list (make-point x0 y0)
                           (make-point x1 y1)
                           (make-point x2 y2)
                           (make-point x3 y3))))

(defun cubic-bezier-point (x0 y0 x1 y1 x2 y2 x3 y3 tt)
  "Return the point at parameter TT on the cubic Bezier curve.
TT is 0 at the start and 1 at the end."
  (let* ((u (- 1 tt))
         (uu (* u u))
         (tt2 (* tt tt))
         (start (* uu u))
         (control-1 (* 3 uu tt))
         (control-2 (* 3 u tt2))
         (end (* tt2 tt)))
    (values (+ (* start x0) (* control-1 x1) (* control-2 x2) (* end x3))
            (+ (* start y0) (* control-1 y1) (* control-2 y2) (* end y3)))))

(defun bezier-curve-at (curve tt)
  "Return the point of CURVE at parameter TT."
  (let ((points (bezier-curve-points curve)))
    (multiple-value-bind (x y)
        (cubic-bezier-point (point-x (first points)) (point-y (first points))
                            (point-x (second points)) (point-y (second points))
                            (point-x (third points)) (point-y (third points))
                            (point-x (fourth points)) (point-y (fourth points))
                            tt)
      (make-point x y))))

(defun bezier-near-position-p (x0 y0 x1 y1 x2 y2 x3 y3 x y pad)
  "Return true when (X, Y) lies within PAD of the cubic Bezier curve.
The test walks the curve in 64 steps.  PAD zero asks for a point on a
sample."
  (let ((best most-positive-double-float)
        (previous-x x0)
        (previous-y y0))
    (loop for index from 1 to 64
          for tt = (/ index 64)
          do (multiple-value-bind (next-x next-y)
                 (cubic-bezier-point x0 y0 x1 y1 x2 y2 x3 y3 tt)
               (let* ((dx (- next-x previous-x))
                      (dy (- next-y previous-y))
                      (length-squared (+ (* dx dx) (* dy dy)))
                      (raw (if (zerop length-squared)
                               0
                               (/ (+ (* (- x previous-x) dx)
                                     (* (- y previous-y) dy))
                                  length-squared)))
                      (clamped (max 0 (min 1 raw)))
                      (nearest-x (+ previous-x (* clamped dx)))
                      (nearest-y (+ previous-y (* clamped dy)))
                      (distance (+ (expt (- x nearest-x) 2)
                                   (expt (- y nearest-y) 2))))
                 (setf best (min best distance)
                       previous-x next-x
                       previous-y next-y))))
    (<= best (* pad pad))))

(defmethod region-contains-position-p ((region standard-bezier-curve) x y)
  (let ((points (bezier-curve-points region)))
    (bezier-near-position-p (point-x (first points)) (point-y (first points))
                            (point-x (second points)) (point-y (second points))
                            (point-x (third points)) (point-y (third points))
                            (point-x (fourth points)) (point-y (fourth points))
                            x y
                            1d-6)))

(defmethod bounding-rectangle* ((region standard-bezier-curve))
  (let ((points (bezier-curve-points region))
        (xs nil)
        (ys nil))
    (loop for index from 0 to 64
          for tt = (/ index 64)
          do (multiple-value-bind (x y)
                 (cubic-bezier-point (point-x (first points))
                                     (point-y (first points))
                                     (point-x (second points))
                                     (point-y (second points))
                                     (point-x (third points))
                                     (point-y (third points))
                                     (point-x (fourth points))
                                     (point-y (fourth points))
                                     tt)
               (push x xs)
               (push y ys)))
    (values (reduce #'min xs) (reduce #'min ys)
            (reduce #'max xs) (reduce #'max ys))))

(export '(bezier-curve
          bezier-curve-at
          bezier-curve-p
          bezier-curve-points
          bezier-near-position-p
          cubic-bezier-point
          make-bezier-curve
          make-bezier-curve*
          standard-bezier-curve)
        :FitzCLIM/geometry)

(behavior 'make-bezier-curve*
  (let ((curve (make-bezier-curve* 0 0 0 1 1 1 1 0)))
    (should-be-true (bezier-curve-p curve))
    (should-be-true (pathp curve))
    (should= 4 (length (bezier-curve-points curve)))
    (should-be-true (region-contains-position-p curve 0 0))
    (should-be-true (region-contains-position-p curve 1 0))
    (let ((middle (bezier-curve-at curve 1/2)))
      (should-be-true (coordinate-near-p 1/2 (point-x middle)))
      (should-be-true (coordinate-near-p 3/4 (point-y middle)))
      (should-be-true (region-contains-position-p curve
                                                  (point-x middle)
                                                  (point-y middle))))
    (should-be-false (region-contains-position-p curve 0 1))
    (multiple-value-bind (left top right bottom) (bounding-rectangle* curve)
      (should-be-true (coordinate-near-p 0 left))
      (should-be-true (coordinate-near-p 0 top))
      (should-be-true (coordinate-near-p 1 right))
      (should-be-true (<= bottom 1))
      (should-be-true (>= bottom 1/2)))))