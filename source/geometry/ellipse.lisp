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

(defclass elliptical-geometry-mixin ()
  ((center-x
    :initarg :center-x
    :reader elliptical-center-x
    :documentation "The x coordinate of the center.")
   (center-y
    :initarg :center-y
    :reader elliptical-center-y
    :documentation "The y coordinate of the center.")
   (radius-1-dx
    :initarg :radius-1-dx
    :reader elliptical-radius-1-dx)
   (radius-1-dy
    :initarg :radius-1-dy
    :reader elliptical-radius-1-dy)
   (radius-2-dx
    :initarg :radius-2-dx
    :reader elliptical-radius-2-dx)
   (radius-2-dy
    :initarg :radius-2-dy
    :reader elliptical-radius-2-dy)
   (start-angle
    :initarg :start-angle
    :reader ellipse-start-angle
    :documentation
    "The start of the sweep, in radians, or NIL.  Angles are measured
from the first radius toward the second.  NIL and NIL is the whole
ellipse.")
   (end-angle
    :initarg :end-angle
    :reader ellipse-end-angle
    :documentation "The end of the sweep, in radians, or NIL."))
  (:documentation
   "The center, the two radius vectors, and the sweep shared by an
ellipse and an elliptical arc."))

(defclass ellipse (area)
  ()
  (:documentation
   "A filled ellipse.  A start and end angle select a pie slice.  The
boundary is inside."))

(defclass standard-ellipse (ellipse elliptical-geometry-mixin)
  ()
  (:documentation "An ellipse stored by its center and two radii."))

(defclass elliptical-arc (path)
  ()
  (:documentation
   "The curve of an ellipse.  A start and end angle select an arc.
The interior is not part of the arc."))

(defclass standard-elliptical-arc (elliptical-arc elliptical-geometry-mixin)
  ()
  (:documentation "An elliptical arc stored by its center and two radii."))

(defun ellipsep (object)
  "Return true if OBJECT is an ellipse."
  (typep object 'ellipse))

(defun elliptical-arc-p (object)
  "Return true if OBJECT is an elliptical arc."
  (typep object 'elliptical-arc))

(defun ellipse-angle-value (name value)
  "Return VALUE when it is an angle or NIL."
  (unless (or (null value) (realp value))
    (error "The ~A of an ellipse must be a real or NIL." name))
  value)

(defun make-elliptical-geometry (class center-x center-y
                                 radius-1-dx radius-1-dy
                                 radius-2-dx radius-2-dy
                                 start-angle end-angle)
  "Return an elliptical region of CLASS from the center, radii, and sweep."
  (check-type center-x real)
  (check-type center-y real)
  (check-type radius-1-dx real)
  (check-type radius-1-dy real)
  (check-type radius-2-dx real)
  (check-type radius-2-dy real)
  (unless (> (abs (- (* radius-1-dx radius-2-dy)
                     (* radius-2-dx radius-1-dy)))
             1d-10)
    (error "The radii of an ellipse must not be parallel."))
  (make-instance class
                 :center-x center-x
                 :center-y center-y
                 :radius-1-dx radius-1-dx
                 :radius-1-dy radius-1-dy
                 :radius-2-dx radius-2-dx
                 :radius-2-dy radius-2-dy
                 :start-angle (ellipse-angle-value "start angle" start-angle)
                 :end-angle (ellipse-angle-value "end angle" end-angle)))

(defun make-ellipse* (center-x center-y
                      radius-1-dx radius-1-dy
                      radius-2-dx radius-2-dy
                      &key start-angle end-angle)
  "Return the ellipse centered at (CENTER-X, CENTER-Y).
The first radius is the vector (RADIUS-1-DX, RADIUS-1-DY).  The second
radius is (RADIUS-2-DX, RADIUS-2-DY).  The two radii must not be
parallel.  START-ANGLE and END-ANGLE, in radians, select a pie slice.
NIL and NIL is the whole ellipse."
  (make-elliptical-geometry 'standard-ellipse
                            center-x center-y
                            radius-1-dx radius-1-dy
                            radius-2-dx radius-2-dy
                            start-angle end-angle))

(defun make-ellipse (center
                     radius-1-dx radius-1-dy
                     radius-2-dx radius-2-dy
                     &key start-angle end-angle)
  "Return the ellipse centered at CENTER.  The radii and angles are as
for MAKE-ELLIPSE*."
  (make-ellipse* (point-x center) (point-y center)
                 radius-1-dx radius-1-dy
                 radius-2-dx radius-2-dy
                 :start-angle start-angle
                 :end-angle end-angle))

(defun make-elliptical-arc* (center-x center-y
                             radius-1-dx radius-1-dy
                             radius-2-dx radius-2-dy
                             &key start-angle end-angle)
  "Return the elliptical arc with the same parameters as MAKE-ELLIPSE*."
  (make-elliptical-geometry 'standard-elliptical-arc
                            center-x center-y
                            radius-1-dx radius-1-dy
                            radius-2-dx radius-2-dy
                            start-angle end-angle))

(defun make-elliptical-arc (center
                            radius-1-dx radius-1-dy
                            radius-2-dx radius-2-dy
                            &key start-angle end-angle)
  "Return the elliptical arc centered at CENTER."
  (make-elliptical-arc* (point-x center) (point-y center)
                        radius-1-dx radius-1-dy
                        radius-2-dx radius-2-dy
                        :start-angle start-angle
                        :end-angle end-angle))

(defun ellipse-center-point (ellipse)
  "Return the center of ELLIPSE as a point.  ELLIPSE may be an arc."
  (make-point (elliptical-center-x ellipse) (elliptical-center-y ellipse)))

(defun ellipse-radii (ellipse)
  "Return the two radius vectors of ELLIPSE as four values, dx1 dy1 dx2 dy2."
  (values (elliptical-radius-1-dx ellipse)
          (elliptical-radius-1-dy ellipse)
          (elliptical-radius-2-dx ellipse)
          (elliptical-radius-2-dy ellipse)))

(defun sweep-span (start end)
  "Return the counterclockwise sweep from START to END, in radians.
NIL and NIL, and any pair that differs by a multiple of a full turn,
sweep the whole ellipse."
  (if (and (null start) (null end))
      (* 2d0 pi)
      (let ((span (mod (- (float (or end 0) 1d0)
                          (float (or start 0) 1d0))
                       (* 2d0 pi))))
        (if (< span 1d-9)
            (* 2d0 pi)
            span))))

(defun full-sweep-p (start end)
  "Return true when START and END name the whole ellipse."
  (< (abs (- (sweep-span start end) (* 2d0 pi))) 1d-8))

(defun parameter-angle (u v)
  "Return the sweep angle of the parameter pair (U, V).
The angle is a double float, so it matches a sweep read from PI."
  (atan (float v 1d0) (float u 1d0)))

(defun angle-in-sweep-p (theta start end)
  "Return true when THETA lies on the sweep from START to END."
  (if (full-sweep-p start end)
      t
      (let* ((origin (float (or start 0) 1d0))
             (span (sweep-span start end))
             (delta (mod (- (float theta 1d0) origin) (* 2d0 pi))))
        (<= delta (+ span 1d-6)))))

(defun angle-on-sweep-ray-p (theta start end)
  "Return true when THETA lies on a bounding ray of a partial sweep."
  (when (full-sweep-p start end)
    (return-from angle-on-sweep-ray-p nil))
  (let* ((origin (float (or start 0) 1d0))
         (span (sweep-span start end))
         (delta (mod (- (float theta 1d0) origin) (* 2d0 pi))))
    (or (< delta 1d-5)
        (< (abs (- delta span)) 1d-5))))

(defun ellipse-parameters (ellipse x y)
  "Return the coordinates of (X, Y) on the radius vectors of ELLIPSE.
The first value is the multiple of the first radius, and the second is
the multiple of the second.  The unit disk in this plane is the ellipse."
  (let* ((dx (- x (elliptical-center-x ellipse)))
         (dy (- y (elliptical-center-y ellipse)))
         (r1x (elliptical-radius-1-dx ellipse))
         (r1y (elliptical-radius-1-dy ellipse))
         (r2x (elliptical-radius-2-dx ellipse))
         (r2y (elliptical-radius-2-dy ellipse))
         (determinant (- (* r1x r2y) (* r2x r1y))))
    (values (/ (- (* dx r2y) (* r2x dy)) determinant)
            (/ (- (* r1x dy) (* dx r1y)) determinant))))

(defun ellipse-near-center-p (u v)
  "Return true when the parameter pair (U, V) is the center."
  (<= (+ (* u u) (* v v)) 1d-16))

(defun ellipse-parameter-inside-p (ellipse u v &key open)
  "Return true when the parameter pair (U, V) lies in ELLIPSE.
OPEN true rejects the boundary rays of a partial sweep."
  (when (<= (+ (* u u) (* v v)) (+ 1d0 1d-8))
    (let ((start (ellipse-start-angle ellipse))
          (end (ellipse-end-angle ellipse)))
      (cond
        ((ellipse-near-center-p u v)
         (not open))
        ((not (angle-in-sweep-p (parameter-angle u v) start end))
         nil)
        (open
         (not (angle-on-sweep-ray-p (parameter-angle u v) start end)))
        (t t)))))

(defun ellipse-contains-xy (ellipse x y)
  "Return true when (X, Y) lies in the elliptical region ELLIPSE."
  (multiple-value-bind (u v) (ellipse-parameters ellipse x y)
    (ellipse-parameter-inside-p ellipse u v)))

(defun arc-contains-xy (arc x y)
  "Return true when (X, Y) lies on the curve ARC."
  (multiple-value-bind (u v) (ellipse-parameters arc x y)
    (and (<= (abs (- (+ (* u u) (* v v)) 1d0)) 1d-7)
         (angle-in-sweep-p (parameter-angle u v)
                           (ellipse-start-angle arc)
                           (ellipse-end-angle arc)))))

(defmethod region-contains-position-p ((region standard-ellipse) x y)
  (ellipse-contains-xy region x y))

(defmethod region-contains-position-p ((region standard-elliptical-arc) x y)
  (arc-contains-xy region x y))

(defun ellipse-convex-p (ellipse)
  "Return true when ELLIPSE is a convex set.  A pie slice is convex
when its sweep is at most half a turn."
  (or (full-sweep-p (ellipse-start-angle ellipse) (ellipse-end-angle ellipse))
      (<= (sweep-span (ellipse-start-angle ellipse) (ellipse-end-angle ellipse))
          (+ pi 1d-8))))

(defun minimal-angle-arc (angles)
  "Return the start and span of the smallest arc that covers ANGLES."
  (let* ((circle (* 2d0 pi))
         (sorted (sort (mapcar (lambda (angle) (mod (float angle 1d0) circle))
                               angles)
                       #'<))
         (count (length sorted)))
    (when (= count 1)
      (return-from minimal-angle-arc (values (first sorted) 0d0)))
    (let ((best-gap -1d0)
          (best-start (first sorted)))
      (loop for index from 0 below count
            for left = (nth index sorted)
            for right = (if (= index (1- count))
                            (first sorted)
                            (nth (1+ index) sorted))
            for gap = (mod (- right left) circle)
            when (> gap best-gap)
              do (setf best-gap gap
                       best-start right))
      (values best-start (- circle best-gap)))))

(defun arc-inside-sweep-p (arc-start arc-span start end)
  "Return true when the arc of length ARC-SPAN from ARC-START lies in
the sweep from START to END.  Both arcs run counterclockwise.  The
whole arc must sit inside the sweep, which the two endpoints alone do
not guarantee when the sweep is reflex."
  (when (full-sweep-p start end)
    (return-from arc-inside-sweep-p t))
  (let* ((origin (float (or start 0) 1d0))
         (sweep (sweep-span start end))
         (delta (mod (- (float arc-start 1d0) origin) (* 2d0 pi))))
    (<= (+ delta arc-span) (+ sweep 1d-7))))

(defun rectangle-interior-contains-p (rectangle x y)
  "Return true when (X, Y) is strictly inside RECTANGLE."
  (and (< (rectangle-min-x rectangle) x (rectangle-max-x rectangle))
       (< (rectangle-min-y rectangle) y (rectangle-max-y rectangle))))

(defun ellipse-contains-rectangle-p (ellipse rectangle)
  "Return true when every point of RECTANGLE lies in ELLIPSE."
  (let ((corners (list (list (rectangle-min-x rectangle)
                             (rectangle-min-y rectangle))
                       (list (rectangle-max-x rectangle)
                             (rectangle-min-y rectangle))
                       (list (rectangle-max-x rectangle)
                             (rectangle-max-y rectangle))
                       (list (rectangle-min-x rectangle)
                             (rectangle-max-y rectangle)))))
    (unless (every (lambda (corner)
                     (ellipse-contains-xy ellipse (first corner) (second corner)))
                   corners)
      (return-from ellipse-contains-rectangle-p nil))
    (when (or (ellipse-convex-p ellipse)
              (full-sweep-p (ellipse-start-angle ellipse)
                            (ellipse-end-angle ellipse)))
      (return-from ellipse-contains-rectangle-p t))
    (when (rectangle-interior-contains-p rectangle
                                         (elliptical-center-x ellipse)
                                         (elliptical-center-y ellipse))
      (return-from ellipse-contains-rectangle-p nil))
    (let ((angles nil))
      (dolist (corner corners)
        (multiple-value-bind (u v)
            (ellipse-parameters ellipse (first corner) (second corner))
          (unless (ellipse-near-center-p u v)
            (push (parameter-angle u v) angles))))
      (if (null angles)
          t
          (multiple-value-bind (arc-start arc-span) (minimal-angle-arc angles)
            (arc-inside-sweep-p arc-start arc-span
                                (ellipse-start-angle ellipse)
                                (ellipse-end-angle ellipse)))))))

(defun ellipse-contains-segment-p (ellipse x1 y1 x2 y2)
  "Return true when the segment from (X1, Y1) to (X2, Y2) lies in ELLIPSE."
  (and (ellipse-contains-xy ellipse x1 y1)
       (ellipse-contains-xy ellipse x2 y2)
       (or (ellipse-convex-p ellipse)
           (multiple-value-bind (u1 v1) (ellipse-parameters ellipse x1 y1)
             (multiple-value-bind (u2 v2) (ellipse-parameters ellipse x2 y2)
               (or (ellipse-near-center-p u1 v1)
                   (ellipse-near-center-p u2 v2)
                   (multiple-value-bind (arc-start arc-span)
                       (minimal-angle-arc (list (parameter-angle u1 v1)
                                                (parameter-angle u2 v2)))
                     (arc-inside-sweep-p arc-start arc-span
                                         (ellipse-start-angle ellipse)
                                         (ellipse-end-angle ellipse)))))))))

(defmethod region-contains-region-p ((region1 standard-ellipse)
                                     (region2 standard-rectangle))
  (ellipse-contains-rectangle-p region1 region2))

(defmethod region-contains-region-p ((region1 standard-ellipse)
                                     (region2 standard-line))
  (ellipse-contains-segment-p region1
                              (point-x (line-start-point region2))
                              (point-y (line-start-point region2))
                              (point-x (line-end-point region2))
                              (point-y (line-end-point region2))))

(defmethod region-contains-region-p ((region1 standard-ellipse)
                                     (region2 standard-polyline))
  (block scan
    (map-polyline-segments region2
                           (lambda (x1 y1 x2 y2)
                             (unless (ellipse-contains-segment-p region1 x1 y1 x2 y2)
                               (return-from scan nil))))
    t))

(defun quadratic-roots (a b c)
  "Return the real roots of A t^2 + B t + C = 0."
  (cond
    ((< (abs a) 1d-14)
     (if (< (abs b) 1d-14)
         nil
         (list (/ (- c) b))))
    (t
     (let ((discriminant (- (* b b) (* 4 a c))))
       (cond
         ((< discriminant -1d-12) nil)
         ((<= discriminant 1d-12) (list (/ (- b) (* 2 a))))
         (t
          (let ((root (sqrt discriminant)))
            (list (/ (- (- b) root) (* 2 a))
                  (/ (+ (- b) root) (* 2 a))))))))))

(defun segment-parameter-samples (ellipse u1 v1 du dv a b c)
  "Return parameter values along a segment that bound its overlap with
ELLIPSE.  (U1, V1) is the start in radius coordinates, and (DU, DV) is
the step.  A, B, and C are the coefficients of the squared radius."
  (let ((samples (list 0d0 1d0))
        (start (ellipse-start-angle ellipse))
        (end (ellipse-end-angle ellipse)))
    (when (> (abs a) 1d-14)
      (push (/ (- b) (* 2 a)) samples))
    (dolist (root (quadratic-roots a b (- c 1d0)))
      (push root samples))
    (unless (full-sweep-p start end)
      (dolist (alpha (list (float (or start 0) 1d0)
                           (float (or end 0) 1d0)))
        (let ((denom (- (* dv (cos alpha)) (* du (sin alpha)))))
          (when (> (abs denom) 1d-12)
            (push (/ (- (* u1 (sin alpha)) (* v1 (cos alpha)))
                     denom)
                  samples)))))
    (sort (remove-if-not (lambda (tt) (<= -1d-8 tt (+ 1d0 1d-8)))
                         samples)
          #'<)))

(defun segment-meets-ellipse-p (ellipse x1 y1 x2 y2 &key open)
  "Return true when the segment meets ELLIPSE.
OPEN true requires a point strictly inside the pie, so a touch of the
rim or of a bounding ray does not count."
  (multiple-value-bind (u1 v1) (ellipse-parameters ellipse x1 y1)
    (multiple-value-bind (u2 v2) (ellipse-parameters ellipse x2 y2)
      (let* ((du (- u2 u1))
             (dv (- v2 v1))
             (a (+ (* du du) (* dv dv)))
             (b (* 2d0 (+ (* u1 du) (* v1 dv))))
             (c (+ (* u1 u1) (* v1 v1)))
             (samples (segment-parameter-samples ellipse u1 v1 du dv a b c)))
        (flet ((hits-p (tt)
                 (let ((u (+ u1 (* du tt)))
                       (v (+ v1 (* dv tt))))
                   (if open
                       (and (< (+ (* u u) (* v v)) (- 1d0 1d-7))
                            (ellipse-parameter-inside-p ellipse u v :open t))
                       (ellipse-parameter-inside-p ellipse u v)))))
          (or (some #'hits-p samples)
              (loop for (left right) on samples
                    thereis (and right
                                 (hits-p (/ (+ left right) 2d0))))))))))

(defun ellipse-inside-polygon-p (polygon ellipse)
  "Return true when the filled region ELLIPSE lies in POLYGON.
The center is in the region, and the ellipse is connected, so it is
inside when the center is inside and no edge cuts the interior."
  (and (ellipse-contains-xy ellipse
                            (elliptical-center-x ellipse)
                            (elliptical-center-y ellipse))
       (region-contains-position-p polygon
                                   (elliptical-center-x ellipse)
                                   (elliptical-center-y ellipse))
       (block edges
         (map-over-polygon-segments
          (lambda (x1 y1 x2 y2)
            (when (segment-meets-ellipse-p ellipse x1 y1 x2 y2 :open t)
              (return-from edges nil)))
          polygon)
         t)))

(defmethod region-contains-region-p ((region1 standard-polygon)
                                     (region2 standard-ellipse))
  (ellipse-inside-polygon-p region1 region2))

(defun ellipse-unit-radius-squared (outer inner)
  "Return the greatest squared radius of INNER in the unit plane of OUTER.
The sample includes the center and a turn of the rim that INNER uses."
  (let ((best 0d0)
        (start (ellipse-start-angle inner))
        (end (ellipse-end-angle inner)))
    (loop for index from 0 to 360
          for theta = (* index (/ (* 2d0 pi) 360))
          when (angle-in-sweep-p theta start end)
            do (multiple-value-bind (x y) (ellipse-rim-point inner theta)
                 (multiple-value-bind (u v) (ellipse-parameters outer x y)
                   (setf best (max best (+ (* u u) (* v v)))))))
    (multiple-value-bind (u v)
        (ellipse-parameters outer
                            (elliptical-center-x inner)
                            (elliptical-center-y inner))
      (max best (+ (* u u) (* v v))))))

(defun ellipse-rim-point (ellipse theta)
  "Return the point of ELLIPSE at the parameter angle THETA."
  (let ((cosine (cos theta))
        (sine (sin theta)))
    (values (+ (elliptical-center-x ellipse)
               (* (elliptical-radius-1-dx ellipse) cosine)
               (* (elliptical-radius-2-dx ellipse) sine))
            (+ (elliptical-center-y ellipse)
               (* (elliptical-radius-1-dy ellipse) cosine)
               (* (elliptical-radius-2-dy ellipse) sine)))))

(defun ellipse-contains-ellipse-p (outer inner)
  "Return true when every point of INNER lies in OUTER."
  (and (<= (ellipse-unit-radius-squared outer inner) (+ 1d0 1d-5))
       (ellipse-contains-xy outer
                            (elliptical-center-x inner)
                            (elliptical-center-y inner))
       (loop for index from 0 to 360
             for theta = (* index (/ (* 2d0 pi) 360))
             always (or (not (angle-in-sweep-p theta
                                               (ellipse-start-angle inner)
                                               (ellipse-end-angle inner)))
                        (multiple-value-bind (x y) (ellipse-rim-point inner theta)
                          (ellipse-contains-xy outer x y))))))

(defmethod region-contains-region-p ((region1 standard-ellipse)
                                     (region2 standard-ellipse))
  (ellipse-contains-ellipse-p region1 region2))

(defun ellipse-form-components (ellipse)
  "Return the three distinct entries of the ellipse's radius matrix
times its transpose: xx, xy, and yy."
  (multiple-value-bind (r1x r1y r2x r2y) (ellipse-radii ellipse)
    (values (+ (* r1x r1x) (* r2x r2x))
            (+ (* r1x r1y) (* r2x r2y))
            (+ (* r1y r1y) (* r2y r2y)))))

(defun ellipse-same-disk-p (left right)
  "Return true when LEFT and RIGHT are the same full elliptical disk."
  (and (coordinate-near-p (elliptical-center-x left)
                          (elliptical-center-x right))
       (coordinate-near-p (elliptical-center-y left)
                          (elliptical-center-y right))
       (multiple-value-bind (xx-1 xy-1 yy-1) (ellipse-form-components left)
         (multiple-value-bind (xx-2 xy-2 yy-2) (ellipse-form-components right)
           (and (coordinate-near-p xx-1 xx-2)
                (coordinate-near-p xy-1 xy-2)
                (coordinate-near-p yy-1 yy-2))))))

(defun ellipse-same-sweep-p (left right)
  "Return true when LEFT and RIGHT sweep the same angles of one disk."
  (let ((left-full (full-sweep-p (ellipse-start-angle left)
                                 (ellipse-end-angle left)))
        (right-full (full-sweep-p (ellipse-start-angle right)
                                  (ellipse-end-angle right))))
    (cond
      ((and left-full right-full) t)
      ((or left-full right-full) nil)
      (t
       (and (coordinate-near-p (sweep-span (ellipse-start-angle left)
                                           (ellipse-end-angle left))
                               (sweep-span (ellipse-start-angle right)
                                           (ellipse-end-angle right)))
            (multiple-value-bind (x y)
                (ellipse-rim-point left (or (ellipse-start-angle left) 0))
              (ellipse-contains-xy right x y))
            (multiple-value-bind (x y)
                (ellipse-rim-point left
                                   (+ (or (ellipse-start-angle left) 0)
                                      (/ (sweep-span (ellipse-start-angle left)
                                                     (ellipse-end-angle left))
                                         2)))
              (ellipse-contains-xy right x y))
            (multiple-value-bind (x y)
                (ellipse-rim-point right (or (ellipse-start-angle right) 0))
              (ellipse-contains-xy left x y)))))))

(defmethod region-equal ((region1 standard-ellipse) (region2 standard-ellipse))
  (and (ellipse-same-disk-p region1 region2)
       (ellipse-same-sweep-p region1 region2)))

(defmethod region-equal ((region1 standard-elliptical-arc)
                         (region2 standard-elliptical-arc))
  (and (ellipse-same-disk-p region1 region2)
       (ellipse-same-sweep-p region1 region2)))

(defmethod region-equal ((region1 standard-ellipse)
                         (region2 standard-elliptical-arc))
  (declare (ignore region1 region2))
  nil)

(defmethod region-equal ((region1 standard-elliptical-arc)
                         (region2 standard-ellipse))
  (declare (ignore region1 region2))
  nil)

(defun axis-extrema-angles (along-1 along-2)
  "Return the parameter angles where the projection on one axis is extreme."
  (when (or (not (zerop along-1)) (not (zerop along-2)))
      (let ((theta (atan (float along-2 1d0) (float along-1 1d0))))
      (list theta (+ theta pi)))))

(defun ellipse-bounding-box* (ellipse filled)
  "Return left, top, right, and bottom of ELLIPSE.
FILLED true includes the center, which a pie slice reaches and an arc
does not."
  (multiple-value-bind (r1x r1y r2x r2y) (ellipse-radii ellipse)
    (let ((center-x (elliptical-center-x ellipse))
          (center-y (elliptical-center-y ellipse))
          (start (ellipse-start-angle ellipse))
          (end (ellipse-end-angle ellipse)))
      (if (full-sweep-p start end)
          (let ((half-x (sqrt (+ (* r1x r1x) (* r2x r2x))))
                (half-y (sqrt (+ (* r1y r1y) (* r2y r2y)))))
            (values (- center-x half-x) (- center-y half-y)
                    (+ center-x half-x) (+ center-y half-y)))
          (let ((angles (list (float (or start 0) 1d0)
                              (+ (float (or start 0) 1d0)
                                 (sweep-span start end)))))
            (dolist (theta (append (axis-extrema-angles r1x r2x)
                                   (axis-extrema-angles r1y r2y)))
              (when (angle-in-sweep-p theta start end)
                (push theta angles)))
            (let ((xs nil)
                  (ys nil))
              (dolist (theta angles)
                (multiple-value-bind (x y) (ellipse-rim-point ellipse theta)
                  (push x xs)
                  (push y ys)))
              (when filled
                (push center-x xs)
                (push center-y ys))
              (values (reduce #'min xs) (reduce #'min ys)
                      (reduce #'max xs) (reduce #'max ys))))))))

(defmethod bounding-rectangle* ((region standard-ellipse))
  (ellipse-bounding-box* region t))

(defmethod bounding-rectangle* ((region standard-elliptical-arc))
  (ellipse-bounding-box* region nil))

(defun ellipse-meets-rectangle-p (ellipse rectangle)
  "Return true when ELLIPSE and RECTANGLE have a point in common."
  (or (some (lambda (corner)
              (ellipse-contains-xy ellipse (first corner) (second corner)))
            (list (list (rectangle-min-x rectangle) (rectangle-min-y rectangle))
                  (list (rectangle-max-x rectangle) (rectangle-min-y rectangle))
                  (list (rectangle-max-x rectangle) (rectangle-max-y rectangle))
                  (list (rectangle-min-x rectangle) (rectangle-max-y rectangle))))
      (and (region-contains-position-p rectangle
                                       (elliptical-center-x ellipse)
                                       (elliptical-center-y ellipse))
           (ellipse-contains-xy ellipse
                                (elliptical-center-x ellipse)
                                (elliptical-center-y ellipse)))
      (segment-meets-ellipse-p ellipse
                               (rectangle-min-x rectangle)
                               (rectangle-min-y rectangle)
                               (rectangle-max-x rectangle)
                               (rectangle-min-y rectangle))
      (segment-meets-ellipse-p ellipse
                               (rectangle-max-x rectangle)
                               (rectangle-min-y rectangle)
                               (rectangle-max-x rectangle)
                               (rectangle-max-y rectangle))
      (segment-meets-ellipse-p ellipse
                               (rectangle-max-x rectangle)
                               (rectangle-max-y rectangle)
                               (rectangle-min-x rectangle)
                               (rectangle-max-y rectangle))
      (segment-meets-ellipse-p ellipse
                               (rectangle-min-x rectangle)
                               (rectangle-max-y rectangle)
                               (rectangle-min-x rectangle)
                               (rectangle-min-y rectangle))))

(defun elliptical-intersection (region-1 region-2)
  "Return the intersection of two elliptical regions, or of an ellipse
and a rectangle."
  (let* ((ellipse (if (ellipsep region-1) region-1 region-2))
         (other (if (eq ellipse region-1) region-2 region-1)))
    (cond
      ((and (ellipsep region-1) (ellipsep region-2))
       (multiple-value-bind (left-1 top-1 right-1 bottom-1)
           (ellipse-bounding-box* region-1 t)
         (multiple-value-bind (left-2 top-2 right-2 bottom-2)
             (ellipse-bounding-box* region-2 t)
           (cond
             ((not (and (<= left-1 right-2) (<= left-2 right-1)
                        (<= top-1 bottom-2) (<= top-2 bottom-1)))
              +nowhere+)
             ((region-contains-region-p region-1 region-2) region-2)
             ((region-contains-region-p region-2 region-1) region-1)
             (t (make-instance 'standard-region-intersection
                               :regions (list region-1 region-2)))))))
      ((not (ellipse-meets-rectangle-p ellipse other))
       +nowhere+)
      ((region-contains-region-p other ellipse) ellipse)
      ((region-contains-region-p ellipse other) other)
      (t (make-instance 'standard-region-intersection
                        :regions (list region-1 region-2))))))

(defmethod region-intersection-2 ((region-1 standard-ellipse)
                                  (region-2 standard-ellipse))
  (elliptical-intersection region-1 region-2))

(defmethod region-intersection-2 ((region-1 standard-ellipse)
                                  (region-2 standard-rectangle))
  (elliptical-intersection region-1 region-2))

(defmethod region-intersection-2 ((region-1 standard-rectangle)
                                  (region-2 standard-ellipse))
  (elliptical-intersection region-1 region-2))

(defmethod region-contains-region-p ((region1 standard-rectangle)
                                     (region2 standard-ellipse))
  (multiple-value-bind (left top right bottom) (ellipse-bounding-box* region2 t)
    (and (<= (rectangle-min-x region1) left)
         (<= (rectangle-min-y region1) top)
         (>= (rectangle-max-x region1) right)
         (>= (rectangle-max-y region1) bottom))))

(defmethod region-contains-region-p ((region1 standard-rectangle)
                                     (region2 standard-elliptical-arc))
  (multiple-value-bind (left top right bottom) (ellipse-bounding-box* region2 nil)
    (and (<= (rectangle-min-x region1) left)
         (<= (rectangle-min-y region1) top)
         (>= (rectangle-max-x region1) right)
         (>= (rectangle-max-y region1) bottom))))

(export '(ellipse
          ellipse-center-point
          ellipse-end-angle
          ellipse-radii
          ellipse-start-angle
          ellipsep
          elliptical-arc
          elliptical-arc-p
          make-ellipse
          make-ellipse*
          make-elliptical-arc
          make-elliptical-arc*
          standard-ellipse
          standard-elliptical-arc)
        :FitzCLIM/geometry)

(behavior 'make-ellipse*
  (let ((disk (make-ellipse* 0 0 1 0 0 1))
        (upper (make-ellipse* 0 0 1 0 0 1 :start-angle 0 :end-angle pi))
        (turned (make-ellipse* 0 0 0 1 -1 0)))
    (should-be-true (ellipsep disk))
    (should-be-true (areap disk))
    (should-be-false (pathp disk))
    (should-be-true (region-equal (ellipse-center-point disk) (make-point 0 0)))
    (multiple-value-bind (dx1 dy1 dx2 dy2) (ellipse-radii disk)
      (should= 1 dx1)
      (should= 0 dy1)
      (should= 0 dx2)
      (should= 1 dy2))
    (should-be-null (ellipse-start-angle disk))
    (should-be-true (region-contains-position-p disk 0 0))
    (should-be-true (region-contains-position-p disk 1 0))
    (should-be-true (region-contains-position-p disk 0.5 0.5))
    (should-be-false (region-contains-position-p disk 2 0))
    (should-be-true (region-contains-position-p upper 0 0.5))
    (should-be-true (region-contains-position-p upper 0 0))
    (should-be-false (region-contains-position-p upper 0 -0.5))
    (should-be-true (region-equal disk turned))
    (should-be-true (region-equal disk (make-ellipse (make-point 0 0) 1 0 0 1)))
    (should-be-false (region-equal disk upper))
    (should-be-true (region-contains-region-p disk (make-rectangle* 0.2 0.2 0.4 0.4)))
    (should-be-false (region-contains-region-p upper (make-rectangle* -0.2 -0.2 0.2 0.2)))
    (should-be-true (region-contains-region-p disk (make-line* -0.5 0 0.5 0)))
    (should-be-false (region-contains-region-p disk (make-line* 0 0 3 0)))
    (should-be-true (region-contains-region-p (make-rectangle* -2 -2 2 2) disk))
    (should-be-true (region-equal disk
                                  (region-intersection disk (make-rectangle* -2 -2 2 2))))
    (should-be-true (region-equal +nowhere+
                                  (region-intersection disk (make-rectangle* 2 2 4 4))))
    (let ((mouth (make-ellipse* 0 0 1 0 0 1 :start-angle 0.2 :end-angle -0.2)))
      (should-be-false (region-contains-region-p
                        mouth (make-rectangle* 0.5 -0.3 0.8 0.3)))
      (should-be-true (region-contains-region-p
                       mouth (make-rectangle* -0.5 0.2 -0.2 0.5))))
    (multiple-value-bind (left top right bottom) (bounding-rectangle* disk)
      (should= -1 left)
      (should= -1 top)
      (should= 1 right)
      (should= 1 bottom))
    (multiple-value-bind (left top right bottom)
        (bounding-rectangle* (make-ellipse* 0 0 1 0 0 1
                                            :start-angle 0
                                            :end-angle (/ pi 2)))
      (should= 0 left)
      (should= 0 top)
      (should= 1 right)
      (should= 1 bottom))
    (let ((small (make-ellipse* 0 0 0.5 0 0 0.5)))
      (should-be-true (region-contains-region-p disk small))
      (should-be-false (region-contains-region-p small disk))
      (should-be-true (region-equal small (region-intersection disk small))))
    (let ((arc (make-elliptical-arc* 0 0 1 0 0 1 :start-angle 0 :end-angle (/ pi 2))))
      (should-be-true (elliptical-arc-p arc))
      (should-be-true (pathp arc))
      (should-be-false (ellipsep arc))
      (should-be-true (region-contains-position-p arc 1 0))
      (should-be-true (region-contains-position-p arc 0 1))
      (should-be-false (region-contains-position-p arc 0 0))
      (should-be-false (region-contains-position-p arc -1 0))
      (should-be-false (region-equal arc upper))
      (should-be-true (region-contains-region-p (make-rectangle* -0.1 -0.1 1.1 1.1) arc)))
    (block caught
      (handler-case (make-ellipse* 0 0 1 0 2 0)
        (error () (return-from caught t)))
      (should-be-true nil))))
