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

(defgeneric transform-region (transformation region)
  (:documentation
   "Return the image of REGION under TRANSFORMATION."))

(defun transform-point (transformation point)
  "Return the image of POINT under TRANSFORMATION."
  (multiple-value-bind (x y)
      (transform-position transformation (point-x point) (point-y point))
    (make-point x y)))

(defmethod transform-region ((transformation transformation) (region point))
  (transform-point transformation region))

(defmethod transform-region ((transformation transformation) (region nowhere))
  (declare (ignore transformation region))
  +nowhere+)

(defmethod transform-region ((transformation transformation) (region everywhere))
  (if (transformation-singular-p transformation)
      (error 'singular-transformation)
      +everywhere+))

(defmethod transform-region ((transformation transformation)
                             (region standard-rectangle))
  (if (transformation-rectilinear-p transformation)
      (multiple-value-bind (x1 y1)
          (transform-position transformation
                              (rectangle-min-x region)
                              (rectangle-min-y region))
        (multiple-value-bind (x2 y2)
            (transform-position transformation
                                (rectangle-max-x region)
                                (rectangle-max-y region))
          (make-rectangle* x1 y1 x2 y2)))
      (make-polygon (list (transform-point transformation
                                           (make-point (rectangle-min-x region)
                                                       (rectangle-min-y region)))
                          (transform-point transformation
                                           (make-point (rectangle-max-x region)
                                                       (rectangle-min-y region)))
                          (transform-point transformation
                                           (make-point (rectangle-max-x region)
                                                       (rectangle-max-y region)))
                          (transform-point transformation
                                           (make-point (rectangle-min-x region)
                                                       (rectangle-max-y region))))
                    :convex-p t)))

(defmethod transform-region ((transformation transformation)
                             (region standard-bezier-curve))
  (make-bezier-curve (mapcar (lambda (point) (transform-point transformation point))
                             (bezier-curve-points region))))

(defmethod transform-region ((transformation transformation) (region standard-line))
  (make-line (transform-point transformation (line-start-point region))
             (transform-point transformation (line-end-point region))))

(defmethod transform-region ((transformation transformation)
                             (region standard-polyline))
  (make-polyline (mapcar (lambda (point) (transform-point transformation point))
                         (polyline-points region))
                 :closed (polyline-closed region)))

(defmethod transform-region ((transformation transformation) (region standard-path))
  (make-path (mapcar (lambda (segment) (transform-region transformation segment))
                     (path-segments region))))

(defun transform-radius-vector (transformation dx dy)
  "Return the image of the vector (DX, DY) under TRANSFORMATION."
  (multiple-value-bind (x y) (transform-position transformation dx dy)
    (multiple-value-bind (origin-x origin-y)
        (transform-position transformation 0 0)
      (values (- x origin-x) (- y origin-y)))))

(defun transform-elliptical-region (transformation region constructor)
  "Return the image of an ellipse or an elliptical arc.
CONSTRUCTOR is MAKE-ELLIPSE* or MAKE-ELLIPTICAL-ARC*.  A singular
transformation has no elliptical image."
  (when (transformation-singular-p transformation)
    (error 'singular-transformation))
  (multiple-value-bind (center-x center-y)
      (transform-position transformation
                          (elliptical-center-x region)
                          (elliptical-center-y region))
    (multiple-value-bind (radius-1-dx radius-1-dy)
        (transform-radius-vector transformation
                                 (elliptical-radius-1-dx region)
                                 (elliptical-radius-1-dy region))
      (multiple-value-bind (radius-2-dx radius-2-dy)
          (transform-radius-vector transformation
                                   (elliptical-radius-2-dx region)
                                   (elliptical-radius-2-dy region))
        (funcall constructor center-x center-y
                 radius-1-dx radius-1-dy
                 radius-2-dx radius-2-dy
                 :start-angle (ellipse-start-angle region)
                 :end-angle (ellipse-end-angle region))))))

(defmethod transform-region ((transformation transformation)
                             (region standard-ellipse))
  (transform-elliptical-region transformation region #'make-ellipse*))

(defmethod transform-region ((transformation transformation)
                             (region standard-elliptical-arc))
  (transform-elliptical-region transformation region #'make-elliptical-arc*))

(defmethod transform-region ((transformation transformation)
                             (region standard-region-intersection))
  (make-instance 'standard-region-intersection
                 :regions (mapcar (lambda (member)
                                    (transform-region transformation member))
                                  (region-intersection-regions region))))

(defmethod transform-region ((transformation transformation)
                             (region standard-polygon))
  (make-polygon (mapcar (lambda (point) (transform-point transformation point))
                        (polygon-points region))
                :convex-p (polygon-convex-p region)))

(defmethod transform-region ((transformation transformation)
                             (region standard-region-set))
  (make-region-from-members
   (mapcar (lambda (member) (transform-region transformation member))
           (region-set-regions region))))

(export '(transform-region) :FitzCLIM/geometry)

(behavior 'transform-region
  (let ((shift (make-translation-transformation 10 0)))
    (should-be-true (region-equal (make-point 12 4)
                                  (transform-region shift (make-point 2 4))))
    (should-be-true (region-equal (make-rectangle* 10 0 14 3)
                                  (transform-region shift
                                                    (make-rectangle* 0 0 4 3)))))
  (let ((turn (make-transformation 0 -1 1 0 0 0))
        (box (make-rectangle* 0 0 2 1)))
    (should-be-true (region-equal (make-rectangle* -1 0 0 2)
                                  (transform-region turn box))))
  (let* ((shear (make-transformation 1 0.5 0 1 0 0))
         (image (transform-region shear (make-rectangle* 0 0 2 2))))
    (should-be-true (polygonp image))
    (should-be-true (polygon-convex-p image))
    (should-be-true (region-contains-position-p image 1 1)))
  (let ((shift (make-translation-transformation 10 0)))
    (should-be-true (region-equal (make-line* 10 0 14 0)
                                  (transform-region shift (make-line* 0 0 4 0))))
    (should-be-true (region-equal (make-ellipse* 10 0 1 0 0 1)
                                  (transform-region shift (make-ellipse* 0 0 1 0 0 1)))))
  (let ((turn (make-transformation 0 -1 1 0 0 0)))
    (should-be-true (region-equal (make-ellipse* 0 0 1 0 0 1)
                                  (transform-region turn (make-ellipse* 0 0 1 0 0 1))))))
