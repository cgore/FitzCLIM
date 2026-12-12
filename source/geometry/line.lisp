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

(defclass line (path)
  ()
  (:documentation "A line segment.  The endpoints are inside the line."))

(defclass standard-line (line)
  ((start
    :initarg :start
    :reader line-start-point
    :documentation "The first endpoint.")
   (end
    :initarg :end
    :reader line-end-point
    :documentation "The second endpoint."))
  (:documentation "A line segment stored as two points."))

(defun linep (object)
  "Return true if OBJECT is a line."
  (typep object 'line))

(defun make-line (start-point end-point)
  "Return the line segment from START-POINT to END-POINT."
  (assert (pointp start-point) (start-point)
          "The start of a line must be a point.")
  (assert (pointp end-point) (end-point)
          "The end of a line must be a point.")
  (make-instance 'standard-line :start start-point :end end-point))

(defun make-line* (x1 y1 x2 y2)
  "Return the line segment from (X1, Y1) to (X2, Y2)."
  (make-line (make-point x1 y1) (make-point x2 y2)))

(defun line-position-p (line x y)
  "Return true when (X, Y) lies on LINE, including the endpoints."
  (position-on-segment-p x y
                         (point-x (line-start-point line))
                         (point-y (line-start-point line))
                         (point-x (line-end-point line))
                         (point-y (line-end-point line))))

(defmethod region-contains-position-p ((region standard-line) x y)
  (line-position-p region x y))

(defmethod region-contains-region-p ((region1 standard-line) (region2 standard-line))
  (and (line-position-p region1
                        (point-x (line-start-point region2))
                        (point-y (line-start-point region2)))
       (line-position-p region1
                        (point-x (line-end-point region2))
                        (point-y (line-end-point region2)))))

(defmethod region-contains-region-p ((region1 standard-rectangle)
                                     (region2 standard-line))
  (and (region-contains-position-p region1
                                   (point-x (line-start-point region2))
                                   (point-y (line-start-point region2)))
       (region-contains-position-p region1
                                   (point-x (line-end-point region2))
                                   (point-y (line-end-point region2)))))

(defun lines-equal-p (line-1 line-2)
  "Return true when the two lines are the same segment, in either order."
  (or (and (region-equal (line-start-point line-1) (line-start-point line-2))
           (region-equal (line-end-point line-1) (line-end-point line-2)))
      (and (region-equal (line-start-point line-1) (line-end-point line-2))
           (region-equal (line-end-point line-1) (line-start-point line-2)))))

(defmethod region-equal ((region1 standard-line) (region2 standard-line))
  (lines-equal-p region1 region2))

(defclass polyline (path)
  ()
  (:documentation
   "A chain of line segments.  A closed polyline includes the segment
that joins the last vertex to the first."))

(defclass standard-polyline (polyline)
  ((points
    :initarg :points
    :reader polyline-points
    :type list
    :documentation "The vertices, in order.")
   (closed
    :initarg :closed
    :reader polyline-closed
    :initform nil
    :documentation "True when the last vertex is joined to the first."))
  (:documentation "A polyline stored as a list of points."))

(defun polylinep (object)
  "Return true if OBJECT is a polyline."
  (typep object 'polyline))

(defun make-polyline (points &key closed)
  "Return a polyline through POINTS.  POINTS holds at least two points."
  (let ((point-list (coerce points 'list)))
    (assert (>= (length point-list) 2) (points)
            "A polyline needs at least two points.")
    (assert (every #'pointp point-list) (points)
            "Every vertex of a polyline must be a point.")
    (make-instance 'standard-polyline :points point-list :closed closed)))

(defun make-polyline* (&rest coordinates)
  "Return a polyline from the flat coordinate list COORDINATES.
A :CLOSED keyword takes the following value.  Without it the polyline
is open."
  (let ((closed nil)
        (numbers nil)
        (expect-closed nil))
    (dolist (item coordinates)
      (cond
        (expect-closed
         (setf closed item
               expect-closed nil))
        ((eq item :closed)
         (setf expect-closed t))
        (t
         (push item numbers))))
    (when expect-closed
      (error "The :CLOSED keyword of a polyline needs a value."))
    (setf numbers (nreverse numbers))
    (assert (evenp (length numbers)) (coordinates)
            "A polyline coordinate list must pair x and y.")
    (apply #'make-polyline
           (loop for (x y) on numbers by #'cddr
                 collect (make-point x y))
           (list :closed closed))))

(defun map-polyline-segments (polyline function)
  "Call FUNCTION on each segment of POLYLINE as four coordinates."
  (let ((points (polyline-points polyline)))
    (loop for (start next) on points
          for end = (or next (and (polyline-closed polyline) (first points)))
          when end
            do (funcall function
                        (point-x start) (point-y start)
                        (point-x end) (point-y end)))))

(defmethod map-over-polygon-coordinates (function (region standard-polyline))
  (dolist (point (polyline-points region))
    (funcall function (point-x point) (point-y point))))

(defmethod map-over-polygon-segments (function (region standard-polyline))
  (map-polyline-segments region function))

(defmethod region-contains-position-p ((region standard-polyline) x y)
  (block search
    (map-polyline-segments region
                           (lambda (x1 y1 x2 y2)
                             (when (position-on-segment-p x y x1 y1 x2 y2)
                               (return-from search t))))
    nil))

(defun segment-on-polyline-p (polyline x1 y1 x2 y2)
  "Return true when the segment from (X1, Y1) to (X2, Y2) lies on one
segment of POLYLINE."
  (block search
    (map-polyline-segments polyline
                           (lambda (ax ay bx by)
                             (when (and (position-on-segment-p x1 y1 ax ay bx by)
                                        (position-on-segment-p x2 y2 ax ay bx by))
                               (return-from search t))))
    nil))

(defmethod region-contains-region-p ((region1 standard-polyline)
                                     (region2 standard-line))
  (segment-on-polyline-p region1
                         (point-x (line-start-point region2))
                         (point-y (line-start-point region2))
                         (point-x (line-end-point region2))
                         (point-y (line-end-point region2))))

(defmethod region-contains-region-p ((region1 standard-polyline)
                                     (region2 standard-polyline))
  (block scan
    (map-polyline-segments region2
                           (lambda (x1 y1 x2 y2)
                             (unless (segment-on-polyline-p region1 x1 y1 x2 y2)
                               (return-from scan nil))))
    t))

(defmethod region-contains-region-p ((region1 standard-line)
                                     (region2 standard-polyline))
  (every (lambda (point)
           (line-position-p region1 (point-x point) (point-y point)))
         (polyline-points region2)))

(defclass standard-path (path)
  ((segments
    :initarg :segments
    :reader path-segments
    :type list
    :documentation "The path pieces, each itself a path."))
  (:documentation
   "A path made by joining other paths.  A position is on the path when
it is on some piece."))

(defun make-path (segments)
  "Return a path whose pieces are SEGMENTS.  Each segment is a path."
  (let ((pieces (coerce segments 'list)))
    (assert pieces (segments) "A path needs at least one segment.")
    (assert (every #'pathp pieces) (segments)
            "Every segment of a path must be a path.")
    (make-instance 'standard-path :segments pieces)))

(defmethod region-contains-position-p ((region standard-path) x y)
  (some (lambda (segment)
          (region-contains-position-p segment x y))
        (path-segments region)))

(defmethod region-contains-region-p ((region1 standard-path) (region2 path))
  (every (lambda (segment)
           (region-contains-region-p region1 segment))
         (if (typep region2 'standard-path)
             (path-segments region2)
             (list region2))))

(defmethod region-contains-region-p ((region1 path) (region2 standard-path))
  (every (lambda (segment)
           (region-contains-region-p region1 segment))
         (path-segments region2)))

(defmethod bounding-rectangle* ((region standard-line))
  (let ((x1 (point-x (line-start-point region)))
        (y1 (point-y (line-start-point region)))
        (x2 (point-x (line-end-point region)))
        (y2 (point-y (line-end-point region))))
    (values (min x1 x2) (min y1 y2) (max x1 x2) (max y1 y2))))

(defmethod bounding-rectangle* ((region standard-polyline))
  (let ((xs (mapcar #'point-x (polyline-points region)))
        (ys (mapcar #'point-y (polyline-points region))))
    (values (reduce #'min xs) (reduce #'min ys)
            (reduce #'max xs) (reduce #'max ys))))

(defmethod bounding-rectangle* ((region standard-path))
  (let ((boxes (mapcar (lambda (segment)
                         (multiple-value-list (bounding-rectangle* segment)))
                       (path-segments region))))
    (values (reduce #'min boxes :key #'first)
            (reduce #'min boxes :key #'second)
            (reduce #'max boxes :key #'third)
            (reduce #'max boxes :key #'fourth))))

(export '(line
          line-end-point
          line-start-point
          linep
          make-line
          make-line*
          make-path
          make-polyline
          make-polyline*
          path-segments
          polyline
          polyline-closed
          polyline-points
          polylinep
          standard-line
          standard-path
          standard-polyline)
        :FitzCLIM/geometry)

(behavior 'make-line*
  (let ((segment (make-line* 0 0 4 0)))
    (should-be-true (linep segment))
    (should-be-true (pathp segment))
    (should-be-false (areap segment))
    (should= 0 (point-x (line-start-point segment)))
    (should= 4 (point-x (line-end-point segment)))
    (should-be-true (region-contains-position-p segment 2 0))
    (should-be-true (region-contains-position-p segment 0 0))
    (should-be-false (region-contains-position-p segment 2 1))
    (should-be-true (region-equal segment (make-line* 4 0 0 0)))
    (should-be-false (region-equal segment (make-line* 0 0 4 1)))
    (should-be-true (region-contains-region-p segment (make-line* 1 0 3 0)))
    (should-be-false (region-contains-region-p segment (make-line* 1 0 5 0)))
    (should-be-true (region-contains-region-p (make-rectangle* 0 0 5 1) segment))
    (multiple-value-bind (left top right bottom) (bounding-rectangle* segment)
      (should= 0 left)
      (should= 0 top)
      (should= 4 right)
      (should= 0 bottom))))

(behavior 'make-polyline*
  (let* ((open (make-polyline* 0 0 4 0 4 3))
         (closed (make-polyline* 0 0 4 0 4 3 0 3 :closed t)))
    (should-be-true (polylinep open))
    (should-be-false (polyline-closed open))
    (should-be-true (polyline-closed closed))
    (should-be-true (region-contains-position-p open 2 0))
    (should-be-true (region-contains-position-p open 4 2))
    (should-be-false (region-contains-position-p open 0 2))
    (should-be-true (region-contains-position-p closed 0 2))
    (should-be-true (region-contains-region-p open (make-line* 0 0 4 0)))
    (should= 3 (length (polyline-points open)))
    (let ((count 0))
      (map-over-polygon-segments (lambda (x1 y1 x2 y2)
                                   (declare (ignore x1 y1 x2 y2))
                                   (incf count))
                                 open)
      (should= 2 count))
    (let ((path (make-path (list (make-line* 0 0 1 0)
                                 (make-line* 1 0 1 2)))))
      (should-be-true (pathp path))
      (should-be-true (region-contains-position-p path 1 1))
      (should-be-false (region-contains-position-p path 2 2))
      (should= 2 (length (path-segments path))))))
