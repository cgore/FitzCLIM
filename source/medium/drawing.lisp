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

(defpackage :FitzCLIM/medium/drawing
  (:use :common-lisp
        :sigma/behave
        :FitzCLIM/geometry
        :FitzCLIM/graphics/color
        :FitzCLIM/graphics/design
        :FitzCLIM/graphics/line-style
        :FitzCLIM/graphics/text-style
        :FitzCLIM/output-record
        :FitzCLIM/medium)
  (:export :draw-arrow
           :draw-arrow*
           :draw-bezier
           :draw-bezier*
           :draw-arrows
           :draw-arrows*
           :draw-circle
           :draw-circle*
           :draw-design
           :draw-ellipse
           :draw-ellipse*
           :draw-line
           :draw-line*
           :draw-lines
           :draw-lines*
           :draw-point
           :draw-point*
           :draw-points
           :draw-points*
           :draw-polygon
           :draw-polygon*
           :draw-rectangle
           :draw-rectangle*
           :draw-rectangles
           :draw-rectangles*
           :draw-text
           :draw-text*))
(in-package :FitzCLIM/medium/drawing)

(defun effective-line-style (stream thickness)
  "Return the line style to draw with.  THICKNESS overrides the stream."
  (let ((style (stream-line-style stream)))
    (if thickness
        (make-line-style :unit (line-style-unit style)
                         :thickness thickness
                         :dashes (line-style-dashes style)
                         :joint-shape (line-style-joint-shape style)
                         :cap-shape (line-style-cap-shape style))
        style)))

(defun stream-record-position (stream x y)
  "Return X and Y in the current record and in sheet coordinates."
  (multiple-value-bind (sheet-x sheet-y)
      (transform-position (stream-transformation stream) x y)
    (multiple-value-bind (origin-x origin-y)
        (output-record-sheet-origin (stream-current-output-record stream))
      (values (- sheet-x origin-x) (- sheet-y origin-y) sheet-x sheet-y))))

(defun graphic-visible? (stream record)
  "Return true when RECORD's box meets STREAM's clipping region.
RECORD's parent is set while the box is computed, and cleared again
when the record is not visible."
  (setf (output-record-parent record) (stream-current-output-record stream))
  (multiple-value-bind (left top right bottom) (output-record-sheet-box record)
    (let* ((clip (stream-clipping-region stream))
           (visible (or (null clip)
                        (everywhere-p clip)
                        (and (not (nowhere-p clip))
                             (region-intersects-region-p
                              clip
                              (make-rectangle* left top right bottom))))))
      (unless visible
        (setf (output-record-parent record) nil))
      visible)))

(defun finish-graphic (stream record drawer)
  "Record RECORD when recording is on, and call DRAWER when drawing.
Return NIL when RECORD is clipped away."
  (when (graphic-visible? stream record)
    (if (stream-recording-p stream)
        (stream-add-output-record stream record)
        (setf (output-record-parent record) nil))
    (when (and (stream-drawing-p stream) (stream-medium stream))
      (funcall drawer))
    record))

(defun draw-point-1 (stream x y thickness)
  "Record and draw one point."
  (multiple-value-bind (record-x record-y sheet-x sheet-y)
      (stream-record-position stream x y)
    (let* ((style (effective-line-style stream thickness))
           (record (make-point-output-record record-x record-y
                                             :ink (stream-ink stream)
                                             :line-style style
                                             :clipping-region (stream-clipping-region stream))))
      (finish-graphic stream record
                      (lambda ()
                        (medium-draw-point* (stream-medium stream)
                                            sheet-x sheet-y
                                            :ink (stream-ink stream)
                                            :line-style style))))))

(defun draw-line-1 (stream x1 y1 x2 y2 thickness)
  "Record and draw one line."
  (multiple-value-bind (rx1 ry1 sx1 sy1) (stream-record-position stream x1 y1)
    (multiple-value-bind (rx2 ry2 sx2 sy2) (stream-record-position stream x2 y2)
      (let* ((style (effective-line-style stream thickness))
             (record (make-line-output-record rx1 ry1 rx2 ry2
                                              :ink (stream-ink stream)
                                              :line-style style
                                              :clipping-region (stream-clipping-region stream))))
        (finish-graphic stream record
                        (lambda ()
                          (medium-draw-line* (stream-medium stream)
                                             sx1 sy1 sx2 sy2
                                             :ink (stream-ink stream)
                                             :line-style style)))))))

(defun draw-rectangle-1 (stream x1 y1 x2 y2 filled thickness)
  "Record and draw one rectangle."
  (multiple-value-bind (rx1 ry1 sx1 sy1) (stream-record-position stream x1 y1)
    (multiple-value-bind (rx2 ry2 sx2 sy2) (stream-record-position stream x2 y2)
      (let* ((style (effective-line-style stream thickness))
             (record (make-rectangle-output-record rx1 ry1 rx2 ry2
                                                   :filled filled
                                                   :ink (stream-ink stream)
                                                   :line-style style
                                                   :clipping-region
                                                   (stream-clipping-region stream))))
        (finish-graphic stream record
                        (lambda ()
                          (medium-draw-rectangle* (stream-medium stream)
                                                  sx1 sy1 sx2 sy2
                                                  :filled filled
                                                  :ink (stream-ink stream)
                                                  :line-style style)))))))

(defun flat-coordinates (sequence)
  "Return SEQUENCE as a list of coordinates.
A sequence of points becomes alternating x and y values."
  (let ((items (coerce sequence 'list)))
    (if (and items (pointp (first items)))
        (loop for point in items
              collect (point-x point)
              collect (point-y point))
        items)))

(defun draw-polygon-1 (stream coordinates closed filled thickness)
  "Record and draw one polygon."
  (let* ((source (flat-coordinates coordinates))
         (sheet nil)
         (local nil))
    (loop for (x y) on source by #'cddr
          do (multiple-value-bind (record-x record-y sheet-x sheet-y)
                 (stream-record-position stream x y)
               (push record-x local)
               (push record-y local)
               (push sheet-x sheet)
               (push sheet-y sheet)))
    (setf local (nreverse local)
          sheet (nreverse sheet))
    (let* ((style (effective-line-style stream thickness))
           (record (make-polygon-output-record local
                                               :closed closed
                                               :filled filled
                                               :ink (stream-ink stream)
                                               :line-style style
                                               :clipping-region
                                               (stream-clipping-region stream))))
      (finish-graphic stream record
                      (lambda ()
                        (medium-draw-polygon* (stream-medium stream) sheet
                                              :closed closed
                                              :filled filled
                                              :ink (stream-ink stream)
                                              :line-style style))))))

(defun draw-ellipse-1 (stream center-x center-y
                       radius-1-dx radius-1-dy radius-2-dx radius-2-dy
                       filled start-angle end-angle thickness)
  "Record and draw one ellipse.  The radii are transformed as vectors."
  (multiple-value-bind (cx cy sx sy) (stream-record-position stream center-x center-y)
    (multiple-value-bind (r1x r1y)
        (transform-position (stream-transformation stream) radius-1-dx radius-1-dy)
      (multiple-value-bind (origin-x origin-y)
          (transform-position (stream-transformation stream) 0 0)
        (declare (ignore origin-x origin-y))
        (multiple-value-bind (r2x r2y)
            (transform-position (stream-transformation stream) radius-2-dx radius-2-dy)
          (let* ((style (effective-line-style stream thickness))
                 (vector-1-dx (- r1x (nth-value 0 (transform-position
                                                   (stream-transformation stream) 0 0))))
                 (vector-1-dy (- r1y (nth-value 1 (transform-position
                                                   (stream-transformation stream) 0 0))))
                 (vector-2-dx (- r2x (nth-value 0 (transform-position
                                                   (stream-transformation stream) 0 0))))
                 (vector-2-dy (- r2y (nth-value 1 (transform-position
                                                   (stream-transformation stream) 0 0))))
                 (record (make-ellipse-output-record
                          cx cy vector-1-dx vector-1-dy vector-2-dx vector-2-dy
                          :filled filled
                          :start-angle start-angle
                          :end-angle end-angle
                          :ink (stream-ink stream)
                          :line-style style
                          :clipping-region (stream-clipping-region stream))))
            (finish-graphic stream record
                            (lambda ()
                              (medium-draw-ellipse* (stream-medium stream)
                                                    sx sy
                                                    vector-1-dx vector-1-dy
                                                    vector-2-dx vector-2-dy
                                                    :filled filled
                                                    :start-angle start-angle
                                                    :end-angle end-angle
                                                    :ink (stream-ink stream)
                                                    :line-style style)))))))))

(defun draw-text-1 (stream string x y start end align-x align-y text-style)
  "Record and draw one run of text."
  (let ((text (subseq string start (or end (length string)))))
    (multiple-value-bind (record-x record-y sheet-x sheet-y)
        (stream-record-position stream x y)
      (let* ((style (or text-style (stream-text-style stream)))
             (record (make-text-output-record text record-x record-y
                                              :text-style style
                                              :align-x align-x
                                              :align-y align-y
                                              :ink (stream-ink stream)
                                              :clipping-region
                                              (stream-clipping-region stream))))
        (finish-graphic stream record
                        (lambda ()
                          (medium-draw-text* (stream-medium stream) text
                                             sheet-x sheet-y
                                             :align-x align-x
                                             :align-y align-y
                                             :text-style style
                                             :ink (stream-ink stream))))))))

(defun without-thickness (options)
  "Return OPTIONS without a :LINE-THICKNESS entry."
  (loop for (key value) on options by #'cddr
        unless (eq key :line-thickness)
          collect key
          and collect value))

(defun draw-point* (stream x y &rest options &key line-thickness &allow-other-keys)
  "Draw a point at X and Y."
  (apply #'invoke-with-drawing-options
         stream
         (lambda () (draw-point-1 stream x y line-thickness))
         (without-thickness options)))

(defun draw-points* (stream coordinates &rest options)
  "Draw a point for each coordinate pair in COORDINATES."
  (let ((coords (flat-coordinates coordinates)))
    (loop for (x y) on coords by #'cddr
          do (apply #'draw-point* stream x y options))))

(defun draw-point (stream point &rest options)
  "Draw POINT."
  (apply #'draw-point* stream (point-x point) (point-y point) options))

(defun draw-points (stream points &rest options)
  "Draw each point in POINTS."
  (apply #'draw-points* stream points options))

(defun draw-line* (stream x1 y1 x2 y2 &rest options &key line-thickness
                   &allow-other-keys)
  "Draw a line from (X1, Y1) to (X2, Y2)."
  (apply #'invoke-with-drawing-options
         stream
         (lambda () (draw-line-1 stream x1 y1 x2 y2 line-thickness))
         (without-thickness options)))

(defun draw-lines* (stream coordinates &rest options)
  "Draw a line for each group of four coordinates."
  (let ((coords (flat-coordinates coordinates)))
    (loop for (x1 y1 x2 y2) on coords by #'cddddr
          do (apply #'draw-line* stream x1 y1 x2 y2 options))))

(defun draw-line (stream point-1 point-2 &rest options)
  "Draw a line from POINT-1 to POINT-2."
  (apply #'draw-line* stream
         (point-x point-1) (point-y point-1)
         (point-x point-2) (point-y point-2)
         options))

(defun draw-lines (stream points &rest options)
  "Draw a line for each successive pair of POINTS."
  (apply #'draw-lines* stream points options))

(defun draw-bezier-1 (stream x0 y0 x1 y1 x2 y2 x3 y3 thickness)
  "Record and draw one cubic Bezier curve."
  (multiple-value-bind (rx0 ry0 sx0 sy0) (stream-record-position stream x0 y0)
    (multiple-value-bind (rx1 ry1 sx1 sy1) (stream-record-position stream x1 y1)
      (multiple-value-bind (rx2 ry2 sx2 sy2) (stream-record-position stream x2 y2)
        (multiple-value-bind (rx3 ry3 sx3 sy3) (stream-record-position stream x3 y3)
          (let* ((style (effective-line-style stream thickness))
                 (record (make-bezier-output-record rx0 ry0 rx1 ry1 rx2 ry2 rx3 ry3
                                                    :ink (stream-ink stream)
                                                    :line-style style
                                                    :clipping-region (stream-clipping-region stream))))
            (finish-graphic stream record
                            (lambda ()
                              (medium-draw-bezier* (stream-medium stream)
                                                   sx0 sy0 sx1 sy1 sx2 sy2 sx3 sy3
                                                   :ink (stream-ink stream)
                                                   :line-style style)))))))))

(defun draw-bezier* (stream x0 y0 x1 y1 x2 y2 x3 y3
                     &rest options &key line-thickness &allow-other-keys)
  "Draw a cubic Bezier curve from (X0, Y0) to (X3, Y3).
(X1, Y1) and (X2, Y2) pull the curve."
  (apply #'invoke-with-drawing-options
         stream
         (lambda ()
           (draw-bezier-1 stream x0 y0 x1 y1 x2 y2 x3 y3 line-thickness))
         (without-thickness options)))

(defun draw-bezier (stream point-0 point-1 point-2 point-3 &rest options)
  "Draw a cubic Bezier curve through four points."
  (apply #'draw-bezier* stream
         (point-x point-0) (point-y point-0)
         (point-x point-1) (point-y point-1)
         (point-x point-2) (point-y point-2)
         (point-x point-3) (point-y point-3)
         options))

(defun arrow-drawing-options (options)
  "Return OPTIONS without the keyword arguments that belong to an arrow."
  (loop for (key value) on options by #'cddr
        unless (member key '(:line-thickness :from-head :to-head
                             :head-length :head-width))
          collect key
          and collect value))

(defun draw-arrow-head (stream tip-x tip-y ux uy head-length head-width thickness)
  "Draw a filled triangular head whose tip is (TIP-X, TIP-Y).
(UX, UY) is a unit vector pointing toward the tip."
  (let* ((base-x (- tip-x (* ux head-length)))
         (base-y (- tip-y (* uy head-length)))
         (half (/ head-width 2))
         (px (- uy))
         (py ux))
    (draw-polygon-1 stream
                    (list tip-x tip-y
                          (+ base-x (* px half))
                          (+ base-y (* py half))
                          (- base-x (* px half))
                          (- base-y (* py half)))
                    t
                    t
                    thickness)))

(defun draw-arrow-1 (stream x1 y1 x2 y2 thickness from-head to-head
                     head-length head-width)
  "Record and draw one arrow.  Each head shortens the shaft by HEAD-LENGTH.
A zero-length arrow, or a head whose size is not positive, is a line."
  (let* ((dx (- x2 x1))
         (dy (- y2 y1))
         (length (sqrt (+ (* dx dx) (* dy dy))))
         (headed (and (not (zerop length))
                      (or from-head to-head)
                      (realp head-length)
                      (plusp head-length)
                      (realp head-width)
                      (plusp head-width))))
    (if (not headed)
        (draw-line-1 stream x1 y1 x2 y2 thickness)
        (let* ((ux (/ dx length))
               (uy (/ dy length))
               (shaft-x1 (if from-head (+ x1 (* ux head-length)) x1))
               (shaft-y1 (if from-head (+ y1 (* uy head-length)) y1))
               (shaft-x2 (if to-head (- x2 (* ux head-length)) x2))
               (shaft-y2 (if to-head (- y2 (* uy head-length)) y2)))
          (when (plusp (+ (* (- shaft-x2 shaft-x1) ux)
                          (* (- shaft-y2 shaft-y1) uy)))
            (draw-line-1 stream shaft-x1 shaft-y1 shaft-x2 shaft-y2 thickness))
          (when from-head
            (draw-arrow-head stream x1 y1 (- ux) (- uy)
                             head-length head-width thickness))
          (when to-head
            (draw-arrow-head stream x2 y2 ux uy
                             head-length head-width thickness))))))

(defun draw-arrow* (stream x1 y1 x2 y2 &rest options &key line-thickness
                    (from-head nil) (to-head t) (head-length 10) (head-width 5)
                    &allow-other-keys)
  "Draw an arrow from (X1, Y1) to (X2, Y2).
TO-HEAD defaults to true and FROM-HEAD to false.  HEAD-LENGTH and
HEAD-WIDTH are in user coordinates and default to 10 and 5.  A head is
a filled triangle, and the shaft stops at the base of each head."
  (apply #'invoke-with-drawing-options
         stream
         (lambda ()
           (draw-arrow-1 stream x1 y1 x2 y2 line-thickness
                         from-head to-head head-length head-width))
         (arrow-drawing-options options)))

(defun draw-arrows* (stream coordinates &rest options)
  "Draw an arrow for each group of four coordinates."
  (let ((coords (flat-coordinates coordinates)))
    (loop for (x1 y1 x2 y2) on coords by #'cddddr
          do (apply #'draw-arrow* stream x1 y1 x2 y2 options))))

(defun draw-arrow (stream point-1 point-2 &rest options)
  "Draw an arrow from POINT-1 to POINT-2."
  (apply #'draw-arrow* stream
         (point-x point-1) (point-y point-1)
         (point-x point-2) (point-y point-2)
         options))

(defun draw-arrows (stream points &rest options)
  "Draw an arrow for each successive pair of POINTS."
  (apply #'draw-arrows* stream points options))

(defun draw-rectangle* (stream x1 y1 x2 y2 &rest options &key (filled t) line-thickness
                        &allow-other-keys)
  "Draw the rectangle with corners (X1, Y1) and (X2, Y2)."
  (declare (ignore filled))
  (apply #'invoke-with-drawing-options
         stream
         (lambda ()
           (draw-rectangle-1 stream x1 y1 x2 y2
                             (getf options :filled t)
                             line-thickness))
         (without-thickness (loop for (key value) on options by #'cddr
                                  unless (eq key :filled)
                                    collect key and collect value))))

(defun draw-rectangles* (stream coordinates &rest options)
  "Draw a rectangle for each group of four coordinates."
  (let ((coords (flat-coordinates coordinates)))
    (loop for (x1 y1 x2 y2) on coords by #'cddddr
          do (apply #'draw-rectangle* stream x1 y1 x2 y2 options))))

(defun draw-rectangle (stream point-1 point-2 &rest options)
  "Draw the rectangle with opposite corners POINT-1 and POINT-2."
  (apply #'draw-rectangle* stream
         (point-x point-1) (point-y point-1)
         (point-x point-2) (point-y point-2)
         options))

(defun draw-rectangles (stream points &rest options)
  "Draw a rectangle for each successive pair of POINTS."
  (apply #'draw-rectangles* stream points options))

(defun clip-bounds (stream)
  "Return the clipping region's bounding box as four values.
An unbounded clip returns NIL."
  (let ((clip (stream-clipping-region stream)))
    (if (or (null clip) (everywhere-p clip) (nowhere-p clip))
        nil
        (bounding-rectangle* clip))))

(defun draw-pattern-cells (stream pattern origin-x origin-y)
  "Draw each cell of PATTERN as a filled unit square at ORIGIN-X, ORIGIN-Y."
  (let ((designs (pattern-designs pattern))
        (array (pattern-array pattern)))
    (dotimes (y (pattern-height pattern))
      (dotimes (x (pattern-width pattern))
        (draw-rectangle* stream
                         (+ origin-x x) (+ origin-y y)
                         (+ origin-x x 1) (+ origin-y y 1)
                         :filled t
                         :ink (elt designs (aref array y x)))))))

(defun draw-one-tile (stream design origin-x origin-y width height)
  "Draw one repeat of DESIGN inside the tile box at ORIGIN-X, ORIGIN-Y."
  (if (patternp design)
      (dotimes (y (pattern-height design))
        (dotimes (x (pattern-width design))
          (when (and (< x width) (< y height))
            (draw-rectangle* stream
                             (+ origin-x x) (+ origin-y y)
                             (+ origin-x x 1) (+ origin-y y 1)
                             :filled t
                             :ink (pattern-design design x y)))))
      (draw-rectangle* stream origin-x origin-y
                       (+ origin-x width) (+ origin-y height)
                       :filled t
                       :ink design)))

(defun draw-rectangular-tile (stream tile)
  "Repeat TILE across the clipping region.  An unbounded clip draws one repeat."
  (let ((design (rectangular-tile-design tile))
        (width (rectangular-tile-width tile))
        (height (rectangular-tile-height tile)))
    (multiple-value-bind (left top right bottom) (clip-bounds stream)
      (if (null left)
          (draw-one-tile stream design 0 0 width height)
          (loop for origin-y from (* (floor top height) height) below bottom by height
                do (loop for origin-x from (* (floor left width) width) below right by width
                         do (draw-one-tile stream design origin-x origin-y
                                           width height)))))))

(defun draw-design (stream design &rest options)
  "Draw DESIGN on STREAM.
A pattern is drawn at the origin, one unit per cell.  A rectangular
tile repeats across the clipping region.  Any other design fills that
region.  An unbounded clip draws no uniform design."
  (apply #'invoke-with-drawing-options
         stream
         (lambda ()
           (cond ((patternp design)
                  (draw-pattern-cells stream design 0 0))
                 ((rectangular-tile-p design)
                  (draw-rectangular-tile stream design))
                 (t
                  (multiple-value-bind (left top right bottom) (clip-bounds stream)
                    (when left
                      (draw-rectangle* stream left top right bottom
                                       :filled t
                                       :ink design))))))
         options))

(defun draw-polygon* (stream coordinates &rest options &key (closed t) (filled t)
                      line-thickness &allow-other-keys)
  "Draw a polygon through the coordinate pairs in COORDINATES."
  (declare (ignore closed filled))
  (apply #'invoke-with-drawing-options
         stream
         (lambda ()
           (draw-polygon-1 stream coordinates
                           (getf options :closed t)
                           (getf options :filled t)
                           line-thickness))
         (without-thickness
          (loop for (key value) on options by #'cddr
                unless (or (eq key :closed) (eq key :filled))
                  collect key and collect value))))

(defun draw-polygon (stream points &rest options)
  "Draw a polygon through POINTS."
  (apply #'draw-polygon* stream points options))

(defun draw-ellipse* (stream center-x center-y
                      radius-1-dx radius-1-dy radius-2-dx radius-2-dy
                      &rest options &key (filled t) start-angle end-angle
                        line-thickness &allow-other-keys)
  "Draw an ellipse centered at (CENTER-X, CENTER-Y)."
  (declare (ignore filled start-angle end-angle))
  (apply #'invoke-with-drawing-options
         stream
         (lambda ()
           (draw-ellipse-1 stream center-x center-y
                           radius-1-dx radius-1-dy radius-2-dx radius-2-dy
                           (getf options :filled t)
                           (getf options :start-angle)
                           (getf options :end-angle)
                           line-thickness))
         (without-thickness
          (loop for (key value) on options by #'cddr
                unless (member key '(:filled :start-angle :end-angle))
                  collect key and collect value))))

(defun draw-ellipse (stream center
                     radius-1-dx radius-1-dy radius-2-dx radius-2-dy
                     &rest options)
  "Draw an ellipse centered at CENTER."
  (apply #'draw-ellipse* stream (point-x center) (point-y center)
         radius-1-dx radius-1-dy radius-2-dx radius-2-dy options))

(defun draw-circle* (stream center-x center-y radius &rest options)
  "Draw a circle centered at (CENTER-X, CENTER-Y)."
  (apply #'draw-ellipse* stream center-x center-y radius 0 0 radius options))

(defun draw-circle (stream center radius &rest options)
  "Draw a circle centered at CENTER."
  (apply #'draw-circle* stream (point-x center) (point-y center) radius options))

(defun draw-text* (stream string x y &rest options &key (start 0) end
                   (align-x :left) (align-y :baseline) text-style
                   &allow-other-keys)
  "Draw STRING at X and Y.  The text stays on a horizontal baseline."
  (declare (ignore start end align-x align-y text-style))
  (apply #'invoke-with-drawing-options
         stream
         (lambda ()
           (draw-text-1 stream string x y
                        (getf options :start 0)
                        (getf options :end)
                        (getf options :align-x :left)
                        (getf options :align-y :baseline)
                        (getf options :text-style)))
         (loop for (key value) on options by #'cddr
               unless (member key '(:start :end :align-x :align-y :text-style))
                 collect key and collect value)))

(defun draw-text (stream string point &rest options)
  "Draw STRING at POINT."
  (apply #'draw-text* stream string (point-x point) (point-y point) options))

(defclass bezier-displayed-output-record (displayed-output-record)
  ((x0 :initarg :x0 :reader bezier-record-x0)
   (y0 :initarg :y0 :reader bezier-record-y0)
   (x1 :initarg :x1 :reader bezier-record-x1)
   (y1 :initarg :y1 :reader bezier-record-y1)
   (x2 :initarg :x2 :reader bezier-record-x2)
   (y2 :initarg :y2 :reader bezier-record-y2)
   (x3 :initarg :x3 :reader bezier-record-x3)
   (y3 :initarg :y3 :reader bezier-record-y3)
   (line-style :initarg :line-style :reader displayed-line-style))
  (:documentation
   "A recorded cubic Bezier curve.  The control points are in its own coordinates."))

(defun make-bezier-output-record (x0 y0 x1 y1 x2 y2 x3 y3
                                  &key (ink +foreground-ink+)
                                    (line-style (make-line-style))
                                    (clipping-region +everywhere+))
  "Return a Bezier record.  The coordinates are in the parent's system."
  (let* ((pad (/ (line-style-thickness (or line-style (make-line-style))) 2))
         (left (min x0 x1 x2 x3))
         (top (min y0 y1 y2 y3))
         (record (make-instance 'bezier-displayed-output-record
                                :x0 (- x0 left) :y0 (- y0 top)
                                :x1 (- x1 left) :y1 (- y1 top)
                                :x2 (- x2 left) :y2 (- y2 top)
                                :x3 (- x3 left) :y3 (- y3 top)
                                :ink ink
                                :line-style line-style
                                :clipping-region clipping-region)))
    (set-output-record-position record left top)
    (set-output-record-extent record
                              (- pad) (- pad)
                              (+ (- (max x0 x1 x2 x3) left) pad)
                              (+ (- (max y0 y1 y2 y3) top) pad))
    record))

(defmethod output-record-refined-position-test
    ((record bezier-displayed-output-record) x y)
  (bezier-near-position-p (bezier-record-x0 record) (bezier-record-y0 record)
                          (bezier-record-x1 record) (bezier-record-y1 record)
                          (bezier-record-x2 record) (bezier-record-y2 record)
                          (bezier-record-x3 record) (bezier-record-y3 record)
                          x y
                          (max 1 (/ (line-style-thickness
                                     (or (displayed-line-style record)
                                         (make-line-style)))
                                    2))))

(defmethod replay-displayed-output-record
    ((record bezier-displayed-output-record) stream x-offset y-offset)
  (let ((medium (stream-medium stream)))
    (when medium
      (multiple-value-bind (x y) (output-record-sheet-origin record)
        (medium-draw-bezier* medium
                             (+ x (bezier-record-x0 record) x-offset)
                             (+ y (bezier-record-y0 record) y-offset)
                             (+ x (bezier-record-x1 record) x-offset)
                             (+ y (bezier-record-y1 record) y-offset)
                             (+ x (bezier-record-x2 record) x-offset)
                             (+ y (bezier-record-y2 record) y-offset)
                             (+ x (bezier-record-x3 record) x-offset)
                             (+ y (bezier-record-y3 record) y-offset)
                             :ink (displayed-output-record-ink record)
                             :line-style (displayed-line-style record))))))

(defmethod replay-displayed-output-record
    ((record point-displayed-output-record) stream x-offset y-offset)
  (let ((medium (stream-medium stream)))
    (when medium
      (multiple-value-bind (x y) (output-record-sheet-origin record)
        (medium-draw-point* medium (+ x x-offset) (+ y y-offset)
                            :ink (displayed-output-record-ink record)
                            :line-style (displayed-line-style record))))))

(defmethod replay-displayed-output-record
    ((record line-displayed-output-record) stream x-offset y-offset)
  (let ((medium (stream-medium stream)))
    (when medium
      (multiple-value-bind (x y) (output-record-sheet-origin record)
        (medium-draw-line* medium
                           (+ x (line-record-x1 record) x-offset)
                           (+ y (line-record-y1 record) y-offset)
                           (+ x (line-record-x2 record) x-offset)
                           (+ y (line-record-y2 record) y-offset)
                           :ink (displayed-output-record-ink record)
                           :line-style (displayed-line-style record))))))

(defmethod replay-displayed-output-record
    ((record rectangle-displayed-output-record) stream x-offset y-offset)
  (let ((medium (stream-medium stream)))
    (when medium
      (multiple-value-bind (x y) (output-record-sheet-origin record)
        (medium-draw-rectangle* medium
                                (+ x x-offset) (+ y y-offset)
                                (+ x (rectangle-record-width record) x-offset)
                                (+ y (rectangle-record-height record) y-offset)
                                :filled (rectangle-record-filled record)
                                :ink (displayed-output-record-ink record)
                                :line-style (displayed-line-style record))))))

(defmethod replay-displayed-output-record
    ((record polygon-displayed-output-record) stream x-offset y-offset)
  (let ((medium (stream-medium stream)))
    (when medium
      (multiple-value-bind (x y) (output-record-sheet-origin record)
        (medium-draw-polygon*
         medium
         (loop for (px py) in (polygon-record-points record)
               collect (+ x px x-offset)
               collect (+ y py y-offset))
         :closed (polygon-record-closed record)
         :filled (polygon-record-filled record)
         :ink (displayed-output-record-ink record)
         :line-style (displayed-line-style record))))))

(defmethod replay-displayed-output-record
    ((record ellipse-displayed-output-record) stream x-offset y-offset)
  (let ((medium (stream-medium stream)))
    (when medium
      (multiple-value-bind (x y) (output-record-sheet-origin record)
        (medium-draw-ellipse* medium
                              (+ x (ellipse-record-center-x record) x-offset)
                              (+ y (ellipse-record-center-y record) y-offset)
                              (ellipse-record-radius-1-dx record)
                              (ellipse-record-radius-1-dy record)
                              (ellipse-record-radius-2-dx record)
                              (ellipse-record-radius-2-dy record)
                              :filled (ellipse-record-filled record)
                              :start-angle (ellipse-record-start-angle record)
                              :end-angle (ellipse-record-end-angle record)
                              :ink (displayed-output-record-ink record)
                              :line-style (displayed-line-style record))))))

(defmethod replay-displayed-output-record
    ((record text-displayed-output-record) stream x-offset y-offset)
  (let ((medium (stream-medium stream)))
    (when medium
      (multiple-value-bind (x y) (output-record-sheet-origin record)
        (medium-draw-text* medium (displayed-text record)
                           (+ x x-offset) (+ y y-offset)
                           :align-x (displayed-text-align-x record)
                           :align-y (displayed-text-align-y record)
                           :text-style (displayed-text-style record)
                           :ink (displayed-output-record-ink record))))))

(defclass noted-medium (basic-medium)
  ((notes
    :initform nil
    :accessor medium-notes
    :documentation "Drawing calls recorded by the medium tests."))
  (:documentation "A medium that records drawing calls for tests."))

(defmethod medium-draw-point* ((medium noted-medium) x y &key ink line-style)
  (declare (ignore ink line-style))
  (push (list :point x y) (medium-notes medium)))

(defmethod medium-draw-line* ((medium noted-medium) x1 y1 x2 y2 &key ink line-style)
  (declare (ignore ink line-style))
  (push (list :line x1 y1 x2 y2) (medium-notes medium)))

(defmethod medium-draw-bezier* ((medium noted-medium) x0 y0 x1 y1 x2 y2 x3 y3
                                &key ink line-style)
  (declare (ignore ink line-style))
  (push (list :bezier x0 y0 x1 y1 x2 y2 x3 y3) (medium-notes medium)))

(defmethod medium-draw-rectangle*
    ((medium noted-medium) x1 y1 x2 y2 &key filled ink line-style)
  (declare (ignore filled ink line-style))
  (push (list :rectangle x1 y1 x2 y2) (medium-notes medium)))

(defmethod medium-draw-polygon* ((medium noted-medium) coordinates
                                 &key closed filled ink line-style)
  (declare (ignore closed ink line-style))
  (push (list* :polygon filled coordinates) (medium-notes medium)))

(defmethod medium-clear-area ((medium noted-medium) left top right bottom)
  (push (list :clear left top right bottom) (medium-notes medium)))

(defmethod medium-copy-area ((medium noted-medium) from-x from-y width height
                             to-x to-y)
  (push (list :copy from-x from-y width height to-x to-y)
        (medium-notes medium)))

(defmethod medium-draw-text* ((medium noted-medium) string x y
                              &key start end align-x align-y text-style ink)
  (declare (ignore start end align-x align-y text-style ink))
  (push (list :text string x y) (medium-notes medium)))

(defun rectangle-record-at (stream x y)
  "Return the rectangle record whose origin is (X, Y)."
  (find-if (lambda (record)
             (and (typep record 'rectangle-displayed-output-record)
                  (multiple-value-bind (origin-x origin-y)
                      (output-record-position record)
                    (and (= origin-x x) (= origin-y y)))))
           (output-record-children (stream-output-history stream))))

(behavior 'draw-design
  (let* ((medium (make-instance 'noted-medium))
         (stream (make-instance 'output-recording-stream :medium medium))
         (pattern (make-pattern (make-array '(1 2) :initial-contents '((0 1)))
                                (list +red+ +blue+))))
    (draw-design stream pattern)
    (should-eq +red+ (displayed-output-record-ink (rectangle-record-at stream 0 0)))
    (should-eq +blue+ (displayed-output-record-ink (rectangle-record-at stream 1 0)))
    (should-be-null (rectangle-record-at stream 2 0))
    (clear-output-record (stream-output-history stream))
    (with-drawing-options (stream :clipping-region (make-rectangle* 0 0 4 1))
      (draw-design stream (make-rectangular-tile pattern 2 1)))
    (should-eq +red+ (displayed-output-record-ink (rectangle-record-at stream 0 0)))
    (should-eq +blue+ (displayed-output-record-ink (rectangle-record-at stream 1 0)))
    (should-eq +red+ (displayed-output-record-ink (rectangle-record-at stream 2 0)))
    (should-eq +blue+ (displayed-output-record-ink (rectangle-record-at stream 3 0)))
    (clear-output-record (stream-output-history stream))
    (with-drawing-options (stream :clipping-region (make-rectangle* 1 2 4 5))
      (draw-design stream +red+))
    (should-equal '(:rectangle 1 2 4 5) (first (medium-notes medium)))
    (should-eq +red+ (displayed-output-record-ink (rectangle-record-at stream 1 2)))))

(behavior 'draw-bezier*
  (let* ((medium (make-instance 'noted-medium))
         (stream (make-instance 'output-recording-stream :medium medium)))
    (draw-bezier* stream 0 0 0 1 1 1 1 0)
    (should-eq :bezier (first (first (medium-notes medium))))
    (should-be-true (output-record-contains-position-p
                     (stream-output-history stream) 1/2 3/4))
    (should-be-false (output-record-contains-position-p
                      (stream-output-history stream) -2 -2))
    (with-translation (stream 10 0)
      (draw-bezier* stream 0 0 0 1 1 1 1 0))
    (should-equal '(:bezier 10 0 10 1 11 1 11 0)
                  (first (medium-notes medium)))
    (setf (medium-notes medium) nil)
    (replay (stream-output-history stream) stream)
    (should-be-true (find :bezier (medium-notes medium) :key #'first))))

(behavior 'draw-line*
  (let* ((medium (make-instance 'noted-medium))
         (stream (make-instance 'output-recording-stream :medium medium)))
    (draw-line* stream 0 0 10 0)
    (should-equal '(:line 0 0 10 0) (first (medium-notes medium)))
    (should-be-true (output-record-contains-position-p
                     (stream-output-history stream) 5 0))
    (with-translation (stream 5 6)
      (draw-line* stream 0 0 1 1))
    (should-equal '(:line 5 6 6 7) (first (medium-notes medium)))
    (multiple-value-bind (x y)
        (transform-position (stream-transformation stream) 3 4)
      (should= 3 x)
      (should= 4 y))
    (with-drawing-options (stream :clipping-region (make-rectangle* 0 0 2 2))
      (draw-rectangle* stream 10 10 12 12)
      (draw-rectangle* stream 0 0 1 1))
    (should-be-false (output-record-contains-position-p
                      (stream-output-history stream) 11 11))
    (should-be-true (output-record-contains-position-p
                     (stream-output-history stream) 1 1))
    (draw-polygon* stream '(0 0 4 0 0 4))
    (should-be-true (output-record-contains-position-p
                     (stream-output-history stream) 1 1))
    (draw-circle* stream 20 20 3)
    (should-be-true (output-record-contains-position-p
                     (stream-output-history stream) 20 20))
    (draw-text* stream "Go" 0 30)
    (should-be-true (some (lambda (record)
                            (and (typep record 'text-displayed-output-record)
                                 (equal (displayed-text record) "Go")))
                          (output-record-children (stream-output-history stream))))
    (with-output-recording-options (stream :record nil :draw t)
      (let ((before (output-record-count (stream-output-history stream))))
        (draw-point* stream 1 1)
        (should= before (output-record-count (stream-output-history stream)))
        (should-eq :point (first (first (medium-notes medium))))))
    (setf (medium-notes medium) nil)
    (replay (stream-output-history stream) stream)
    (should-be-true (find :line (medium-notes medium) :key #'first))))

(behavior 'draw-arrow*
  (labels ((line-ends (record)
             (multiple-value-bind (x y) (output-record-position record)
               (list (+ x (line-record-x1 record))
                     (+ y (line-record-y1 record))
                     (+ x (line-record-x2 record))
                     (+ y (line-record-y2 record)))))
           (polygon-ends (record)
             (multiple-value-bind (x y) (output-record-position record)
               (loop for (px py) in (polygon-record-points record)
                     collect (+ x px)
                     collect (+ y py))))
           (same-numbers (expected actual)
             (should= (length expected) (length actual))
             (loop for left in expected
                   for right in actual
                   do (should= left right)))
           (fresh ()
             (let ((medium (make-instance 'noted-medium)))
               (values medium
                       (make-instance 'output-recording-stream :medium medium))))
           (records (stream type)
             (remove-if-not (lambda (record) (typep record type))
                            (output-record-children
                             (stream-output-history stream)))))
    (multiple-value-bind (medium stream) (fresh)
      (draw-arrow* stream 0 0 40 0)
      (same-numbers '(0 0 30 0) (line-ends (first (records stream 'line-displayed-output-record))))
      (same-numbers '(40 0 30 5/2 30 -5/2)
                    (polygon-ends (first (records stream 'polygon-displayed-output-record))))
      (should-eq :polygon (first (first (medium-notes medium))))
      (should-eq :line (first (second (medium-notes medium)))))
    (multiple-value-bind (medium stream) (fresh)
      (declare (ignore medium))
      (draw-arrow* stream 0 0 40 0 :head-length 10 :head-width 6 :ink +red+
                   :line-style (make-line-style :dashes '(4 2)))
      (let ((line (first (records stream 'line-displayed-output-record)))
            (head (first (records stream 'polygon-displayed-output-record))))
        (same-numbers '(0 0 30 0) (line-ends line))
        (should-equal '(4 2) (line-style-dashes (displayed-line-style line)))
        (should-be-true (polygon-record-filled head))
        (same-numbers '(40 0 30 3 30 -3) (polygon-ends head))
        (should-eq +red+ (displayed-output-record-ink line))
        (should-eq +red+ (displayed-output-record-ink head))
        (should-be-true (output-record-contains-position-p
                         (stream-output-history stream) 40 0))
        (should-be-true (output-record-contains-position-p
                         (stream-output-history stream) 15 0))
        (should-be-false (output-record-contains-position-p
                          (stream-output-history stream) 30 4))))
    (multiple-value-bind (medium stream) (fresh)
      (declare (ignore medium))
      (draw-arrow* stream 0 0 0 40 :head-length 10 :head-width 6)
      (same-numbers '(0 0 0 30)
                    (line-ends (first (records stream 'line-displayed-output-record))))
      (same-numbers '(0 40 -3 30 3 30)
                    (polygon-ends (first (records stream 'polygon-displayed-output-record)))))
    (multiple-value-bind (medium stream) (fresh)
      (declare (ignore medium))
      (draw-arrow* stream 0 0 40 0 :from-head t :to-head t :head-length 10 :head-width 6)
      (same-numbers '(10 0 30 0)
                    (line-ends (first (records stream 'line-displayed-output-record))))
      (should= 2 (length (records stream 'polygon-displayed-output-record)))
      (same-numbers '(0 0 10 -3 10 3)
                    (polygon-ends (first (records stream 'polygon-displayed-output-record))))
      (same-numbers '(40 0 30 3 30 -3)
                    (polygon-ends (second (records stream 'polygon-displayed-output-record)))))
    (multiple-value-bind (medium stream) (fresh)
      (declare (ignore medium))
      (draw-arrow* stream 0 0 40 0 :from-head nil :to-head nil)
      (same-numbers '(0 0 40 0)
                    (line-ends (first (records stream 'line-displayed-output-record))))
      (should-be-null (records stream 'polygon-displayed-output-record)))
    (multiple-value-bind (medium stream) (fresh)
      (declare (ignore medium))
      (draw-arrow* stream 3 4 3 4)
      (same-numbers '(3 4 3 4)
                    (line-ends (first (records stream 'line-displayed-output-record))))
      (should-be-null (records stream 'polygon-displayed-output-record)))
    (multiple-value-bind (medium stream) (fresh)
      (declare (ignore medium))
      (draw-arrow* stream 0 0 4 0 :head-length 10 :head-width 4)
      (should-be-null (records stream 'line-displayed-output-record))
      (same-numbers '(4 0 -6 2 -6 -2)
                    (polygon-ends (first (records stream 'polygon-displayed-output-record)))))
    (multiple-value-bind (medium stream) (fresh)
      (declare (ignore medium))
      (draw-arrow* stream 0 0 40 0 :head-width 0)
      (same-numbers '(0 0 40 0)
                    (line-ends (first (records stream 'line-displayed-output-record))))
      (should-be-null (records stream 'polygon-displayed-output-record)))
    (multiple-value-bind (medium stream) (fresh)
      (declare (ignore medium))
      (with-translation (stream 5 7)
        (draw-arrow* stream 0 0 40 0 :head-length 10 :head-width 6))
      (same-numbers '(5 7 35 7)
                    (line-ends (first (records stream 'line-displayed-output-record))))
      (same-numbers '(45 7 35 10 35 4)
                    (polygon-ends (first (records stream 'polygon-displayed-output-record))))
      (should-be-false (output-record-contains-position-p
                        (stream-output-history stream) 40 0)))
    (multiple-value-bind (medium stream) (fresh)
      (declare (ignore medium))
      (with-drawing-options (stream :clipping-region (make-rectangle* 0 -1 20 1))
        (draw-arrow* stream 0 0 40 0 :head-length 10 :head-width 6))
      (should-be-true (records stream 'line-displayed-output-record))
      (should-be-null (records stream 'polygon-displayed-output-record))
      (let ((before (output-record-count (stream-output-history stream))))
        (with-drawing-options (stream :clipping-region (make-rectangle* 100 100 110 110))
          (draw-arrow* stream 0 0 40 0))
        (should= before (output-record-count (stream-output-history stream)))))
    (multiple-value-bind (medium stream) (fresh)
      (declare (ignore medium))
      (draw-arrow stream (make-point 0 0) (make-point 40 0) :head-length 10 :head-width 6)
      (same-numbers '(0 0 30 0)
                    (line-ends (first (records stream 'line-displayed-output-record)))))
    (multiple-value-bind (medium stream) (fresh)
      (declare (ignore medium))
      (draw-arrows* stream '(0 0 40 0 0 10 40 10) :head-length 10 :head-width 6)
      (should= 2 (length (records stream 'line-displayed-output-record)))
      (should= 2 (length (records stream 'polygon-displayed-output-record)))
      (draw-arrows stream (list (make-point 0 20) (make-point 40 20))
                   :head-length 10 :head-width 6)
      (should= 3 (length (records stream 'line-displayed-output-record))))
    (multiple-value-bind (medium stream) (fresh)
      (draw-arrow* stream 0 0 40 0 :head-length 10 :head-width 6)
      (let ((before (output-record-count (stream-output-history stream))))
        (with-output-recording-options (stream :record nil :draw t)
          (draw-arrow* stream 0 20 40 20 :head-length 10 :head-width 6)
          (should= before (output-record-count (stream-output-history stream)))
          (should-eq :polygon (first (first (medium-notes medium))))))
      (setf (medium-notes medium) nil)
      (replay (stream-output-history stream) stream)
      (should-be-true (find :line (medium-notes medium) :key #'first))
      (should-be-true (find :polygon (medium-notes medium) :key #'first)))))

(behavior 'clear-area
  (let* ((medium (make-instance 'noted-medium))
         (stream (make-instance 'output-recording-stream :medium medium))
         (history (stream-output-history stream)))
    (draw-line* stream 0 0 10 0)
    (draw-point* stream 50 50)
    (clear-area stream 12 -1 -1 2)
    (should-be-false (output-record-contains-position-p history 5 0))
    (should-be-true (output-record-contains-position-p history 50 50))
    (should-equal '(:clear -1 -1 12 2) (first (medium-notes medium)))
    (let ((count (output-record-count history)))
      (clear-area stream 0 0 0 4)
      (should-equal '(:clear -1 -1 12 2) (first (medium-notes medium)))
      (clear-area stream 1 1 -3 2)
      (should= count (output-record-count history))
      (should-equal '(:clear -3 1 1 2) (first (medium-notes medium))))
    (with-output-recording-options (stream :record nil :draw t)
      (clear-area stream 40 40 60 60)
      (should-be-true (output-record-contains-position-p history 50 50))
      (should-equal '(:clear 40 40 60 60) (first (medium-notes medium))))
    (with-output-recording-options (stream :record t :draw nil)
      (clear-area stream 40 40 60 60)
      (should-be-false (output-record-contains-position-p history 50 50))
      (should-equal '(:clear 40 40 60 60) (first (medium-notes medium))))))

(behavior 'copy-area
  (let* ((medium (make-instance 'noted-medium))
         (stream (make-instance 'output-recording-stream :medium medium))
         (history (stream-output-history stream)))
    (labels ((at (type)
               (output-record-position
                (find-if (lambda (record) (typep record type))
                         (output-record-children history)))))
      (draw-point* stream 4 4)
      (draw-line* stream 0 0 40 0)
      (copy-area stream 0 0 12 12 20 30)
      (multiple-value-bind (x y) (at 'point-displayed-output-record)
        (should= 24 x)
        (should= 34 y))
      (multiple-value-bind (x y) (at 'line-displayed-output-record)
        (should= 0 x)
        (should= 0 y)
        (should= 40 (line-record-x2
                     (find-if (lambda (record)
                                (typep record 'line-displayed-output-record))
                              (output-record-children history)))))
      (should-equal '(:copy 0 0 12 12 20 30) (first (medium-notes medium)))
      (copy-area stream 0 0 10 10 0 0)
      (should-equal '(:copy 0 0 10 10 0 0) (first (medium-notes medium)))
      (multiple-value-bind (x y) (at 'line-displayed-output-record)
        (should= 0 x)
        (should= 0 y))
      (let ((count (output-record-count history)))
        (copy-area stream 0 0 0 10 5 5)
        (copy-area stream 0 0 10 -2 5 5)
        (should= count (output-record-count history))
        (should-equal '(:copy 0 0 10 10 0 0) (first (medium-notes medium))))
      (with-output-recording-options (stream :record nil :draw t)
        (copy-area stream 20 30 12 12 0 0)
        (multiple-value-bind (x y) (at 'point-displayed-output-record)
          (should= 24 x)
          (should= 34 y))
        (should-eq :copy (first (first (medium-notes medium)))))
      (with-output-recording-options (stream :record t :draw nil)
        (setf (medium-notes medium) nil)
        (copy-area stream 20 30 12 12 0 0)
        (multiple-value-bind (x y) (at 'point-displayed-output-record)
          (should= 4 x)
          (should= 4 y))
        (should-be-null (medium-notes medium))))))

(behavior 'with-local-coordinates
  (let* ((medium (make-instance 'noted-medium))
         (stream (make-instance 'output-recording-stream :medium medium)))
    (setf (stream-cursor-x stream) 3
          (stream-cursor-y stream) 4)
    (with-local-coordinates (stream)
      (draw-point* stream 0 0)
      (should-equal '(:point 3 4) (first (medium-notes medium))))
    (with-local-coordinates (stream 10 6)
      (draw-line* stream 0 0 2 0)
      (should-equal '(:line 10 6 12 6) (first (medium-notes medium))))
    (with-translation (stream 2 3)
      (with-local-coordinates (stream 4 5)
        (draw-point* stream 1 1)
        (should-equal '(:point 7 9) (first (medium-notes medium)))))))
