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

(defpackage :FitzCLIM/medium
  (:use :common-lisp
        :sigma/behave
        :FitzCLIM/geometry
        :FitzCLIM/graphics/color
        :FitzCLIM/graphics/design
        :FitzCLIM/graphics/line-style
        :FitzCLIM/graphics/text-style
        :FitzCLIM/output-record)
  (:export :basic-medium
           :invoke-with-drawing-options
           :medium
           :medium-background
           :clear-area
           :copy-area
           :medium-clear-area
           :medium-clipping-region
           :medium-copy-area
           :medium-default-text-style
           :medium-foreground
           :medium-ink
           :medium-line-style
           :medium-merged-text-style
           :medium-sheet
           :medium-text-style
           :medium-transformation
           :medium-draw-bezier*
           :medium-draw-ellipse*
           :medium-draw-line*
           :medium-draw-point*
           :medium-draw-polygon*
           :medium-draw-rectangle*
           :medium-draw-text*
           :mediump
           :text-size
           :text-style-ascent
           :text-style-descent
           :text-style-fixed-width-p
           :text-style-height
           :text-style-width
           :with-drawing-options
           :with-identity-transformation
           :with-local-coordinates
           :with-rotation
           :with-scaling
           :with-translation))
(in-package :FitzCLIM/medium)

(defclass medium ()
  ((sheet
    :initarg :sheet
    :initform nil
    :accessor medium-sheet
    :documentation "The sheet this medium draws on, or NIL.")
   (foreground
    :initarg :foreground
    :initform +black+
    :accessor medium-foreground)
   (background
    :initarg :background
    :initform +white+
    :accessor medium-background)
   (ink
    :initarg :ink
    :initform +foreground-ink+
    :accessor medium-ink)
   (transformation
    :initarg :transformation
    :initform +identity-transformation+
    :accessor medium-transformation)
   (clipping-region
    :initarg :clipping-region
    :initform +everywhere+
    :accessor medium-clipping-region)
   (line-style
    :initarg :line-style
    :initform (make-line-style)
    :accessor medium-line-style)
   (text-style
    :initarg :text-style
    :initform *default-text-style*
    :accessor medium-text-style)
   (default-text-style
    :initarg :default-text-style
    :initform *default-text-style*
    :accessor medium-default-text-style))
  (:documentation
   "The drawing state of a sheet.  A medium with no sheet can still
receive drawing calls.  A port turns those calls into pixels later."))

(defclass basic-medium (medium)
  ()
  (:documentation "A medium that remembers its drawing state."))

(defun mediump (object)
  "Return true if OBJECT is a medium."
  (typep object 'medium))

(defgeneric medium-clear-area (medium left top right bottom)
  (:documentation "Fill the rectangle on MEDIUM with its background.
LEFT and TOP are included.  RIGHT and BOTTOM are excluded.")
  (:method ((medium basic-medium) left top right bottom)
    (declare (ignore medium left top right bottom))
    nil))

(defgeneric medium-copy-area (medium from-x from-y width height to-x to-y)
  (:documentation "Copy a rectangle of MEDIUM's pixels.
The source starts at FROM-X and FROM-Y and is WIDTH by HEIGHT.  The
copy is placed at TO-X and TO-Y.  A medium with no pixels does nothing.")
  (:method ((medium basic-medium) from-x from-y width height to-x to-y)
    (declare (ignore medium from-x from-y width height to-x to-y))
    nil))

(defun record-inside-rectangle? (record left top right bottom)
  "Return true when RECORD's sheet box lies inside the rectangle.
The rectangle includes its minimum edges and excludes its maximum edges."
  (multiple-value-bind (record-left record-top record-right record-bottom)
      (output-record-sheet-box record)
    (and (<= left record-left)
         (<= top record-top)
         (< record-right right)
         (< record-bottom bottom))))

(defun clear-area (stream x1 y1 x2 y2)
  "Clear the rectangle on STREAM and drop output records that meet it.
The rectangle includes its minimum edges and excludes its maximum
edges.  An empty rectangle does nothing."
  (let* ((left (min x1 x2))
         (top (min y1 y2))
         (right (max x1 x2))
         (bottom (max y1 y2)))
    (unless (and (> right left) (> bottom top))
      (return-from clear-area nil))
    (when (stream-recording-p stream)
      (let ((region (make-rectangle* left top right bottom))
            (doomed nil))
        (map-over-output-records-overlapping-region
         (lambda (record) (push record doomed))
         (stream-output-history stream)
         region)
        (dolist (record doomed)
          (delete-output-record record (stream-output-history stream) nil))))
    (let ((medium (stream-medium stream)))
      (when (and medium (stream-drawing-p stream))
        (medium-clear-area medium left top right bottom))))
  nil)

(defun copy-area (stream from-x from-y width height to-x to-y)
  "Copy a rectangle of STREAM's output, both records and pixels.
A record moves only when its whole box lies inside the source.  The
source includes its minimum edges and excludes its maximum edges.  A
width or height that is not positive does nothing."
  (unless (and (realp width) (plusp width) (realp height) (plusp height))
    (return-from copy-area nil))
  (let ((dx (- to-x from-x))
        (dy (- to-y from-y))
        (right (+ from-x width))
        (bottom (+ from-y height)))
    (when (and (stream-recording-p stream)
               (not (and (zerop dx) (zerop dy))))
      (let ((moving nil))
        (map-over-output-records
         (lambda (record x y)
           (declare (ignore x y))
           (when (record-inside-rectangle? record from-x from-y right bottom)
             (push record moving)))
         (stream-output-history stream))
        (dolist (record moving)
          (multiple-value-bind (x y) (output-record-position record)
            (set-output-record-position record (+ x dx) (+ y dy))))))
    (let ((medium (stream-medium stream)))
      (when (and medium (stream-drawing-p stream))
        (medium-copy-area medium from-x from-y width height to-x to-y))))
  nil)

(defun medium-merged-text-style (medium)
  "Return the text style used for drawing on MEDIUM.
Each component comes from the medium's text style when that style
specifies it, and from the default text style otherwise."
  (merge-text-styles (medium-text-style medium)
                     (medium-default-text-style medium)))

(defgeneric medium-draw-point* (medium x y &key ink line-style)
  (:documentation "Draw a point on MEDIUM.  X and Y are sheet coordinates.")
  (:method ((medium basic-medium) x y &key ink line-style)
    (declare (ignore medium x y ink line-style))
    nil))

(defgeneric medium-draw-line* (medium x1 y1 x2 y2 &key ink line-style)
  (:documentation "Draw a line on MEDIUM.  The coordinates are sheet coordinates.")
  (:method ((medium basic-medium) x1 y1 x2 y2 &key ink line-style)
    (declare (ignore medium x1 y1 x2 y2 ink line-style))
    nil))

(defgeneric medium-draw-bezier* (medium x0 y0 x1 y1 x2 y2 x3 y3 &key ink line-style)
  (:documentation
   "Draw a cubic Bezier curve on MEDIUM.  The coordinates are sheet
coordinates.  The default strokes the curve as short lines.")
  (:method ((medium basic-medium) x0 y0 x1 y1 x2 y2 x3 y3 &key ink line-style)
    (let ((steps 32)
          (previous-x x0)
          (previous-y y0))
      (loop for index from 1 to steps
            for tt = (/ index steps)
            do (multiple-value-bind (next-x next-y)
                   (cubic-bezier-point x0 y0 x1 y1 x2 y2 x3 y3 tt)
                 (medium-draw-line* medium previous-x previous-y next-x next-y
                                    :ink ink :line-style line-style)
                 (setf previous-x next-x
                       previous-y next-y))))))

(defgeneric medium-draw-rectangle* (medium x1 y1 x2 y2 &key filled ink line-style)
  (:documentation "Draw a rectangle on MEDIUM.")
  (:method ((medium basic-medium) x1 y1 x2 y2 &key filled ink line-style)
    (declare (ignore medium x1 y1 x2 y2 filled ink line-style))
    nil))

(defgeneric medium-draw-polygon* (medium coordinates &key closed filled ink line-style)
  (:documentation "Draw a polygon on MEDIUM.  COORDINATES is a flat list.")
  (:method ((medium basic-medium) coordinates &key closed filled ink line-style)
    (declare (ignore medium coordinates closed filled ink line-style))
    nil))

(defgeneric medium-draw-ellipse* (medium center-x center-y
                                  radius-1-dx radius-1-dy
                                  radius-2-dx radius-2-dy
                                  &key filled start-angle end-angle ink line-style)
  (:documentation "Draw an ellipse on MEDIUM.")
  (:method ((medium basic-medium) center-x center-y
            radius-1-dx radius-1-dy radius-2-dx radius-2-dy
            &key filled start-angle end-angle ink line-style)
    (declare (ignore medium center-x center-y radius-1-dx radius-1-dy
                     radius-2-dx radius-2-dy filled start-angle end-angle
                     ink line-style))
    nil))

(defgeneric medium-draw-text* (medium string x y
                               &key start end align-x align-y text-style ink)
  (:documentation "Draw STRING on MEDIUM.  X and Y are the alignment point.")
  (:method ((medium basic-medium) string x y
            &key start end align-x align-y text-style ink)
    (declare (ignore medium string x y start end align-x align-y text-style ink))
    nil))

(defun copy-medium-from-stream (stream)
  "Copy STREAM's drawing state onto its medium, when it has one."
  (let ((medium (stream-medium stream)))
    (when medium
      (setf (medium-ink medium) (stream-ink stream)
            (medium-line-style medium) (stream-line-style stream)
            (medium-text-style medium) (stream-text-style stream)
            (medium-transformation medium) (stream-transformation stream)
            (medium-clipping-region medium) (stream-clipping-region stream)))
    medium))

(defun invoke-with-drawing-options (stream function &key
                                                   (ink nil inkp)
                                                   (line-style nil linep)
                                                   (text-style nil textp)
                                                   (clipping-region nil clipp)
                                                   (transformation nil transformp))
  "Bind drawing options around a call of FUNCTION.
A clipping region is intersected with the current clip.  It is
expressed in the user coordinates in effect before TRANSFORMATION.
TRANSFORMATION is applied before the current transformation."
  (let ((old-ink (stream-ink stream))
        (old-line (stream-line-style stream))
        (old-text (stream-text-style stream))
        (old-clip (stream-clipping-region stream))
        (old-transform (stream-transformation stream)))
    (when inkp
      (setf (stream-ink stream) ink))
    (when linep
      (setf (stream-line-style stream) line-style))
    (when textp
      (setf (stream-text-style stream) text-style))
    (when clipp
      (setf (stream-clipping-region stream)
            (region-intersection old-clip
                                 (transform-region old-transform clipping-region))))
    (when transformp
      (setf (stream-transformation stream)
            (compose-transformations old-transform transformation)))
    (copy-medium-from-stream stream)
    (unwind-protect
         (funcall function)
      (setf (stream-ink stream) old-ink
            (stream-line-style stream) old-line
            (stream-text-style stream) old-text
            (stream-clipping-region stream) old-clip
            (stream-transformation stream) old-transform)
      (copy-medium-from-stream stream))))

(defmacro with-drawing-options ((stream &rest options &key ink clipping-region
                                      transformation line-style text-style)
                                &body body)
  "Bind drawing options of STREAM around BODY."
  (declare (ignore ink clipping-region transformation line-style text-style))
  `(invoke-with-drawing-options ,stream (lambda () ,@body) ,@options))

(defmacro with-identity-transformation ((stream) &body body)
  "Run BODY with STREAM's transformation set to the identity."
  (let ((stream-var (gensym "STREAM"))
        (old (gensym "OLD")))
    `(let* ((,stream-var ,stream)
            (,old (stream-transformation ,stream-var)))
       (setf (stream-transformation ,stream-var) +identity-transformation+)
       (copy-medium-from-stream ,stream-var)
       (unwind-protect
            (progn ,@body)
         (setf (stream-transformation ,stream-var) ,old)
         (copy-medium-from-stream ,stream-var)))))

(defmacro with-translation ((stream dx dy) &body body)
  "Run BODY with STREAM's coordinates translated by DX and DY."
  `(invoke-with-drawing-options
    ,stream
    (lambda () ,@body)
    :transformation (make-translation-transformation ,dx ,dy)))

(defmacro with-scaling ((stream sx &optional (sy sx) origin) &body body)
  "Run BODY with STREAM's coordinates scaled by SX and SY."
  `(invoke-with-drawing-options
    ,stream
    (lambda () ,@body)
    :transformation (make-scaling-transformation ,sx ,sy ,origin)))

(defmacro with-local-coordinates ((stream &optional x y) &body body)
  "Run BODY in a coordinate system whose origin is at X and Y.
X and Y default to STREAM's cursor.  The cursor starts at the new
origin.  On the way out, the cursor is translated back into the
surrounding coordinates."
  (let ((stream-var (gensym "STREAM"))
        (x-var (gensym "X"))
        (y-var (gensym "Y")))
    `(let* ((,stream-var ,stream)
            (,x-var ,(if x x `(stream-cursor-x ,stream-var)))
            (,y-var ,(if y y `(stream-cursor-y ,stream-var))))
       (invoke-with-drawing-options
        ,stream-var
        (lambda ()
          (setf (stream-cursor-x ,stream-var) 0
                (stream-cursor-y ,stream-var) 0)
          (unwind-protect
               (progn ,@body)
            (incf (stream-cursor-x ,stream-var) ,x-var)
            (incf (stream-cursor-y ,stream-var) ,y-var)))
        :transformation (make-translation-transformation ,x-var ,y-var)))))

(defmacro with-rotation ((stream angle &optional origin) &body body)
  "Run BODY with STREAM's coordinates rotated by ANGLE radians."
  `(invoke-with-drawing-options
    ,stream
    (lambda () ,@body)
    :transformation (make-rotation-transformation ,angle ,origin)))

(defgeneric text-style-ascent (text-style medium)
  (:documentation "Return the ascent of TEXT-STYLE on MEDIUM.
The ascent is the distance from the baseline to the top of the text.")
  (:method (text-style (medium medium))
    (nth-value 1 (text-metrics text-style ""))))

(defgeneric text-style-descent (text-style medium)
  (:documentation "Return the descent of TEXT-STYLE on MEDIUM.
The descent is the distance from the baseline to the bottom of the text.")
  (:method (text-style (medium medium))
    (nth-value 2 (text-metrics text-style ""))))

(defgeneric text-style-height (text-style medium)
  (:documentation "Return the height of TEXT-STYLE on MEDIUM.
The height is the ascent plus the descent.")
  (:method (text-style (medium medium))
    (+ (text-style-ascent text-style medium)
       (text-style-descent text-style medium))))

(defgeneric text-style-width (text-style medium)
  (:documentation "Return the width of one character of TEXT-STYLE on MEDIUM.
The result is NIL when the characters do not share one width.")
  (:method (text-style (medium medium))
    (nth-value 0 (text-metrics text-style "M"))))

(defgeneric text-style-fixed-width-p (text-style medium)
  (:documentation "Return true when every character of TEXT-STYLE has the same width on MEDIUM.")
  (:method (text-style (medium medium))
    (and (text-style-width text-style medium) t)))

(defun text-size (stream object &key text-style (start 0) end)
  "Return the width, height, final x, final y, and baseline of OBJECT.
OBJECT is a string or a character.  START and END select a substring.
TEXT-STYLE defaults to STREAM's text style.  The width is the widest
line.  The height is one line for each line of text.  The final
position is where the cursor would be after drawing the text, and a
newline returns to the left margin.  The baseline is the ascent.  The
cursor does not move."
  (let* ((style (or text-style (stream-text-style stream)))
         (text (etypecase object
                 (character (string object))
                 (string (subseq object start (or end (length object))))))
         (ascent (if (mediump (stream-medium stream))
                     (text-style-ascent style (stream-medium stream))
                     (nth-value 1 (text-metrics style ""))))
         (line-height (text-line-height style))
         (x (stream-cursor-x stream))
         (y (stream-cursor-y stream))
         (widest 0)
         (line-width 0)
         (height 0))
    (flet ((end-line ()
             (setf widest (max widest line-width)
                   height (+ height line-height)
                   line-width 0
                   x (stream-left-margin stream)
                   y (+ y line-height))))
      (loop for character across text
            do (if (char= character #\Newline)
                   (end-line)
                   (let ((advance (nth-value 0
                                             (text-metrics style
                                                           (string character)))))
                     (incf line-width advance)
                     (incf x advance))))
      (unless (and (plusp (length text))
                   (char= (char text (1- (length text))) #\Newline))
        (setf widest (max widest line-width))
        (when (plusp (length text))
          (incf height line-height))))
    (values widest height x y ascent)))

(behavior 'with-local-coordinates
  (let ((stream (make-instance 'output-recording-stream)))
    (setf (stream-cursor-x stream) 3
          (stream-cursor-y stream) 4)
    (with-local-coordinates (stream)
      (should= 0 (stream-cursor-x stream))
      (should= 0 (stream-cursor-y stream))
      (multiple-value-bind (x y)
          (transform-position (stream-transformation stream) 1 2)
        (should= 4 x)
        (should= 6 y))
      (setf (stream-cursor-x stream) 5
            (stream-cursor-y stream) 1))
    (should= 8 (stream-cursor-x stream))
    (should= 5 (stream-cursor-y stream))
    (multiple-value-bind (x y)
        (transform-position (stream-transformation stream) 1 2)
      (should= 1 x)
      (should= 2 y))
    (with-local-coordinates (stream 0 0)
      (multiple-value-bind (x y)
          (transform-position (stream-transformation stream) 1 1)
        (should= 1 x)
        (should= 1 y)))
    (with-translation (stream 2 3)
      (with-local-coordinates (stream 4 5)
        (multiple-value-bind (x y)
            (transform-position (stream-transformation stream) 0 0)
          (should= 6 x)
          (should= 8 y))))))

(behavior 'text-size
  (let ((stream (make-instance 'output-recording-stream))
        (medium (make-instance 'basic-medium)))
    (multiple-value-bind (width height final-x final-y baseline)
        (text-size stream "Hi")
      (should= 72/5 width)
      (should= 12 height)
      (should= 72/5 final-x)
      (should= 0 final-y)
      (should= 48/5 baseline))
    (should= 0 (stream-cursor-x stream))
    (should= 0 (stream-cursor-y stream))
    (multiple-value-bind (width height final-x final-y baseline)
        (text-size stream "abcd" :start 1 :end 3)
      (should= 72/5 width)
      (should= 12 height)
      (should= 72/5 final-x)
      (should= 0 final-y)
      (should= 48/5 baseline))
    (should= 36/5 (nth-value 0 (text-size stream #\A)))
    (multiple-value-bind (width height final-x final-y baseline)
        (text-size stream "")
      (should= 0 width)
      (should= 0 height)
      (should= 0 final-x)
      (should= 0 final-y)
      (should= 48/5 baseline))
    (multiple-value-bind (width height final-x final-y baseline)
        (text-size stream #\Newline)
      (declare (ignore baseline))
      (should= 0 width)
      (should= 12 height)
      (should= 0 final-x)
      (should= 12 final-y))
    (multiple-value-bind (width height final-x final-y baseline)
        (text-size stream (format nil "A~%BB")
                   :text-style (make-text-style :fix :bold 10))
      (declare (ignore baseline))
      (should= 12 width)
      (should= 20 height)
      (should= 12 final-x)
      (should= 10 final-y))
    (setf (stream-cursor-x stream) 10
          (stream-cursor-y stream) 4)
    (setf (stream-left-margin stream) 2)
    (multiple-value-bind (width height final-x final-y baseline)
        (text-size stream (format nil "A~%B"))
      (declare (ignore height baseline))
      (should= 36/5 width)
      (should= (+ 2 36/5) final-x)
      (should= 16 final-y))
    (should= 10 (stream-cursor-x stream))
    (should= 4 (stream-cursor-y stream))
    (should= 96/5 (text-style-ascent (make-text-style :serif :roman :huge) medium))
    (should= 24/5 (text-style-descent (make-text-style :serif :roman :huge) medium))
    (should= 24 (text-style-height (make-text-style :serif :roman :huge) medium))
    (should= 72/5 (text-style-width (make-text-style :fix :roman :huge) medium))
    (should-be-true (text-style-fixed-width-p
                     (make-text-style :sans-serif :roman :normal) medium))
    (should= 12 (text-style-height nil medium))))

(behavior 'medium
  (let ((medium (make-instance 'basic-medium)))
    (should-be-true (mediump medium))
    (should-eq +black+ (medium-foreground medium))
    (should-eq +white+ (medium-background medium))
    (should-eq +foreground-ink+ (medium-ink medium))
    (should-eq :sans-serif
               (text-style-family (medium-merged-text-style medium)))))
