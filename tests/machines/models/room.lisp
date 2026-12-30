;;;; A room of 4 by 3 metres, a cart with two wheels in it, and the LD19 that the cart carries. An
;;;; angle of 0 points along x, and angles grow clockwise as seen from above, as those of the
;;;; sensor.

(defpackage :machine-room
  (:use :cl :machine-vectors :machine-octets)
  (:export #:hall #:make-hall #:cart #:make-cart #:cart-angle #:move-cart #:find-nearest
           #:lidar #:start-lidar #:turn-lidar))

(in-package :machine-room)

(defconstant +full-speed+ 0.5d0 "In metres a second.")
(defconstant +wheel-distance+ 0.15d0)
(defconstant +wheel-lag+ 0.08d0)
(defconstant +least-power+ 0.25d0 "A motor with less hums and stands still.")

(defconstant +points-in-packet+ 12)
(defconstant +points-in-second+ 4500)
(defconstant +turns-in-second+ 10)
(defconstant +step+ 4/5 "Degrees from one point to the next.")
(defconstant +noise+ 8 "In millimetres.")

(defstruct hall
  "The wall in front, at the far end of x, may be black and give no light back."
  (length 4d0)
  (width 3d0)
  (has-black-wall nil))

(defstruct cart
  (x 0d0)
  (y 0d0)
  (angle 0d0)
  (left 0d0)
  (right 0d0))

;;; The cart

(defun find-wheel-speed (power)
  (if (< (abs power) +least-power+) 0d0 (* power +full-speed+)))

(defun follow-power (speed power seconds)
  (+ speed (/ (* (- (find-wheel-speed power) speed) seconds) +wheel-lag+)))

(defun move-cart (cart left right seconds)
  "left and right are parts of the full power, from -1 to 1."
  (setf (cart-left cart) (follow-power (cart-left cart) left seconds)
        (cart-right cart) (follow-power (cart-right cart) right seconds))
  (incf (cart-angle cart)
        (* (/ (- (cart-left cart) (cart-right cart)) +wheel-distance+) seconds))

  (let ((way (* (/ (+ (cart-left cart) (cart-right cart)) 2) seconds)))
    (incf (cart-x cart) (* way (cos (cart-angle cart))))
    (incf (cart-y cart) (* way (sin (cart-angle cart))))))

(defun find-nearest (hall cart)
  "Metres from the lidar to the nearest wall."
  (min (cart-x cart)
       (cart-y cart)
       (- (hall-length hall) (cart-x cart))
       (- (hall-width hall) (cart-y cart))))

;;; What the lidar measures

(defun find-way (place end direction)
  "How far it is along one axis to the wall that lies in this direction, or nil."
  (cond
    ((> direction 1d-9) (/ (- end place) direction))
    ((< direction -1d-9) (/ (- place) direction))))

(defun measure (hall cart angle)
  "Metres to the wall in this direction, or nil when no light comes back."
  (let ((ahead (find-way (cart-x cart) (hall-length hall) (cos angle)))
        (aside (find-way (cart-y cart) (hall-width hall) (sin angle))))
    (cond
      ((and ahead (or (null aside) (<= ahead aside)))
       (unless (and (hall-has-black-wall hall) (plusp (cos angle)))
         ahead))
      (t aside))))

(defstruct lidar
  "due counts the points that the time has brought, and points are those of the next packet, the
last one first, each with its degrees and millimetres."
  hall
  cart
  noise
  (degrees 0)
  (due 0)
  (points '()))

(defun start-lidar (hall cart)
  (make-lidar :hall hall :cart cart :noise (start-noise 7)))

(defun measure-point (lidar)
  "Millimetres, or 0 when no light comes back."
  (let* ((cart (lidar-cart lidar))
         (angle (+ (cart-angle cart) (to-radians (lidar-degrees lidar))))
         (distance (measure (lidar-hall lidar) cart angle)))
    (if distance
        (max 1 (round (+ (* distance 1000) (draw-noise (lidar-noise lidar) +noise+))))
        0)))

(defun find-hundredths (point)
  (round (* (first point) 100)))

(defun make-packet (points)
  "points stand in the order in which they were measured."
  (let ((octets (coerce
                 (append (list #x54 #x2C)
                         (split-word (* 360 +turns-in-second+) 2)
                         (split-word (find-hundredths (first points)) 2)
                         (loop for (nil distance) in points
                               append (split-word distance 2)
                               collect (if (zerop distance) 0 200))
                         (split-word (find-hundredths (first (last points))) 2)
                         (list 0 0))
                 'vector)))
    (concatenate 'vector octets (list (find-check octets #x4D)))))

(defun take-point (lidar)
  "Gives a packet with every twelfth point."
  (push (list (lidar-degrees lidar) (measure-point lidar)) (lidar-points lidar))
  (setf (lidar-degrees lidar) (mod (+ (lidar-degrees lidar) +step+) 360))

  (when (= (length (lidar-points lidar)) +points-in-packet+)
    (let ((points (reverse (lidar-points lidar))))
      (setf (lidar-points lidar) '())
      (make-packet points))))

(defun turn-lidar (lidar seconds)
  "seconds is a ratio. Gives the packets that are ready."
  (incf (lidar-due lidar) (* seconds +points-in-second+))

  (loop while (>= (lidar-due lidar) 1)
        do (decf (lidar-due lidar))
        when (take-point lidar)
          collect it))
