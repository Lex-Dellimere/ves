;;;; Loops that gather a word from the items of a list, with the first item high or low.

(defpackage :gathered-bytes-gathering
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :gathered-bytes-items)
  (:export #:gathering #:gathering-type #:draw-gathering #:print-gathering #:run-gathering
           #:draw-word-type))

(in-package :gathered-bytes-gathering)

(defstruct gathering
  "A loop over so many items. The step is what the word or the item moves by in each round. The
range is :counted from 0, :walked from the base to a known distance, or :open, where the caller
gives the distance."
  type
  range
  base
  count
  step
  is-first-high
  sign
  start
  form
  item
  counter)

(defun draw-word-type (source)
  (choose-one-of source "u32" "u32" "u32" "u64" "u64" "u16"))

(defun draw-step (source list type)
  "The build refuses a shift that moves every bit out."
  (min (if (= (source-list-width list) 16)
           (choose-one-of source 16 16 8 12)
           (choose-one-of source 8 8 8 8 7 4 1))
       (1- (find-width type))))

(defun draw-count (source type step is-first-high)
  "An item that moves by itself may not move by the width of the word."
  (let ((most (if is-first-high
                  9
                  (min 9 (ceiling (find-width type) step)))))
    (draw-inclusive source 1 most)))

(defun make-walking-place (counter base form count)
  "Forward, backward or over every second item, from a base that the state may hold."
  (let ((base-text (place-text base))
        (last-place (1- count)))
    (flet ((find-place (state distance)
             (+ (funcall (place-work base) state) distance)))
      (ecase form
        (:forward (make-place :text (format nil "~a + ~a" base-text counter)
                              :work (lambda (state)
                                      (find-place state (read-name state counter)))))
        (:backward (make-place :text (format nil "~a + (~d - ~a)" base-text last-place counter)
                               :work (lambda (state)
                                       (find-place state
                                                   (- last-place (read-name state counter))))))
        (:second (make-place :text (format nil "~a + ~a * 2" base-text counter)
                             :work (lambda (state)
                                     (find-place state (* 2 (read-name state counter))))))))))

(defun make-direct-place (counter base)
  "The counter itself is the index. In the state it counts from 0."
  (make-place :text counter
              :work (lambda (state)
                      (+ (funcall (place-work base) state) (read-name state counter)))))

(defun draw-range-of-loop (source is-first-high)
  "An item that moves by itself needs a counter that begins at 0."
  (if is-first-high
      (choose-one-of source :counted :counted :walked :open)
      :counted))

(defun draw-start (source type)
  "0, or bits that a gathering with its first item high pushes up and out."
  (choose-one-of source
                 (make-expression :text "0" :work (constantly 0))
                 (make-expression :text "0" :work (constantly 0))
                 (make-expression :text (format nil "wrap(seed, ~a)" type)
                                  :work (lambda (state)
                                          (cut-number (read-name state "seed") type)))))

(defun draw-gathering (source counter base)
  "The base is a place that leaves room for 18 items behind it."
  (let* ((type (draw-word-type source))
         (list (draw-source-list source))
         (step (draw-step source list type))
         (is-first-high (is-chosen source 0.5d0))
         (count (draw-count source type step is-first-high))
         (range (draw-range-of-loop source is-first-high))
         (form (choose-one-of source :forward :forward :backward :second))
         (place (if (eq range :counted)
                    (make-walking-place counter base form count)
                    (make-direct-place counter base))))
    (make-gathering :type type
                    :range range
                    :base base
                    :count count
                    :step step
                    :is-first-high is-first-high
                    :sign (choose-one-of source "|" "|" "|" "^" "+%")
                    :start (draw-start source type)
                    :form (choose-one-of source :reduce :reduce :var)
                    :item (draw-item source list place type)
                    :counter counter)))

(defun print-next-word (gathering word)
  (let ((item (expression-text (gathering-item gathering)))
        (step (gathering-step gathering)))
    (if (gathering-is-first-high gathering)
        (format nil "(~a << ~d) ~a ~a" word step (gathering-sign gathering) item)
        (format nil "~a ~a (~a << (~a * ~d))"
                word (gathering-sign gathering) item (gathering-counter gathering) step))))

(defun print-range (gathering)
  (let ((counter (gathering-counter gathering))
        (base (place-text (gathering-base gathering)))
        (last-round (1- (gathering-count gathering))))
    (ecase (gathering-range gathering)
      (:counted (format nil "~a in 0..~d" counter last-round))
      (:walked (format nil "~a in (~a)..(~a + ~d)" counter base base last-round))
      (:open (format nil "~a in (~a)..(~a + extra)" counter base base)))))

(defun print-gathering (gathering name)
  "The lines that give the name its word. An @ stands before a type that may be secret."
  (let ((type (gathering-type gathering))
        (start (expression-text (gathering-start gathering)))
        (range (print-range gathering)))
    (ecase (gathering-form gathering)
      (:reduce
       (list (format nil "~a = for ~a, reduce word: @~a = ~a {" name range type start)
             (format nil "    ~a" (print-next-word gathering "word"))
             "}"))
      (:var
       (list (format nil "var ~a: @~a = ~a" name type start)
             (format nil "for ~a {" range)
             (format nil "    ~a = ~a" name (print-next-word gathering name))
             "}")))))

(defun find-next-word (gathering word place item)
  (let* ((type (gathering-type gathering))
         (step (gathering-step gathering))
         (sign (gathering-sign gathering))
         (moved-word (cut-number (ash word step) type))
         (moved-item (cut-number (ash item (* place step)) type)))
    (cut-number (if (gathering-is-first-high gathering)
                    (apply-operator sign moved-word item)
                    (apply-operator sign word moved-item))
                type)))

(defun count-rounds (gathering state)
  (if (eq (gathering-range gathering) :open)
      (1+ (read-name state "extra"))
      (gathering-count gathering)))

(defun run-gathering (gathering state)
  "The word that the loop gives."
  (let ((word (work-out (gathering-start gathering) state)))
    (dotimes (place (count-rounds gathering state) word)
      (setf (gethash (gathering-counter gathering) state) place)
      (setf word (find-next-word gathering word place
                                 (work-out (gathering-item gathering) state))))))
