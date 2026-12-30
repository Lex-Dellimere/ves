;;;; Mistakes on the first and the last line of a module, and what the other files still answer.

(defpackage :header-tests
  (:use :cl :ves-base :ves-base/json :checks :text-places :workspace :told-modules))

(in-package :header-tests)

(defparameter *header* "module Tools::Sensor {")
(defparameter *last-line* (1- (count-lines *sensor-text*)))
(defparameter *open-text* (subseq *sensor-text* 0 (- (length *sensor-text*) 2))
  "The module without the brace that closes it.")

(defun break-sensor (&rest words)
  "The text of the sensor with words replaced, which all stand there once."
  (loop with text = *sensor-text*
        for (old new) on words by #'cddr
        do (setf text (replace-once text old new))
        finally (return text)))

(defun check-sensors (rows)
  "Each row has a title, a broken text of the sensor, the line of its message and places."
  (with-good-answers (told good)
    (check-each (lambda (row)
                  (destructuring-bind (title text line places) row
                    (declare (ignore title))
                    (check-broken told good
                                  `((,*sensor* . ,text))
                                  `((,*sensor* ,line))
                                  places)))
                rows)))

;;; The first line

(defun check-headers (headers)
  (check-sensors (loop for header in headers
                       collect (list header (break-sensor *header* header) 0 *every-place*))))

(defun test-misspelt-first-line-of-a-module ()
  (check-headers '("mdule Tools::Sensor {" "module Tools:Sensor {" "module {" "module"
                   "Tools::Sensor {" "module Tools::Sensor" "module Tools::Sensor xx {")))

(defun test-signs-beside-the-first-line-of-a-module ()
  (check-headers '("module Tools::Sensor { {" "module Tools::Sensor { xx"
                   "module Tools::Sensor { \"" "module Tools::Sensor { ("
                   "} module Tools::Sensor {" "\"\"\" module Tools::Sensor {")))

(defun test-wrong-name-of-a-module ()
  (check-headers '("module Tools::Sens {" "module Sensor {" "module Tools::Second {")))

;;; The last line

(defun test-signs-behind-the-last-brace ()
  (check-sensors (loop for closing in '("} xx" "} \"" "} (" "} }" "} {")
                       collect (list closing
                                     (format nil "~A~A~%" *open-text* closing)
                                     *last-line*
                                     *every-place*))))

(defun test-lines-behind-the-last-brace ()
  (check-sensors
   (loop for (behind down) in `((,(format nil "}~%") 1)
                                (,(format nil "xx~%") 1)
                                (,(format nil "more(x: u16) = u16 {~%    x +~%}~%") 2))
         collect (list behind
                       (join-texts (list *sensor-text* behind))
                       (+ *last-line* down)
                       *every-place*))))

(defun list-inner-rows (indent)
  "The lines inside the module, with the first items at this column."
  (loop for row in (butlast (rest (split-rows *sensor-text*)) 2)
        collect (subseq row (min (length row) (- 4 indent)))))

(defun write-with-indent (indent &rest last-rows)
  (join-rows (append (list *header*) (list-inner-rows indent) last-rows '(""))))

(defun test-braces-that-do-not-pair ()
  (check-sensors `(("no closing brace" ,*open-text* 0 ,*every-place*)
                   ("items at column 0 and a brace" ,(write-with-indent 0 "}" "}")
                    ,(1+ *last-line*) ,*all-places*))))

(defun test-brace-before-the-first-item ()
  (check-sensors
   `(("} before the first item" ,(break-sensor "    type Sort" "    } type Sort") 1 ,*name-places*)
     ("} above the first item"
      ,(break-sensor "    type Sort" (format nil "}~%    type Sort"))
      1
      ,*all-places*)
     ("} above another item"
      ,(break-sensor "    sort(" (format nil "}~%~%    sort("))
      10
      ,*all-places*))))

;;; Files with nearly nothing in them

(defun test-module-of-one-line ()
  (check-sensors (loop for text in `("module Tools::Sensor {" "module Tools::Sensor" "mod"
                                     "module Tools::Sensor { }"
                                     ,(format nil "module Tools::Sensor {~%") "}")
                       collect (list text text 0 *second-places*))))

(defun test-empty-module ()
  (check-sensors `(("an empty file" "" 0 ,*second-places*))))

(defun test-note-in-place-of-a-module ()
  (check-sensors
   `(("a note"
      ,(join-rows '("This is a note." "It has { some } marks;" "    and ( more" "}" "} }" "\"\"\""
                    ""))
      0
      ,*second-places*))))

(defun test-text-above-a-module ()
  (let ((note (join-rows '("@module \"\"\"" "Reads module { of a sensor." "\"\"\"" ""))))
    (check-sensors
     `(("a word" ,(format nil "xx~%~A" *sensor-text*) 0 ,*all-places*)
       ("three quotes" ,(format nil "\"\"\"~%~A" *sensor-text*) 0 ,*all-places*)
       ("a broken tag"
        ,(join-texts (list (replace-once note "@module" "@modul") *sensor-text*))
        0
        ,*all-places*)
       ("a note and a broken line"
        ,(join-texts (list note (break-sensor "module" "mdule")))
        3
        ,*all-places*)))))

;;; Several mistakes

(defun test-two-broken-modules ()
  (with-good-answers (told good)
    (let ((sensor (break-sensor "module" "mdule"))
          (second (replace-once *second-text* "module" "modul"))
          (closed (format nil "~A} xx~%" (subseq *second-text* 0 (- (length *second-text*) 2)))))
      (check-broken told good
                    `((,*sensor* . ,sensor) (,*second* . ,second))
                    `((,*sensor* 0) (,*second* 0))
                    *every-place*)
      (check-broken told good
                    `((,*sensor* . ,sensor) (,*second* . ,closed))
                    `((,*sensor* 0) (,*second* ,(1- (count-lines *second-text*))))
                    *every-place*)
      (check-broken told good
                    `((,*sensor* . "") (,*second* . ,second))
                    `((,*sensor* 0) (,*second* 0))
                    *own-places*))))

(defparameter *limit* "limit: u16 = 100")
(defparameter *wrong-limit* "limit: u16 = = 100")

(defun test-broken-first-line-and-item ()
  "The second mistake in the file is named as well."
  (with-good-answers (told good)
    (check-broken told good
                  `((,*sensor* . ,(break-sensor "module" "mdule" *limit* *wrong-limit*)))
                  `((,*sensor* 0) (,*sensor* 8))
                  *all-places*)))

(defun test-item-with-a-missing-brace ()
  "Its words are mended away, and still no other file gets a message."
  (check-sensors
   `(("in a function"
      ,(break-sensor "when reading > limit {" "when reading > limit")
      20
      ,*second-places*)
     ("at a function"
      ,(break-sensor "capped(reading: u16) = u16 {" "capped(reading: u16) = u16")
      19
      ,*second-places*))))

(defun test-sixty-broken-items ()
  (let ((items (loop for number below 60
                     collect (format nil "    item_~D(x: u16) = u16 {~%        x x~%    }~%~%"
                                     number))))
    (check-sensors `(("sixty broken items"
                      ,(break-sensor "    type Sort" (join-texts (append items '("    type Sort"))))
                      2
                      ,*all-places*)))))

;;; Other layouts

(defun test-tabs-in-a-broken-module ()
  (check-sensors `(("tabs"
                    ,(replace-text (break-sensor *limit* *wrong-limit*)
                                   "    "
                                   (string #\Tab))
                    8
                    ,*name-places*))))

(defun test-byte-order-mark-before-a-module ()
  "The mark hides no first line, and there is one message alone."
  (with-good-answers (told good)
    (check-same "the count of messages"
                (length (check-broken told good
                                      `((,*sensor* . ,(format nil "~C~A} xx~%"
                                                              (code-char #xFEFF) *open-text*)))
                                      `((,*sensor* ,*last-line*))
                                      *all-places*))
                1)))

(defun test-items-at-other-columns ()
  (check-sensors
   (loop for indent in '(0 2)
         for wrong = (replace-once (write-with-indent indent "}") *limit* *wrong-limit*)
         append `((,(format nil "items at column ~D" indent) ,wrong 8 ,*all-places*)
                  (,(format nil "items at column ~D and a first line" indent)
                   ,(replace-once wrong "module" "mdule")
                   0
                   ,*all-places*)))))
