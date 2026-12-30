;;;; What an instruction has to stand beside, and what is wrong where it does not.

(in-package :riscv-order)

(defconstant fence-before #x0FF0000F)
(defconstant fence-after-read #x08F0000F)
(defconstant device-page #x10001)
(defconstant reach 60)

(defun name-access (word base)
  "read or write if the word loads or stores through the register base, else NIL."
  (if (= (logand word 3) 3)
      (and (= (ldb (byte 5 15) word) base)
           (case (logand word #x7F)
             (#x03 "read")
             (#x23 "write")))
      (and (= (+ 8 (ldb (byte 3 7) word)) base)
           (case (logand word #xE003)
             (#x4000 "read")
             (#xC000 "write")))))

(defun is-fenced-before (words place)
  (loop for before from (max (- place 2) 0) below place
        thereis (= (aref words before) fence-before)))

(defun is-fenced-after (words place)
  (and (< (1+ place) (length words))
       (= (aref words (1+ place)) fence-after-read)))

(defun list-access-faults (words place kind)
  (append
   (unless (is-fenced-before words place)
     (list (format nil "no fence in front of the ~A at instruction ~D" kind place)))
   (when (and (string= kind "read") (not (is-fenced-after words place)))
     (list (format nil "no fence behind the read at instruction ~D" place)))))

(defun loads-device-page (word)
  (and (= (logand word #x7F) #x37)
       (= (ash word -12) device-page)))

(defun find-device-faults (words)
  "Follows the register that takes the page of the device over the next instructions."
  (let ((faults nil)
        (kinds nil))
    (loop for start below (length words)
          when (loads-device-page (aref words start))
            do (loop with base = (ldb (byte 5 7) (aref words start))
                     for place from (1+ start) below (min (+ start reach) (length words))
                     for kind = (name-access (aref words place) base)
                     when kind
                       do (pushnew kind kinds :test #'string=)
                          (setf faults (append faults (list-access-faults words place kind)))))

    (if (= (length kinds) 2)
        faults
        (append faults
                (list (format nil "the accesses to the device are not found, only [~{~A~^, ~}]"
                              (sort (copy-list kinds) #'string<)))))))

(defun find-atomic-faults (words)
  (let ((changes (remove-if-not (lambda (word) (= (logand word #x7F) #x2F))
                                (coerce words 'list))))
    (if (< (length changes) 2)
        (list "the atomic changes are not found")
        (loop for word in changes
              unless (= (ldb (byte 2 25) word) 3)
                collect (format nil "0x~(~8,'0X~) has no order" word)))))

(defun count-fences (words)
  (count-if (lambda (word) (or (= word fence-before) (= word fence-after-read)))
            words))
