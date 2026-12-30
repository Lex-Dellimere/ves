;;;; Changes to the tokens that keep their meaning: brackets, braces and commas.

(in-package :run-format)

(defparameter *keywords*
  (split-words
   "type choice record layout journal states reactor interrupt connect module use extern
    reserve check var ghost owns input output on every when wait for in collect ret none
    never true false and or not as if change take copy ref untrusted secret atomic dma asm
    quote of per within reduce"))

(defun is-small-name (text)
  (and (find (char text 0) "abcdefghijklmnopqrstuvwxyz_")
       (not (member text *keywords* :test #'string=))))

(defun read-text-at (found number)
  "The text of a token. A number before the first counts from the end."
  (token-text (aref found (if (minusp number) (+ number (length found)) number))))

(defun is-record (found number)
  "Whether the brace at this number holds a record and no body."
  (if (string/= (read-text-at found (1+ number)) (string #\Newline))
      t
      (let ((place (1+ number)))
        (loop while (< place (token-partner (aref found number)))
              do (cond ((is-among (read-text-at found place) "(" "[" "{")
                        (setf place (token-partner (aref found place))))
                       ((and (string= (read-text-at found place) ",")
                             (is-among (read-text-at found (1+ place)) (string #\Newline) "}"))
                        (return-from is-record t)))
                 (incf place))

        nil)))

(defun find-raw-end (found number)
  (let ((place number))
    (loop while (string/= (read-text-at found place) "{")
          do (incf place))

    (token-partner (aref found place))))

(defun find-raw-places (found)
  "The numbers of the tokens of each quote and asm block."
  (let ((places (make-hash-table)))
    (loop for token across found
          for number from 0
          when (and (is-among (token-text token) "quote" "asm") (not (gethash number places)))
            do (loop for place from number to (find-raw-end found number)
                     do (setf (gethash place places) t)))

    places))

(defun find-line-end (found number)
  "The end of the line that starts here, or NIL when a block opens on it."
  (let ((place number))
    (loop while (and (< place (length found))
                     (string/= (read-text-at found place) (string #\Newline)))
          do (cond ((is-among (read-text-at found place) "(" "[")
                    (setf place (token-partner (aref found place))))
                   ((string= (read-text-at found place) "{")
                    (when (or (not (is-record found place))
                              (is-among (read-text-at found (1- place)) "quote" "every"))
                      (return-from find-line-end nil))
                    (setf place (token-partner (aref found place))))
                   ((is-among (read-text-at found place) "quote" "asm" "$" "when" "}" "check")
                    (return-from find-line-end nil)))
             (incf place))

    place))

(defun has-quote (found first-number last-number)
  (loop for place from first-number below last-number
          thereis (is-among (read-text-at found place) "quote" "when" "for")))

(defun is-module-brace (found brace)
  (let ((place brace))
    (loop while (and (> place 0) (string/= (read-text-at found (1- place)) (string #\Newline)))
          do (decf place))

    (string= (read-text-at found place) "module")))

(defun find-assignment (found number end)
  "The places of the first = of the line and of the last -> behind it."
  (let ((place number)
        (assign nil)
        (arrow nil))
    (loop while (< place end)
          do (cond ((is-among (read-text-at found place) "(" "[" "{")
                    (setf place (token-partner (aref found place))))
                   ((and (string= (read-text-at found place) "=") (not assign))
                    (setf assign place))
                   ((and (string= (read-text-at found place) "->") assign)
                    (setf arrow place)))
             (incf place))

    (values assign arrow)))

(defun choose-change (found number inside chance)
  "NIL, or the form that the line starting here gets, with its first place and its end."
  (let ((end (find-line-end found number)))
    (when (and end
               (string/= (read-text-at found (1- end)) ",")
               (not (has-quote found number end)))
      (multiple-value-bind (assign arrow) (find-assignment found number end)
        (cond ((and arrow
                    (or (null inside)
                        (and (null (rest inside)) (is-module-brace found (first inside))))
                    (is-small-name (read-text-at found number))
                    (string= (read-text-at found (1+ number)) "("))
               (list :braces arrow end))
              ((and assign
                    (not arrow)
                    (< (draw-fraction chance) 0.5d0)
                    (notany (lambda (brace) (string= (read-text-at found (1- brace)) "states"))
                            inside)
                    (string/= (read-text-at found (1- assign)) ")"))
               (list :brackets assign end)))))))

(defun starts-line (found number)
  (or (zerop number)
      (string= (read-text-at found (1- number)) (string #\Newline))))

(defun list-changes (found chance)
  "The changes to lines, the last first."
  (let ((changes nil)
        (braces nil)
        (raw (find-raw-places found)))
    (loop for token across found
          for number from 0
          do (when (and (string= (token-text token) "{") (not (is-record found number)))
               (push number braces))

             (when (and (string= (token-text token) "}")
                        braces
                        (eql (token-partner token) (first braces)))
               (pop braces))

             (unless (or (gethash number raw)
                         (not (starts-line found number))
                         (and (member (token-text token) *keywords* :test #'string=)
                              (string/= (token-text token) "var")))
               (let* ((inside (remove-if-not (lambda (brace)
                                               (> (token-partner (aref found brace)) number))
                                             braces))
                      (change (choose-change found number inside chance)))
                 (when change
                   (push change changes)))))

    changes))

(defun splice-tokens (found start end tokens)
  "The vector with the tokens in place of those from start up to end, changed where it stands."
  (let* ((old-size (length found))
         (size (+ old-size (length tokens) (- start end))))
    (when (> size (array-total-size found))
      (setf found (adjust-array found (* 2 size))))

    (setf (fill-pointer found) (max size old-size))
    (replace found found :start1 (+ start (length tokens)) :start2 end :end2 old-size)
    (replace found tokens :start1 start)
    (setf (fill-pointer found) size)

    found))

(defun put-braces (found arrow end chance)
  "Writes a body that stands behind an arrow in braces."
  (let* ((body (coerce (subseq found (1+ arrow) end) 'list))
         (opening (list (make-token :text "{" :spaced t)
                        (make-token :text (string #\Newline))))
         (closing (list (make-token :text (string #\Newline))
                        (make-token :text "}"))))
    (when (< (draw-fraction chance) 0.5d0)
      (setf opening (append opening (list (make-token :text "ret"))))
      (setf (token-spaced (first body)) t))

    (splice-tokens found arrow end (append opening body closing))))

(defun change-lines (found chance)
  "Puts brackets round values and braces round the bodies after an arrow."
  (loop for (form first-place end) in (list-changes found chance)
        do (cond ((eq form :brackets)
                  (setf found (splice-tokens found end end (list (make-token :text ")"))))
                  (setf found (splice-tokens found
                                             (1+ first-place)
                                             (1+ first-place)
                                             (list (make-token :text "(" :spaced t)))))
                 ((< (draw-fraction chance) 0.7d0)
                  (setf found (put-braces found first-place end chance)))))

  found)

(defun add-commas (found chance)
  "Puts a comma before the end of some calls."
  (let ((places nil)
        (raw (find-raw-places found))
        (line-start ""))
    (loop for token across found
          for number from 0
          do (when (starts-line found number)
               (setf line-start (token-text token)))

             (when (and (string= (token-text token) "(")
                        (plusp number)
                        (is-small-name (read-text-at found (1- number)))
                        (not (gethash number raw))
                        (string/= line-start "on")
                        (string/= (read-text-at found (1+ number)) ")")
                        (not (is-among (read-text-at found (1- (token-partner token)))
                                       "," (string #\Newline)))
                        (< (draw-fraction chance) 0.3d0))
               (push (token-partner token) places)))

    (dolist (place (sort places #'>))
      (setf found (splice-tokens found place place (list (make-token :text ",")))))

    found))
