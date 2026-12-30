;;;; Throws away the layout of a Ves file and gives it another legal one.

(in-package :run-format)

(defstruct walk
  "Where the writing of a file stands: what it writes to, and the blocks and headers open."
  out
  chance
  (blocks nil)
  (headers (list nil)))

(defun write-spaces (walk least)
  (let ((count (choose (walk-chance walk) (list least least 1 2 5))))
    (loop repeat count
          do (write-char #\Space (walk-out walk)))))

(defun write-line-end (walk blanks)
  (let ((out (walk-out walk))
        (chance (walk-chance walk)))
    (write-string (make-string (choose chance '(0 0 3)) :initial-element #\Space) out)
    (terpri out)

    (loop repeat blanks
          do (write-string (choose chance (list "" "  ")) out)
             (terpri out))

    (write-string (make-string (choose chance '(0 1 4 7 12)) :initial-element #\Space) out)))

(defun move-doc (text chance)
  (let* ((lines (split-text (subseq text 3 (- (length text) 3)) (string #\Newline)))
         (shift (make-string (choose chance '(0 2 9)) :initial-element #\Space))
         (inner (loop for line in (butlast (rest lines))
                      collect (if (string= "" (string-trim '(#\Space #\Tab #\Return) line))
                                  ""
                                  (concatenate 'string
                                               shift
                                               line
                                               (choose chance (list "" "  ")))))))
    (format nil "\"\"\"~{~A~^~%~}\"\"\"" (append (list (first lines)) inner (list shift)))))

(defun choose-block-kind (found number headers)
  (cond ((and (plusp number) (string= (read-text-at found (1- number)) "$")) :claims)
        ((equal (first headers) "when") :rows)
        (t :lines)))

(defun write-raw (walk found number)
  "Copies a quote or asm block with its lines, and gives the number behind it."
  (let ((end (find-raw-end found number)))
    (loop for place from number to end
          for token = (aref found place)
          do (cond ((string= (token-text token) (string #\Newline))
                    (write-line-end walk (if (token-blank token) 1 0)))
                   (t
                    (when (and (> place number) (token-spaced token))
                      (write-spaces walk 1))
                    (write-string (token-text token) (walk-out walk)))))

    (1+ end)))

(defun write-own-line-end (walk found number)
  "What stands for a line end of the source."
  (let* ((token (aref found number))
         (chance (walk-chance walk))
         (before (read-text-at found (1- number))))
    (cond ((not (eq (first (walk-blocks walk)) :free))
           (let ((blanks (if (token-blank token) (draw-inclusive chance 1 3) 0))
                 (after (if (< (1+ number) (length found))
                            (read-text-at found (1+ number))
                            "")))
             (when (or (string= before "{")
                       (string= after "}")
                       (member (first (walk-blocks walk)) '(:rows :claims)))
               (setf blanks (choose chance '(0 0 1 2))))
             (write-line-end walk blanks)))
          ((and (< (draw-fraction chance) 0.5d0)
                (string/= (read-text-at found (1+ number)) "->"))
           (write-line-end walk (choose chance '(0 0 1))))
          (t
           (write-char #\Space (walk-out walk))))))

(defun write-gap (walk found number)
  "What stands between two tokens of a line."
  (let* ((token (aref found number))
         (before (read-text-at found (1- number)))
         (loose '("(" ")" "," "[" "]" "{" "}"))
         (may-join (or (member before loose :test #'string=)
                       (member (token-text token) loose :test #'string=)
                       (not (token-spaced token))))
         (stays (or (string= before "::")
                    (is-among (token-text token) "::" "->"))))
    (if (and (eq (first (walk-blocks walk)) :free)
             (not stays)
             (< (draw-fraction (walk-chance walk)) 0.15d0))
        (write-line-end walk 0)
        (write-spaces walk (if may-join 0 1)))))

(defun follow-blocks (walk found number)
  "Notes the block or header that the token at this number opens or closes."
  (let ((text (token-text (aref found number))))
    (cond ((is-among text "(" "[")
           (push :free (walk-blocks walk))
           (push nil (walk-headers walk)))
          ((string= text "{")
           (cond ((is-record found number)
                  (push :free (walk-blocks walk)))
                 (t
                  (push (choose-block-kind found number (first (walk-headers walk)))
                        (walk-blocks walk))
                  (pop (first (walk-headers walk)))))
           (push nil (walk-headers walk)))
          ((and (is-among text ")" "]" "}") (walk-blocks walk))
           (pop (walk-blocks walk))
           (pop (walk-headers walk)))
          ((is-among text "when" "for")
           (push text (first (walk-headers walk)))))))

(defun write-token (walk found number)
  "Writes what stands at this number and gives the next number to write."
  (let ((text (token-text (aref found number))))
    (cond ((string= text (string #\Newline))
           (write-own-line-end walk found number)
           (1+ number))
          (t
           (when (and (plusp number)
                      (string/= (read-text-at found (1- number)) (string #\Newline)))
             (write-gap walk found number))

           (cond ((is-among text "quote" "asm")
                  (write-raw walk found number))
                 (t
                  (write-string (if (starts-with "\"\"\"" text)
                                    (move-doc text (walk-chance walk))
                                    text)
                                (walk-out walk))
                  (follow-blocks walk found number)
                  (1+ number)))))))

(defun prepare-tokens (text chance)
  (let ((found (read-tokens text)))
    (pair-brackets found)
    (setf found (change-lines found chance))
    (pair-brackets found)
    (setf found (add-commas found chance))
    (pair-brackets found)

    found))

(defun scramble-text (text seed)
  (let* ((chance (make-chance (+ (* seed 1000003) (length text))))
         (found (prepare-tokens text chance))
         (written (with-output-to-string (out)
                    (let ((walk (make-walk :out out :chance chance))
                          (number 0))
                      (loop while (< number (length found))
                            do (setf number (write-token walk found number)))))))
    (string-right-trim " " written)))
