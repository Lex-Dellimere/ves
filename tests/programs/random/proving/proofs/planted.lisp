;;;; Wrong claims planted on purpose: values outside every function that hand a rule to a chain.

(in-package :proofs-claims)

(defparameter *chain-ways* '("index" "static" "divide" "gap" "below" "near" "minus"))

(defun print-chain-body (way by)
  (let ((minus (if (zerop by) "" (format nil " - ~d" by))))
    (cond
      ((string= way "index") (format nil "items[one~a]" minus))
      ((string= way "static") (format nil "table_of_four[one~a]" minus))
      ((string= way "divide") "1000 / one")
      ((string= way "gap") "gap(one, two)")
      ((string= way "below") "below(one, two)")
      ((string= way "near") "at_near(table_of_four, one)")
      (t "one - two"))))

(defun write-chain-base (hunt)
  "The function that needs something: its name, its count of numbers and what it does."
  (let* ((writer (hunt-writer hunt))
         (name (new-name writer "chain_"))
         (way (pick writer *chain-ways*))
         (by (if (member way '("index" "static") :test #'string=)
                 (draw-from writer 0 3)
                 0))
         (count (if (member way '("gap" "below" "minus") :test #'string=) 2 1))
         (given (if (= count 2) "one: u32, two: u32" "one: u32"))
         (lines (when (string= way "index")
                  (list (format nil "    items: [u8; 3] = [7, 8, 9]~%")))))
    (add-declaration writer
                     (append (list (format nil "~a(~a) = u64 {~%" name given))
                             lines
                             (list (format nil "    ~a~%}~%~%" (print-chain-body way by)))))

    (values name count (make-base-step :name name :way way :by by :count count))))

(defun print-chain-argument (name more)
  (cond
    ((> more 0) (format nil "~a + ~d" name more))
    ((< more 0) (format nil "~a -| ~d" name (- more)))
    (t name)))

(defun print-chain-call (inner arguments limit)
  "The call of the function before, which some chains make only below a limit."
  (let ((call (format nil "~a(~{~a~^, ~})" inner arguments)))
    (if (zerop limit)
        (format nil "    ~a~%" call)
        (format nil "    when one < ~d {~%        true -> ~a~%        false -> 5~%    }~%"
                limit call))))

(defun write-chain-link (hunt inner count chain kind)
  "A function that calls the one before it with what it got, or a little more or less."
  (let* ((writer (hunt-writer hunt))
         (name (new-name writer "chain_"))
         (names (subseq '("one" "two") 0 count))
         (order (loop for place below count
                      collect place)))
    (when (and (= count 2) (is-likely writer 0.2d0))
      (setf order (reverse order)))

    (let* ((by (loop repeat count
                     collect (pick writer '(0 0 0 1 2 -1 -2))))
           (arguments (loop for place in order
                            for more in by
                            collect (print-chain-argument (nth place names) more)))
           (limit (pick writer '(0 0 3 5 8))))
      (add-declaration writer
                       (list (format nil "~a(~{~a~^, ~}) = u64 {~%~a}~%~%"
                                     name
                                     (loop for one in names
                                           collect (format nil "~a: ~a" one kind))
                                     (print-chain-call inner arguments limit))))

      (values name (make-link :inner chain :limit limit :order order :by by)))))

(defun write-chain (hunt)
  "A chain of one to three functions, and the value outside every function that calls it."
  (let ((writer (hunt-writer hunt)))
    (multiple-value-bind (outer count chain) (write-chain-base hunt)
      (loop for depth below (pick writer '(0 1 1 2 2))
            do (multiple-value-setq (outer chain)
                 (write-chain-link hunt outer count chain (nth depth '("u16" "u8")))))

      (let* ((given (loop repeat count
                          collect (pick writer '(0 1 2 3 4 5 7 9 12))))
             (kind (find-plain-kind "u64"))
             (value (make-node (list (format nil "~a(~{~d~^, ~})" outer given))
                               'work-chain
                               (list chain given)
                               :kind kind
                               :low 0
                               :high (kind-high kind))))
        (add-table writer (new-name writer "known_") kind value)))))

(defun write-chains (hunt)
  "Functions that only a build time value calls, and that hand a rule on to it."
  (loop repeat (draw-from (hunt-writer hunt) 1 3)
        do (write-chain hunt)))
