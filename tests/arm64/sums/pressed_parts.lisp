;;;; Parts in which the registers are taken: many values, a busier loop, and a far list.

(in-package :arm64-list-sums)

(defparameter *ends* '((1 3) (18 41) (100 259) (300 66) (65540 65537)))

(defparameter *crowded*
  "crowded_KIND(list: [KIND; ROOM], seed: u64, end: Count, other: Count) = u64 {
VALUES
    var one: KIND = wrap(seed, KIND)
    var two: KIND = wrap(value_3, KIND)
    for index in 1..(end - 1) {
        one = one +% list[index]
    }

    for index in 3..(other - 1) {
        two = two +% list[index]
    }

    whole: u64 = REST
    (whole +% wrap(one, u64)) +% (wrap(two, u64) *% 3)
}

")

(defparameter *far* "far_KIND(
    list: [KIND; ROOM],
    beside: [KIND; ROOM],
    seed: u64,
    turns: Count,
    first: KIND,
    second: KIND,
    end: Count,
    other: Count,
) = u64 {
VALUES
    for turn in 0..(turns - 1) {
CHANGES
    }

    var one: KIND = first
    for index in 1..(end - 1) {
        one = one +% list[index]
    }

    var two: KIND = second
    for index in 3..(other - 1) {
        two = two +% beside[index]
    }

    whole: u64 = REST
    (whole +% wrap(one, u64)) +% (wrap(two, u64) *% 3)
}

")

(defparameter *distant* "var wide: [KIND; SIZE] $ {
    zeroed
}

distant(list: [KIND; SIZE], start: KIND, end: Count) = KIND {
    var sum: KIND = start
    for index in 0..(end - 1) {
        sum = sum +% list[index + PLACE]
    }

    sum
}

")

(defun write-value-lines (count word)
  (format nil "~{~A~^~%~}"
          (loop for at below count
                collect (format nil "    ~Avalue_~D: u64 = mixed(seed +% ~D)" word at at))))

(defun write-weighed (count)
  (format nil "~{~A~^ +% ~}"
          (loop for at below count
                collect (format nil "(value_~D *% ~D)" at (1+ (* 2 at))))))

(defun list-mixed (seed count)
  (loop for at below count
        collect (mix-index (+ seed at))))

(defun add-crowded-run (part kind seed end other)
  (add-call part (format nil "crowded_~A(list_~A, ~D, ~D, ~D)" kind kind seed end other))

  (let* ((values (list-mixed seed 34))
         (first-sum (find-total kind (narrow-value seed kind) 1 (- end 1)))
         (second-sum (find-total kind (narrow-value (fourth values) kind) 3 (- other 3))))
    (add-wanted part (list kind end) (weigh-values values first-sum second-sum))))

(defun make-crowded-part ()
  "34 other values are alive around the loops."
  (let ((part (make-part :name "crowded")))
    (dolist (kind *kinds*)
      (add-function part *crowded* 2
                    "KIND" kind
                    "VALUES" (write-value-lines 34 "")
                    "REST" (write-weighed 34))

      (loop for (end other) in *ends*
            do (dolist (seed (list end (1+ end)))
                 (add-crowded-run part kind seed end other))))

    (finish-part part)))

(defun change-values (values)
  "Three turns of the busier loop over the 30 values."
  (let ((changed (coerce values 'vector)))
    (dotimes (turn 3)
      (dotimes (at 30)
        (setf (aref changed at)
              (take-long (+ (* (aref changed at) 5)
                            (logxor (aref changed (mod (1- at) 30)) turn))))))

    (coerce changed 'list)))

(defun add-far-run (part kind seed end other)
  (let ((given (format nil "list_~A, list_~A, ~D, 3, ~D, 7"
                       kind kind seed (narrow-value seed kind))))
    (add-call part (format nil "far_~A(~A, ~D, ~D)" kind given end other)))

  (let ((values (change-values (list-mixed seed 30)))
        (first-sum (find-total kind (narrow-value seed kind) 1 (- end 1)))
        (second-sum (find-total kind 7 3 (- other 3))))
    (add-wanted part (list kind end) (weigh-values values first-sum second-sum))))

(defun make-far-part ()
  "A busier loop has the registers, so the lists, the ends and the starts lie in memory."
  (let* ((part (make-part :name "far"))
         (changes (format nil "~{~A~^~%~}"
                          (loop for at below 30
                                collect (format nil "        value_~D = (value_~D *% 5) +% ~
                                                     (value_~D ^ turn)"
                                                at at (mod (1- at) 30)))))
         (text (fill-names *far*
                           "VALUES" (write-value-lines 30 "var ")
                           "CHANGES" changes
                           "REST" (write-weighed 30))))
    (dolist (kind *kinds*)
      (add-function part text 2 "KIND" kind)

      (loop for (end other) in *ends*
            do (dolist (seed (list end (1+ end)))
                 (add-far-run part kind seed end other))))

    (finish-part part)))

(defun make-distant-part (kind)
  "The items lie 16 MiB behind the start of the list, so the distance needs a register."
  (let* ((part (make-part :name (format nil "distant_~A" kind)))
         (place (+ (floor #x1000000 (find-width kind)) 5))
         (size (+ place 400)))
    (add-function part *distant* 1 "KIND" kind "SIZE" size "PLACE" place)
    (setf (part-owned part) (format nil "    owns wide_list: [~A; ~D] = wide~%" kind size))
    (add-lines part (format nil "        for index in 0..299 {
            wide_list[index + ~D] = list_~A[index]
        }

"
                            place kind))
    (add-loop part 0 300 (list (format nil "distant(wide_list, ~A, count)" (write-start kind))))

    (dotimes (count 301)
      (add-wanted part count (find-total kind (find-start kind count) 0 count)))

    (finish-part part)))
