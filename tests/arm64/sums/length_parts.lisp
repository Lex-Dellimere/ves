;;;; Parts whose ends are a parameter or are in the source, and the parts that end with a fault.

(in-package :arm64-list-sums)

(defparameter *starts* '(0 1 3))
(defparameter *long-lengths* '(65535 65536 65537 65541))

(defparameter *lengths*
  (append (loop for length from 0 to 70 collect length)
          (loop for length from 250 to 300 collect length)
          *long-lengths*))

(defparameter *by-index* "by_index_KIND_FIRST(list: [KIND; ROOM], start: KIND, end: Count) = KIND {
    var sum: KIND = start
    for index in FIRST..(end - 1) {
        sum = sum +% list[index]
    }

    sum
}

")

(defparameter *by-item* "by_item_KIND(list: [KIND; ..ROOM]) = KIND {
    for item in list, reduce sum: KIND = 0 {
        sum +% item
    }
}

")

(defparameter *behind*
  "behind_KIND(list: [KIND; ROOM], start: KIND, first: Far, end: Count) = KIND {
    var sum: KIND = start
    for index in first..(end - 1) {
        sum = sum +% list[index - 5]
    }

    sum
}

")

(defparameter *known* "known_FIRST_LENGTH(list: [KIND; ROOM], start: KIND) = KIND {
    var sum: KIND = START
    for index in FIRST..LAST {
        sum = sum +% list[index]
    }

    _ = start
    sum
}

")

(defparameter *checked* "checked(list: [KIND; 100], start: KIND, end: Count) = KIND {
    var sum: KIND = start
    for index in 0..(end - 1) {
        sum = sum +% list[index]
    }

    sum
}

")

(defun write-start (kind)
  (format nil "wrap(count *% ~D, ~A)" factor kind))

(defun find-start (kind count)
  (narrow-value (* count factor) kind))

(defun add-by-index (part kind first-item)
  (let ((name (format nil "by_index_~A_~D" kind first-item)))
    (add-function part *by-index* 1 "KIND" kind "FIRST" first-item)

    (loop for (low high) in (list (list 0 70)
                                  (list 250 300)
                                  (list (first *long-lengths*) (first (last *long-lengths*))))
          do (add-loop part low high
                       (list (format nil "~A_end = clamp(count + ~D, Count)" name first-item)
                             (format nil "~A(list_~A, ~A, ~A_end)"
                                     name kind (write-start kind) name)))
             (loop for count from low to high
                   do (add-wanted part
                                  (list name count)
                                  (find-total kind (find-start kind count) first-item count))))))

(defun add-behind (part kind)
  (add-function part *behind* 1 "KIND" kind)

  (dolist (first-item '(5 6 12))
    (let ((name (format nil "behind_~A" kind)))
      (add-loop part 0 99
                (list (format nil "~A_~D = clamp(count + ~D, Count)" name first-item first-item)
                      (format nil "~A(list_~A, ~A, ~D, ~A_~D)"
                              name kind (write-start kind) first-item name first-item)))

      (dotimes (count 100)
        (add-wanted part
                    (list name first-item count)
                    (find-total kind (find-start kind count) (- first-item 5) count))))))

(defun add-by-item (part kind)
  (add-function part *by-item* 1 "KIND" kind)

  (dolist (count '(1 2 7 8 9 15 16 17 31 33 63 64 65 70 250 300 65536))
    (add-call part (format nil "by_item_~A(list_~A[3..~D])" kind kind (+ count 2)))
    (add-wanted part (list (format nil "by_item_~A" kind) count) (find-total kind 0 3 count))))

(defun make-given-part ()
  "The end is a parameter. One loop goes by index, one by item, and one reads 5 items back."
  (let ((part (make-part :name "given")))
    (dolist (kind *kinds*)
      (dolist (first-item *starts*)
        (add-by-index part kind first-item))

      (add-behind part kind)
      (add-by-item part kind))

    (finish-part part)))

(defun add-known (part kind first-item place count)
  (let ((given (narrow-value (* count factor) kind))
        (is-long (>= (* count (find-width kind)) 128)))
    (destructuring-bind (begin start)
        (nth (mod place 3) (list (list given "start") (list 0 "0") (list 5 "5")))
      (add-function part
                    (fill-names *known*
                                "FIRST" first-item
                                "LENGTH" count
                                "LAST" (+ first-item count -1)
                                "START" start)
                    (if is-long 1 0)
                    "KIND" kind)
      (add-call part (format nil "known_~D_~D(list_~A, ~D)" first-item count kind given))
      (add-wanted part (list first-item count) (find-total kind begin first-item count)))))

(defun make-known-part (kind)
  "Both ends are in the source. The start is a parameter, 0 or another number."
  (let ((part (make-part :name (format nil "known_~A" kind))))
    (dolist (first-item *starts*)
      (loop for count in (rest *lengths*)
            for place from 0
            do (add-known part kind first-item place count)))

    (finish-part part)))

(defun make-fault-part (kind)
  "The loop reads past the end of 100 items. The sums before are printed, then a check fails."
  (let ((part (make-part :name (format nil "fault_~A" kind)
                         :ends "ends with 1 fault[V0504]")))
    (add-function part *checked* 1 "KIND" kind)
    (add-lines part (format nil "        short: [~A; 100] = map(0..99, (index) -> list_~A[index])~%"
                            kind kind))
    (add-loop part 90 200
              (list "end = clamp(count, Count)"
                    (format nil "checked(short, ~A, end)" (write-start kind))))

    (loop for count from 90 to 100
          do (add-wanted part count (find-total kind (find-start kind count) 0 count)))

    (finish-part part)))
