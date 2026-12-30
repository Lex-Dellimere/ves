;;;; The head of every program and the whole text of one.

(in-package :arm64-list-sums)

(defparameter *head* "type Count: usize ? 0..ROOM

type Far: usize ? 5..ROOM

type Short: usize ? 0..300

mixed(index: u64) = u64 {
    first: u64 = (index +% SEED) *% 0x9E37_79B9_7F4A_7C15
    second: u64 = (first ^ (first >> 30)) *% 0xBF58_476D_1CE4_E5B9
    third: u64 = (second ^ (second >> 27)) *% 0x94D0_49BB_1331_11EB
    third ^ (third >> 31)
}

shown(change out: Stdout, value: u64) = none {
    Show::unsigned(out, value)
    Show::line(out)
}

")

(defparameter *held* "var held_KIND: [KIND; ROOM] $ {
    zeroed
}

")

(defparameter *settings* "build: Project = Project {
    entry = \"src/main.ves\",
    target = LinuxArm64,
    lanes = LANES,
    proof = Flow,
    faults = Restart { limit = 0, within = 1s, then = Exit },
}
")

(defun write-program (part)
  (let ((text (with-output-to-string (stream)
                (format stream "use Show~%~%~A" *head*)

                (dolist (kind *kinds*)
                  (write-string (fill-names *held* "KIND" kind) stream))

                (format stream "~{~A~}reactor Main {~%    owns out: Stdout = stdout~%"
                        (part-functions part))

                (dolist (kind *kinds*)
                  (format stream "    owns list_~A: [~A; ROOM] = held_~A~%" kind kind kind))

                (format stream "~A~%    on start {~%        for index in 0..~D {~%"
                        (part-owned part) (1- list-room))
                (format stream "            item = mixed(index)~%")

                (dolist (kind *kinds*)
                  (format stream "            list_~A[index] = wrap(item, ~A)~%" kind kind))

                (format stream "        }~%~%~{~A~}        Linux::exit(0)~%    }~%}~%"
                        (part-calls part)))))
    (fill-names text)))
