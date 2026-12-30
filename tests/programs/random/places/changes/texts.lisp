;;;; The text of a program: its declarations, its random functions, the printing and the reactor.

(defpackage :changes-texts
  (:use :cl :changes-declarations :changes-statements :changes-writer)
  (:export #:print-draft))

(in-package :changes-texts)

(defparameter *printing* "show_window(change out: Stdout, window: Window) = none {
    Show::unsigned(out, window.low)
    Show::unsigned(out, window.high)
    for mark in window.marks {
        Show::unsigned(out, mark)
    }

    Show::line(out)
}

show_slot(change out: Stdout, slot: Slot) = none {
    when slot {
        Idle -> Show::unsigned(out, 0 as u32)
        Run(job) -> {
            Show::unsigned(out, job.count)
            for tag in job.tags {
                Show::unsigned(out, tag)
            }
        }
        Wait(left) -> Show::unsigned(out, left)
        Hold(window) -> {
            Show::unsigned(out, window.low)
            Show::unsigned(out, window.high)
        }
    }

    Show::line(out)
}

show_world(change out: Stdout, world: World) = none {
    show_window(out, world.main)
    Show::unsigned(out, world.buffer.used)
    Show::unsigned(out, world.buffer.first)
    Show::unsigned(out, world.buffer.last)
    for byte in world.buffer.bytes {
        Show::unsigned(out, byte)
    }

    Show::line(out)
    for group in world.groups {
        for window in group.windows {
            show_window(out, window)
        }

        for slot in group.slots {
            show_slot(out, slot)
        }

        for job in group.queue {
            Show::unsigned(out, job.count)
            Show::unsigned(out, job.tags[2])
        }

        Show::line(out)
        show_window(out, group.open)
    }

    show_slot(out, world.spare)
    Show::unsigned(out, world.pick)
    Show::unsigned(out, world.total)
    Show::line(out)
}

")

;; The control takes the number of rounds and the calls of one round.
(defparameter *building-control* "group_of(seed: u32) = Group {
    var queue: Bounded<Job, 4> = Bounded()
    Bounded::append(queue, job_of(seed as u64))
    Group {
        windows = map(0..2, (at) -> Window {
            low = seed +% wrap(at, u32),
            high = seed *% 2 +% wrap(at, u32) *% 5,
            marks = [wrap(at, u8), 1, 2, 3],
        }),
        slots = [Run(job_of(seed as u64 +% 3)), Wait(seed), Idle],
        queue = queue,
        open = Window { low = seed, high = seed +% 40, marks = [9, 8, 7, 6] },
    }
}

whole(n: u32) = World {
    var world: World = World {
        main = Window { low = n % 1000, high = n % 1000 + 10, marks = [1, 2, 3, 4] },
        buffer = Buffer { used = 0, first = 1, last = 2, bytes = map(0..7, (_) -> 0) },
        groups = [group_of(5), group_of(11)],
        spare = Idle,
        pick = n,
        total = 1,
    }

    for _ in 1..~d {
~a    }

    world
}

")

;; The control takes the line that shows the World that was built at build time.
(defparameter *reactor-control* "reactor Main {
    owns out: Stdout = stdout
    owns given: Arguments = arguments

    on start {
        n = wrap(Show::argument(given, 1), u32)
~a        show_world(out, whole(n))
        Linux::exit(0)
    }
}
")

(defun print-function (number shelf)
  (format nil "step~d(change world: World) = none {~%~a    world.pick = world.pick +% 1~%}~%~%"
          number (print-shelf shelf "    ")))

(defun print-functions (functions)
  (format nil "~{~a~}"
          (loop for (number . shelf) in functions
                collect (print-function number shelf))))

(defun print-calls (functions)
  (format nil "~{        step~d(world)~%~}" (mapcar #'car functions)))

(defun print-known (known)
  (if known
      (format nil "known: World = whole(~d)~%~%" known)
      ""))

(defun print-shown (known)
  (if known
      (format nil "        show_world(out, known)~%")
      ""))

(defun print-draft (draft)
  "The whole program of the draft."
  (let ((functions (shelf-items (draft-functions draft)))
        (known (draft-known draft)))
    (concatenate 'string
                 *declarations*
                 (print-functions functions)
                 *printing*
                 (format nil *building-control* (draft-rounds draft) (print-calls functions))
                 (print-known known)
                 (format nil *reactor-control* (print-shown known)))))
