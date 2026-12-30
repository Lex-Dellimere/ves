;;;; Random spaces taken from an allocator and given back, as a program in Ves.

(defpackage :stores
  (:use :cl :ves-base/seeded-random :more-random :routines :stores-model)
  (:export #:*targets* #:write-program))

(in-package :stores)

(defparameter *targets*
  #("LinuxX86_64" "LinuxThumb" "LinuxArm64" "LinuxRISCV32" "LinuxRISCV64"))

(defparameter *drawn-function*
  "drawn(change seed: u32, limit: u32) = u32 ? limit > 0 ! result < limit {
    seed = seed *% 1_664_525 +% 1_013_904_223

    (seed ^ (seed >> 15)) % limit
}

")

(defparameter *paint-functions*
  "paint(change space: Region, mark: u8) = none {
    for index in 0..~d {
        when index < space.size {
            true -> Memory::write(
                space,
                bits(space.start +% index, addr),
                mark +% wrap(index, u8),
            )
            false -> none
        }
    }
}

is_painted(space: Region, mark: u8) = bool {
    for index in 0..~d {
        when index < space.size {
            true -> {
                byte: untrusted u8 = Memory::read(space, bits(space.start +% index, addr))

                when validate(byte) == mark +% wrap(index, u8) {
                    true -> none
                    false -> ret false
                }
            }
            false -> none
        }
    }

    true
}

")

(defparameter *tell-function*
  "tell(kind: u32, seat: usize, start: usize, size: usize) = none {
    Log::info(\"{kind} {seat} {start} {size}\")
}

")

(defparameter *reactor-opening*
  "reactor Main {
    owns store: Allocator = scratch

    on start {
        var seed: u32 = ~d
        var seats: [Maybe<Region>; ~d] = map(0..~d, (_) -> Nothing)

")

(defparameter *reactor-steps*
  "        for step in 1..~d {
            place: usize = drawn(seed, ~d)

            when exchange(seats[place], Nothing) {
                Some(space) -> {
                    kind: u32 = when is_painted(space, wrap(place *% 37, u8)) {
                        true -> ~d
                        false -> ~d
                    }
                    tell(kind, place, space.start, space.size)
                    Allocator::give(store, space)
                }
                Nothing -> when step <= ~d {
                    true -> {
                        size: usize = 1 + drawn(seed, max([~d, 1 << drawn(seed, ~d)]))

                        when Allocator::get(store, size) {
                            Some(taken) -> {
                                var space: Region = taken
                                paint(space, wrap(place *% 37, u8))
                                tell(~d, place, space.start, size)

                                when exchange(seats[place], Some(space)) {
                                    Some(older) -> Allocator::give(store, older)
                                    Nothing -> none
                                }
                            }
                            Nothing -> tell(~d, place, 0, size)
                        }
                    }
                    false -> none
                }
            }
        }

")

(defparameter *reactor-closing*
  "        for place in 0..~d {
            when exchange(seats[place], Nothing) {
                Some(space) -> Allocator::give(store, space)
                Nothing -> none
            }
        }

        when Allocator::get(store, ~d) {
            Some(space) -> {
                tell(~d, ~d, space.start, space.size)
                Allocator::give(store, space)
            }
            Nothing -> tell(~d, ~d, 0, ~d)
        }

        Linux::exit(0)
    }
}
")

(defstruct plan
  "What a program of one seed does with its store."
  size
  seats
  steps
  seed
  small)

(defun choose-plan (seed)
  (let* ((source (make-chance (format nil "stores ~d" seed)))
         (size (choose-one-of source 256 1024 4096 8192))
         (seats (choose-one-of source 2 5 12 24))
         (steps (choose-one-of source 300 600))
         (drawing-seed (draw-bits source 32))
         (small (choose-one-of source 8 40 (floor size 16))))
    (make-plan :size size :seats seats :steps steps :seed drawing-seed :small small)))

(defun print-paint-functions (plan)
  (let ((last-byte (1- (plan-size plan))))
    (format nil *paint-functions* last-byte last-byte)))

(defun print-reactor-opening (plan)
  (format nil *reactor-opening* (plan-seed plan) (plan-seats plan) (1- (plan-seats plan))))

(defun print-reactor-steps (plan)
  (format nil *reactor-steps*
          (plan-steps plan)
          (plan-seats plan)
          *whole*
          *spoilt*
          (- (plan-steps plan) 40)
          (plan-small plan)
          (1- (integer-length (plan-size plan)))
          *taken*
          *refused*))

(defun print-reactor-closing (plan)
  (let ((whole-size (- (plan-size plan) *header-size*)))
    (format nil *reactor-closing*
            (1- (plan-seats plan))
            whole-size
            *taken*
            *last-seat*
            *refused*
            *last-seat*
            whole-size)))

(defun print-text (plan)
  (concatenate 'string
               *drawn-function*
               (print-paint-functions plan)
               *tell-function*
               (print-reactor-opening plan)
               (print-reactor-steps plan)
               (print-reactor-closing plan)))

(defun print-head (plan)
  "The line that stands before the project in build.ves."
  (format nil "scratch: Allocator = Allocator { region = ram, size = ~d }~%~%" (plan-size plan)))

(defun write-program (seed)
  (let ((plan (choose-plan seed)))
    (make-program :text (print-text plan)
                  :head (print-head plan)
                  :target (aref *targets* (mod seed (length *targets*)))
                  :judge (lambda (lines) (judge-lines (plan-size plan) lines)))))
