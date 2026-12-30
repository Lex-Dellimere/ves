;;;; Programs that move handles through names, lists, records, functions and loops, and end them.

(defpackage :linear
  (:use :cl :statement-trees)
  (:import-from :linear-writer #:write-handles #:writer-functions #:play-name #:play-takes
                #:play-body)
  (:export #:write-program #:print-program))

(in-package :linear)

(defparameter *fixed-head* "type Handle: record {
    number: u32
    lent: u32
} $ {
    linear
}

type Lease: record {
    handle: Handle
} $ {
    linear
    release end_lease
}

type Slot: choice -> u8 {
    Empty
    Held: Handle
}

type Box: record {
    handle: Handle
    tag: u8
}

type World: record {
    next: u32
    list: Bounded<Handle, 6>
    kept: [Handle; 2]
}

make(change out: Stdout, change world: World) = Handle {
    world.next = world.next +% 1
    Show::words(out, \"+\")
    Show::unsigned(out, world.next)
    Handle { number = world.next, lent = 0 }
}

finish(change out: Stdout, take handle: Handle) = none {
    show_end(out, handle)
    Handle { number, lent } = handle
    _ = number +% lent
}

show_end(change out: Stdout, handle: Handle) = none {
    Show::words(out, \"-\")
    Show::unsigned(out, handle.number)
    Show::words(out, \":\")
    Show::unsigned(out, handle.lent)
}

begin(change out: Stdout, take handle: Handle) = Lease {
    Show::words(out, \"^\")
    Show::unsigned(out, handle.number)
    Lease { handle = handle }
}

begin_one(change out: Stdout, take handle: Handle, take other: Handle) = Lease {
    finish(out, other)
    begin(out, handle)
}

end_lease(take lease: Lease) = Handle {
    Lease { handle } = lease
    Handle { number, lent } = handle
    Handle { number = number, lent = lent +% 1 }
}

pass(take handle: Handle) = Handle -> handle

look(handle: Handle) = u32 -> handle.number

put(change slot: Slot, take handle: Handle) = Slot {
    old = slot
    slot = Held(handle)
    old
}

take_out(change slot: Slot) = Slot {
    old = slot
    slot = Empty
    old
}

empty_slot(change out: Stdout, take slot: Slot) = none {
    when slot {
        Empty -> none
        Held(handle) -> finish(out, handle)
    }
}

empty_all(change out: Stdout, take slots: [Slot; 3]) = none {
    [one, two, three] = slots
    empty_slot(out, one)
    empty_slot(out, two)
    empty_slot(out, three)
}

trade(change one: Handle, change two: Handle) = none {
    held = one
    one = two
    two = held
}

store(change out: Stdout, change world: World, take handle: Handle) = none {
    when length(world.list) < 6 {
        true -> Bounded::append(world.list, handle)
        false -> finish(out, handle)
    }
}

draw(change out: Stdout, change world: World) = none {
    when length(world.list) {
        0 -> none
        _ -> finish(out, Bounded::take_last(world.list))
    }
}

apply(take handle: Handle, act: (Handle) -> Handle) = Handle -> act(handle)

")

(defun write-program (seed)
  "The form of the program of a seed that follows the rules, as a writer."
  (write-handles seed))

(defun print-play (play stream)
  (format stream "~a(change out: Stdout, change world: World, n: u32, flag: bool" (play-name play))
  (format stream "~{, take ~a: Handle~}) = none {~%" (play-takes play))
  (print-arm-body (arm-statements (play-body play)) 1 stream)
  (format stream "}~%~%"))

(defun print-call (play stream)
  "The lines of the reactor that make the handles of a function and call it."
  (dolist (name (play-takes play))
    (format stream "        ~a = make(out, world)~%" name))

  (format stream "        ~a(out, world, n, n > 4~{, ~a~})~%        Show::line(out)~%"
          (play-name play)
          (play-takes play)))

(defun print-reactor (plays stream)
  (format stream "reactor Main {
    owns out: Stdout = stdout
    owns given: Arguments = arguments
    var world: World = World {
        next = 2,
        list = Bounded(),
        kept = [Handle { number = 1, lent = 0 }, Handle { number = 2, lent = 0 }],
    }

    on start {
        n = wrap(Show::argument(given, 1), u32)
        Show::words(out, \"+1 +2 \")
")

  (dolist (play plays)
    (print-call play stream))

  (format stream "        for handle in world.list {
            show_end(out, handle)
        }

        for handle in world.kept {
            show_end(out, handle)
        }

        Linux::exit(0)
    }
}
"))

(defun print-program (writer)
  (with-output-to-string (stream)
    (write-string *fixed-head* stream)

    (dolist (play (writer-functions writer))
      (print-play play stream))

    (print-reactor (writer-functions writer) stream)))
