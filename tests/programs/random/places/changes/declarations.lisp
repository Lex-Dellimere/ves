;;;; The fixed Ves text before the random functions: the types and what the statements call.

(defpackage :changes-declarations
  (:use :cl)
  (:export #:*declarations*))

(in-package :changes-declarations)

(defparameter *declarations* "type Window: record {
    low: u32
    high: u32
    marks: [u8; 4]
} ? low <= high

type Buffer: record {
    used: u32 ? 0..8
    first: u32
    last: u32
    bytes: [u8; 8]
} ? first <= last and used <= 8

type Count: u32 ? 0..1000

type Job: record {
    count: Count
    tags: [u16; 4]
}

type Slot: choice -> u8 {
    Idle
    Run: Job
    Wait: u32
    Hold: Window
}

type Group: record {
    windows: [Window; 3]
    slots: [Slot; 3]
    queue: Bounded<Job, 4>
    open: Window
}

type World: record {
    main: Window
    buffer: Buffer
    groups: [Group; 2]
    spare: Slot
    pick: u32
    total: u64
}

job_of(count: u64) = Job {
    Job {
        count = wrap(count % 1001, u32) as Count,
        tags = map(0..3, (at) -> wrap(count +% wrap(at, u64), u16)),
    }
}

grow(change window: Window, by: u64) = none {
    window.high = window.high +| wrap(by % 100, u32)
}

sink(change window: Window, by: u64) = none {
    window.low = window.low -| wrap(by % 100, u32)
}

close(change window: Window, by: u64) = none {
    step = wrap(by % 100, u32)
    window.low = min([window.low +| step, window.high])
    window.marks[by % 4] = wrap(by, u8)
}

rebuild(change window: Window, by: u64) = none {
    low = wrap(by % 1_000_000, u32)
    marks = window.marks
    window = Window { low = low, high = low +| window.high % 1000, marks = marks }
}

creep(change window: Window, by: u64) = none {
    for _ in 0..3 {
        when window.low < window.high {
            true -> window.low = window.low + 1
            false -> window.high = window.high +| wrap(by % 3, u32)
        }
    }
}

sweep(change group: Group, by: u64) = none {
    for at in 0..2 {
        when group.open.low < group.open.high {
            true -> group.open.low = group.open.low + 1
            false -> group.open.high = group.open.high +| 2
        }

        group.windows[at].high = group.windows[at].high +| group.open.low % 50
    }

    for _ in 0..1 {
        for at in 0..2 {
            creep(group.windows[at], by)
        }
    }
}

fill(change buffer: Buffer, by: u64) = none {
    for at in 0..wrap(by % 6, u32) {
        push(buffer, at as u64 +% by)
        when buffer.first < buffer.last {
            true -> buffer.first = buffer.first + 1
            false -> buffer.last = buffer.first +| 3
        }
    }
}

widened(window: Window) = Window {
    Window { low = window.low / 2, high = window.high +| 1, marks = window.marks }
}

push(change buffer: Buffer, value: u64) = none {
    when buffer.used < 8 {
        true -> {
            buffer.bytes[buffer.used] = wrap(value, u8)
            buffer.used = buffer.used + 1
        }
        false -> buffer.used = 0
    }
}

span(change buffer: Buffer, value: u64) = none {
    buffer.last = max([buffer.first, wrap(value % 5000, u32)])
    buffer.first = buffer.first / 2
}

turn(change slot: Slot) = u64 {
    when slot {
        Idle -> {
            slot = Wait(7)
            1
        }
        Run(job) -> {
            slot = Wait(job.count as u32)
            job.count as u64 +% job.tags[3] as u64
        }
        Wait(left) -> {
            slot = when left % 3 {
                0 -> Idle
                1 -> Run(job_of(left as u64 +% 3))
                _ -> Hold(Window { low = left % 100, high = 100 +| left, marks = [1, 1, 2, 2] })
            }

            left as u64
        }
        Hold(window) -> {
            var held: Window = window
            creep(held, window.high as u64)
            slot = when held.low < held.high {
                true -> Hold(held)
                false -> Wait(held.low)
            }

            weigh(window)
        }
    }
}

wider(one: Window, two: Window) = Window {
    when one.high - one.low < two.high - two.low {
        true -> two
        false -> one
    }
}

widest(change group: Group) = none {
    best = reduce(group.windows, group.open, (held, window) -> wider(held, window))
    group.open = best
    group.windows = map(0..2, (at) -> widened(group.windows[2 - at]))
}

renewed(change group: Group) = none {
    group.windows = for window in group.windows, collect {
        wider(window, group.open)
    }

    _ = for at in 0..2, reduce low: u32 = group.open.low {
        next = (group.windows[at].low / 2) as u32 +| low % 7
        group.open = Window { low = next, high = next +| 9, marks = group.windows[at].marks }
        group.windows[at] = group.open
        next
    }
}

bump(change world: World) = u32 {
    world.pick = world.pick +% 1
    world.spare = Run(job_of(world.pick as u64))
    world.main.high = world.main.high +| 1
    world.pick % 3
}

weigh(window: Window) = u64 {
    window.low as u64 *% 3 +% window.high as u64 +% window.marks[1] as u64
}

weigh_slot(slot: Slot) = u64 {
    when slot {
        Idle -> 1
        Run(job) -> job.count as u64 +% job.tags[0] as u64 *% 5
        Wait(left) -> left as u64 *% 11
        Hold(window) -> weigh(window) *% 19
    }
}

weigh_group(group: Group) = u64 {
    var total: u64 = weigh(group.open)
    for window in group.windows {
        total = total *% 7 +% weigh(window)
    }

    for slot in group.slots {
        total = total *% 13 +% weigh_slot(slot)
    }

    for job in group.queue {
        total = total *% 17 +% job.count as u64
    }

    total
}

")
