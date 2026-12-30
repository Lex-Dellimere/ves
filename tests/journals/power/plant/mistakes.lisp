;;;; The mistakes to plant: a name, a file of Ves, the text that stands there and the wrong one.

(in-package :journal-plants)

(defstruct (mistake (:constructor make-mistake (name file old new)))
  name
  file
  old
  new)

(defparameter *opening* "core/journal/opening.ves")
(defparameter *writing* "core/journal/writing.ves")
(defparameter *places* "core/journal/places.ves")
(defparameter *format* "core/journal/format.ves")
(defparameter *records* "core/journal/records.ves")
(defparameter *sectors* "core/journal/sectors.ves")
(defparameter *driver* "chips/STM32F405/flash.ves")

(defun join-lines (&rest lines)
  (join-texts lines (string #\Newline)))

(defparameter *last-generation*
  (join-lines "            false -> 0"
              "        }"
              "    }"
              ""
              "    write_word"))

;; The end of a write of one unit. The end of an erase reads the same up to the last line.
(defparameter *waiting*
  (join-lines "        let_through(before)"
              "        is_done = finish_work() and is_open"
              "        lock()"
              ""
              "        is_done"
              "    }"
              ""
              "    @function \"\"\""
              "    Writes a whole page"))

(defun list-reading-mistakes ()
  (list
   (make-mistake "a record with no seal counts as sealed" *places*
                 (join-lines "false -> Whole" "")
                 (join-lines "false -> Sealed" ""))
   (make-mistake "a doubtful record is not copied" *opening*
                 "is_open_ended(entry: Writing::Entry) = bool -> entry.is_found"
                 "is_open_ended(entry: Writing::Entry) = bool -> false and entry.is_found")
   (make-mistake "a half written place raises no doubt" *opening*
                 "(false, false) -> note_doubt(log, kinds, seen, label)"
                 "(false, false) -> none")
   (make-mistake "a half written place that reads as the end of the copies is passed over"
                 *opening*
                 "when (is_older, is_below_end and seen == Torn) {"
                 "when (is_older, (is_below_end and seen == Torn) or is_ending) {")
   (make-mistake "copies count before they are all there" *places*
                 "reduce so_far: Copies = Unfinished {"
                 "reduce so_far: Copies = Complete {")
   (make-mistake "the end of the copies is not made certain" *opening*
                 "when is_doubtful(log) and not Writing::confirm_copies(log, plan) {"
                 "when false {")
   (make-mistake "the check leaves out the generation and the place" *format*
                 "Sum::add(Sum::add(Sum::first, generation), wrap(place, u32))"
                 "Sum::first ^ ((generation ^ generation) | wrap(place ^ place, u32))")))

(defun list-writing-mistakes ()
  (list
   (make-mistake "no place is kept for a start" *writing*
                 "places_left(log, plan, log.current) > spare_places(log) and"
                 "places_left(log, plan, log.current) > 0 and")
   (make-mistake "a place that is not blank is used" *writing*
                 "when Places::are_blank(place.address, place.size / 4) {"
                 "when Places::are_blank(place.address, place.size / 4) or true {")
   (make-mistake "nothing is kept beside an unread record" *writing*
                 (join-lines "when is_unread {" "            true -> when")
                 (join-lines "when false {" "            true -> when"))
   (make-mistake "a sector turns with no copies" *writing*
                 (join-lines "when entry.is_found {"
                             "                true -> when carry(log, plan, number, true, entry)")
                 (join-lines "when false {"
                             "                true -> when carry(log, plan, number, true, entry)"))
   (make-mistake "a longer record is cut short" *writing*
                 (join-lines "            true -> longest" "")
                 (join-lines "            true -> w *% 4" ""))
   (make-mistake "a write is not read back" *records*
                 "Flash::read(address +% (index *% 4)) == unit[index],"
                 "Flash::read(address +% (index *% 4)) == unit[index] or true,")
   (make-mistake "a copy is not checked against its source" *records*
                 "(not is_check or is_right(from, index +% 1, held))"
                 "(not is_check or is_right(from, index +% 1, held) or true)")))

(defun list-erasing-mistakes ()
  (list
   (make-mistake "the head stays before an erase" *sectors*
                 (join-lines "        clear_head(address)" "")
                 "")
   (make-mistake "the last generation is used twice" *sectors*
                 *last-generation*
                 (replace-text *last-generation* "false -> 0" "false -> last"))
   (make-mistake "the current sector is erased" *sectors*
                 "when index == log.current or own >= lowest {"
                 "when own >= lowest {")
   (make-mistake "each start begins a cut erase again" *sectors*
                 "when reason == Early and can_wait {"
                 "when reason == Early and can_wait and false {")
   (make-mistake "an erase takes a value that stands nowhere else" *sectors*
                 "when save_values(log, plan, chosen) or reason == Asked {"
                 "when reason == Early or reason == Needed or reason == Asked {")))

(defun list-keeping-mistakes ()
  (list
   (make-mistake "a full sector is left before the values with a seal are safe" *opening*
                 "is_safe = Sectors::save_values(log, plan, s)"
                 "is_safe = true")
   (make-mistake "the value that an older program was given is not written down" *opening*
                 "when Writing::has_unread(entry) and not is_known {"
                 "when Writing::has_unread(entry) and not is_known and false {")
   (make-mistake "a start with no room takes records with no seal" *opening*
                 (join-lines "        find_values(log, plan, kinds, true)"
                             "        Writing::note_open(log)"
                             "")
                 (join-lines "        find_values(log, plan, kinds, false)"
                             "        Writing::note_open(log)"
                             ""))
   (make-mistake "a sector below one that holds records is chosen" *writing*
                 (join-lines "sector.generation >= latest" "")
                 (join-lines "sector.generation >= latest -| 0xFFFF_FFFF" ""))
   (make-mistake "the current sector takes values after its copies were made" *writing*
                 "spare_places(log) and not is_passed_on(log)"
                 "spare_places(log) or is_passed_on(log)")
   (make-mistake "a value with no seal counts behind an unread record" *opening*
                 "is_settled = entry.is_settled and look == Sealed"
                 "is_settled = entry.is_settled and look != Torn")))

(defun list-driver-mistakes ()
  (list
   (make-mistake "the driver leaves old words in the cache" *driver*
                 (join-lines "        barrier()" "        empty_cache()" "")
                 (join-lines "        barrier()" ""))
   (make-mistake "the driver does not wait" *driver*
                 *waiting*
                 (replace-text *waiting* "finish_work()" "true"))
   (make-mistake "the driver lets interrupts in between its steps" *driver*
                 (join-lines "        Native::thumb(\"1011 0110 0111 0010\")" "")
                 "")
   (make-mistake "the driver erases the next sector" *driver*
                 (join-lines "0x4000 -> 1" "")
                 (join-lines "0x4000 -> 2" ""))
   (make-mistake "the driver writes bytes" *driver*
                 "programs: usize = 0x201"
                 "programs: usize = 0x1")))

(defun list-mistakes ()
  (append (list-reading-mistakes)
          (list-writing-mistakes)
          (list-erasing-mistakes)
          (list-keeping-mistakes)
          (list-driver-mistakes)))
