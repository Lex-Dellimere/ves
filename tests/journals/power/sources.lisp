;;;; The Ves programs that the tests run: they carry out commands and tell each result.

(in-package :journal-power)

(defparameter *commands-template* "
reactor Main {
OWNS
    on start {
        Flash::serve()
        for index in 0..(Flash::command_count() - 1) {
            (what, value) = Flash::command(index)
            answer = when what {
ROWS
                _ -> Power::prepare(PREPARED)
            }

            Flash::tell(what, answer)
        }

        Flash::finish()
    }
}
")

(defparameter *rows-template*
  "                {recover} -> {name}::number_of({name}::recover({store}))
                {commit} -> Power::commit_code({name}::commit({name}::made_of(value), {store}))
                {condition} -> Power::condition_code({name}::condition({store}))
                {keep} -> {
                    next = {name}::made_of(value)
                    when {name}::commit(next, {store}) {
                        Full -> {
                            _ = Journal::prepare({store})
                            Power::commit_code({name}::commit(next, {store}))
                        }
                        result -> Power::commit_code(result)
                    }
                }")

(defparameter *plain-template* "type {name}: journal in {region} version 1 {
    number: u32 = 0
}

{name}::made_of(value: u32) = {name} {
    {name} { number = value }
}

{name}::number_of(held: {name}) = u32 {
    held.number
}
")

(defparameter *long-template* "type {name}: journal in {region} version 1 {
    number: u32 = 0
    bytes: [u8; {count}] = map(0..{last}, (place) -> Power::mixed(0, place))
}

{name}::made_of(value: u32) = {name} {
    {name} { number = value, bytes = map(0..{last}, (place) -> Power::mixed(value, place)) }
}

{name}::number_of(held: {name}) = u32 {
    for place in 0..{last} {
        when held.bytes[place] == Power::mixed(held.number, place) {
            true -> none
            false -> ret 0xBAD0_0000
        }
    }

    held.number
}
")

(defparameter *first-version* "type Settings: journal in flash version 1 {
    number: u32 = 0
    limit: u8 = 0
    spare: i16 = -7
}

Settings::made_of(value: u32) = Settings {
    Settings { number = value, limit = value % 100, spare = -7 }
}

Settings::number_of(held: Settings) = u32 {
    when held.limit == held.number % 100 and held.spare == -7 {
        true -> held.number
        false -> 0xBAD0_0000
    }
}
")

(defparameter *second-version* "type Speed: u16 ? 0..4000

type Settings: journal in flash version 2 {
    limit: Speed = 0
    gain: fraction16 = 0.5
    number: u32 = 0
    migrate from 1 {
        old number: u32
        old limit: u8
        old spare: i16
        limit = clamp(old.limit * 40, Speed)
        gain = when old.spare {
            -7 -> 0.25
            _ -> 0.75
        }
    }
}

Settings::made_of(value: u32) = Settings {
    Settings { limit = (value % 100) * 40, gain = 0.25, number = value }
}

Settings::number_of(held: Settings) = u32 {
    is_first = held.number == 0 and held.limit == 0 and held.gain == 0.5
    is_right = held.limit == (held.number % 100) * 40 and held.gain == 0.25
    when is_first or is_right {
        true -> held.number
        false -> 0xBAD0_0000
    }
}
")

(defparameter *third-version* "type Speed: u16 ? 0..4000

type Settings: journal in flash version 3 {
    number: u32 = 0
    limit: u32 = 0
    migrate from 2 {
        old limit: Speed
        old gain: fraction16
        old number: u32
        limit = when old.gain == 0.25 {
            true -> old.limit * 10
            false -> 0
        }
    }

    migrate from 1 {
        old number: u32
        old limit: u8
        old spare: i16
        limit = when old.spare {
            -7 -> old.limit * 400
            _ -> 1
        }
    }
}

Settings::made_of(value: u32) = Settings {
    Settings { number = value, limit = (value % 100) * 400 }
}

Settings::number_of(held: Settings) = u32 {
    when held.limit == (held.number % 100) * 400 {
        true -> held.number
        false -> 0xBAD0_0000
    }
}
")

(defparameter *longer-version* "type Settings: journal in flash version 2 {
    number: u32 = 0
    bytes: [u8; 24] = map(0..23, (place) -> Power::mixed(0, place))
    migrate from 1 {
        old number: u32
        bytes = map(0..23, (place) -> Power::mixed(old.number, place))
    }
}
")

(defparameter *stranger-version* "type Settings: journal in flash version 2 {
    number: u32 = 0
    limit: u16 = 0
}

Settings::made_of(value: u32) = Settings {
    Settings { number = value, limit = value % 100 }
}

Settings::number_of(held: Settings) = u32 {
    held.number
}
")

(defstruct (journal (:constructor make-journal (name text store)))
  "A journal of a test: its name, its type with functions, and the owned region it lies in."
  name
  text
  store)

(defun fill-template (template &rest names-and-values)
  "The template with each {name} replaced by its value."
  (loop for (name value) on names-and-values by #'cddr
        do (setf template (replace-text template
                                        (format nil "{~A}" name)
                                        (format nil "~A" value))))

  template)

(defun spell-rows (journal owner)
  (fill-template *rows-template*
                 "name" (journal-name journal)
                 "store" (journal-store journal)
                 "recover" (+ 1 (* 16 owner))
                 "commit" (+ 2 (* 16 owner))
                 "condition" (+ 4 (* 16 owner))
                 "keep" (+ 5 (* 16 owner))))

(defun spell-program (journals &key (regions '(("storage" "flash"))) (prepared "storage"))
  (let* ((rows (loop for journal in journals
                     for owner from 0
                     collect (spell-rows journal owner)))
         (owns (format nil "~:{    owns ~A: Region = ~A~%~}" regions))
         (text (replace-text (replace-text (replace-text *commands-template* "OWNS" owns)
                                           "ROWS" (join-texts rows (string #\Newline)))
                             "PREPARED" prepared)))
    (format nil "use Journal~%~%~A~A" (join-texts (mapcar #'journal-text journals)
                                                  (string #\Newline))
            text)))

(defun plain-journal (&optional (name "Settings") (region "flash") (store "storage"))
  (make-journal name (fill-template *plain-template* "name" name "region" region) store))

(defun spell-long (name region count)
  (fill-template *long-template* "name" name "region" region "count" count "last" (1- count)))

(defun long-journal (count &optional (name "Table") (region "flash") (store "storage"))
  (make-journal name (spell-long name region count) store))

(defun version-journal (number)
  (make-journal "Settings"
                (ecase number
                  (1 *first-version*)
                  (2 *second-version*)
                  (3 *third-version*))
                "storage"))

(defun stranger-journal ()
  "A later version of the first one that says nothing of how to read it."
  (make-journal "Settings" *stranger-version* "storage"))

(defun longer-journal ()
  "The journal of plain in a later version, with more fields."
  (let* ((functions (spell-long "Settings" "flash" 24))
         (end-of-type (search (format nil "~%}~%") functions)))
    (make-journal "Settings"
                  (concatenate 'string *longer-version* (subseq functions (+ end-of-type 3)))
                  "storage")))
