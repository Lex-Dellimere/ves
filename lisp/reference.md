# Reference

A path is a text. No character in it is special, and lists of names are sorted.

## Loading

```lisp
(load (merge-pathnames "../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts/patterns")
(ves-loader:load-parts "model" "cases")
```

- `(ves-loader:load-parts names...)` loads files beside the driver, compiled under `build/lisp`. A
  long driver starts much faster with its code in parts, and only there the compiler warns about a
  function that is missing.
- `(ves-loader:load-system name)` loads `ves-base-texts/patterns`, `ves-base-texts/json` or both as
  `ves-base-texts`.

## Driver

- `(run-driver main &key about options words)` calls the main function with the options as keyword
  arguments and ends with the exit code it gives. A fault or a wrong option ends with 2, Ctrl C with
  130. `words` says what plain words are for, and the main function gets them as `:words`.
- An option is a row: `("--first SEED" :whole 1 "the first seed")`. The kinds are `:whole`,
  `:number`, `:text`, `:flag`, `:texts` for one that may come several times, and a list of texts to
  choose from.
- `(environment-text name &optional default)` gives a variable, or the default if it is empty.
- `(this-folder)` gives the folder of the source file in which it stands.
- `(project-path parts...)` gives a path below the top of the project.
- `(find-compiler)` gives the path in `VES`, or `build/ves` of the project.

## Programs

- `(run-program words &key input folder environment stack join-errors seconds processor-seconds
  handed-descriptor form take-line take-piece take-error-line take-error-piece)` runs a program
  to its end and gives its outcome.
  - `input` is a text or bytes. Without it the program finds the end of its input at once.
  - `environment` is a list such as `(("NAME" . "text") ("REMOVED"))`.
  - `stack` is a count of bytes or `:unlimited`.
  - `seconds` ends the program and its children: first the end signal, and the kill 5 s later.
  - `processor-seconds` ends it with signal 24.
  - `handed-descriptor` is a descriptor of the driver that the program finds as its number 3. Without
    it the program inherits none past its three streams.
  - `join-errors` puts the error output into the output.
  - `form` is `:text` or `:bytes`. In a text U+FFFD stands for bytes that are no UTF-8.
  - `take-line` gets each line of the output as it comes, `take-piece` some bytes.
  - `take-error-line` and `take-error-piece` get the same of the error output. With `join-errors`
    they are a fault.
  - What a function takes is missing in the outcome. An output that none takes may have 100 MB.
- `(outcome-code outcome)` gives the exit code, or NIL if a signal ended the program.
- `(outcome-signal outcome)` gives that signal, or NIL.
- `(outcome-output outcome)` and `(outcome-errors outcome)` give the two outputs.
- `(outcome-timed-out outcome)` says whether the time ran out.
- `(has-succeeded outcome)` says whether the exit code is 0.
- `(with-program (program words options...) body...)` binds a running program with an open input and
  ends it with the body. It takes the options of `run-program` without `form`.
- `(send-input program input)` sends a text or bytes.
- `(close-input program)` ends the input.
- `(read-output-line program &key seconds)` gives the next line, or NIL at the end. It is a fault if
  none comes in time.
- `(read-output-piece program &key seconds)` gives the bytes that are there, none if the time is
  over, or NIL at the end.
- `(finish-program program &key form)` closes the input, waits for the end and gives the outcome.
- `(program-id program)` gives the process number.
- `(start-program words options...)` starts a program without a body around it.
- `(end-program program)` ends such a program and all it started.

What a program leaves running in its session ends with it. A child in a session of its own lives on.

## Jobs

- `(run-jobs function items &key jobs minutes on-fault)` gives the results in the order of the
  items.
  - `jobs` is how many run at a time, else the number in `JOBS`, else 4.
  - After `minutes` no job starts, and the list ends with the last that did. 0 is no limit.
  - `on-fault` gets the item and the fault and gives the result. Without it all jobs run, and then
    one error names each that failed.
  - A job runs in a thread, which sees the global value of a special variable. Hand it what it
    needs.
- `(count-default-jobs)` gives the number in `JOBS`, or 4.
- `(fault-message fault)` gives what the fault says, and `(fault-frames fault)` where it happened.
- `(describe-fault fault)` gives both as one text.
- `(fault-p thing)` says whether it is a fault.

## Counting

- `(check-all check items &key jobs name)` runs the check for each item and gives a tally. The check
  gives NIL or a text that says what is wrong, and a fault counts as wrong. `name` is a function
  that gives the name of an item.
- `(report-tally tally words)` prints the last line, `12 of 12` and the words, and gives the exit
  code. It is 0 only if something was counted and nothing failed.
- `(make-tally)` gives an empty tally.
- `(count-good tally &optional line)` counts what passed, and prints `ok` and the line if there is
  one.
- `(count-bad tally line)` counts what failed, and prints `FAIL` and the line.
- `(tally-good tally)` and `(tally-bad tally)` give the counts.
- `(print-line control arguments...)` prints a line whole, also from a job. The arguments are those
  of `format`, and without any the text prints as it is.

## Files and folders

- `(with-work-folder (folder &key parent) body...)` binds an empty folder in `build/test_runs`,
  which goes away at the end, also after a fault or Ctrl C.
- `(read-text path)` and `(read-bytes path)` give a whole file. A text has to be UTF-8.
- `(write-text path text)` and `(write-bytes path bytes)` replace a file, and make missing folders.
- `(append-text path text)` adds to the end of a file.
- `(copy-file source target)` copies a file with its right to run.
- `(copy-folder source target &key except)` copies a tree into a folder, without the names that
  match one of the patterns.
- `(has-same-bytes one two)` compares two files.
- `(list-files folder &key pattern is-deep)` gives the files as paths from the folder on. In the
  pattern `*` stands for any characters and `?` for one. With `is-deep` it goes into the folders.
- `(list-folders folder &key pattern is-deep)` does the same for folders.
- `(match-name pattern name)` says whether a name fits such a pattern.
- `(make-folder path)` makes a folder and those above it.
- `(delete-path path)` deletes a file, a link or an empty folder.
- `(delete-folder folder)` deletes a folder with all in it.
- `(is-file path)` and `(is-folder path)` say what stands there.
- `(join-path first parts...)` puts slashes between the parts.
- `(base-name path &optional ending)` gives the last part, without the ending if it has it.
- `(folder-of path)` gives the path without its last part.
- `(real-path path)` gives the full path without links. Something has to stand there.

## Texts

- `(split-lines text)` gives the lines, `(split-words text)` what stands between spaces.
- `(split-text text separator)` gives the pieces, empty ones too.
- `(join-texts texts &optional separator)` joins them.
- `(starts-with part text)`, `(ends-with part text)` and `(contains part text)` look for a part.
- `(count-places part text)` counts how often a part stands in the text.
- `(replace-text text old new)` replaces every place.
- `(replace-once text old new)` replaces the only place, and is a fault if there is another count.
- `(cut-text text most)` gives the first characters, at most so many.
- `(cut-ending ending text)` gives the text without the ending, if it has it.
- `(describe-difference wanted got)` gives a line on the first line that differs, or NIL.
- `(decode-text bytes)` and `(encode-text text)` go from UTF-8 and to it.

## Messages of the compiler

- `(read-messages printed)` gives the errors and warnings in what the compiler printed.
- `(message-kind message)` gives `error` or `warning`, `(message-code message)` such as `V0101`,
  `(message-words message)` the rest of the line, and `(message-place message)` such as
  `src/main.ves:1` or NIL.

## Random numbers

They are those of Python for the same seed, if the calls come in the same order.

- `(make-chance seed)` is `random.Random(seed)`, for a whole number or a text.
- `(draw-fraction chance)` is `random()`.
- `(draw-bits chance count)` is `getrandbits(count)`.
- `(draw-bytes chance size)` is `randbytes(size)`.
- `(draw-below chance limit)` is `randrange(limit)`.
- `(draw-range chance first limit &optional step)` is `randrange(first, limit, step)`.
- `(draw-inclusive chance first last)` is `randint(first, last)`.
- `(choose chance items)` is `choice(items)`.
- `(choose-many chance items count &optional weights)` is `choices(items, weights, k=count)`. A
  weight is a whole number or a double float such as `0.5d0`.
- `(choose-some chance items count)` is `sample(items, count)`.
- `(shuffle chance items)` is `shuffle(items)`, and gives a new list or vector.

## Regular expressions, in the package `ves-base/patterns`

A match is a list of the whole text and its groups, NIL for a group that took no part.

- `(find-match pattern text)` is `re.search`.
- `(match-whole pattern text)` is `re.fullmatch`.
- `(find-matches pattern text)` is `re.finditer`, as a list.
- `(replace-matches pattern text new)` is `re.sub`. `new` is a text that is taken as it is, or a
  function that gets a match.
- `(split-at-matches pattern text)` is `re.split` for a pattern without groups.
- `(quote-pattern text)` is `re.escape`.

## JSON, in the package `ves-base/json`

- `(parse-json source)` reads a text or bytes. An object becomes a hash table, a list a vector,
  false NIL, true T and null the symbol `null`.
- `(print-json value &key is-pretty)` gives the text of such a value. An empty list is `#()`.
- `(make-json-object names-and-values...)` gives an object that prints in this order.
- `(find-json value steps...)` goes to an inner value by names and indexes, and says as its second
  value whether it is there.
