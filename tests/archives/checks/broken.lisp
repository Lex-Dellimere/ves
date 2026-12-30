;;;; Archives that are broken or hold what the compiler refuses.

(in-package :ves-archives)

(defun list-two-sources ()
  (list (list "a.c" (write-both "uint32_t helper(uint32_t);" "return helper(value) + 1;"))
        (list "b.c" "unsigned helper(unsigned v) { return v * 3; }")))

(defun join-mark (mark data)
  (concatenate '(vector (unsigned-byte 8)) (encode-text mark) (subseq data 8)))

(defun cut-data (data end)
  (subseq data 0 end))

(defun list-broken-container ()
  (list
   (list "wrong_mark" (lambda (data) (join-mark (format nil "!<arcs>~%") data))
         "does not begin as an ar archive")
   (list "thin" (lambda (data) (join-mark (format nil "!<thin>~%") data))
         "is a thin archive")
   (list "empty" (lambda (data) (cut-data data 0)) "does not begin as an ar archive")
   (list "mark_alone" (lambda (data) (cut-data data 8)) "defines no function vendor_")
   (list "cut_in_a_header" (lambda (data) (cut-data data (- (find-first-object data) 30)))
         "broken header")
   (list "cut_in_a_member" (lambda (data) (cut-data data (+ (find-first-object data) 100)))
         "is cut short")))

(defun list-broken-relocations ()
  (list
   (list "relocation_outside" (lambda (data) (change-relocation data 0 8 (ash 1 40)))
         "a relocation that lies outside its section")
   (list "relocation_at_the_end"
         (lambda (data) (change-relocation data 0 8 (- (ash 1 64) 2)))
         "a relocation that lies outside its section")
   (list "relocation_to_no_symbol" (lambda (data) (change-relocation data 12 4 #xFFFF))
         "a relocation to a symbol it does not hold")
   (list "relocation_unknown" (lambda (data) (change-relocation data 8 4 200)) "of type 200")))

(defun list-broken-objects ()
  (list
   (list "sections_outside" (lambda (data) (change-object data 40 8 (ash 1 63)))
         "a section table that lies outside it")
   (list "section_outside" (lambda (data) (change-section data 1 32 8 (ash 1 62)))
         "a section that lies outside it")
   (list "symbols_uneven" (lambda (data) (change-section data 2 56 8 7)) "a broken symbol table")
   (list "names_elsewhere" (lambda (data) (change-section data 2 40 4 1))
         "no names for its symbols")
   (list "other_processor" (lambda (data) (change-object data 18 2 40)) "another processor")
   (list "a_linked_file" (lambda (data) (change-object data 16 2 2)) "is a linked file")))

(defun list-broken ()
  "A name, what spoils the archive and what the message says."
  (append (list-broken-container) (list-broken-relocations) (list-broken-objects)))

(defun list-refused ()
  "A name, its sources, the flags and what the message says."
  (list
   (list "slim_objects"
         (list (list "a.c" (write-both "" "return value;")))
         (append *plain* '("-flto"))
         "a.o of libvendor.a was compiled with -flto and holds no machine code")
   (list "two_brought_in_with_one_name"
         (list (list "a.c" (write-both "uint32_t helper(uint32_t); uint32_t further(uint32_t);"
                                       "return helper(value) + 1;"
                                       "return further(value);"))
               (list "b.c" "unsigned helper(unsigned v) { return v * 3; }")
               (list "c.c" (glue "unsigned further(unsigned v) { return v + 6; }"
                                 " unsigned helper(unsigned v) { return v * 4; }")))
         *plain*
         "helper is defined by b.o of libvendor.a and by c.o of libvendor.a")
   (list "wants_libc"
         (list (list "a.c" (write-both
                            (glue "void *memcpy(void *, const void *, unsigned long);"
                                  " static char room[999];")
                            "memcpy(room, &room[value], value * 9); return room[1];")))
         *plain*
         "a.o of libvendor.a needs memcpy")
   (list "code_before_main"
         (list (list "a.c" (write-both
                            (glue "static uint32_t k; __attribute__((constructor)) void f(void)"
                                  " { k = 5; }")
                            "return k;")))
         *plain*
         ".init_array")
   (list "per_thread"
         (list (list "a.c" (write-both "static _Thread_local uint32_t k;" "return k += value;")))
         *plain*
         "keeps a value for each thread")
   (list "no_such_function"
         '(("a.c" "unsigned vendor_first(unsigned v) { return v; }"))
         *plain*
         "defines no function vendor_second")
   (list "a_value_for_a_function"
         (list (list "a.c" (glue "unsigned vendor_first = 4;"
                                 " unsigned vendor_second(unsigned v) { return v; }")))
         *plain*
         "holds no code under the name vendor_first")))

(defun prepare-two (name &optional (sources (list-two-sources)) (flags *plain*))
  (let ((folder (prepare-folder name)))
    (write-archive folder (compile-sources folder sources flags))

    folder))

(defun spoil-archive (folder spoil)
  (let ((path (path-in folder "libvendor.a")))
    (write-bytes path (funcall spoil (read-bytes path)))))

(defun check-spoiled-archive (name spoil message)
  (when (is-wanted name)
    (let ((folder (prepare-two name)))
      (spoil-archive folder spoil)
      (expect-refusal name folder message))))

(defun check-unreadable-files ()
  (when (is-wanted "no_file")
    (expect-refusal "no_file" (prepare-folder "no_file") "and that file can't be read"))

  (when (is-wanted "an_empty_block_with_no_file")
    (let ((folder (prepare-two "an_empty_block_with_no_file")))
      (write-main folder (format nil "extern c \"libmore.a\" {~%}~%~%~A" (read-main folder)))
      (expect-refusal "an_empty_block_with_no_file" folder
                      "this names libmore.a, and that file can't")))

  (when (is-wanted "no_plain_file")
    (let* ((folder (prepare-folder "no_plain_file"))
           (path (path-in folder "libvendor.a")))
      (sb-posix:mkfifo path #o666)
      (expect-refusal "no_plain_file" folder "and that file can't be read")

      (delete-path path)
      (make-folder path)
      (expect-refusal "no_plain_file, a folder" folder "and that file can't be read"))))

(defun check-text-member ()
  (when (is-wanted "a_text_member")
    (let* ((folder (prepare-folder "a_text_member"))
           (objects (compile-sources folder (list-two-sources) *plain*)))
      (write-text (path-in folder "notes.txt")
                  (format nil "~{~A~}" (make-list 40 :initial-element "notes ")))
      (write-archive folder (append objects '("notes.txt")))
      (expect-refusal "a_text_member" folder "notes.txt of libvendor.a is no ELF object"))))

(defun check-lying-index ()
  (when (is-wanted "index_that_lies")
    (let* ((folder (prepare-two "index_that_lies"))
           (program (path-in folder "build/program")))
      (build-project folder)

      (let ((right (read-bytes program)))
        (spoil-archive folder #'spoil-index)

        (let ((made (build-project folder)))
          (count-result "index_that_lies"
                        (equalp (read-bytes program) right)
                        (outcome-errors made)))))))

(defun check-broken-archives ()
  (loop for (name spoil message) in (list-broken)
        do (check-spoiled-archive name spoil message))

  (loop for (name sources flags message) in (list-refused)
        do (when (is-wanted name)
             (expect-refusal name (prepare-two name sources flags) message)))

  (check-unreadable-files)
  (check-text-member)
  (check-lying-index))

(defun change-arm-relocation (data size value)
  "Changes the first relocation of the first object of Arm, from its byte at size on."
  (let ((table (section-place-offset (find-section data 9))))
    (if (= size 4)
        (change-number data table 4 value)
        (change-number data (+ table 4) 1 value))))

(defun list-broken-on-arm ()
  (list
   (list "relocation_outside" (lambda (data) (change-arm-relocation data 4 #xFFFFFFFE))
         "a relocation that lies outside its section")
   (list "relocation_unknown" (lambda (data) (change-arm-relocation data 1 200)) "of type 200")
   (list "cut_in_a_member" (lambda (data) (cut-data data (+ (find-first-object data) 100)))
         "is cut short")
   (list "other_processor" (lambda (data) (change-object data 18 2 62)) "another processor")))

(defun check-made-for-core (name core source message)
  "Compiles one source for other core flags and expects the message."
  (when (is-wanted name)
    (let ((folder (prepare-folder name)))
      (let ((*core* core))
        (write-archive folder (compile-sources folder (list (list "a.c" source)) *plain*)))

      (expect-refusal name folder message))))

(defun check-larger-cores ()
  "A Cortex-M0 runs nothing that was made for a larger core, or for one that no file names."
  (loop for (name core) in '(("made_for_a_cortex_m3" ("-mcpu=cortex-m3"))
                             ("made_for_a_cortex_m4" ("-mcpu=cortex-m4" "-mfloat-abi=soft"))
                             ("made_for_a_cortex_m23" ("-mcpu=cortex-m23"))
                             ("made_for_another_profile" ("-mcpu=cortex-a9")))
        do (check-made-for-core name
                                (append core '("-mthumb"))
                                (write-both "" "return value + 1;")
                                "for another core"))

  (when (is-wanted "made_for_no_core")
    (let* ((folder (prepare-folder "made_for_no_core"))
           (source (write-both "" "return value + 1;"))
           (objects (compile-sources folder (list (list "a.c" source)) *plain*)))
      (run-command (append (list (name-tool "objcopy") "--remove-section=.ARM.attributes")
                           objects)
                   folder)
      (write-archive folder objects)
      (expect-refusal "made_for_no_core" folder "does not say for which core it was built"))))

(defun check-other-cores ()
  (check-made-for-core "old_arm_code"
                       '("-mcpu=cortex-r4" "-mthumb")
                       (write-both
                        (glue "static __attribute__((noinline, target(\"arm\")))"
                              " uint32_t old(uint32_t v) { return v ^ 5; }")
                        "return old(value);")
                       "holds Arm code")

  (loop for (name core message)
          in '(("made_for_a_newer_core" ("-mcpu=cortex-m33" "-mfloat-abi=soft")
                "for another core")
               ("made_for_another_profile" ("-mcpu=cortex-a9") "for another core")
               ("made_for_double_floats"
                ("-mcpu=cortex-m7" "-mfpu=fpv5-d16" "-mfloat-abi=softfp")
                "uses a float unit that the target does not have"))
        do (check-made-for-core name
                                (append core '("-mthumb"))
                                (write-both "" "return value + 1;")
                                message)))

(defun check-broken-on-arm ()
  (loop for (name spoil message) in (list-broken-on-arm)
        do (check-spoiled-archive name spoil message))

  (if (is-small)
      (check-larger-cores)
      (check-other-cores))

  (when (is-wanted "wants_the_library_of_gcc")
    (let* ((source (write-both "" "volatile double d = value; return (uint32_t)(d * 3.5);"))
           (folder (prepare-two "wants_the_library_of_gcc" (list (list "a.c" source)))))
      (expect-refusal "wants_the_library_of_gcc" folder "a.o of libvendor.a needs __aeabi_"))))
