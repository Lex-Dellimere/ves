;;;; Programs that have to link and print what the same calls from C print.

(in-package :ves-archives)

(defun check-words ()
  (when (is-wanted "words")
    (let ((folder (prepare-folder "words" "words")))
      (write-archive folder (compile-sources folder '(("words.c" nil)) *plain*))

      (when (is-small)
        (add-library-of-gcc folder))

      (build-and-compare "words" folder)

      (let ((names (outcome-output
                    (run-command (list (name-tool "nm") "build/program") folder))))
        (count-result "names_of_c_functions"
                      (and (contains (format nil " t vendor_crc~%") names)
                           (contains (format nil " t twice~%") names))
                      names))))

  (when (and (is-arm) (not (is-small)) (is-wanted "numbers_in_the_code"))
    (let ((folder (prepare-folder "numbers_in_the_code" "words")))
      (write-archive folder (compile-sources folder
                                             '(("words.c" nil))
                                             (append *plain* '("-mslow-flash-data"
                                                               "-ffunction-sections"))))
      (build-and-compare "numbers_in_the_code" folder))))

(defun check-library-of-gcc ()
  (when (is-wanted "library_of_gcc")
    (let* ((whole (if (is-arm) "uint64_t" "unsigned __int128"))
           (folder (prepare-folder "library_of_gcc"))
           (source (write-both
                    ""
                    (format nil "~A v = value + 1000000000000ull; volatile ~A by = 77; ~
                                 return (uint32_t)(v / by);"
                            whole whole)
                    "volatile double d = value; return (uint32_t)(d * 3.5);")))
      (write-archive folder (compile-sources folder (list (list "a.c" source)) *plain*))
      (add-library-of-gcc folder)
      (build-and-compare "library_of_gcc" folder))))

(defun check-library-of-newlib ()
  (when (and (is-arm) (is-wanted "library_of_newlib"))
    (let ((folder (prepare-folder "library_of_newlib"))
          (source (write-both
                   (format nil "#include <string.h>~%static char room[200];~%~
                                int strncasecmp(const char *, const char *, size_t);")
                   (glue "memset(room, value, 150); memcpy(room + 10, \"abcdefghijkl\", 12);"
                         " memmove(room + 11, room + 10, value * 3);"
                         " return strlen(room + 10) + room[12];")
                   "return strncasecmp(\"Radio\", \"rADIo\", value) + 40;")))
      (write-archive folder (compile-sources folder (list (list "a.c" source)) *plain*))

      (dolist (name '("libc.a" "libgcc.a"))
        (copy-toolchain-file folder (list (format nil "-print-file-name=~A" name))))

      (write-main folder (format nil "~{extern c \"~A\" {~%}~%~%~}~A"
                                 '("libc.a" "libgcc.a")
                                 (read-main folder)))
      (build-and-compare "library_of_newlib" folder))))

(defun check-calls ()
  (when (and (not (is-arm)) (is-wanted "calls"))
    (let ((folder (prepare-folder "calls" "calls")))
      (write-archive folder (compile-sources folder
                                             '(("unused.c" nil) ("sums.c" nil) ("scale.c" nil))
                                             *plain*))
      (build-and-compare "calls" folder))))

(defun check-good-cases ()
  (loop for (name flags sources) in (list-good-cases)
        do (when (is-wanted name)
             (let ((folder (prepare-folder name)))
               (write-archive folder (compile-sources folder sources flags))
               (build-and-compare name folder)))))

(defun check-two-archives ()
  (when (is-wanted "two_archives")
    (let* ((folder (prepare-folder "two_archives"))
           (sources (list (list "a.c" (glue "unsigned vendor_first(unsigned v) { return v + 3; }"
                                            " unsigned helper(unsigned v) { return v * 7; }"))
                          (list "b.c" (glue "unsigned helper(unsigned);"
                                            " unsigned vendor_second(unsigned v)"
                                            " { return helper(v) + 1; }"))))
           (objects (compile-sources folder sources *plain*)))
      (make-folder (path-in folder "vendor"))
      (write-archive folder (list (first objects)))
      (write-archive folder (rest objects) :name "vendor/libtwo.a")

      (let ((text (read-main folder)))
        (write-main folder
                    (replace-text text
                                  "    vendor_second(value"
                                  (format nil "}~%~%extern c \"vendor/libtwo.a\" {~%~A"
                                          "    vendor_second(value")))
        (expect-output "two_archives" folder (format nil "8 43 10 ~%"))

        (write-main folder text)
        (expect-refusal "two_archives_and_the_wrong_one" folder
                        "libvendor.a defines no function vendor_second")))))

(defun check-no-symbol-index ()
  (when (is-wanted "no_symbol_index")
    (let ((folder (prepare-folder "no_symbol_index")))
      (destructuring-bind (name flags sources) (find-good-case "pulls_more_members")
        (declare (ignore name))

        (write-archive folder (compile-sources folder sources flags) :how "rcS"))

      (let* ((whole (read-bytes (path-in folder "libvendor.a")))
             (made (build-project folder))
             (ran (run-built folder))
             (start (subseq whole 0 (min 80 (length whole)))))
        (count-result "no_symbol_index"
                      (and (not (search (encode-text (format nil "~%/   ")) start))
                           (string= (outcome-output ran) (format nil "43 6 64 ~%")))
                      (format nil "~A~A" (outcome-errors made) (outcome-output ran)))))))

(defun run-right-programs ()
  (check-words)

  (when (is-arm)
    (run-on-the-board))

  (check-library-of-gcc)
  (check-library-of-newlib)

  (when (is-arm)
    (check-toolchain-cases))

  (check-calls)
  (check-good-cases)
  (check-two-archives)

  (loop for (name first-archive) in '(("a_hook_named_by_its_weak_archive" "libvendor.a")
                                      ("a_hook_named_by_its_strong_archive" "libtwo.a"))
        do (when (is-wanted name)
             (check-called-beside-c name first-archive)))

  (when (is-wanted "memory_that_c_keeps")
    (check-lasting-memory))

  (when (is-wanted "many_sections")
    (check-many-sections 6000 2))

  (check-no-symbol-index))
