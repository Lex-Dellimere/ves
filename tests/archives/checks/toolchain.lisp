;;;; Archives beside the libraries of the toolchain that define some of the same names.

(in-package :ves-archives)

(defun write-nano-source ()
  (write-both
   "#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
static uint32_t sum_of(const char *text) {
    uint32_t sum = 7;
    while (*text) sum = sum * 31 + (uint8_t)*text++;
    return sum;
}"
   "char text[90];
    char *part = malloc(20 + value);
    strcpy(part, \"words\");
    int size = snprintf(text, 90, \"%d|%06u|%x|%-8s|%c\", -1234 * (int)value, (unsigned)value,
                        (unsigned)(value * 99999), part, 'A' + (int)value);
    free(part);
    return sum_of(text) + size;"
   "int power;
    double part = frexp(scalbn(sin(value * 0.7) + 2, 9), &power);
    return (uint32_t)(part * 1e9) + power + !isnan(nan(\"\")) + finite(part) * 5;"))

(defparameter *heap-in-c*
  "static char room[20000];
static unsigned used;
void *_sbrk(int size) { used += size; return room + used - size; }
")

(defparameter *no-system-in-c*
  "int _write(int file, const void *from, int size) { return size; }
int _read(int file, void *to, int size) { return 0; }
int _close(int file) { return 0; }
int _fstat(int file, void *facts) { return 0; }
int _isatty(int file) { return 1; }
int _lseek(int file, int to, int from) { return 0; }
void _exit(int code) { for (;;); }
int _kill(int process, int signal) { return 0; }
int _getpid(void) { return 1; }
")

(defun copy-toolchain-file (folder words &key name)
  "Copies the file whose path gcc prints for the words into the folder."
  (let* ((found (run-command (append (list (name-tool "gcc")) *core* words)))
         (path (string-trim '(#\Space #\Newline #\Tab) (outcome-output found))))
    (copy-file path (path-in folder (or name (base-name path))))))

(defun add-library-of-gcc (folder)
  "Names the library in which gcc keeps what the processor can't do, such as a division."
  (copy-toolchain-file folder '("-print-libgcc-file-name") :name "libgcc.a")
  (write-main folder (format nil "extern c \"libgcc.a\" {~%}~%~%~A" (read-main folder))))

(defun check-beside-toolchain (name system libraries)
  "Names libraries of the toolchain that define some of the same names, as gcc -lm -lc does."
  (let* ((folder (prepare-folder name))
         (objects (compile-sources folder
                                   (list (list "a.c" (write-nano-source))
                                         (list "room.c" system))
                                   '("-O2"))))
    (write-archive folder (list (first objects)))
    (write-archive folder (rest objects) :name "libroom.a")

    (dolist (library libraries)
      (copy-toolchain-file folder (list (format nil "-print-file-name=~A" library))))

    (write-main folder (format nil "~A~{~%extern c \"~A\" {~%}~%~}"
                               (read-main folder)
                               (cons "libroom.a" libraries)))

    (build-and-compare name folder
                       (cons "libvendor.a" (remove "libnosys.a" libraries :test #'string=)))))

(defun check-toolchain-cases ()
  (when (is-wanted "nano_beside_math")
    (check-beside-toolchain "nano_beside_math"
                            (glue *heap-in-c* *no-system-in-c*)
                            '("libm.a" "libc_nano.a" "libgcc.a")))

  (when (is-wanted "nosys_beside_nano")
    (check-beside-toolchain "nosys_beside_nano" *heap-in-c*
                            '("libnosys.a" "libm.a" "libc_nano.a" "libgcc.a")))

  (when (is-wanted "nosys_beside_libc")
    (check-beside-toolchain "nosys_beside_libc" *heap-in-c*
                            '("libnosys.a" "libm.a" "libc.a" "libgcc.a"))))
