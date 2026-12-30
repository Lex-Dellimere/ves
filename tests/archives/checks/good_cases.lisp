;;;; The C sources of the archives that the compiler has to link as GNU ld does.

(in-package :ves-archives)

(defun glue (&rest pieces)
  "The pieces of one C text."
  (apply #'concatenate 'string pieces))

(defun make-case (name flags &rest sources)
  "A name, its flags and its sources, each a list of the file and the text."
  (list name flags sources))

(defparameter *common* (append *plain* '("-fcommon")))

(defparameter *shared-in-cpp*
  "struct Kept { static unsigned next() { static unsigned n = 7; return n += 3; } };
inline unsigned total = 100;
template <class T> T held = 5;
")

(defparameter *grouped*
  (glue "__asm__(\".section .data.kept,\\\"awG\\\",%progbits,kept,comdat\\n.globl kept\\n\""
        " \".balign 4\\nkept: .long 50\\n.text\\n\"); extern unsigned kept; "))

(defparameter *hook*
  "__attribute__((weak, noinline)) uint32_t hook(uint32_t v) { return v + 2; }")

(defparameter *count-of-first*
  (glue "__attribute__((weak)) unsigned count = 100;"
        " unsigned vendor_first(unsigned v) { return count += v; }"))

(defparameter *count-of-second*
  (glue "__attribute__((weak)) unsigned count = 100;"
        " unsigned vendor_second(unsigned v) { return count += v; }"))

(defparameter *plain-count-of-first*
  "unsigned count; unsigned vendor_first(unsigned v) { return count += v; }")

(defun list-symbol-cases ()
  (list
   (make-case
    "pulls_more_members" *plain*
    (list "a.c" (write-both "uint32_t helper(uint32_t);" "return helper(value) + 1;"))
    (list "b.c" (glue "unsigned further(unsigned);"
                      " unsigned helper(unsigned v) { return further(v) * 3; }"))
    (list "c.c" "static unsigned kept = 9; unsigned further(unsigned v) { return kept += v; }")
    (list "d.c" "void missing(void); void nobody_calls(void) { missing(); }"))
   (make-case
    "common_symbols" *common*
    (list "a.c" (write-both "uint32_t shared; void add(uint32_t);"
                            "add(value); return shared;"
                            "shared += value; return shared;"))
    (list "b.c" "unsigned shared; void add(unsigned v) { shared += v * 100; }"))
   (make-case
    "common_beside_a_value" *common*
    (list "a.c" (write-both "uint32_t shared; void add(uint32_t);" "add(value); return shared;"))
    (list "b.c" "unsigned shared = 40; void add(unsigned v) { shared += v; }"))))

(defun list-weak-cases ()
  (list
   (make-case
    "weak_kept" *plain*
    (list "a.c" (write-both *hook* "return hook(value);")))
   (make-case
    "weak_beside_strong" *plain*
    (list "a.c" (write-both (format nil "~A~%uint32_t other(uint32_t);" *hook*)
                            "return hook(value);"
                            "return other(value);"))
    (list "b.c" (glue "unsigned hook(unsigned v) { return v * 50; }"
                      " unsigned other(unsigned v) { return v; }")))
   (make-case
    "weak_and_absent" *plain*
    (list "a.c" (write-both "__attribute__((weak)) uint32_t maybe(uint32_t);"
                            "return maybe ? maybe(value) : value + 70;")))
   (make-case
    "weak_and_loaded" *plain*
    (list "a.c" (write-both (glue "__attribute__((weak)) uint32_t maybe(uint32_t);"
                                  " uint32_t other(uint32_t);")
                            "return maybe ? maybe(value) : value + 70;"
                            "return other(value);"))
    (list "b.c" (glue "unsigned maybe(unsigned v) { return v * 9; }"
                      " unsigned other(unsigned v) { return v; }")))))

(defun list-weak-value-cases ()
  (list
   (make-case
    "weak_value_in_two_members" *plain*
    (list "a.c" *count-of-first*)
    (list "b.c" *count-of-second*))
   (make-case
    "common_over_weak" *common*
    (list "a.c" *plain-count-of-first*)
    (list "b.c" *count-of-second*))
   (make-case
    "common_brings_a_value" *common*
    (list "a.c" (glue *plain-count-of-first*
                      " unsigned vendor_second(unsigned v) { return v; }"))
    (list "b.c" "unsigned count = 300;"))
   (make-case
    "common_brings_no_function" *common*
    (list "a.c" (glue "unsigned hook; unsigned vendor_first(unsigned v) { return hook += v; }"
                      " unsigned vendor_second(unsigned v) { return v; }"))
    (list "b.c" "unsigned hook(unsigned v) { return v; }"))
   (make-case
    "strong_value_that_comes_later" *plain*
    (list "a.c" *count-of-first*)
    (list "b.c" (glue "extern unsigned other(unsigned);"
                      " unsigned vendor_second(unsigned v) { return other(v); }"))
    (list "c.c" "unsigned count = 5000; unsigned other(unsigned v) { return count += v; }"))))

(defun list-strong-cases ()
  (list
   (make-case
    "first_of_two_strong" *plain*
    (list "a.c" (write-both "uint32_t helper(uint32_t);" "return helper(value) + 1;"))
    (list "b.c" "unsigned helper(unsigned v) { return v * 3; }")
    (list "c.c" "unsigned helper(unsigned v) { return v * 4; }"))
   (make-case
    "strong_that_nothing_brings" *plain*
    (list "a.c" (glue "__attribute__((weak, noinline)) unsigned hook(unsigned v) { return v + 1; }"
                      " unsigned vendor_first(unsigned v) { return hook(v); }"
                      " unsigned vendor_second(unsigned v) { return v; }"))
    (list "b.c" "unsigned hook(unsigned v) { return v * 100; }"))
   (make-case
    "weak_reference_beside_two" *plain*
    (list "a.c" (glue "__attribute__((weak)) unsigned hook(unsigned);"
                      " unsigned vendor_first(unsigned v) { return hook ? hook(v) : 75; }"))
    (list "b.c" (glue "__attribute__((weak)) unsigned hook(unsigned v) { return v * 2; }"
                      " unsigned vendor_second(unsigned v) { return v + 1; }"))
    (list "c.c" "unsigned hook(unsigned v) { return v * 1000; }"))
   (make-case
    "weak_reference_to_an_address" *plain*
    (list "a.c" (glue "extern char limit[];"
                      " unsigned vendor_first(unsigned v) { return (unsigned)(long)limit + v; }"))
    (list "b.c" (glue "extern char limit[] __attribute__((weak));"
                      " unsigned vendor_second(unsigned v) { return (unsigned)(long)limit + v; }"))
    (list "c.c" "__asm__(\".globl limit\\nlimit = 0x1230\\n\");"))
   (make-case
    "static_names_that_are_equal" *plain*
    (list "a.c" (glue "static unsigned count = 100;"
                      " unsigned vendor_first(unsigned v) { return count += v; }"))
    (list "b.c" (glue "static unsigned count = 700;"
                      " unsigned vendor_second(unsigned v) { return count += v; }")))))

(defun list-section-cases ()
  (list
   (make-case
    "inline_values_of_cpp" (append *plain* '("-fno-exceptions"))
    (list "a.cpp" (glue *shared-in-cpp*
                        "extern \"C\" unsigned vendor_first(unsigned v)"
                        " { total += v; held<unsigned> += v; return Kept::next() + total; }"))
    (list "b.cpp" (glue *shared-in-cpp*
                        "extern \"C\" unsigned vendor_second(unsigned v)"
                        " { total += v; held<unsigned> += v;"
                        " return held<unsigned> * 9 + Kept::next(); }")))
   (make-case
    "strong_names_in_groups" *plain*
    (list "a.c" (glue *grouped* "unsigned vendor_first(unsigned v) { return kept += v; }"))
    (list "b.c" (glue *grouped* "unsigned vendor_second(unsigned v) { return kept += v; }")))
   (make-case
    "position_independent" '("-O2" "-ffreestanding" "-fPIC")
    (list "a.c" (write-both "extern uint32_t far; extern uint32_t (*step)(uint32_t);"
                            "far += value; return step(far);"))
    (list "b.c" (glue "unsigned far = 3; static unsigned twice(unsigned v) { return v * 2; }"
                      " unsigned (*step)(unsigned) = twice;")))
   (make-case
    "own_section_each" (append *plain* '("-ffunction-sections" "-fdata-sections"))
    (list "a.c" (write-both "void absent(void); void unused(void) { absent(); }"
                            "return value * 8;")))))

(defun list-code-cases ()
  (list
   (make-case
    "vectors_and_floats_inside" '("-O3" "-ffreestanding" "-fno-pic")
    (list "a.c" (write-both
                 "static uint32_t held[64];"
                 (glue "for (int i = 0; i < 64; i++) held[i] += value * i; uint32_t t = 0;"
                       " for (int i = 0; i < 64; i++) t += held[i]; return t;")
                 (glue "double d = value; for (int i = 0; i < 9; i++) d = d * 1.5 + 0.25;"
                       " return (uint32_t)d;"))))
   (make-case
    "switch_table" *plain*
    (list "a.c" (write-both
                 (glue "uint32_t f(uint32_t v) { switch (v) { case 0: return 9; case 1: return 4;"
                       " case 2: return 77; case 3: return v * v; case 4: return 1;"
                       " case 5: return 31; case 6: return v + 90; case 7: return 1234;"
                       " default: return 5; } }")
                 "return f(value);"
                 "return f(value + 9);")))
   (make-case
    "large_alignment" *plain*
    (list "a.c" (write-both
                 (glue "_Alignas(1024) static uint32_t held[4];"
                       " _Alignas(2048) uint32_t set[2] = {5, 6};")
                 (glue "held[1] += value; return ((uintptr_t)held & 1023)"
                       " + ((uintptr_t)set & 2047) + held[1] + set[1];"))))))

(defun make-float-case ()
  (make-case
   "float_unit_inside" '("-O3" "-ffreestanding" "-mfloat-abi=softfp" "-mfpu=fpv4-sp-d16")
   (list "a.c" (write-both
                "static float held[16];"
                (glue "for (int i = 0; i < 16; i++) held[i] += value * 1.5f + i; float t = 0;"
                      " for (int i = 0; i < 16; i++) t += held[i]; return (uint32_t)t;")
                (glue "float d = value; for (int i = 0; i < 9; i++) d = d * 1.5f + 0.25f;"
                      " return (uint32_t)d;")))))

(defun list-good-cases ()
  "The cases of the target, in the order in which they run."
  (let ((cases (append (list-symbol-cases)
                       (list-weak-cases)
                       (list-weak-value-cases)
                       (list-strong-cases)
                       (list-section-cases)
                       (list-code-cases))))
    (when (is-arm)
      (setf cases (remove-if (lambda (one)
                               (member (first one)
                                       '("position_independent" "vectors_and_floats_inside")
                                       :test #'string=))
                             cases)))

    (if (and (is-arm) (not (is-small)))
        (append cases (list (make-float-case)))
        cases)))

(defun find-good-case (name)
  (assoc name (list-good-cases) :test #'string=))
