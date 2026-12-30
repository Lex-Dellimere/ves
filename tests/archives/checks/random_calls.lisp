;;;; Functions with parameters and results of random types, and a program that calls them.

(in-package :ves-archives)

(defparameter *kinds*
  '(("u8" . "uint8_t") ("i8" . "int8_t") ("u16" . "uint16_t") ("i16" . "int16_t")
    ("u32" . "uint32_t") ("i32" . "int32_t") ("u64" . "uint64_t") ("i64" . "int64_t")))

(defparameter *clobbered*
  (if (is-arm)
      "\"r0\", \"r1\", \"r2\", \"r3\", \"r12\""
      (glue "\"rax\", \"rcx\", \"rdx\", \"rsi\", \"rdi\", \"r8\", \"r9\", \"r10\", \"r11\","
            " \"xmm0\", \"xmm1\", \"xmm15\"")))

(defstruct drawn-function
  number
  name
  takes
  gives
  calls)

(defstruct drawn-call
  used
  place
  factor)

(defun name-in-c (kind)
  (cdr (assoc kind *kinds* :test #'string=)))

(defun list-kinds ()
  "The kinds that the target passes to C."
  (remove-if (lambda (kind) (and (is-arm) (ends-with "64" kind)))
             (mapcar #'car *kinds*)))

(defun draw-call (chance takes)
  (let* ((used (loop repeat (length takes)
                     collect (draw-below chance 8)))
         (place (draw-below chance 8))
         (factor (logior (draw-range chance 1 (expt 2 32)) 1)))
    (make-drawn-call :used used :place place :factor factor)))

(defun draw-function (chance number kinds)
  (let* ((takes (loop repeat (draw-range chance 0 13)
                      collect (choose chance kinds)))
         (gives (choose chance kinds))
         (calls (loop repeat 2
                      collect (draw-call chance takes))))
    (make-drawn-function :number number
                         :name (format nil "made_~D" number)
                         :takes takes
                         :gives gives
                         :calls calls)))

(defun write-c-head (function)
  (format nil "~A ~A(~:[void~;~:*~{~A~^, ~}~])"
          (name-in-c (drawn-function-gives function))
          (drawn-function-name function)
          (loop for kind in (drawn-function-takes function)
                for place from 0
                collect (format nil "~A v~D" (name-in-c kind) place))))

(defun write-c-function (function)
  "A function that mixes its arguments and spoils the registers that a call may spoil."
  (format nil "~A { uint64_t h = ~D; volatile _Alignas(8) uint64_t place = 0;~{~A~} ~
               h += (uintptr_t)&place & 7; __asm__ volatile(\"\" ::: ~A, \"memory\"); ~
               return (~A)h; }"
          (write-c-head function)
          (drawn-function-number function)
          (loop for place below (length (drawn-function-takes function))
                collect (format nil " h = h * 31 + (uint64_t)(int64_t)v~D;" place))
          *clobbered*
          (name-in-c (drawn-function-gives function))))

(defun write-made-code (functions)
  (format nil "#include <stdint.h>~%~{~A~^~%~}~%" (mapcar #'write-c-function functions)))

(defun write-declaration (function)
  (format nil "    ~A(~{~A~^, ~}) = ~A $ {~%        stack 256~%    }~%"
          (drawn-function-name function)
          (loop for kind in (drawn-function-takes function)
                for place from 0
                collect (format nil "v~D: ~A" place kind))
          (drawn-function-gives function)))

(defun write-ves-call (function call index)
  (let ((made (format nil "next_~D" index))
        (place (drawn-call-place call)))
    (format nil (glue "        ~A = wrap(validate(~A(~{~A~^, ~})), u64)~%"
                      "        held[~D] = (held[~D] *% ~D) +% ~A~%"
                      "        Show::unsigned(out, held[~D])~%"
                      "        Show::line(out)~%")
            made
            (drawn-function-name function)
            (loop for from in (drawn-call-used call)
                  for kind in (drawn-function-takes function)
                  collect (format nil "wrap(held[~D], ~A)" from kind))
            place place (drawn-call-factor call) made
            place)))

(defun write-c-call (function call)
  (let ((place (drawn-call-place call)))
    (format nil "held[~D] = held[~D] * ~Dull + (uint64_t)(int64_t)~A(~{~A~^, ~}); ~
                 printf(\"%llu \\n\", (unsigned long long)held[~D]);"
            place place (drawn-call-factor call)
            (drawn-function-name function)
            (loop for from in (drawn-call-used call)
                  for kind in (drawn-function-takes function)
                  collect (format nil "(~A)held[~D]" (name-in-c kind) from))
            place)))

(defun write-ves-calls (functions)
  (let ((index -1))
    (loop for function in functions
          nconc (loop for call in (drawn-function-calls function)
                      collect (write-ves-call function call (incf index))))))

(defun write-calling-program (functions starts is-hiding)
  "The program in Ves. With a secret it keeps one value across all the calls."
  (format nil "extern c \"libvendor.a\" {~%~{~A~^~%~}}~%~%reactor Main {~%    ~
               owns out: Stdout = stdout~%~%    on start {~%        ~
               var held: [u64; 8] = [~{~D~^, ~}]~%~A~{~A~}~A        ~
               Linux::exit(0)~%    }~%}~%"
          (mapcar #'write-declaration functions)
          starts
          (if is-hiding
              (format nil "        hidden: secret u64 = held[1] *% 3~%")
              "")
          (write-ves-calls functions)
          (if is-hiding
              (format nil "        Show::unsigned(out, declassify(hidden))~%")
              "")))

(defun write-comparing-source (functions starts is-hiding)
  (format nil "#include <stdint.h>~%#include <stdio.h>~%~{~A~^~%~}~%~
               int main(void) { uint64_t held[8] = {~{~Dull~^, ~}}, hidden = held[1] * 3;~%~
               ~{~A~^~%~}~A}~%"
          (loop for function in functions
                collect (format nil "~A;" (write-c-head function)))
          starts
          (loop for function in functions
                nconc (loop for call in (drawn-function-calls function)
                            collect (write-c-call function call)))
          (if is-hiding
              "printf(\"%llu \", (unsigned long long)hidden);"
              "")))

(defun check-random-program (seed)
  (let* ((chance (make-chance seed))
         (kinds (list-kinds))
         (functions (loop for number below 24
                          collect (draw-function chance number kinds)))
         (starts (loop repeat 8
                       collect (draw-below chance (expt 2 64))))
         (name (format nil "random_~D" seed))
         (folder (prepare-folder name)))
    (write-main folder (write-calling-program functions starts (oddp seed)))
    (write-text (path-in folder "compare.c")
                (write-comparing-source functions starts (oddp seed)))
    (replace-listed folder (format nil "~{~A~^, ~}" (mapcar #'drawn-function-name functions)))

    (write-archive folder (compile-sources folder
                                           (list (list "made.c" (write-made-code functions)))
                                           *plain*))
    (build-and-compare name folder)

    (unless (environment-text "KEEP")
      (delete-folder folder))))

(defun run-random-calls (count first)
  (loop for seed from first below (+ first count)
        do (check-random-program seed))

  (print-line "random calls: ~D programs of 24 functions from seed ~D on ~A"
              count first *target*))
