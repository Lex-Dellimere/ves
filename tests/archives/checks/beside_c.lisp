;;;; A hook that Ves and C both call, and registers that C reads beside a secret.

(in-package :ves-archives)

(defun write-extern-entry (name)
  (format nil "    ~A(value: u32) = u32 $ {~%        stack 128~%    }~%" name))

(defun write-extern-blocks (first-archive)
  "The two extern blocks, with hook in the archive that comes first."
  (let ((blocks (list (cons "libvendor.a" (write-extern-entry "vendor_first"))
                      (cons "libtwo.a" (copy-seq "")))))
    (let ((block (assoc first-archive blocks :test #'string=)))
      (setf (cdr block)
            (format nil "~A~A~A"
                    (cdr block)
                    (if (string= (cdr block) "") "" (string #\Newline))
                    (write-extern-entry "hook"))))

    (loop for archive in (cons first-archive
                               (remove first-archive (mapcar #'car blocks) :test #'string=))
          collect (format nil "extern c \"~A\" {~%~A}~%"
                          archive (cdr (assoc archive blocks :test #'string=))))))

(defparameter *weak-hook*
  (glue "__attribute__((weak, noinline)) unsigned hook(unsigned v) { return v + 1; }"
        " unsigned vendor_first(unsigned v) { return hook(v); }"))

(defun check-called-beside-c (name first-archive)
  "Ves and C call hook, which is weak in libvendor.a and strong in libtwo.a."
  (let* ((folder (prepare-folder name))
         (objects (compile-sources
                   folder
                   (list (list "a.c" *weak-hook*)
                         (list "b.c" "unsigned hook(unsigned v) { return v * 100; }"))
                   *plain*)))
    (write-archive folder (list (first objects)))
    (write-archive folder (rest objects) :name "libtwo.a")

    (let* ((text (read-main folder))
           (main (subseq text (search "reactor Main" text))))
      (setf main (replace-first main "vendor_first(5)" "hook(5)"))
      (setf main (replace-first main "vendor_second(6)" "vendor_first(6)"))
      (write-main folder (join-texts (append (write-extern-blocks first-archive) (list main))
                                     (string #\Newline))))

    (replace-in-file (path-in folder "build.ves") "vendor_second" "hook")

    (let ((compare (path-in folder "compare.c")))
      (write-text compare
                  (replace-text (replace-text (replace-text (read-text compare)
                                                            "vendor_first(5)" "hook(5)")
                                              "vendor_second(6)" "vendor_first(6)")
                                "vendor_second" "hook")))

    (build-and-compare name folder
                       (cons first-archive
                             (remove first-archive '("libvendor.a" "libtwo.a")
                                     :test #'string=)))))

;; A C function that joins every register but its first argument, so 0 means that none held
;; anything.
(defparameter *look-on-x86*
  ".globl vendor_look
vendor_look: xor %eax, %eax
 .irp r, rcx, rdx, rsi, r8, r9, r10, r11, rbx, rbp, r12, r13, r14, r15
 or %\\r, %rax
 .endr
 .irp r, 0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15
 movq %xmm\\r, %rcx
 or %rcx, %rax
 .endr
 ret
")

(defparameter *look-on-arm*
  ".syntax unified
.thumb
.fpu fpv4-sp-d16
.globl vendor_look
.type vendor_look, %function
.thumb_func
vendor_look: movs r0, #0
 .irp r, r1, r2, r3, r4, r5, r6, r7, r8, r9, r10, r11, r12
 orr r0, r0, \\r
 .endr
 .irp r, s0, s1
 vmov r1, \\r
 orr r0, r0, r1
 .endr
 bx lr
")

(defparameter *look-on-small-arm*
  ".syntax unified
.thumb
.globl vendor_look
.type vendor_look, %function
.thumb_func
vendor_look: movs r0, #0
 .irp r, r1, r2, r3, r4, r5, r6, r7
 orrs r0, r0, \\r
 .endr
 .irp r, r8, r9, r10, r11, r12
 mov r1, \\r
 orrs r0, r0, r1
 .endr
 bx lr
")

(defun find-look ()
  (cond ((is-small) *look-on-small-arm*)
        ((is-arm) *look-on-arm*)
        (t *look-on-x86*)))

(defparameter *hiding*
  "extern c \"libvendor.a\" {
    vendor_look(value: u32) = u32 $ {
        stack 128
    }

    vendor_number() = u32 $ {
        stack 128
    }

    vendor_many(
        a: u32,
        b: u32,
        c: u32,
        d: u32,
        e: u32,
        f: u32,
        g: u32,
        h: u32,
        i: u32,
    ) = u32 $ {
        stack 128
    }
}

mixed(key: secret u32, by: u32) = secret u32 {
    first = (key *% by) ^ (key >> 7)
    second = first +% (key *% 3)
    third = second ^ (first << 3)
    seen = validate(vendor_look(by)) +% validate(vendor_many(1, 2, 3, by, 5, 6, 7, 8, 9))
    ((first ^ third) +% second) +% seen
}

reactor Main {
    owns out: Stdout = stdout

    on start {
        key: secret u32 = validate(vendor_number())
        Show::unsigned(out, declassify(mixed(key, 77)))
        Show::unsigned(out, validate(vendor_look(5)))
        Show::unsigned(out, declassify(mixed(key, 78)))
        Show::line(out)
        Linux::exit(0)
    }
}
")

(defun write-hidden-source ()
  (let ((look (join-texts
               (loop for line in (split-lines (find-look))
                     collect (format nil "__asm__(\"~A\\n\");" (replace-text line "\\" "\\\\")))
               (string #\Newline))))
    (format nil "~A~%~A~%~A~%"
            "unsigned vendor_number(void) { return 0x89ABCDEF; }"
            (glue "unsigned vendor_many(unsigned a, unsigned b, unsigned c, unsigned d, unsigned e,"
                  " unsigned f, unsigned g, unsigned h, unsigned i) { return ((((((((a * 10 + b)"
                  " * 10 + c) * 10 + d) * 10 + e) * 10 + f) * 10 + g) * 10 + h) * 10 + i); }")
            look)))

(defun mix-key (key by)
  "What mixed gives in the program, worked out here."
  (let ((first-step (ldb (byte 32 0) (logxor (* key by) (ash key -7))))
        (seen (reduce (lambda (so-far one) (+ (* so-far 10) one))
                      (list 1 2 3 by 5 6 7 8 9))))
    (let ((second-step (ldb (byte 32 0) (+ first-step (* key 3)))))
      (ldb (byte 32 0)
           (+ (logxor first-step second-step (ldb (byte 32 0) (ash first-step 3)))
              second-step
              seen)))))

(defun check-hidden-registers ()
  (let ((folder (prepare-folder "registers_beside_a_secret")))
    (write-archive folder (compile-sources folder
                                           (list (list "a.c" (write-hidden-source)))
                                           *plain*))
    (write-main folder *hiding*)
    (replace-listed folder "vendor_look, vendor_number, vendor_many")

    (let ((made (build-project folder))
          (ran (run-built folder))
          (right (format nil "~D 0 ~D ~%" (mix-key #x89ABCDEF 77) (mix-key #x89ABCDEF 78))))
      (count-result "registers_beside_a_secret"
                    (string= (outcome-output ran) right)
                    (format nil "wanted ~A, got ~A ~A"
                            (describe-text right)
                            (describe-text (outcome-output ran))
                            (outcome-errors made))))))
