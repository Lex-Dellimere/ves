;;;; Memory that C keeps, and an archive of very many sections.

(in-package :ves-archives)

(defparameter *lasting*
  "extern c \"libvendor.a\" {
    vendor_keep(place: addr) = none $ {
        stack 128
    }

    vendor_bump() = none $ {
        stack 128
    }

    vendor_size(name: text) = u32 $ {
        stack 128
    }
}

reactor Main {
    owns out: Stdout = stdout
    owns store: Allocator = scratch

    on start {
        when Allocator::get(store, 8) {
            Some(taken) -> {
                var space: Region = taken
                place: addr = bits(space.start, addr)
                Memory::write(space, place, 1 as u32)
                vendor_keep(place)
                vendor_bump()
                vendor_bump()
                now: untrusted u32 = Memory::read(space, place)
                Show::unsigned(out, validate(now))
                Allocator::give(store, space)
            }
            Nothing -> none
        }

        Show::unsigned(out, validate(vendor_size(\"config\\0\")))
        Show::line(out)
        Linux::exit(0)
    }
}
")

(defparameter *lasting-in-c*
  (glue "static unsigned *held;"
        " void vendor_keep(unsigned *place) { held = place; *place += 1; }"
        " void vendor_bump(void) { *held += 10; }"
        " unsigned vendor_size(const char *name)"
        " { unsigned size = 0; while (name[size]) size++; return size; }"))

(defun check-lasting-memory ()
  (let ((folder (prepare-folder "memory_that_c_keeps")))
    (write-archive folder (compile-sources folder (list (list "a.c" *lasting-in-c*)) *plain*))
    (write-main folder *lasting*)

    (let ((settings (path-in folder "build.ves")))
      (write-text settings
                  (format nil "scratch: Allocator = Allocator { region = ram, size = 4KiB }~%~%~A"
                          (replace-text (read-text settings)
                                        "vendor_first, vendor_second"
                                        "vendor_keep, vendor_bump, vendor_size"))))

    (let* ((made (build-project folder))
           (ran (run-built folder)))
      (count-result "memory_that_c_keeps"
                    (string= (outcome-output ran) (format nil "22 6 ~%"))
                    (format nil "~A~A" (outcome-errors made) (join-outputs ran))))))

(defun write-chain (count)
  "A chain of so many functions, and the two that the program calls."
  (join-texts
   (append (list (format nil "unsigned f~D(unsigned v) { return v; }" count))
           (loop for place from (1- count) downto 0
                 collect (format nil "__attribute__((noinline)) unsigned f~D(unsigned v) ~
                                      { return f~D(v + 1); }"
                                 place (1+ place)))
           (list (glue "unsigned vendor_first(unsigned v) { return f0(v); }"
                       " unsigned vendor_second(unsigned v) { return v; }")))
   (string #\Newline)))

(defun read-children-time ()
  "The processor time in seconds that ended programs have used in user code."
  (multiple-value-bind (is-read microseconds)
      (sb-unix:unix-getrusage sb-unix:rusage_children)
    (declare (ignore is-read))

    (/ microseconds 1000000.0)))

(defun check-many-sections (count most-seconds)
  "Each function has a section of its own. The time of the build grows with the count."
  (let ((folder (prepare-folder "many_sections")))
    (write-archive folder (compile-sources folder
                                           (list (list "a.c" (write-chain count)))
                                           (append *plain* '("-O1" "-ffunction-sections"))))

    (let* ((started (read-children-time))
           (made (build-project folder))
           (used (- (read-children-time) started))
           (ran (run-built folder)))
      (count-result "many_sections"
                    (and (string= (outcome-output ran)
                                  (format nil "~D 6 ~D ~%" (+ count 5) (+ count 7)))
                         (< used most-seconds))
                    (format nil "~,2F s of processor time, ~A ~A"
                            used (outcome-output ran) (outcome-errors made))))))
