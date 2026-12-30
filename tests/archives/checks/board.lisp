;;;; Archives linked for a board and run in the model of one.

(in-package :ves-archives)

(defparameter *two-levels*
  "extern c \"libvendor.a\" {
    vendor_step(rounds: u32, line: addr) = u32 $ {
        stack 64
    }
}

reactor Low {
    on every 1ms {
        low = validate(vendor_step(50, bits(pending, addr)))
        high = Atomic::read(seen)
        Log::info(\"{low} {high}\")
        Bare::exit(0)
    }
}

reactor High {
    on interrupt usart1 {
        Atomic::write(seen, validate(vendor_step(20, bits(elsewhere, addr))))
    } $ {
        priority 3
    }
}

seen: atomic u32 = 0
pending: u32 = 0xE000_E204
elsewhere: u32 = 0xE000_E27C
")

(defparameter *two-levels-in-c*
  "
static volatile unsigned inside, most;
unsigned vendor_step(unsigned rounds, volatile unsigned *line) {
    unsigned total = 0;
    if (++inside > most) most = inside;
    for (unsigned at = 0; at < rounds; at++) {
        if (at == rounds / 2) *line = 0x20;
        total = total * 3 + at;
    }
    inside--;
    return total * 10 + most;
}
")

(defparameter *ram-code*
  "extern c \"libvendor.a\" {
    through_flash(value: u32) = u32 $ {
        stack 32
    }

    in_ram(value: u32) = u32 $ {
        stack 32
    }
}

from_memory(value: u32) = u32 {
    validate(in_ram(value)) +% validate(through_flash(value))
} $ {
    region iram
}

reactor Main {
    on start {
        first = validate(in_ram(1))
        second = validate(through_flash(1))
        third = from_memory(1)
        Log::info(\"{first} {second} {third}\")
        Bare::exit(0)
    }
}
")

(defun write-ram-code-in-c (section &key (added "1000"))
  (format nil "#include <stdint.h>
static uint32_t calls = 5;
uint32_t in_flash(uint32_t v) { return v * 10 + ((uintptr_t)in_flash >> 28) + calls++; }
__attribute__((section(\"~A\"), noinline)) uint32_t in_ram(uint32_t v) {
    return in_flash(v) * 10 + ((uintptr_t)in_ram >> 28); }
uint32_t through_flash(uint32_t v) { return in_ram(v) + ~A; }
"
          section added))

(defun describe-two-levels ()
  "What the two calls of vendor_step give when the second one stands inside the first."
  (let ((totals (loop for rounds in '(50 20)
                      collect (let ((total 0))
                                (dotimes (place rounds)
                                  (setf total (mod (+ (* total 3) place) (expt 2 32))))

                                (mod (+ (* total 10) 2) (expt 2 32))))))
    (format nil "~D ~D~%" (first totals) (second totals))))

(defstruct board-case
  name
  main
  code
  listed
  wanted)

(defun refuse-section (section)
  (format nil "a.o of libvendor.a uses a section whose place only a linker script would tell: ~A"
          section))

(defun make-ram-case (name section wanted &key (code (write-ram-code-in-c section)))
  (make-board-case :name name
                   :main *ram-code*
                   :code code
                   :listed "in_ram, through_flash"
                   :wanted wanted))

(defun list-board-cases ()
  "The two levels write to registers that only the larger core has, so they stay off the small one."
  (let ((ran (format nil "152 1162 1354~%")))
    (list
     (make-board-case :name "board"
                      :code (read-text (join-path *home* "words/words.c"))
                      :wanted (format nil "84 3421780262 270 44 0~%"))
     (make-ram-case "board_code_in_ram" ".data.ramfunc" ran)
     (make-ram-case "board_code_in_ram_of_st" ".RamFunc" ran)
     (make-ram-case "board_code_in_its_own_place" ".itcm" (refuse-section ".itcm"))
     (make-board-case :name "board_two_levels"
                      :main *two-levels*
                      :code *two-levels-in-c*
                      :listed "vendor_step"
                      :wanted (describe-two-levels))
     (make-ram-case "board_code_in_flash" ".text.fast" (format nil "150 1160 1350~%"))
     (make-ram-case "board_value_that_stays" ".text" (refuse-section ".noinit")
                    :code (format nil "__attribute__((section(\".noinit\"))) unsigned kept;~%~A"
                                  (write-ram-code-in-c ".text" :added "kept"))))))

(defparameter *machine*
  (if (is-small) "microbit" "netduinoplus2"))

(defun list-board-words ()
  (list "timeout" "20" "qemu-system-arm" "-icount" "shift=3,sleep=off" "-M" *machine*
        "-display" "none" "-monitor" "none" "-serial" "stdio" "-semihosting-config"
        "enable=on,target=native" "-kernel" "build/program"))

(defun check-board-case (one whole)
  (let ((folder (prepare-folder (board-case-name one) "board")))
    (delete-path (path-in folder "src/show.ves"))
    (write-text (path-in folder "build.ves") whole)

    (when (board-case-main one)
      (write-main folder (board-case-main one))
      (write-text (path-in folder "build.ves")
                  (format nil "~Aunprotected = [~A],~%}~%"
                          (subseq whole 0 (search "unprotected = [" whole))
                          (board-case-listed one))))

    (write-archive folder (compile-sources folder
                                           (list (list "a.c" (board-case-code one)))
                                           (append *plain* '("-ffunction-sections"))))

    (when (is-small)
      (add-library-of-gcc folder))

    (let* ((made (build-project folder))
           (ran (if (has-succeeded made)
                    (run-command (list-board-words) folder)
                    made))
           (text (join-outputs ran)))
      (count-result (board-case-name one)
                    (contains (board-case-wanted one) text)
                    (format nil "~A~A" (join-outputs made) text)))))

(defun read-board-build ()
  "The build.ves of the board of the target."
  (let ((text (read-text (join-path *home* "board/build.ves"))))
    (when (is-small)
      (loop for (old new) in '(("FeatherF405" "QemuMicrobit")
                               ("0x0800_0000, size = 1MiB" "0x0000_0000, size = 256KiB")
                               ("112KiB" "12KiB")
                               ("0x2001_C000, size = 16KiB" "0x2000_3000, size = 4KiB"))
            do (setf text (replace-text text old new))))

    text))

(defun suits-target (one)
  (not (and (is-small) (equal (board-case-name one) "board_two_levels"))))

(defun run-on-the-board ()
  (let ((whole (read-board-build)))
    (dolist (one (remove-if-not #'suits-target (list-board-cases)))
      (when (is-wanted (board-case-name one))
        (check-board-case one whole)))))
