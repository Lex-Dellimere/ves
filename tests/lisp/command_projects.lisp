;;;; The small projects on which the commands are tried.

(in-package :run-commands)

(defparameter *runs*
  "reactor Main {
    on start {
        Log::info(\"it runs\")
        Linux::exit(0)
    }
}
")

(defparameter *limit*
  "
twice(x: u8) = u16 {
    x as u16 * 2
} $ {
    stack 64
}

check twice(3) == 6
")

;; The same loop over the bits of an open value and of one that only its type makes secret.
(defparameter *checks*
  "open_check(bytes: [u8; 4]) = u8 {
    for byte in bytes, reduce total: u8 = 0 {
        for _ in 1..8, reduce rest: u8 = total ^ byte {
            (rest >> 1) ^ (0x8C & (0 -% (rest & 1)))
        }
    }
}

secret_check(bytes: [u8; 4]) = secret u8 {
    for byte in bytes, reduce total: secret u8 = 0 {
        for _ in 1..8, reduce rest: secret u8 = total ^ byte {
            (rest >> 1) ^ (0x8C & (0 -% (rest & 1)))
        }
    }
}

reactor Main {
    on start {
        open = open_check([1, 2, 3, 4])
        hidden = declassify(secret_check([1, 2, 3, 4]))
        Log::info(\"{open} {hidden}\")
        Linux::exit(0)
    }
}
")

(defparameter *lines*
  "use Text::NumberText

reactor Main {
    owns source: Stdin = stdin

    on start {
        var name: Bounded<u8, 8> = Bounded()
        var answer: Bounded<u8, 80> = Bounded()
        first = word_of(Linux::read_line(source, name))
        second = word_of(Linux::read_line(source, answer))
        size = length(name)
        age = when NumberText::to_u64(answer) {
            Some(value) -> value
            Nothing -> 0
        }

        third = word_of(Linux::read_line(source, answer))
        Log::info(\"{first} {size} {second} {age} {third}\")
        Linux::exit(0)
    }
}

word_of(typed: Linux::Typed) = u8 {
    when typed {
        Whole -> 1
        Cut -> 2
        Ended -> 3
    }
}
")

(defun make-project (folder &optional (main *runs*))
  (copy-file (project-path "tests/programs/shared/build.ves") (join-path folder "build.ves"))
  (write-text (join-path folder "src/main.ves") main))

(defun make-loops (folder count)
  "Each loop gives a result, and the build keeps the results of all loops before it."
  (make-project folder
                (with-output-to-string (text)
                  (format text "reactor Main {~%    on start {~%        first: u64 = 1~%")

                  (loop for index from 1 to count
                        do (format text "        x~D = for _ in 0..3, reduce sum: u64 = first {~%~
                                         ~12Tsum +% ~D~%        }~%"
                                   index index))

                  (format text "        var total: u64 = 0~%")

                  (loop for index from 1 to count
                        do (format text "        total = total +% x~D~%" index))

                  (format text "        Linux::exit(wrap(total, u8))~%    }~%}~%"))))

(defun make-limit (folder)
  (make-project folder (replace-text (concatenate 'string *runs* *limit*)
                                     "Linux::exit(0)"
                                     "Linux::exit(wrap(twice(0), u8))")))
