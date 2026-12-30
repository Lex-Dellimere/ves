;;;; Names that members share, and the choice of the compiler beside that of GNU ld.

(in-package :ves-archives)

(defparameter *value-roles*
  (append (make-list 5 :initial-element :none)
          '(:strong :weak :weak :common :static :asks :asks :asks-weakly :grouped
            :grouped-weakly)))

(defparameter *code-roles*
  (append (make-list 5 :initial-element :none)
          '(:strong :weak :weak :static :asks :asks :asks-weakly)))

(defparameter *names*
  '(("n0" nil) ("n1" nil) ("n2" nil) ("f0" t) ("f1" t)))

(defparameter *weakly* "__attribute__((weak)) ")

(defun write-code-definition (role name number)
  (let ((body (format nil "uint32_t ~A(uint32_t v) { return v * ~Du + ~Du; }" name number number))
        (apart "__attribute__((noinline)) "))
    (ecase role
      (:strong (glue apart body))
      (:weak (glue *weakly* apart body))
      (:static (glue "static " apart body))
      (:asks (format nil "uint32_t ~A(uint32_t);" name))
      (:asks-weakly (format nil "~Auint32_t ~A(uint32_t);" *weakly* name)))))

(defun write-grouped-value (binding name number)
  "A value in a section group, which the assembler gives the binding."
  (format nil "__asm__(\".section .data.~A,\\\"awG\\\",%progbits,~A,comdat\\n.~A ~A\\n~
               .balign 4\\n~A: .long ~D\\n.text\\n\"); extern uint32_t ~A;"
          name name binding name name number name))

(defun write-value-definition (role name number)
  (ecase role
    (:strong (format nil "uint32_t ~A = ~D;" name number))
    (:common (format nil "uint32_t ~A;" name))
    (:weak (format nil "~Auint32_t ~A = ~D;" *weakly* name number))
    (:static (format nil "static uint32_t ~A = ~D;" name number))
    (:asks (format nil "extern uint32_t ~A;" name))
    (:asks-weakly (format nil "~Aextern uint32_t ~A;" *weakly* name))
    (:grouped (write-grouped-value "globl" name number))
    (:grouped-weakly (write-grouped-value "weak" name number))))

(defun write-use (name number is-code)
  (if is-code
      (format nil "if (~A) t = t * 31 + ~A(v);" name name)
      (format nil "if (&~A) { ~A += v + ~D; t = t * 31 + ~A; }" name name (mod number 7) name)))

(defun draw-roles (chance count is-code)
  "One role for each member. Most names get one strong definition at most, and one at least."
  (let* ((roles (coerce (loop repeat count
                              collect (choose chance (if is-code *code-roles* *value-roles*)))
                        'vector))
         (firm (loop for role across roles
                     for place from 0
                     when (member role '(:strong :grouped))
                       collect place)))
    (when (and (rest firm) (< (draw-fraction chance) 0.9d0))
      (dolist (place (rest firm))
        (setf (aref roles place) :weak)))

    (when (and (find :asks roles)
               (notany (lambda (role)
                         (member role '(:strong :weak :common :grouped :grouped-weakly)))
                       roles)
               (< (draw-fraction chance) 0.95d0))
      (let ((role (choose chance '(:strong :weak))))
        (setf (aref roles (draw-below chance count)) role)))

    roles))

(defun draw-member (chance member roles)
  "The C source of one member. Most uses stand in its function and some in a second one."
  (let ((lines '())
        (uses '())
        (others '()))
    (loop for (name is-code) in *names*
          for place from 0
          for role = (aref (nth place roles) member)
          unless (eq role :none)
            do (let ((number (+ (* member 100) (* place 7) 5)))
                 (push (if is-code
                           (write-code-definition role name number)
                           (write-value-definition role name number))
                       lines)

                 (if (< (draw-fraction chance) 0.15d0)
                     (push (write-use name number is-code) others)
                     (push (write-use name number is-code) uses))))

    (push (format nil "uint32_t member_~D(uint32_t v) { uint32_t t = ~D; ~{~A~^ ~} return t; }"
                  member member (reverse uses))
          lines)

    (when others
      (push (format nil "uint32_t beside_~D(uint32_t v) { uint32_t t = 0; ~{~A~^ ~} return t; }"
                    member (reverse others))
            lines))

    (format nil "#include <stdint.h>~%~{~A~^~%~}~%" (reverse lines))))

(defun draw-sources (chance)
  (let* ((count (draw-range chance 2 6))
         (roles (loop for (name is-code) in *names*
                      collect (draw-roles chance count is-code))))
    (loop for member below count
          collect (list (format nil "m~D.c" member) (draw-member chance member roles)))))

(defun split-halves (chance objects)
  "The objects for one archive, or for two."
  (let* ((second-cut (draw-range chance 1 (1+ (length objects))))
         (cut (choose chance (list (length objects) second-cut))))
    (remove nil (list (subseq objects 0 cut) (subseq objects cut)))))

(defun read-member-number (object)
  "The 0 of m0.o."
  (subseq object 1 (- (length object) 2)))

(defun has-own-f0 (source)
  (some (lambda (line)
          (and (contains "noinline)) uint32_t f0(" line)
               (not (starts-with "static" line))))
        (split-lines source)))

(defstruct drawn-program
  called
  calls
  homes)

(defun list-homes (halves libraries)
  "Which archive holds each function, by the name of the function."
  (loop for half in halves
        for library in libraries
        nconc (loop for object in half
                    collect (cons (format nil "member_~A" (read-member-number object)) library))))

(defun name-member-function (member)
  (format nil "member_~A" member))

(defun draw-member-calls (chance chosen)
  "One call of each chosen member, then six of members and values at random."
  (let ((mixed (loop repeat 6
                     collect (let* ((member (choose chance chosen))
                                    (value (draw-range chance 1 90)))
                               (cons member value)))))
    (loop for (member . value) in (append (loop for member in chosen
                                                collect (cons member 3))
                                          mixed)
          collect (cons (name-member-function member) value))))

(defun find-object-source (object sources)
  "The C text of m0.o."
  (second (assoc (format nil "~Ac" (subseq object 0 (1- (length object))))
                 sources
                 :test #'string=)))

(defun find-f0-holder (halves libraries sources)
  "The first archive with a member that defines f0 for all to see, or NIL."
  (loop for half in halves
        for library in libraries
        when (some (lambda (object) (has-own-f0 (find-object-source object sources)))
                   half)
          return library))

(defun add-f0-call (chance program holder)
  "Lets the program call f0 too, at a place at random."
  (push (cons "f0" holder) (drawn-program-homes program))
  (setf (drawn-program-called program)
        (append (drawn-program-called program) (list "f0")))

  (let* ((calls (drawn-program-calls program))
         (place (draw-below chance (1+ (length calls)))))
    (setf (drawn-program-calls program)
          (append (subseq calls 0 place)
                  (list (cons "f0" 2))
                  (subseq calls place)))))

(defun draw-program (chance objects halves libraries sources)
  "Which functions the program calls, in which order, and where each one is."
  (let* ((members (mapcar #'read-member-number objects))
         (chosen (choose-some chance members (draw-range chance 1 (1+ (length members)))))
         (program (make-drawn-program :calls (draw-member-calls chance chosen)
                                      :called (mapcar #'name-member-function chosen)
                                      :homes (list-homes halves libraries)))
         (holder (find-f0-holder halves libraries sources)))
    (when (and holder (< (draw-fraction chance) 0.6d0))
      (add-f0-call chance program holder))

    program))

(defun write-shared-block (library program)
  (format nil "extern c \"~A\" {~%~{~A~^~%~}}~%"
          library
          (loop for name in (drawn-program-called program)
                when (string= (cdr (assoc name (drawn-program-homes program) :test #'string=))
                              library)
                  collect (format nil "    ~A(value: u32) = u32 $ {~%        stack 128~%    }~%"
                                  name))))

(defun write-shared-main (libraries program)
  (format nil "~{~A~^~%~}~%reactor Main {~%    owns out: Stdout = stdout~%~%    on start {~%~
               ~{~A~}        Show::line(out)~%        Linux::exit(0)~%    }~%}~%"
          (loop for library in libraries
                collect (write-shared-block library program))
          (loop for (name . value) in (drawn-program-calls program)
                collect (format nil "        Show::unsigned(out, validate(~A(~D)))~%"
                                name value))))

(defun write-shared-comparison (program)
  (format nil "#include <stdint.h>~%#include <stdio.h>~%~{~A~}int main(void) {~%~{~A~}    ~
               printf(\"\\n\");~%}~%"
          (loop for name in (drawn-program-called program)
                collect (format nil "uint32_t ~A(uint32_t);~%" name))
          (loop for (name . value) in (drawn-program-calls program)
                collect (format nil "    printf(\"%lu \", (unsigned long)~A(~D));~%"
                                name value))))

(defun link-in-c (folder libraries)
  "What the C program prints, or NIL and what ld says. The archives are tried as a group too."
  (loop with groups = (list libraries
                            (append '("-Wl,--start-group") libraries '("-Wl,--end-group")))
        with linked = nil
        for around in groups
        do (setf linked (run-command (append (list (name-tool "gcc"))
                                             *core*
                                             '("-O2" "-w" "compare.c")
                                             around
                                             *whole*
                                             '("-o" "compare"))
                                     folder))
        when (has-succeeded linked)
          return (values (outcome-output (run-command (list-runner-words "./compare") folder)) "")
        finally (return (values nil (outcome-errors linked)))))

(defun judge-choice (from-c from-ves made trouble)
  "The kind of the outcome, and whether it is right."
  (cond ((and from-c from-ves)
         (values "same" (string= from-c from-ves)))
        ((not (or from-c from-ves))
         (values "both refuse"
                 (and (eql (outcome-code made) 1)
                      (contains "error[V0807]" (join-outputs made)))))
        ((not from-ves)
         (values "only Ves refuses" nil))
        (t
         (values "only ld refuses"
                 (and (contains "undefined reference" trouble)
                      (not (contains "multiple definition" trouble)))))))

(defun compare-choices (name folder libraries seen)
  "Builds the program with both linkers and counts whether they agree."
  (let ((made (build-project folder)))
    (multiple-value-bind (from-c trouble) (link-in-c folder libraries)
      (let ((from-ves (and (has-succeeded made)
                           (outcome-output (run-built folder)))))
        (multiple-value-bind (kind is-good) (judge-choice from-c from-ves made trouble)
          (incf (cdr (assoc kind seen :test #'string=)))
          (count-result name is-good
                        (format nil "~A: C ~A ~A, Ves ~A ~A"
                                kind
                                (describe-text from-c)
                                (describe-text (cut-text trouble 200))
                                (describe-text from-ves)
                                (join-outputs made)))

          (when (and is-good (not (environment-text "KEEP")))
            (delete-folder folder)))))))

(defun check-shared-names (seed seen)
  (let* ((chance (make-chance seed))
         (name (format nil "names_~D" seed))
         (folder (prepare-folder name))
         (sources (draw-sources chance))
         (flags (append *plain*
                        '("-fcommon")
                        (choose chance '(() ("-ffunction-sections")))))
         (objects (shuffle chance (compile-sources folder sources flags)))
         (halves (split-halves chance objects))
         (libraries (loop for place below (length halves)
                          collect (format nil "lib~D.a" place))))
    (loop for library in libraries
          for half in halves
          do (write-archive folder half :name library))

    (let ((program (draw-program chance objects halves libraries sources)))
      (write-main folder (write-shared-main libraries program))
      (write-text (path-in folder "compare.c") (write-shared-comparison program))
      (replace-listed folder (format nil "~{~A~^, ~}" (drawn-program-called program))))

    (compare-choices name folder libraries seen)))

(defun run-shared-names (count first)
  (let ((seen (loop for kind in '("same" "both refuse" "only Ves refuses" "only ld refuses")
                    collect (cons kind 0))))
    (loop for seed from first below (+ first count)
          do (check-shared-names seed seen))

    (print-line "names: ~D programs from seed ~D on ~A: ~{~A~^, ~}"
                count first *target*
                (loop for (kind . number) in seen
                      collect (format nil "~A ~D" kind number)))))
