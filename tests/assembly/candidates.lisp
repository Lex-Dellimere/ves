;;;; The operands of the instruction tables: values at the ends of each class and beyond.

(in-package :ves-assembly)

(defun draw-thumb-numbers (chance)
  (append (list 0 1 255 256 #x00FF00FF #xFF00FF00 #xFFFFFFFF #x00010001 #x01000100 #x01010101
                #x80000000 #xFF000000 #x1FE #x3FC00)
          (loop repeat 6
                collect (let* ((turn (draw-inclusive chance 8 31))
                               (value (draw-inclusive chance 128 255)))
                          (ldb (byte 32 0)
                               (logior (ash value (- turn)) (ash value (- 32 turn))))))))

(defun draw-logic-number (width chance)
  "A run of bits, turned, and repeated over the width."
  (let* ((sizes (remove-if (lambda (size) (> size width)) '(2 4 8 16 32 64)))
         (size (choose chance sizes))
         (count (draw-inclusive chance 1 (1- size)))
         (turn (draw-inclusive chance 0 (1- size)))
         (ones (1- (ash 1 count)))
         (turned (ldb (byte size 0) (logior (ash ones (- turn)) (ash ones (- size turn))))))
    (loop for place from 0 below width by size
          sum (ash turned place))))

(defun draw-logic-numbers (width chance)
  (append (list 1
                (ash 1 (1- width))
                (- (ash 1 width) 2)
                (loop for place from 0 below width by 2
                      sum (ash 1 place)))
          (loop repeat 8
                collect (draw-logic-number width chance))))

(defun sort-values (values)
  (sort (remove-duplicates values) #'<))

(defun list-signed-values ()
  (list 0 1 -1 2047 2048 -2048 -2049 4095 4096 (1- (ash 1 31)) (- (ash 1 31)) #x7FFFF800
        #x12345678))

(defun find-thumb-candidates (spelled chance)
  (cond ((string= spelled "t32")
         (list (draw-thumb-numbers chance)
               (list 257 #x101 #x12345678 #xFFFFFFFE #x1FF (ash 1 32) -1 -256)))
        ((string= spelled "t32not")
         (list (mapcar #'lognot (draw-thumb-numbers chance))
               (list (lognot 257) (lognot #x12345678))))
        ((string= spelled "t32minus")
         (list (mapcar #'- (remove 0 (draw-thumb-numbers chance)))
               (list -257 (- #x12345678))))
        ((string= spelled "movw16")
         (list (list 0 1 255 256 65535 #x1234 #x800 #xF000)
               (list 65536 -1 (ash 1 32))))))

(defun find-wide-candidates (spelled chance)
  "The classes of 32 and 64 bits."
  (let* ((width (cond ((ends-with "32" spelled) 32)
                      ((ends-with "64" spelled) 64)))
         (top (if (eql width 32) 1 3)))
    (cond ((null width) nil)
          ((starts-with "logic" spelled)
           (list (draw-logic-numbers width chance)
                 (list 0 (1- (ash 1 width)) 5 #x1234 (ash 1 width))))
          ((starts-with "movz" spelled)
           (list (append (list 0 1 65535)
                         (loop for part to top collect (ash 65535 (* 16 part)))
                         (list (ash #x1234 (* 16 top))))
                 (list #x10001 (ash 1 64))))
          ((starts-with "movn" spelled)
           (list (append (list -1 -2 -65536)
                         (loop for part to top collect (lognot (ash #x1234 (* 16 part)))))
                 (list (lognot #x10001))))
          ((starts-with "left" spelled)
           (list (list 0 1 (1- width) (floor width 2))
                 (list width -1))))))

(defun find-named-candidates (spelled chance)
  (cond ((string= spelled "whole")
         (list (list 0 1 (ash 1 63) (1- (ash 1 64)) #x123456789ABCDEF0 (ash 1 31) (1- (ash 1 32))
                     (- (- (ash 1 31)) 1) (- (ash 1 63)))
               nil))
        ((string= spelled "signed32")
         (list (list-signed-values) (list (ash 1 31) (1- (ash 1 32)) (ash 1 40))))
        ((string= spelled "split32")
         (list (list-signed-values) (list (ash 1 40))))
        (t (or (find-thumb-candidates spelled chance)
               (find-wide-candidates spelled chance)))))

(defun find-range-candidates (spelled chance)
  "Classes such as r1to32."
  (let ((found (match-whole "[rw](\\d+)to(\\d+)" spelled)))
    (when found
      (let ((low (parse-integer (second found)))
            (high (parse-integer (third found))))
        (list (sort-values (list low high (draw-inclusive chance low high)))
              (list (1- low) (1+ high)))))))

(defun find-bit-candidates (spelled chance)
  "Classes such as u12, s9x8 and m8: a sign, a count of bits and a scale."
  (let ((found (match-whole "([usm])(\\d+)(?:x(\\d+))?" spelled)))
    (when found
      (let* ((sign (second found))
             (bits (parse-integer (third found)))
             (scale (if (fourth found) (parse-integer (fourth found)) 1))
             (low (cond ((string= sign "u") 0)
                        ((string= sign "m") (1+ (- (ash 1 bits))))
                        (t (- (ash 1 (1- bits))))))
             (high (cond ((string= sign "u") (1- (ash 1 bits)))
                         ((string= sign "m") -1)
                         (t (1- (ash 1 (1- bits))))))
             (inside (list low (1+ low) high (1- high) (draw-inclusive chance low high))))
        (list (loop for value in (sort-values inside)
                    when (<= low value high)
                      collect (* value scale))
              (append (list (* (1- low) scale) (* (1+ high) scale))
                      (when (> scale 1)
                        (list (1+ (* low scale)) (1- (* high scale))))))))))

(defun find-candidates (spelled chance)
  "Two lists for a class of numbers, inside and outside its range, or NIL for a class of places."
  (or (find-named-candidates spelled chance)
      (find-range-candidates spelled chance)
      (find-bit-candidates spelled chance)))

(defparameter *addresses*
  (split-words "[rax] [rbp] [rsp] [r12] [r13] [r8+8] [rbp-128] [rax+127] [rax+128] [rsp+8]
    [rax+rcx*4] [r13+r12*8+0x12345678] [rcx*8] [r9*2-4] [0x1000] [rsp+rbp] [rbp+rsp]
    [rbx+r15*1+127] [r12+rax*2] [r13+rax] [rdi-0x80000000] [rdi+0x7FFFFFFF]"))

(defparameter *no-addresses*
  (split-words "[rax+rsp*2] [rax+rcx*3] [rax+rcx+rdx] [rdi+0x80000000] [eax+rcx]"))

(defparameter *sizes*
  '((8 . "byte ptr ") (16 . "word ptr ") (32 . "dword ptr ") (64 . "qword ptr ")
    (128 . "xmmword ptr ")))

(defun find-x86-places (spelled chance)
  "Registers and addresses for a class such as rm64, x32 or m."
  (let ((found (match-whole "(rm|x|m)(\\d*)" spelled)))
    (when found
      (let* ((group (second found))
             (bits (if (string= (third found) "") 0 (parse-integer (third found))))
             (registers (unless (string= group "m")
                          (list-x86-registers bits)))
             (size (or (cdr (assoc bits *sizes*)) ""))
             (inside (append (coerce (choose-some chance registers (min (length registers) 5))
                                     'list)
                             (when registers
                               (list (first registers) (first (last registers))))
                             (loop for address in *addresses*
                                   collect (format nil "~A~A" size address))
                             (unless (string= group "x")
                               (coerce (choose-some chance *addresses* 4) 'list))))
             (outside (append (loop for address in *no-addresses*
                                    collect (format nil "~A~A" size address))
                              (loop for other in '(8 16 32 64)
                                    unless (= other bits)
                                      append (subseq (list-x86-registers other) 1 3))
                              (when (string= group "x")
                                (list (first *addresses*))))))
        (list inside outside)))))
