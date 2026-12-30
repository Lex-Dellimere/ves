;;;; A memory that the driver shares with the program it runs.

(in-package :journal-power)

(sb-alien:define-alien-routine ("memfd_create" create-memory-file) sb-alien:int
  (name sb-alien:c-string)
  (flags sb-alien:unsigned-int))

(sb-alien:define-alien-routine ("memcpy" copy-memory) sb-alien:void
  (target sb-alien:system-area-pointer)
  (source sb-alien:system-area-pointer)
  (count sb-alien:unsigned-long))

(defconstant +close-on-exec+ 1)

(defstruct shared-memory
  descriptor
  address
  size)

(defun open-shared-memory (size)
  (let ((descriptor (create-memory-file "flash" +close-on-exec+)))
    (when (minusp descriptor)
      (error "there is no memory to share"))

    (sb-posix:ftruncate descriptor size)

    (make-shared-memory :descriptor descriptor
                        :address (sb-posix:mmap nil
                                                size
                                                (logior sb-posix:prot-read sb-posix:prot-write)
                                                sb-posix:map-shared
                                                descriptor
                                                0)
                        :size size)))

(defun close-shared-memory (memory)
  (sb-posix:munmap (shared-memory-address memory) (shared-memory-size memory))
  (sb-posix:close (shared-memory-descriptor memory)))

(defun put-octets (memory at octets)
  (declare (type octets octets))

  (sb-sys:with-pinned-objects (octets)
    (copy-memory (sb-sys:sap+ (shared-memory-address memory) at)
                 (sb-sys:vector-sap octets)
                 (length octets))))

(defun take-octets (memory at count)
  (let ((octets (make-filled count 0)))
    (sb-sys:with-pinned-objects (octets)
      (copy-memory (sb-sys:vector-sap octets)
                   (sb-sys:sap+ (shared-memory-address memory) at)
                   count))

    octets))

(defun take-word (memory at)
  (sb-sys:sap-ref-32 (shared-memory-address memory) at))

(defun put-words (memory at words)
  (loop for word in words
        for place from at by 4
        do (setf (sb-sys:sap-ref-32 (shared-memory-address memory) place) word)))
