;;;; Messages that are broken, strange or very large.

(defpackage :message-tests
  (:use :cl :ves-base :ves-base/json :checks :text-places :editor))

(in-package :message-tests)

(defun join-bytes (&rest parts)
  (apply #'concatenate '(vector (unsigned-byte 8))
         (loop for part in parts
               collect (if (stringp part)
                           (encode-text part)
                           part))))

(defun make-lines (&rest lines)
  "Lines that end as those of a header do."
  (format nil "~{~A~C~C~}"
          (loop for line in lines
                append (list line #\Return #\Newline))))

(defparameter *not-ready* -32002)
(defparameter *no-json* -32700)
(defparameter *no-request* -32600)
(defparameter *no-method* -32601)

(defun check-codes (editor bytes &rest codes)
  "The bytes get as many answers as there are codes."
  (send-bytes editor bytes)
  (check-same (cut-text (map 'string #'code-char bytes) 80)
              (loop repeat (length codes)
                    collect (find-json (read-message editor :seconds 10) "error" "code"))
              codes))

(defun make-deep-list (depth)
  (format nil "~A~A"
          (make-string depth :initial-element #\[)
          (make-string depth :initial-element #\])))

(defun check-broken-bodies (editor)
  (check-codes editor (make-frame "{{{") *no-json*)
  (check-codes editor (make-frame "[1,2]") *no-request*)
  (check-codes editor (make-frame "{\"id\":2,\"method\":\"shut") *no-json*)
  (check-codes editor (make-frame "{\"id\":3,\"method\":\"ves/nothing\"}") *no-method*)
  (check-codes editor (make-frame "{\"id\":4,\"method\":5}") *no-method*)
  (check-codes editor (make-frame (make-deep-list 100000)) *no-json*)
  (check-codes editor
               (make-frame (join-bytes "{\"id\":\"" #(#xFF #xFE) "\",\"method\":\"x\"}"))
               *no-method*))

(defun check-broken-headers (editor)
  (check-codes editor (join-bytes (make-lines "rubbish" "") (make-frame "{")) *no-json*)
  (check-codes editor (join-bytes (make-frame "{") (make-frame "[")) *no-json* *no-json*)
  (check-codes editor (join-bytes (make-lines "content-length: 1" "") "{") *no-json*)
  (check-codes editor
               (join-bytes (make-lines "Content-Type: x" "Content-Length: 1" "") "{")
               *no-json*))

(defun check-single-bytes (editor)
  "A message may come byte by byte."
  (loop for byte across (make-frame "{\"id\":5,\"method\":\"ves/nothing\"}")
        do (send-bytes editor (vector byte)))

  (check-same "the number of the answer"
              (read-field (read-message editor :seconds 10) "id")
              5))

(defun check-huge-message (editor)
  "It is refused without being kept, and the next message is read as usual."
  (let ((size 99999999))
    (check-codes editor
                 (join-bytes (make-lines (format nil "Content-Length: ~D" size) "")
                             (make-array size :element-type '(unsigned-byte 8)
                                              :initial-element (char-code #\x)))
                 *no-request*))

  (check-codes editor (make-frame "{\"id\":6,\"method\":\"ves/nothing\"}") *no-method*))

(defparameter *strange-notices*
  '("{\"method\":\"textDocument/didOpen\"}"
    "{\"method\":\"textDocument/didOpen\",\"params\":{\"textDocument\":{\"uri\":5,\"text\":{}}}}"
    "{\"method\":\"textDocument/didChange\",\"params\":{\"textDocument\":{\"uri\":\"file:///x\"}}}"
    "{\"method\":\"$/cancelRequest\",\"params\":{\"id\":77}}"
    "{\"method\":\"textDocument/didClose\",\"params\":[]}"
    "{\"method\":\"$/unknown\"}"
    "{\"id\":9,\"result\":null}"))

(defun check-strange-requests (editor)
  "Each gets an answer, whatever it is."
  (dolist (method '("hover" "completion" "definition" "rename" "documentSymbol" "inlayHint"))
    (dolist (params (list (make-spot "/nowhere.ves" 1 2) (make-json-object)))
      (request editor (format nil "textDocument/~A" method) params))))

(defun test-broken-messages ()
  (with-editor (editor)
    (check-codes editor (make-frame "{\"id\":1,\"method\":\"textDocument/hover\"}") *not-ready*)
    (start-session editor (join-path (this-folder) "projects/sensor"))
    (check-broken-bodies editor)
    (check-broken-headers editor)
    (check-single-bytes editor)
    (check-huge-message editor)

    (dolist (body *strange-notices*)
      (send-bytes editor (make-frame body)))

    (check-strange-requests editor)))
