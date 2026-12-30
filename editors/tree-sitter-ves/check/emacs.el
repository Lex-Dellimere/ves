;;; emacs.el --- Prints the indents and faces that ves-mode gives  -*- lexical-binding: t; -*-

(setq treesit-extra-load-path (list (getenv "GRAMMAR_FOLDER")))
(setq treesit-font-lock-level 4)
(add-to-list 'load-path (getenv "MODE_FOLDER"))
(require 'ves-mode)

(require 'cl-lib)
(require 'hideshow)

(defun check-indent ()
  (let ((before (buffer-substring-no-properties (point-min) (point-max))))
    (let ((inhibit-message t))
      (indent-region (point-min) (point-max)))
    (let ((after (buffer-substring-no-properties (point-min) (point-max)))
          (line 1))
      (unless (equal before after)
        (cl-mapc (lambda (old new)
                   (unless (equal old new)
                     (princ (format "I %d %s\n" line new)))
                   (setq line (1+ line)))
                 (split-string before "\n")
                 (split-string after "\n"))))))

(defun check-folds ()
  "Print the lines that each brace at the end of a line folds to."
  (hs-minor-mode 1)
  (goto-char (point-min))
  (while (re-search-forward "{$" nil t)
    (unless (nth 8 (syntax-ppss))
      (let ((first (line-number-at-pos)))
        (save-excursion
          (hs-hide-block)
          (let* ((all (cl-remove-if-not (lambda (overlay) (overlay-get overlay 'hs))
                                        (overlays-in (point-min) (point-max))))
                 (last (and all (line-number-at-pos (overlay-end (car all))))))
            (princ (format "B %d %s\n" (1- first) (if last (1- last) "none")))))
        (hs-discard-overlays (point-min) (point-max))))))

(defun check-faces ()
  (font-lock-ensure)
  (let ((place (point-min)))
    (while (< place (point-max))
      (let ((end (next-single-property-change place 'face nil (point-max)))
            (face (get-text-property place 'face)))
        (when face
          (princ (format "P %d %d %s\n" (1- place) (1- end) face)))
        (setq place end)))))

(defun check-file (file)
  "Print the faces, folds and indents of FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (ves-mode)
    (princ (format "F %s\n" file))
    (check-faces)
    (check-folds)
    (check-indent)))

(defun check-begun (file number)
  "Print the indent that line NUMBER of FILE gets, which is empty."
  (with-temp-buffer
    (insert-file-contents file)
    (ves-mode)
    (forward-line number)
    (indent-according-to-mode)
    (princ (format "%s %d\n" file (current-column)))))

(while command-line-args-left
  (let ((argument (pop command-line-args-left)))
    (if (equal argument "begun")
        (check-begun (pop command-line-args-left)
                     (string-to-number (pop command-line-args-left)))
      (check-file argument))))
