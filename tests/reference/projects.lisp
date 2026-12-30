;;;; The project that a case stands for.

(in-package :run-reference)

(defun write-project (kase folder)
  (dolist (source (kase-sources kase))
    (write-text (join-path folder (source-path source)) (join-source source)))

  (unless (find-source kase "build.ves")
    (write-text (join-path folder "build.ves")
                (code-size:add-code-size
                 (make-case-build (kase-target kase) (kase-level kase) *root*))))

  (when (contains "Show::" (join-source (find-source kase "src/main.ves")))
    (copy-file (join-path *root* "tests/programs/shared/show.ves")
               (join-path folder "src/show.ves")))

  (make-folder (join-path folder "build")))
