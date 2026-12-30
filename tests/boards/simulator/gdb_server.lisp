;;;; Lets a debugger hold a program on the simulated Pico or Pico 2, whichever takes its UF2 file:
;;;; sbcl --script gdb_server.lisp PROGRAM PLACE [FILE]
;;;;
;;;; PROGRAM is build/program of a project, and PLACE the path of a socket or a port of this
;;;; computer, 0 for any. The server waits there for one debugger and reads PROGRAM.uf2 when it
;;;; comes, so that ves debug can make the program first. It ends when the debugger leaves, the
;;;; program stops, or its caller ends before a debugger came. The lines drive, voltage, speed and
;;;; receive of FILE say what comes to the board from outside.

(load (merge-pathnames "start.lisp" *load-truename*))

(start:start-command "serve-debugger")
