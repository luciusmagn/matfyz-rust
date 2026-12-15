#!/usr/bin/env -S sbcl --script
(require :asdf)

(define-condition example-verification-error (error)
  ((message :initarg :message :reader verification-message))
  (:report (lambda (condition stream)
             (write-string (verification-message condition) stream))))

(defun fail (control &rest arguments)
  (error 'example-verification-error
         :message (apply #'format nil control arguments)))

(defun attribute (line name)
  (let ((start (search (format nil "~A=\"" name) line)))
    (when start
      (let* ((begin (+ start (length name) 2))
             (end (position #\" line :start begin)))
        (unless end (fail "Unclosed ~A attribute: ~A" name line))
        (subseq line begin end)))))

(defun command (arguments directory)
  (multiple-value-bind (output diagnostic status)
      (uiop:run-program arguments :directory directory
                        :output :string :error-output :string
                        :ignore-error-status t)
    (values status output diagnostic)))

(defun write-cargo-manifest (directory crate)
  (destructuring-bind (name &optional version &rest extra) (uiop:split-string crate :separator '(#\@))
    (unless (and version (not extra) (plusp (length name)) (plusp (length version))
                 (every (lambda (c) (or (alphanumericp c) (find c "-_"))) name)
                 (every (lambda (c) (or (digit-char-p c) (char= c #\.))) version))
      (fail "Expected data-crate in the form name@version, got ~S." crate))
    (with-open-file (stream (merge-pathnames "Cargo.toml" directory) :direction :output)
      (format stream "[package]~%name = \"example\"~%version = \"0.0.0\"~%edition = \"2021\"~%~%")
      (format stream "[[bin]]~%name = \"example\"~%path = \"main.rs\"~%~%")
      (format stream "[dependencies]~%~A = \"=~A\"~%" name version))))

(defun expected-output (opening)
  (let ((lines (attribute opening "data-output-lines")))
    (if lines
        (format nil "~{~A~^~%~}" (uiop:split-string lines :separator '(#\|)))
        (attribute opening "data-output"))))

(defun verify-example (opening code number line-number lesson heading toolchain root)
  (let* ((directory (merge-pathnames (format nil "example-~D/" number) root))
         (source (merge-pathnames "main.rs" directory))
         (crate (attribute opening "data-crate"))
         (binary (merge-pathnames (if crate "target/debug/example" "example") directory))
         (expected-error (attribute opening "data-error"))
         (expected-output (expected-output opening)))
    (ensure-directories-exist source)
    (with-open-file (stream source :direction :output :if-exists :supersede)
      (write-string code stream))
    (when crate (write-cargo-manifest directory crate))
    (multiple-value-bind (status output diagnostic)
        (command (append (list "rustup" "run" toolchain)
                         (if crate
                             '("cargo" "build" "--target-dir" "target")
                             '("rustc" "--edition=2021" "--crate-name" "example" "main.rs" "-o" "example")))
                 directory)
      (if expected-error
          (unless (and (not (zerop status)) (search expected-error diagnostic))
            (fail "~A:~D (~A): expected ~A, got compiler exit ~D.~%~A~A"
                  lesson line-number heading expected-error status output diagnostic))
          (progn
            (unless (zerop status)
              (fail "~A:~D (~A): compilation failed.~%~A~A"
                    lesson line-number heading output diagnostic))
            (multiple-value-bind (run-status run-output run-diagnostic)
                (command (list (namestring binary)) directory)
              (unless (zerop run-status)
                (fail "~A:~D (~A): execution failed.~%~A~A"
                      lesson line-number heading run-output run-diagnostic))
              (let ((actual (string-right-trim '(#\Return #\Linefeed) run-output)))
                (when (and expected-output (not (string= expected-output actual)))
                  (fail "~A:~D (~A): expected output ~S, got ~S."
                        lesson line-number heading expected-output actual)))))))))

(defun main ()
  (let* ((arguments (uiop:command-line-arguments))
         (toolchain (or (uiop:getenv "RUSTUP_TOOLCHAIN") "1.88.0"))
         (script-directory (uiop:pathname-directory-pathname *load-truename*))
         (path (find-if (lambda (argument) (not (uiop:string-prefix-p "--" argument)))
                        arguments))
         (lesson (if path (truename path) (merge-pathnames "lesson.md" script-directory)))
         (lines (coerce (uiop:read-file-lines lesson) 'vector))
         (root (uiop:ensure-directory-pathname
                (uiop:run-program '("mktemp" "-d" "-t" "ownership-examples.XXXXXX")
                                  :output '(:string :stripped t))))
         (heading "document")
         (examples 0))
    (unwind-protect
         (progn
           (dolist (argument arguments)
             (when (uiop:string-prefix-p "--toolchain=" argument)
               (setf toolchain (subseq argument 12))))
           (loop for index from 0 below (length lines)
                 for line = (aref lines index)
                 do (when (uiop:string-prefix-p "## " line)
                      (setf heading (subseq line 3)))
                    (when (and (uiop:string-prefix-p "```{.rust" line)
                               (search ".runnable" line))
                      (let ((closing (position "```" lines :start (1+ index) :test #'string=)))
                        (unless closing
                          (fail "~A:~D (~A): unclosed Rust example." lesson (1+ index) heading))
                        (incf examples)
                        (verify-example
                         line (format nil "~{~A~%~}" (coerce (subseq lines (1+ index) closing) 'list))
                         examples (1+ index) lesson heading toolchain root)
                        (setf index closing))))
           (when (zerop examples) (fail "No runnable Rust examples in ~A." lesson))
           (format t "Verified ~D Rust examples with toolchain ~A.~%" examples toolchain))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(handler-case (main)
  (error (condition)
    (format *error-output* "verify-examples: ~A~%" condition)
    (uiop:quit 1)))
