(uiop:define-package #:40ants-ci-tests/core
  (:use #:cl)
  (:import-from #:40ants-ci/github
                #:prepare-data)
  (:import-from #:40ants-ci/jobs/job
                #:steps)
  (:import-from #:40ants-ci/jobs/linter
                #:linter)
  (:import-from #:rove
                #:testing
                #:ok
                #:deftest))
(in-package 40ants-ci-tests/core)


(deftest linter-mallet-steps
  (flet ((step-data (job)
           (mapcar #'prepare-data (steps job))))
    (let ((default-steps (step-data (linter :asdf-systems '("example")
                                           :check-imports t))))
      (testing "Mallet is absent unless enabled"
        (ok (not (find "Install Mallet" default-steps
                       :key (lambda (step) (cdr (assoc "name" step :test #'equal)))
                       :test #'equal)))
        (ok (equal default-steps
                   (step-data (linter :asdf-systems '("example")
                                      :check-imports t
                                      :mallet nil
                                      :mallet-paths '("src"))))))
      (testing "Opting in appends the Mallet steps and scans the repository root"
        (let* ((enabled-steps (step-data (linter :asdf-systems '("example")
                                                :check-imports t
                                                :mallet t)))
               (mallet-steps (nthcdr (length default-steps) enabled-steps)))
          (ok (equal default-steps (subseq enabled-steps 0 (length default-steps))))
          (ok (equal (mapcar (lambda (step) (cdr (assoc "name" step :test #'equal)))
                             mallet-steps)
                     '("Install Mallet" "Run Mallet")))
          (ok (equal (cdr (assoc "run" (second mallet-steps) :test #'equal))
                     "mallet ."))))
      (testing "Explicit paths become individual shell arguments"
        (let* ((enabled-steps (step-data (linter :asdf-systems '("example")
                                                :mallet t
                                                :mallet-paths '("src dir"
                                                                "it's-$literal.asd"
                                                                "-project.asd"))))
               (command (cdr (assoc "run" (car (last enabled-steps)) :test #'equal))))
          (ok (equal (uiop:run-program
                      (list "bash" "-c"
                            (concatenate 'string
                                         "mallet() { printf '%s\\n' \"$@\"; }; "
                                         command))
                      :output :lines)
                     '("src dir" "it's-$literal.asd" "./-project.asd"))))))))
