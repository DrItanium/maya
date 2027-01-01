(deffunction build-test-case-list
             ()
             (bind ?base-directory 
                   ".")
             (bind ?test-cases
                   (create$))
             (progn$ (?entry (get-directory-contents ?base-directory))
                     (if (filep ?entry) then
                       (if (eq (get-file-extension ?entry)
                               ".tst") then
                         (bind ?test-cases
                               ?test-cases
                               ?entry))))
             ?test-cases)

(deffunction init
             ()
             
             (printout stdout 
                       "Running clips 64x test cases" crlf)
             (progn$ (?tc (build-test-case-list))
                     (format stdout
                             "outcome of running %s: %s%n"
                             ?tc
                             (in-separate-environment:batch* ?tc)))
             (printout stdout
                       "done" crlf))



; from the test_suite directory do
; maya --f2 ../runner.clp --exit
