(uiop:define-package #:40ants-mcp-tests/core
  (:use #:cl)
  (:import-from #:rove
                #:deftest
                #:ok))
(in-package #:40ants-mcp-tests/core)


(deftest test-example ()
  (ok t "Replace this test with something useful."))
