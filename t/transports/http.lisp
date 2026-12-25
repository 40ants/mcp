(uiop:define-package #:40ants-mcp-tests/transports/http
  (:use #:cl
        #:rove)
  (:import-from #:40ants-mcp/http-transport
                #:transport-lack-app
                #:transport-message-handler
                #:make-request-handler
                #:http-transport
                #:transport-app
                #:start-loop
                #:stop-loop
                #:transport-server
                #:transport-running-p)
  (:import-from #:yason)
  (:import-from #:lack/test
                #:generate-env)
  (:import-from #:serapeum
                #:dict)
  (:import-from #:40ants-mcp/server/definition
                #:handle-message
                #:initialize-rpc-server))
(in-package #:40ants-mcp-tests/transports/http)


(defun make-json-rpc-request (method params &key id)
  "Create a JSON-RPC request object"
  (let ((payload
          (dict "jsonrpc" "2.0"
                "method" method
                "params" params)))
    (when id
      (setf (gethash "id" payload)
            id))
    
    (yason:with-output-to-string* ()
      (yason:encode payload))))


(deftest http-transport-test
  (testing "Basic HTTP transport functionality"
    (let* ((transport (make-instance 'http-transport :port 8081))
           (app (transport-lack-app transport))
           (messages nil)
           ;; No tools for this test:
           (rpc-server (initialize-rpc-server nil)))
      
      (setf (transport-message-handler transport)
            (lambda (message)
              (let ((result (handle-message rpc-server message)))
                (push message messages)
                (values result))))
      
      (testing "POST to /mcp endpoint"
        (let* ((request (make-json-rpc-request "echo"
                                               (dict "text" "Hello World!")
                                               :id 1))
               (response (funcall app
                                  (generate-env "/mcp"
                                                :method :post
                                                :content request
                                                :headers '(("content-type" . "application/json")
                                                           ("mcp-protocol-version" . "2025-06-18"))))))
          (ok (= 200 (first response))
              "Response status should be 200")
          (ok (equal "application/json"
                     (getf (second response) :content-type))
              "Response should have JSON content type")))

      (testing "GET to /mcp endpoint should return 404"
        (let ((response (funcall app
                                 (generate-env "/mcp"))))
          (ok (typep response 'function)
              "GET requests should a function for handling SSE")

          (when (typep response 'function)
            ;; (= 200 (first response))
            ;; TODO: call it to see response code and headers
            nil
            )
          ))

      (testing "POST to wrong endpoint should return 404"
        (let ((response (funcall app
                                 (generate-env "/wrong-path"
                                               :method :post))))
          (ok (= 404 (first response))
              "Wrong paths should return 404")))

      (testing "Invalid JSON should return error"
        (let ((response (funcall app
                                 (generate-env "/mcp"
                                               :method :post
                                               :content "invalid json"
                                               :headers '(("content-type" . "application/json")
                                                          ("mcp-protocol-version" . "2025-06-18"))))))
          (ok (= 400 (first response))
              "Invalid JSON should return 400 Bad Request"))))))


(deftest http-transport-notifications-test
  (testing "JSON-RPC notification handling"
    (let ((transport (make-instance 'http-transport :port 8082))
          (messages nil)
          (rpc-server (initialize-rpc-server nil)))
      
      (setf (transport-message-handler transport)
            (lambda (message)
              (let ((result (handle-message rpc-server message)))
                (push message messages)
                (values result))))
      
      (unwind-protect
           (testing "Notification should return 202 Accepted"
             (let* ((request (make-json-rpc-request "echo"
                                                    (alexandria:alist-hash-table
                                                     '(("text" . "Hello World!"))
                                                     :test 'equal)))
                    (response (funcall (transport-lack-app transport)
                                       (generate-env "/mcp"
                                                     :method :post
                                                     :content request
                                                     :headers '(("content-type" . "application/json")
                                                                ("mcp-protocol-version" . "2025-06-18"))))))
               (ok (= 202 (first response))
                   "Notifications should return 202 Accepted")))))))


(defmacro with-mocked-function ((name mock) &body body)
  "Temporarily replace a global function binding NAME with MOCK."
  (let ((original (gensym "ORIGINAL-FDEFINITION")))
    `(let ((,original (fdefinition ',name)))
       (unwind-protect
            (progn
              (setf (fdefinition ',name) ,mock)
              ,@body)
         (setf (fdefinition ',name) ,original)))))


(deftest http-transport-clackup-arguments-test
  (testing "start-loop should run the server without the debugger and without default middlewares"
    (let* ((transport (make-instance 'http-transport
                                     :port 8083
                                     :interface "127.0.0.1"))
           (fake-server (gensym "FAKE-CLACK-SERVER"))
           (captured-app nil)
           (captured-args nil)
           (not-passed '(not-passed)))
      (with-mocked-function
          (clack:clackup
           (lambda (app &rest args)
             (setf captured-app
                   app
                   captured-args
                   args)
             fake-server))
        ;; Should not bind any real port, because clack:clackup is mocked:
        (start-loop transport
                    (lambda (message)
                      (declare (ignore message))
                      (values))))
      
      (ok (eq (transport-server transport)
              fake-server)
          "Server returned by clack:clackup should be stored in the transport")
      (ok (eq captured-app
              (transport-lack-app transport))
          "The transport's Lack app should be passed to clack:clackup")
      (ok (eq (getf captured-args :server)
              :hunchentoot)
          "Server should be hunchentoot")
      (ok (equal (getf captured-args :address)
                 "127.0.0.1")
          "Interface should be passed as :address")
      (ok (eql (getf captured-args :port)
               8083)
          "Port should be passed as :port")
      (ok (null (getf captured-args :use-thread
                      not-passed))
          "Server should not spawn a separate thread")
      (ok (null (getf captured-args :debug
                      not-passed))
          ":debug should be NIL, otherwise an unhandled error drops SBCL into the debugger and the listener thread hangs")
      (ok (null (getf captured-args :use-default-middlewares
                      not-passed))
          ":use-default-middlewares should be NIL, otherwise the backtrace middleware prints multi-line traces into stderr")
      (ok (getf captured-args :silent)
          ":silent should be T to hide the clack's startup message"))))


#+sbcl
(deftest http-transport-stop-loop-join-thread-error-test
  (testing "stop-loop should not propagate SB-THREAD:JOIN-THREAD-ERROR from clack:stop"
    (let ((transport (make-instance 'http-transport :port 8084))
          (stop-called nil))
      (setf (transport-server transport)
            (gensym "FAKE-CLACK-SERVER"))
      (with-mocked-function
          (clack:stop
           (lambda (server)
             (declare (ignore server))
             (setf stop-called
                   t)
             ;; The :abort value for :problem is needed so that the
             ;; condition can be printed:
             (error 'sb-thread:join-thread-error
                    :thread sb-thread:*current-thread*
                    :problem :abort)))
        ;; This call should not signal join-thread-error:
        (stop-loop transport))
      
      (ok stop-called
          "clack:stop should be called even if it errors")
      (ok (not (transport-running-p transport))
          "Transport should be marked as stopped despite the error"))))
