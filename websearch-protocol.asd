(defsystem "websearch-protocol"
  :version "0.2.1"
  :description "CLOS web search protocol for cl-stack (SearXNG JSON + fetch-page)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "http-protocol" "0.5.0")
               (:version "json-protocol" "0.22.0")
               (:version "encoding-protocol" "0.3.0")
               (:version "html-protocol" "0.1.3")
               (:version "html-backend-plump" "0.1.3")
               (:version "mime-protocol" "0.4.0")
               "quri")
  :properties (:cl-repo
               (:ci (:with ("websearch-protocol/capability"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "protocol")
               (:file "searxng")
               (:file "mock"))
  :in-order-to ((test-op (test-op "websearch-protocol/tests"))))

(defsystem "websearch-protocol/capability"
  :version "0.2.0"
  :description "capability-protocol :web-search adapter over websearch-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("websearch-protocol" "capability-protocol")
  :serial t
  :pathname "src/capability"
  :components ((:file "adapter"))
  :in-order-to ((test-op (test-op "websearch-protocol/tests"))))

(defsystem "websearch-protocol/tests"
  :depends-on ("websearch-protocol" "websearch-protocol/capability" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "protocol-test")
               (:file "restarts-test")
               (:file "capability-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
