(defsystem "doc-extract-render"
  :version "0.1.2"
  :description "Markdown and HTML render/parse for extracted-document (C3e)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "doc-extract-protocol" "0.3.0") "html-protocol"
               ;; 0.1.2: UTF-8 decode (#3)
               (:version "cl-stack-pathlib" "0.11.0"))
  :properties (:cl-repo (:ci (:with ("html-backend-plump"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "render")
               (:file "html")
               (:file "parse-html")
               (:file "parse-markdown"))
  :in-order-to ((test-op (test-op "doc-extract-render/tests"))))

(defsystem "doc-extract-render/tests"
  :depends-on ("doc-extract-render" "html-backend-plump" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "helpers")
               (:file "render-test")
               (:file "render-property-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
