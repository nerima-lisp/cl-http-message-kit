(progn (require :asdf) (funcall (find-symbol "LOAD-SYSTEM" "ASDF") "cl-weave") (funcall (find-symbol "TEST-SYSTEM" "ASDF") "cl-http-message-kit"))
