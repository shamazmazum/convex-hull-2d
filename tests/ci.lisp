(defun do-all()
  (handler-case
      (asdf:load-system :convex-hull-2d/tests)
    (error ()
      (uiop:quit 1)))
  (uiop:quit
   (if (uiop:call-function "convex-hull-2d/tests:run-tests")
       0 1)))

(do-all)
