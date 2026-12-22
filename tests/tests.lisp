(in-package :convex-hull-2d/tests)

(defun run-tests ()
  (let ((*num-trials* 10000)
        (*random-state* (make-random-state t)))
    (explain! (run 'convex-hull))))

(defun gen-point (f)
  (lambda ()
    (ch:point (funcall f) (funcall f))))

(picolens:gen-lenses ch:point
  (ch:point-x x)
  (ch:point-y y))

(def-suite convex-hull :description "The main test suite")

(in-suite convex-hull)

(test convexity
  (for-all ((points (gen-list :length   (gen-integer :min 300 :max 1000)
                              :elements (gen-point   (gen-float :bound 3000d0
                                                                :type  'double-float)))))
    (let ((ch-points (ch:convex-hull-points (ch:convex-hull points))))
      (is-true
       (every
        (lambda (point)
          (or (find point ch-points)
              (notany
               #'identity
               (maplist
                (lambda (ps)
                  (let ((p1 (first ps))
                        (p2 (or (second ps) (first ch-points))))
                    (ch:leftp p1 p2 point)))
                ch-points))))
        points)))))

(test members
  (for-all ((points (gen-list :length   (gen-integer :min 300 :max 1000)
                              :elements (gen-point   (gen-float :bound 3000d0
                                                                :type  'double-float)))))
    (let* ((hull  (ch:convex-hull points))
           (trias (ch:triangularize hull))
           (inside-points (set-difference points (ch:convex-hull-points hull))))
      (is-true
       (every
        (lambda (point)
          (ch:inside-convex-hull-p trias point))
        inside-points)))))

(test not-members
  (for-all ((ps1 (gen-list :length   (gen-integer :min 300 :max 1000)
                           :elements (gen-point (gen-float :bound 3000d0
                                                           :type  'double-float))))
            (ps2 (gen-list :length   (gen-integer :min 300 :max 1000)
                           :elements (gen-point (gen-float :bound 3000d0
                                                           :type  'double-float)))))
    (let* ((outside-ps (picolens:over
                        (picolens:compose #'picolens:all #'x)
                        (lambda (x) (+ x 6010d0))
                        ps2))
           (trias (ch:triangularize (ch:convex-hull ps1))))
      (is-true
       (notany
        (lambda (point)
          (ch:inside-convex-hull-p trias point))
        outside-ps)))))

(test perimeter-and-surface
  (for-all ((points (gen-list :length   (gen-integer :min 5000 :max 5200)
                              :elements (gen-point (gen-float :bound 1d0
                                                              :type  'double-float)))))
    (let ((trias (ch:triangularize (ch:convex-hull points))))
      (is (approx:approxp (ch:convex-hull-perimeter trias) 8 :rtol 0.05))
      (is (approx:approxp (ch:convex-hull-surface   trias) 4 :rtol 0.05)))))
