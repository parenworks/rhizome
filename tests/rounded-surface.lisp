;;; Tests the antialiased rounded-rectangle helpers in surface.lisp:
;;; the signed distance to a rounded rect's outline, the coverage of a
;;; pixel at an edge, the premultiplied pixel of a fill under a border,
;;; and the counter of distance calls. Pure arithmetic; no buffer, no
;;; compositor.
(ql:quickload :rhizome)

(in-package #:rhizome)

(configure '(:bar (:enabled nil)))

(defvar *rs-pass* 0)
(defvar *rs-fail* 0)

(defun rs-ok (name actual expected)
  (if (equal actual expected)
      (progn (incf *rs-pass*) (format t "~&PASS: ~A~%" name))
      (progn (incf *rs-fail*)
             (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                     name actual expected))))

(defun rs-near (a b)
  "True when A and B differ by less than 1e-4."
  (< (abs (- a b)) 1.0e-4))

(defun rs-distance (x y)
  "Signed distance from (X Y) to the 20 x 10 rect with corner radius 4."
  (rounded-rect-distance (float x 1.0) (float y 1.0) 20.0 10.0 4.0))

(defun rs-pixel-coverage (px py)
  "Coverage of pixel (PX PY) of the 20 x 10 rect with corner radius 4,
sampled at the pixel centre."
  (edge-coverage (rs-distance (+ px 0.5) (+ py 0.5))))

;;; --- Signed distance ---

(rs-ok "the centre lies 5 px inside, the distance to the long edges"
       (rs-near (rs-distance 10 5) -5.0) t)
(rs-ok "a point 5 px right of the right edge lies 5 px outside"
       (rs-near (rs-distance 25 5) 5.0) t)
(rs-ok "a point on the left edge lies on the outline"
       (rs-near (rs-distance 0 5) 0.0) t)
(rs-ok "a point on the top edge lies on the outline"
       (rs-near (rs-distance 10 0) 0.0) t)
(rs-ok "the square corner point lies outside the rounded corner"
       (rs-near (rs-distance 0 0) (- (sqrt 32.0) 4.0)) t)
(let ((arc (- 4.0 (/ 4.0 (sqrt 2.0)))))
  (rs-ok "a point on the corner arc lies on the outline"
         (rs-near (rs-distance arc arc) 0.0) t))
(rs-ok "a radius over half the shorter side is clamped to it"
       (rs-near (rounded-rect-distance 0.0 0.0 20.0 10.0 50.0)
                (- (sqrt 50.0) 5.0))
       t)

;;; --- Edge coverage ---

(rs-ok "a pixel half a pixel or more inside is fully covered"
       (list (edge-coverage -5.0) (edge-coverage -0.5)) '(1.0 1.0))
(rs-ok "a pixel half a pixel or more outside is not covered"
       (list (edge-coverage 5.0) (edge-coverage 0.5)) '(0.0 0.0))
(rs-ok "a pixel centred on the edge is half covered"
       (edge-coverage 0.0) 0.5)
(rs-ok "coverage falls linearly across the edge"
       (edge-coverage 0.25) 0.25)

;;; --- A corner pixel ---

(rs-ok "the corner pixel outside the arc is not covered"
       (rs-pixel-coverage 0 0) 0.0)
(let ((coverage (rs-pixel-coverage 0 1)))
  (rs-ok "a pixel the corner arc crosses is partly covered"
         (and (< 0.0 coverage 1.0) (rs-near coverage (- 4.5 (sqrt 18.5))))
         t))
(rs-ok "a pixel on the straight edge away from the corners is fully covered"
       (rs-pixel-coverage 10 0) 1.0)

;;; --- The premultiplied pixel ---

(rs-ok "a fully covered fill with no border is the fill colour"
       (rounded-surface-pixel 255 0 10 20 30 200 100 50 255) #xFF0A141E)
(rs-ok "a fully covered border is the border colour"
       (rounded-surface-pixel 255 255 10 20 30 200 100 50 255) #xFFC86432)
(rs-ok "a half covered white fill is premultiplied by its coverage"
       (rounded-surface-pixel 128 0 255 255 255 0 0 0 255) #x80808080)
(rs-ok "the surface alpha scales the alpha and every channel"
       (rounded-surface-pixel 255 0 254 254 254 0 0 0 128) #x807F7F7F)
(rs-ok "no coverage is a transparent pixel"
       (rounded-surface-pixel 0 0 10 20 30 200 100 50 255) 0)

;;; --- The call counter ---

(let ((before *rounded-rect-distance-calls*))
  (rs-distance 1 1)
  (rs-distance 2 2)
  (rs-distance 3 3)
  (rs-ok "each distance call adds one to the counter"
         (- *rounded-rect-distance-calls* before) 3))

(format t "~&=== ~A passed, ~A failed ===~%" *rs-pass* *rs-fail*)
(uiop:quit (if (zerop *rs-fail*) 0 1))
