;;; Frame trees for Rhizome — StumpWM's core data structure
;;;
;;; StumpWM doesn't have "layouts" in the i3 sense: the screen is a
;;; recursive binary tree of FRAMES (rectangles) that the user carves
;;; up interactively. Internal nodes are splits (a direction and a
;;; dividing line), leaves are frames holding windows — one visible at
;;; a time, cycled with C-t n/p. New windows open into the current
;;; frame; an empty frame stays or closes as (:frames (:prune-empty ...))
;;; says; master-stack, even and monocle are all just particular trees.
;;;
;;;   C-t s / C-t S    split the current frame (side-by-side / stacked)
;;;   C-t R            remove the current split (merge into sibling)
;;;   C-t arrows       move focus between frames
;;;   C-t n / C-t p    cycle the windows in the current frame
;;;
;;; Each output keeps one tree per workspace (the StumpWM per-group
;;; layout). Trees are pure client-side state: the manage pass proposes
;;; each frame's visible window its rectangle, the render pass places
;;; it — the same river requests the preset layouts used.

(in-package #:rhizome)

(defparameter *frame-min-size* 50
  "Smallest frame dimension a split or resize may produce.")

;;; --- Frame structure ---

(defstruct frame
  "A rectangular region of an output that can hold windows."
  (x 0 :type integer)
  (y 0 :type integer)
  (width 0 :type integer)
  (height 0 :type integer)
  (parent nil :type (or null frame))
  (first-child nil :type (or null frame))
  (second-child nil :type (or null frame))
  (split-direction nil :type (or null (member :horizontal :vertical)))
  ;; T when an explicit split command divided this node; under the
  ;; :auto policy its empty child leaves survive the manage pass.
  (user-split nil :type boolean)
  (windows nil :type list))

(defvar *frame-trees* (make-hash-table :test 'equal)
  "Maps (OUTPUT . WORKSPACE) to the root frame of its tree.")
(defvar *current-frames* (make-hash-table :test 'equal)
  "Maps (OUTPUT . WORKSPACE) to the frame commands act on.")

(defun frame-key (output workspace)
  (cons output workspace))

(defun frame-tree-for (output workspace)
  "The workspace's frame tree, created on first use as a single
full-screen frame (the StumpWM default — split from there)."
  (or (gethash (frame-key output workspace) *frame-trees*)
      (setf (gethash (frame-key output workspace) *frame-trees*)
            (make-frame
              :width (output-width output)
              :height (max 0 (- (output-height output)
                                (bar-reserved-height output)))))))

(defun frame-leaves (frame)
  "All leaf frames of the tree rooted at FRAME, in layout order."
  (if (frame-first-child frame)
      (append (frame-leaves (frame-first-child frame))
              (frame-leaves (frame-second-child frame)))
      (list frame)))

(defun frame-sibling (frame)
  "FRAME's sibling under its parent, or NIL at the root."
  (let ((parent (frame-parent frame)))
    (and parent
         (if (eq (frame-first-child parent) frame)
             (frame-second-child parent)
             (frame-first-child parent)))))

(defun frame-current-window (frame)
  "The window FRAME shows: its focused window if any, else the first."
  (or (find-if #'window-focused-p (frame-windows frame))
      (first (frame-windows frame))))

(defun frame-push-window (win frame)
  "Put WIN in FRAME, making it the frame's visible window."
  (push win (frame-windows frame))
  (setf (window-frame win) frame))

(defun frame-remove-window (win)
  "Take WIN out of whatever frame holds it."
  (let ((frame (window-frame win)))
    (when frame
      (setf (frame-windows frame)
            (remove win (frame-windows frame)))
      (setf (window-frame win) nil))))

(defun current-frame-for (output workspace)
  "The frame commands act on: the focused window's frame when its
window lives on this workspace and that frame is a leaf of the tree,
else the stored pointer, else the first leaf."
  (let* ((key (frame-key output workspace))
         (root (frame-tree-for output workspace))
         (leaves (frame-leaves root))
         (stored (gethash key *current-frames*))
         (focused (find-if #'window-focused-p (all-windows))))
    (or (and focused
             (window-frame focused)
             (eq (window-output focused) output)
             (eql (window-workspace focused) workspace)
             (member (window-frame focused) leaves :test #'eq)
             (window-frame focused))
        (and stored
             (member stored leaves)
             stored)
        (first leaves))))

;;; --- Tree editing ---

(defun split-frame (frame direction ratio)
  "Split FRAME in DIRECTION (:horizontal side-by-side, :vertical
stacked) at RATIO (0.0-1.0). Returns the new (second) child frame."
  (let ((first (make-frame :parent frame))
        (second (make-frame :parent frame)))
    (setf (frame-split-direction frame) direction
          (frame-user-split frame) nil
          (frame-first-child frame) first
          (frame-second-child frame) second)
    (ecase direction
      (:horizontal
       (let ((split-x (+ (frame-x frame)
                          (floor (* (frame-width frame) ratio)))))
         (setf (frame-x first) (frame-x frame)
               (frame-y first) (frame-y frame)
               (frame-width first) (- split-x (frame-x frame))
               (frame-height first) (frame-height frame)
               (frame-x second) split-x
               (frame-y second) (frame-y frame)
               (frame-width second) (- (+ (frame-x frame) (frame-width frame))
                                       split-x)
               (frame-height second) (frame-height frame))))
      (:vertical
       (let ((split-y (+ (frame-y frame)
                          (floor (* (frame-height frame) ratio)))))
         (setf (frame-x first) (frame-x frame)
               (frame-y first) (frame-y frame)
               (frame-width first) (frame-width frame)
               (frame-height first) (- split-y (frame-y frame))
               (frame-x second) (frame-x frame)
               (frame-y second) split-y
               (frame-width second) (frame-width frame)
               (frame-height second) (- (+ (frame-y frame) (frame-height frame))
                                        split-y)))))
    second))

(defun split-current-frame (output workspace direction &optional (ratio 1/2))
  "Split the current frame. The current window stays in the first
child; the placement policy picks what the new (second) child shows
(see placement-fill-new-frame). The current frame stays on the
original half, the first child, as StumpWM's hsplit and vsplit keep
focus. The split is user-made, so its frames stay when they go empty (see
prune-empty-frames)."
  (let ((frame (current-frame-for output workspace)))
    (split-frame frame direction ratio)
    (setf (frame-user-split frame) t)
    ;; Windows move down to the first child
    (let ((first (frame-first-child frame)))
      (dolist (win (frame-windows frame))
        (setf (window-frame win) first))
      (setf (frame-windows first) (frame-windows frame)
            (frame-windows frame) nil))
    (placement-fill-new-frame (frame-second-child frame) output workspace)
    (setf (gethash (frame-key output workspace) *current-frames*)
          (frame-first-child frame))
    (message "split")
    (request-manage-dirty)))

(defun remove-current-split (output workspace)
  "Remove the current frame's split: its windows merge into the
sibling frame, which takes over the parent's rectangle. The removed
split's user mark goes with it; a split below the sibling keeps its
own. No-op at the root."
  (let* ((frame (current-frame-for output workspace))
         (parent (frame-parent frame)))
    (unless parent
      (message "no split to remove")
      (return-from remove-current-split))
    (let ((sibling (frame-sibling frame)))
      ;; Windows merge in, behind the sibling's own current window
      (setf (frame-windows sibling)
            (append (frame-windows sibling) (frame-windows frame)))
      (dolist (win (frame-windows sibling))
        (setf (window-frame win) sibling))
      ;; The sibling takes over the parent's rectangle and position
      (setf (frame-x sibling) (frame-x parent)
            (frame-y sibling) (frame-y parent)
            (frame-width sibling) (frame-width parent)
            (frame-height sibling) (frame-height parent)
            (frame-parent sibling) (frame-parent parent))
      (let ((grand (frame-parent parent)))
        (cond (grand
               (if (eq (frame-first-child grand) parent)
                   (setf (frame-first-child grand) sibling)
                   (setf (frame-second-child grand) sibling)))
              (t
               (setf (gethash (frame-key output workspace) *frame-trees*)
                     sibling))))
      (setf (frame-user-split parent) nil)
      (setf (gethash (frame-key output workspace) *current-frames*) sibling)
      (message "split removed")
      (request-manage-dirty))))

(defun resize-current-split (output workspace delta)
  "Move the dividing line between the current frame and its sibling by
DELTA pixels along the split axis (clamped so both sides stay
usable). No-op at the root."
  (let* ((frame (current-frame-for output workspace))
         (parent (frame-parent frame)))
    (unless parent
      (message "no split to resize")
      (return-from resize-current-split))
    (let ((first (frame-first-child parent))
          (second (frame-second-child parent))
          (x2 (+ (frame-x parent) (frame-width parent)))
          (y2 (+ (frame-y parent) (frame-height parent))))
      (ecase (frame-split-direction parent)
        (:horizontal
         (let ((line (max (+ (frame-x parent) *frame-min-size*)
                          (min (- x2 *frame-min-size*)
                               (+ (frame-x first) (frame-width first) delta)))))
           (setf (frame-width first) (- line (frame-x first))
                 (frame-x second) line
                 (frame-width second) (- x2 line))))
        (:vertical
         (let ((line (max (+ (frame-y parent) *frame-min-size*)
                          (min (- y2 *frame-min-size*)
                               (+ (frame-y first) (frame-height first) delta)))))
           (setf (frame-height first) (- line (frame-y first))
                 (frame-y second) line
                 (frame-height second) (- y2 line)))))
      (request-manage-dirty))))

;;; --- Growing a frame into its neighbours ---
;;;
;;; grow-current-frame absorbs the one frame that shares the current
;;; frame's whole edge on one side; a frame covering more than 3/4 of
;;; the axis grows to the screen edge instead, as
;;; grow-current-frame-to-edge does. grow-current-frame-to-edge absorbs
;;; every frame between that edge and the screen edge. The absorbed
;;; frames' windows queue behind the shown window. Only the subtree
;;; under the lowest split holding every frame involved is rebuilt: a
;;; new split whose rectangle matches an old one takes its dividing line
;;; and user mark when that line is still valid. A frame spanning the
;;; whole screen on the growth axis has nothing to absorb, so
;;; grow-current-frame and grow-current-frame-to-edge halve it.

(defun frame-direction-axes (direction)
  "For DIRECTION, return (values AXIS CROSS SIGN): the axis the frame
grows along (:x or :y), the axis across it, and +1 toward larger
coordinates or -1 toward smaller ones."
  (ecase direction
    (:right (values :x :y 1))
    (:left  (values :x :y -1))
    (:down  (values :y :x 1))
    (:up    (values :y :x -1))))

(defun frame-span (frame axis)
  "FRAME's extent along AXIS (:x or :y) as (values LOW HIGH)."
  (ecase axis
    (:x (values (frame-x frame) (+ (frame-x frame) (frame-width frame))))
    (:y (values (frame-y frame) (+ (frame-y frame) (frame-height frame))))))

(defun frame-rect-list (frame)
  "FRAME's rectangle as (x y width height)."
  (list (frame-x frame) (frame-y frame)
        (frame-width frame) (frame-height frame)))

(defun frame-internal-nodes (frame)
  "The split (non-leaf) frames of the tree under FRAME."
  (when (frame-first-child frame)
    (append (list frame)
            (frame-internal-nodes (frame-first-child frame))
            (frame-internal-nodes (frame-second-child frame)))))

(defun frame-cut-valid-p (rects direction pos)
  "T when the line at POS (x for :horizontal, y for :vertical) crosses
none of RECTS."
  (every (lambda (r)
           (destructuring-bind (x y w h) r
             (ecase direction
               (:horizontal (or (<= (+ x w) pos) (>= x pos)))
               (:vertical   (or (<= (+ y h) pos) (>= y pos))))))
         rects))

(defun build-subtree-from-leaves (items old-nodes)
  "Build a split tree over ITEMS, a list of (LEAF X Y W H), without
modifying any LEAF. Returns the new root (a LEAF itself when ITEMS
holds one), or NIL when the rectangles form no split tree. A node
whose rectangle matches one of OLD-NODES reuses that node's dividing
line and user mark when the line is still valid; any other new split
is marked as a user split when one of OLD-NODES was."
  (let ((marked (some #'frame-user-split old-nodes))
        (leaf-of (make-hash-table :test 'eq)))
    (labels ((bounds (rects)
               (let ((x1 (reduce #'min rects :key #'first))
                     (y1 (reduce #'min rects :key #'second))
                     (x2 (reduce #'max rects
                                 :key (lambda (r) (+ (first r) (third r)))))
                     (y2 (reduce #'max rects
                                 :key (lambda (r) (+ (second r) (fourth r))))))
                 (list x1 y1 (- x2 x1) (- y2 y1))))
             (old-cut (bnd rects)
               ;; (DIRECTION POS MARK) of the old split at BND, if valid
               (let ((old (find bnd old-nodes
                                :key #'frame-rect-list :test #'equal)))
                 (when old
                   (let* ((dir (frame-split-direction old))
                          (second (frame-second-child old))
                          (pos (if (eq dir :horizontal)
                                   (frame-x second)
                                   (frame-y second))))
                     (when (frame-cut-valid-p rects dir pos)
                       (list dir pos (frame-user-split old)))))))
             (split-at (rects dir pos)
               (let ((key (if (eq dir :horizontal) #'first #'second)))
                 (values (remove-if (lambda (r) (>= (funcall key r) pos)) rects)
                         (remove-if (lambda (r) (< (funcall key r) pos)) rects))))
             (build (rects)
               (if (null (rest rects))
                   (gethash (first rects) leaf-of)
                   (let* ((bnd (bounds rects))
                          (cut (or (old-cut bnd rects)
                                   (let ((found (frame-find-cut rects)))
                                     (and found
                                          (list (first found) (second found)
                                                marked))))))
                     (when cut
                       (destructuring-bind (dir pos mark) cut
                         (multiple-value-bind (a b) (split-at rects dir pos)
                           (let* ((fa (build a))
                                  (fb (and fa (build b))))
                             (when (and fa fb)
                               (destructuring-bind (x y w h) bnd
                                 (make-frame :x x :y y :width w :height h
                                             :split-direction dir
                                             :user-split mark
                                             :first-child fa
                                             :second-child fb)))))))))))
      (build (mapcar (lambda (item)
                       (let ((r (copy-list (rest item))))
                         (setf (gethash r leaf-of) (first item))
                         r))
                     items)))))

(defun absorb-frames (output workspace frame absorbed new-rect
                      &key quiet)
  "Grow FRAME to NEW-RECT (x y w h), removing the ABSORBED leaves and
queueing their windows, in order, behind FRAME's own. Rebuilds only
the subtree under the lowest split holding FRAME and every absorbed
leaf. Returns T, or returns NIL, changing nothing, when the remaining
frames form no split tree; unless QUIET, that refusal shows a
message."
  (let* ((lca (loop for node = (frame-parent frame) then (frame-parent node)
                    while node
                    when (subsetp absorbed (frame-leaves node))
                      return node))
         (items (loop for leaf in (frame-leaves lca)
                      unless (member leaf absorbed)
                        collect (cons leaf (if (eq leaf frame)
                                               new-rect
                                               (frame-rect-list leaf)))))
         (subtree (build-subtree-from-leaves items
                                             (frame-internal-nodes lca))))
    (unless subtree
      (unless quiet
        (message "cannot grow: the result is not a split tree"))
      (return-from absorb-frames nil))
    ;; The absorbed frames' windows queue behind FRAME's own
    (let ((moved (loop for leaf in absorbed append (frame-windows leaf))))
      (dolist (leaf absorbed)
        (setf (frame-windows leaf) nil
              (frame-parent leaf) nil))
      (setf (frame-windows frame) (append (frame-windows frame) moved))
      (dolist (win moved)
        (setf (window-frame win) frame)))
    (destructuring-bind (x y w h) new-rect
      (setf (frame-x frame) x (frame-y frame) y
            (frame-width frame) w (frame-height frame) h))
    ;; The rebuilt subtree takes the old one's slot
    (labels ((link (node)
               (when (frame-first-child node)
                 (setf (frame-parent (frame-first-child node)) node
                       (frame-parent (frame-second-child node)) node)
                 (link (frame-first-child node))
                 (link (frame-second-child node)))))
      (link subtree))
    (let ((grand (frame-parent lca)))
      (setf (frame-parent subtree) grand)
      (cond (grand
             (if (eq (frame-first-child grand) lca)
                 (setf (frame-first-child grand) subtree)
                 (setf (frame-second-child grand) subtree)))
            (t
             (setf (gethash (frame-key output workspace) *frame-trees*)
                   subtree))))
    (setf (gethash (frame-key output workspace) *current-frames*) frame)
    (request-manage-dirty)
    t))

(defun frames-beyond-edge (frame leaves direction &key touching)
  "The LEAVES other than FRAME that lie past FRAME's edge in DIRECTION
and overlap it across that axis. With TOUCHING, only those whose
facing edge lies on FRAME's edge."
  (multiple-value-bind (axis cross sign) (frame-direction-axes direction)
    (multiple-value-bind (lo hi) (frame-span frame axis)
      (multiple-value-bind (clo chi) (frame-span frame cross)
        (let ((edge (if (plusp sign) hi lo)))
          (remove-if-not
           (lambda (leaf)
             (and (not (eq leaf frame))
                  (multiple-value-bind (nlo nhi) (frame-span leaf axis)
                    (let ((facing (if (plusp sign) nlo nhi)))
                      (if touching
                          (= facing edge)
                          (if (plusp sign) (>= facing edge) (<= facing edge)))))
                  (multiple-value-bind (nclo nchi) (frame-span leaf cross)
                    (> (min chi nchi) (max clo nclo)))))
           leaves))))))

(defun frame-rect-along (frame axis lo hi)
  "FRAME's rectangle as (x y w h) with its AXIS extent set to LO..HI."
  (if (eq axis :x)
      (list lo (frame-y frame) (- hi lo) (frame-height frame))
      (list (frame-x frame) lo (frame-width frame) (- hi lo))))

(defun frame-spans-axis-p (frame root axis)
  "T when FRAME covers ROOT's whole extent along AXIS (:x or :y)."
  (equal (multiple-value-list (frame-span frame axis))
         (multiple-value-list (frame-span root axis))))

(defun halve-frame-toward (output workspace frame direction)
  "Split leaf FRAME in half across DIRECTION's axis and move its shown
window into the half on the DIRECTION side, which becomes the current
frame. The other half keeps the remaining windows, starting with the
one queued after the shown window. The split is user-made, so an empty
half stays under the :auto and :never prune policies; under :always
the next manage pass prunes it. Returns T. Shows a message and returns NIL, changing
nothing, when FRAME holds no window."
  (let ((shown (frame-current-window frame)))
    (unless shown
      (message "cannot grow ~A: the frame is empty"
               (string-downcase (symbol-name direction)))
      (return-from halve-frame-toward nil))
    (multiple-value-bind (axis cross sign) (frame-direction-axes direction)
      (declare (ignore cross))
      (split-frame frame (if (eq axis :x) :horizontal :vertical) 1/2)
      (setf (frame-user-split frame) t)
      (let* ((windows (frame-windows frame))
             (tail (member shown windows))
             (others (append (rest tail) (ldiff windows tail)))
             (target (if (plusp sign)
                         (frame-second-child frame)
                         (frame-first-child frame)))
             (vacated (frame-sibling target)))
        (setf (frame-windows frame) nil
              (frame-windows target) (list shown)
              (window-frame shown) target
              (frame-windows vacated) others)
        (dolist (win others)
          (setf (window-frame win) vacated))
        (setf (gethash (frame-key output workspace) *current-frames*) target)
        (request-manage-dirty)
        t))))

(defun grow-frame-to-screen-edge (output workspace frame root direction
                                  &key quiet)
  "Grow leaf FRAME to ROOT's edge in DIRECTION, absorbing every frame in
the way; their windows queue behind FRAME's own, nearest frame first.
Returns T. Returns NIL, changing nothing, when no frame lies that way,
when a frame in the way extends past FRAME's sides, or when the
result would form no split tree; unless QUIET, the last two show a
message."
  (let ((in-way (frames-beyond-edge frame (frame-leaves root) direction))
        (side (string-downcase (symbol-name direction))))
    (multiple-value-bind (axis cross sign) (frame-direction-axes direction)
      (multiple-value-bind (clo chi) (frame-span frame cross)
        (cond
          ((null in-way) nil)
          ((find-if (lambda (leaf)
                      (multiple-value-bind (nclo nchi) (frame-span leaf cross)
                        (or (< nclo clo) (> nchi chi))))
                    in-way)
           (unless quiet
             (message "cannot grow ~A to edge: a frame in the way overhangs ~
                       the ~A"
                      side (if (eq axis :x) "top or bottom" "sides")))
           nil)
          (t
           (multiple-value-bind (lo hi) (frame-span frame axis)
             (multiple-value-bind (rlo rhi) (frame-span root axis)
               (absorb-frames
                output workspace frame
                ;; Nearest frame first, ties in layout order
                (stable-sort (copy-list in-way) #'<
                             :key (lambda (leaf)
                                    (multiple-value-bind (nlo nhi)
                                        (frame-span leaf axis)
                                      (if (plusp sign) nlo (- nhi)))))
                (if (plusp sign)
                    (frame-rect-along frame axis lo rhi)
                    (frame-rect-along frame axis rlo hi))
                :quiet quiet)))))))))

(defun grow-current-frame (output workspace direction)
  "Grow the current frame into the frame beside it in DIRECTION (:left
:right :up :down). The neighbour must share the current frame's whole
edge on that side; it is removed and its windows queue behind the
shown window. A frame covering more than 3/4 of DIRECTION's axis
grows to the screen edge, as grow-current-frame-to-edge does, since
the space left on that side is under 1/4 of the axis. When that
growth is refused, the frame grows into the neighbour. A frame
spanning the whole screen on DIRECTION's axis splits in half (see
halve-frame-toward). Returns T. Shows a message and returns NIL,
changing nothing, in these cases:
- the frame only touches the screen edge;
- the frame spans the screen but is empty;
- the frames there do not line up with the edge;
- the result would form no split tree."
  (let* ((frame (current-frame-for output workspace))
         (root (frame-tree-for output workspace))
         (touching (frames-beyond-edge
                    frame (frame-leaves root)
                    direction :touching t))
         (side (string-downcase (symbol-name direction))))
    (multiple-value-bind (axis cross) (frame-direction-axes direction)
      (cond
        ((and (null touching) (frame-spans-axis-p frame root axis))
         (halve-frame-toward output workspace frame direction))
        ((null touching)
         (message "cannot grow ~A: constrained by the screen edge" side)
         nil)
        ((and (multiple-value-bind (lo hi) (frame-span frame axis)
                (multiple-value-bind (rlo rhi) (frame-span root axis)
                  (> (* 4 (- hi lo)) (* 3 (- rhi rlo)))))
              (grow-frame-to-screen-edge output workspace frame root direction
                                         :quiet t)))
        ((rest touching)
         (message "cannot grow ~A: ~D frames share that edge"
                  side (length touching))
         nil)
        ((not (equal (multiple-value-list (frame-span (first touching) cross))
                     (multiple-value-list (frame-span frame cross))))
         (message "cannot grow ~A: neighbour is ~A than this frame"
                  side (if (eq axis :x) "taller" "wider"))
         nil)
        (t
         (let ((target (first touching)))
           (multiple-value-bind (lo hi) (frame-span frame axis)
             (multiple-value-bind (nlo nhi) (frame-span target axis)
               (absorb-frames output workspace frame (list target)
                              (frame-rect-along frame axis
                                                (min lo nlo)
                                                (max hi nhi)))))))))))

(defun grow-current-frame-to-edge (output workspace direction)
  "Grow the current frame to the screen edge in DIRECTION (:left :right
:up :down), absorbing every frame in the way; their windows queue
behind the shown window, nearest frame first. A frame spanning the
whole screen on DIRECTION's axis splits in half instead (see
halve-frame-toward). Returns T. Shows a message and returns NIL,
changing nothing, in these cases:
- the frame only touches that screen edge;
- the frame spans the screen but is empty;
- a frame in the way extends past the current frame's sides;
- the result would form no split tree."
  (let* ((frame (current-frame-for output workspace))
         (root (frame-tree-for output workspace))
         (in-way (frames-beyond-edge frame (frame-leaves root) direction)))
    (cond
      ((and (null in-way)
            (frame-spans-axis-p frame root (frame-direction-axes direction)))
       (halve-frame-toward output workspace frame direction))
      ((null in-way)
       (message "cannot grow ~A: constrained by the screen edge"
                (string-downcase (symbol-name direction)))
       nil)
      (t
       (grow-frame-to-screen-edge output workspace frame root direction)))))

;;; --- Focus ---

(defun frame-at-direction (frame direction leaves)
  "The leaf nearest FRAME in DIRECTION (:left :right :up :down), or
NIL. Prefers frames that share an edge band; falls back to the
nearest in the raw direction."
  (let ((fx1 (frame-x frame)) (fy1 (frame-y frame))
        (fx2 (+ (frame-x frame) (frame-width frame)))
        (fy2 (+ (frame-y frame) (frame-height frame))))
    (flet ((in-dir-p (f)
             (let ((x1 (frame-x f)) (y1 (frame-y f))
                   (x2 (+ (frame-x f) (frame-width f)))
                   (y2 (+ (frame-y f) (frame-height f))))
               (ecase direction
                 (:right (>= x1 fx2))
                 (:left  (<= x2 fx1))
                 (:down  (>= y1 fy2))
                 (:up    (<= y2 fy1)))))
           (distance (f)
             (let ((x1 (frame-x f)) (y1 (frame-y f))
                   (x2 (+ (frame-x f) (frame-width f)))
                   (y2 (+ (frame-y f) (frame-height f))))
               (ecase direction
                 (:right (- x1 fx2))
                 (:left  (- fx1 x2))
                 (:down  (- y1 fy2))
                 (:up    (- fy1 y2)))))
           (overlaps-p (f)
             (let ((x1 (frame-x f)) (y1 (frame-y f))
                   (x2 (+ (frame-x f) (frame-width f)))
                   (y2 (+ (frame-y f) (frame-height f))))
               (ecase direction
                 ((:right :left) (> (min y2 fy2) (max y1 fy1)))
                 ((:down :up)    (> (min x2 fx2) (max x1 fx1)))))))
      (let ((cands (remove-if-not #'in-dir-p
                                  (remove frame leaves))))
        (let ((sorted (sort cands #'< :key #'distance)))
          (or (find-if #'overlaps-p sorted)
              (first sorted)))))))

(defun frames-focus-empty-p ()
  "True when (:frames (:focus-empty t)) lets frame focus move into an
empty frame."
  (and (config-getf '(:frames) :focus-empty :default nil) t))

(defun frames-cycle-skips-empty-p ()
  "True when (:frames (:cycle-skips-empty t)) makes fnext and fprev pass
over frames that hold no unminimized window."
  (and (config-getf '(:frames) :cycle-skips-empty :default nil) t))

(defun workspace-frame-leaf (output workspace index)
  "The leaf frame at 0-based INDEX in layout order of WORKSPACE's tree
on OUTPUT, or NIL when the tree has fewer leaves."
  (and (integerp index)
       (>= index 0)
       (nth index (frame-leaves (frame-tree-for output workspace)))))

(defun frame-focus-window (frame)
  "The window focusing FRAME gives keyboard focus to: its current
window unless minimized, else its first unminimized window, else NIL."
  (let ((current (frame-current-window frame)))
    (if (and current (not (window-minimized-p current)))
        current
        (find-if-not #'window-minimized-p (frame-windows frame)))))

(defun clear-keyboard-focus ()
  "Unfocus every window and queue a focus clear on every seat."
  (dolist (win (all-windows))
    (setf (window-focused-p win) nil))
  (dolist (seat (all-seats))
    (clear-focus seat)))

(defun focus-frame (output workspace frame)
  "Make FRAME the current frame of WORKSPACE on OUTPUT and move keyboard
focus with it: every seat focuses (frame-focus-window FRAME), or, when
FRAME holds no such window, keyboard focus clears, so a new window
opens in FRAME under the :focused placement entry. OUTPUT becomes the
output holding keyboard focus either way. Returns FRAME, or
NIL with nothing changed when OUTPUT does not show WORKSPACE or FRAME
is not a leaf of its tree."
  (when (and (eql (current-workspace output) workspace)
             (member frame (frame-leaves (frame-tree-for output workspace))
                     :test #'eq))
    (setf (gethash (frame-key output workspace) *current-frames*) frame)
    (note-keyboard-output output)
    (let ((win (frame-focus-window frame)))
      (if win
          (dolist (seat (all-seats))
            (focus-window win seat))
          (clear-keyboard-focus)))
    (request-manage-dirty)
    frame))

(defun frame-cycle-hidden-p (output workspace)
  "True when OUTPUT/WORKSPACE shows no frames for fnext and fprev: a
ribbon or a floating workspace, or the output expose is open on."
  (or (scroll-workspace-p output workspace)
      (floating-workspace-p output workspace)
      (and (frames-preserve-empty-p)
           (boundp '*expose-output*)
           (eq (symbol-value '*expose-output*) output))))

(defun frame-cycle-fullscreen-windows (output workspace)
  "The fullscreen windows of WORKSPACE on OUTPUT that are on screen:
unminimized, and either floating, the window their frame shows, or a
ribbon column in view (scroll-window-in-view-p)."
  (remove-if-not (lambda (win)
                   (and (window-fullscreen-p win)
                        (not (window-minimized-p win))
                        (or (window-floating-p win)
                            (let ((frame (window-frame win)))
                              (if frame
                                  (eq (frame-current-window frame) win)
                                  (scroll-window-in-view-p
                                   output workspace win))))))
                 (windows-on-workspace output workspace)))

(defun frame-cycle-current-target (output)
  "The stop on OUTPUT's current workspace that fnext and fprev start
from, or NIL when the focus there sits on no stop. The focused
window counts when it is one of the fullscreen stops, and its frame
when that frame is a leaf of the tree. With no focused window on the
workspace, the start is its current frame (current-frame-for), unless
fullscreen windows or a hidden workspace leave no frame stops."
  (let* ((workspace (current-workspace output))
         (fullscreen (frame-cycle-fullscreen-windows output workspace))
         (focused (find-if (lambda (win)
                             (and (window-focused-p win)
                                  (eq (window-output win) output)
                                  (eql (window-workspace win) workspace)))
                           (all-windows))))
    (cond (fullscreen
           (and focused (member focused fullscreen :test #'eq) focused))
          ((frame-cycle-hidden-p output workspace) nil)
          (focused
           (let ((frame (window-frame focused)))
             (and frame
                  (member frame (frame-leaves
                                 (frame-tree-for output workspace))
                          :test #'eq)
                  frame)))
          (t (current-frame-for output workspace)))))

(defun frame-cycle-output-stops (output &optional keep)
  "The fnext and fprev stops of OUTPUT's current workspace, in order,
each a list (OUTPUT WORKSPACE TARGET), where TARGET is a frame or a
fullscreen window. When frame-cycle-fullscreen-windows finds any, they
are the only stops, whatever the workspace type. Otherwise a hidden
workspace (frame-cycle-hidden-p) has none, and the stops are the
leaves in tree order, less those without a frame-focus-window under
(:frames (:cycle-skips-empty t)). KEEP, the frame the cycle starts
from, is never dropped."
  (let* ((workspace (current-workspace output))
         (fullscreen (frame-cycle-fullscreen-windows output workspace))
         (skip-empty (frames-cycle-skips-empty-p)))
    (mapcar (lambda (target) (list output workspace target))
            (cond (fullscreen fullscreen)
                  ((frame-cycle-hidden-p output workspace) '())
                  (t (remove-if (lambda (leaf)
                                  (and skip-empty
                                       (not (eq leaf keep))
                                       (null (frame-focus-window leaf))))
                                (frame-leaves
                                 (frame-tree-for output workspace))))))))

(defun frame-cycle-land (stop)
  "Move keyboard focus to STOP, a list (OUTPUT WORKSPACE TARGET), and
return TARGET. A frame, or a fullscreen window in a frame, takes focus
through focus-frame. A fullscreen float takes focus on every seat
directly, and OUTPUT becomes the output holding keyboard focus."
  (destructuring-bind (output workspace target) stop
    (if (frame-p target)
        (focus-frame output workspace target)
        (let ((frame (window-frame target)))
          (unless (and frame (focus-frame output workspace frame))
            (note-keyboard-output output)
            (dolist (seat (all-seats))
              (focus-window target seat))
            (request-manage-dirty))
          target))))

(defun cycle-frame (start delta)
  "Focus the stop DELTA steps from the current one, across every
output, wrapping: fnext for DELTA 1, fprev for -1. The stops run
through the outputs in all-outputs-sorted order, starting at START,
and through each output's frame-cycle-output-stops. When the focus on
START sits on no stop (frame-cycle-current-target), DELTA 1 goes to
START's first stop and DELTA -1 to its last; when START has no stop,
they go to the first stop after it and the last stop before it.
Returns the frame or fullscreen window focused, or NIL with nothing
changed when no other stop exists."
  (let* ((sorted (all-outputs-sorted))
         (pos (position start sorted :test #'eq))
         (current (and pos (frame-cycle-current-target start)))
         (own (and pos (frame-cycle-output-stops start current)))
         (stops (append own
                        (loop for output in (if pos
                                                (append (nthcdr (1+ pos) sorted)
                                                        (subseq sorted 0 pos))
                                                sorted)
                              append (frame-cycle-output-stops output))))
         (count (length stops)))
    (when (plusp count)
      (let* ((index (and current
                         (position current stops :key #'third :test #'eq)))
             (stop (nth (mod (cond (index (+ index delta))
                                   ((plusp delta) (1- delta))
                                   (t (+ (length own) delta)))
                             count)
                        stops)))
        (unless (eq (third stop) current)
          (frame-cycle-land stop))))))

(defun focus-frame-direction (output workspace direction)
  "Move frame focus one step in DIRECTION. If the target frame holds
windows, the nearest one takes keyboard focus. An empty target takes
focus only under (:frames (:focus-empty t)), through focus-frame;
otherwise only the stored current-frame pointer moves."
  (let* ((root (frame-tree-for output workspace))
         (target (frame-at-direction (current-frame-for output workspace)
                                     direction (frame-leaves root))))
    (when target
      (if (and (null (frame-focus-window target))
               (frames-focus-empty-p))
          (focus-frame output workspace target)
          (progn
            (setf (gethash (frame-key output workspace) *current-frames*)
                  target)
            (let ((win (frame-current-window target)))
              (when win
                (dolist (seat (all-seats))
                  (focus-window win seat))))
            (request-manage-dirty))))))

(defun move-window-to-frame-direction (output workspace direction)
  "Move the focused window to the frame in DIRECTION (StumpWM's
move-window): it becomes the target frame's visible window and keeps
keyboard focus. Floats stay put (they are not in the tiling)."
  (let* ((root (frame-tree-for output workspace))
         (leaves (frame-leaves root))
         (target (frame-at-direction (current-frame-for output workspace)
                                     direction leaves))
         (win (find-if #'window-focused-p (all-windows))))
    (cond ((null win) (message "no focused window"))
          ((window-floating-p win) (message "floats are not in the tiling"))
          ((null target) (message "no frame ~A" direction))
          ((eq (window-frame win) target) (message "already in that frame"))
          (t
           (frame-remove-window win)
           (frame-push-window win target)
           (dolist (seat (all-seats))
             (focus-window win seat))
           (request-manage-dirty)))))

(defun cycle-frame-window (output workspace &optional (delta 1))
  "Cycle the visible window of the current frame by DELTA (+1/-1).
With a single window this is a no-op."
  (let* ((frame (current-frame-for output workspace))
         (wins (remove-if #'window-minimized-p (frame-windows frame))))
    (when (cdr wins)
      (let* ((cur (frame-current-window frame))
             (pos (or (position cur wins :test #'eq) 0))
             (next (nth (mod (+ pos delta) (length wins)) wins)))
        (setf (frame-windows frame)
              (append (list next) (remove next (frame-windows frame))))
        (dolist (seat (all-seats))
          (focus-window next seat))
        (request-manage-dirty)))))

;;; --- Pull / exchange / frame tree collapse (StumpWM commands) ---

(defun pull-window-into-current-frame (win output workspace)
  "Pull WIN into the current frame, making it the visible window
(StumpWM's pull). Floats stay put."
  (cond ((null win) (message "no window"))
        ((window-floating-p win) (message "floats are not pulled into frames"))
        (t
         (frame-remove-window win)
         (frame-push-window win (current-frame-for output workspace))
         (dolist (seat (all-seats))
           (focus-window win seat))
         (request-manage-dirty))))

(defun pull-window-by-number (n &optional (output (current-output))
                                   (workspace (current-workspace output)))
  "Pull the window with number N into the current frame
(StumpWM's pull N)."
  (pull-window-into-current-frame (find-window-by-number n output workspace)
                                  output workspace))

(defun visible-frame-windows (output workspace)
  "The windows currently displayed by the workspace's frames."
  (remove nil
          (mapcar #'frame-current-window
                  (frame-leaves (frame-tree-for output workspace)))))

(defun pull-hidden-next (output workspace &optional (delta 1))
  "Pull the hidden window next (or previous, DELTA -1) by number from
the focused window into the current frame, wrapping at either end;
unnumbered windows sort last (StumpWM's pull-hidden-next/previous).
With no focused window on WORKSPACE, DELTA 1 takes the first hidden
window and DELTA -1 the last."
  (let* ((visible (visible-frame-windows output workspace))
         (tiled (remove-if #'window-floating-p
                           (windows-on-workspace output workspace)))
         (hidden (remove-if (lambda (w) (member w visible :test #'eq))
                            tiled))
         (focused (find-if #'window-focused-p tiled)))
    (flet ((by-number (windows)
             (stable-sort (copy-list windows)
                          (lambda (a b) (and a (or (null b) (< a b))))
                          :key #'window-number)))
      (if (null hidden)
          (message "no hidden windows")
          (let* ((ring (by-number
                        (remove-if-not (lambda (w)
                                         (or (eq w focused)
                                             (member w hidden :test #'eq)))
                                       tiled)))
                 (pos (and focused (position focused ring :test #'eq)))
                 (next (if pos
                           (nth (mod (+ pos (if (plusp delta) 1 -1))
                                     (length ring))
                                ring)
                           (if (plusp delta)
                               (first ring)
                               (car (last ring))))))
            (pull-window-into-current-frame next output workspace))))))

(defun exchange-window-direction (output workspace direction)
  "Swap the current frame's window with the one in the frame in
DIRECTION (StumpWM's exchange-direction). Focus follows the window
that arrives in the current frame."
  (let* ((root (frame-tree-for output workspace))
         (cur (current-frame-for output workspace))
         (target (frame-at-direction cur direction (frame-leaves root)))
         (w1 (frame-current-window cur))
         (w2 (and target (frame-current-window target))))
    (cond ((null w1) (message "no window in the current frame"))
          ((null target) (message "no frame ~A" direction))
          ((eq target cur) (message "already there"))
          (t
           (frame-remove-window w1)
           (when w2 (frame-remove-window w2))
           (frame-push-window w1 target)
           (when w2 (frame-push-window w2 cur))
           (when w2
             (dolist (seat (all-seats))
               (focus-window w2 seat)))
           (request-manage-dirty)))))

(defun frame-only (output workspace)
  "Collapse the workspace to a single frame: every window merges into
the current frame, which becomes the whole content area (StumpWM's
only, C-t Q). The removed splits' user marks go with them."
  (let* ((root (frame-tree-for output workspace))
         (leaves (frame-leaves root))
         (cur (current-frame-for output workspace))
         (wins (loop for leaf in leaves append (frame-windows leaf))))
    (if (= (length leaves) 1)
        (message "already the only frame")
        (progn
          (dolist (win wins)
            (setf (window-frame win) nil))
          (setf (frame-windows cur) wins)
          (dolist (win wins)
            (setf (window-frame win) cur))
          ;; The current frame becomes the root
          (setf (frame-x cur) 0
                (frame-y cur) 0
                (frame-width cur) (output-width output)
                (frame-height cur) (max 0 (- (output-height output)
                                              (bar-reserved-height output)))
                (frame-parent cur) nil
                (frame-first-child cur) nil
                (frame-second-child cur) nil
                (frame-split-direction cur) nil
                (frame-user-split cur) nil)
          (setf (gethash (frame-key output workspace) *frame-trees*) cur
                (gethash (frame-key output workspace) *current-frames*) cur)
          (request-manage-dirty)))))

(defun frame-balance (output workspace)
  "Equalize every split in the workspace's tree (StumpWM's
balance-frames)."
  (labels ((balance (frame)
             (when (frame-first-child frame)
               (let ((first (frame-first-child frame))
                     (second (frame-second-child frame))
                     (x (frame-x frame))
                     (y (frame-y frame))
                     (w (frame-width frame))
                     (h (frame-height frame)))
                 (ecase (frame-split-direction frame)
                   (:horizontal
                    (let ((half (floor w 2)))
                      (frame-set-rect first x y half h)
                      (frame-set-rect second (+ x half) y (- w half) h)))
                   (:vertical
                    (let ((half (floor h 2)))
                      (frame-set-rect first x y w half)
                      (frame-set-rect second x (+ y half) w (- h half)))))
                 (balance first)
                 (balance second)))))
    (balance (frame-tree-for output workspace))
    (request-manage-dirty)))

(defun frame-clear (output workspace)
  "Clear the current frame: its windows move out to the other frames,
round-robin (StumpWM's fclear)."
  (let* ((root (frame-tree-for output workspace))
         (leaves (frame-leaves root))
         (cur (current-frame-for output workspace))
         (others (remove cur leaves)))
    (cond ((null others)
           (message "no other frame to move windows to"))
          ((null (frame-windows cur))
           (message "frame is already empty"))
          (t
           (let ((rest (frame-windows cur)))
             (setf (frame-windows cur) nil)
             (loop for win in rest
                   for i from 0
                   do (frame-push-window win
                                          (nth (mod i (length others))
                                               others))))
           (request-manage-dirty)))))

;;; --- Frame dump/restore (StumpWM's fdump) ---
;;;
;;; A workspace's frame tree serializes to a readable sexp:
;;;
;;;   (:split :horizontal (0 0 1920 1060)
;;;     (:frame (0 0 960 1060) 1 2)
;;;     (:split :vertical (960 0 960 1060) (:frame ...) (:frame ...)))
;;;
;;; Windows are recorded by number; windows that no longer exist when
;;; the dump is restored are skipped, and tiled windows not mentioned
;;; in the dump pile onto the last frame. Rectangles scale
;;; proportionally when the output's content area changed since the
;;; dump.

(defun frame-dump-pathname (name)
  "Pathname of the frame dump NAME (rhizome-cmd dump-frame <name>)."
  (merge-pathnames
    (make-pathname :name (string-downcase (string name))
                   :type "lisp"
                   :directory '(:relative "frame-dumps"))
    (data-directory)))

(defun frame-tree-to-sexp (root)
  "Serialize the frame tree ROOT to a readable sexp (window numbers
per frame, the visible window first). A user split ends in :user t;
sexp-to-frame-tree rebuilds it as a user split, whose empty frames
survive :auto pruning."
  (labels ((walk (frame)
             (let ((rect (list :rect (frame-x frame) (frame-y frame)
                                   (frame-width frame)
                                   (frame-height frame))))
               (if (frame-first-child frame)
                   (list* :split (frame-split-direction frame) rect
                          (walk (frame-first-child frame))
                          (walk (frame-second-child frame))
                          (when (frame-user-split frame)
                            (list :user t)))
                   (list* :frame rect
                          (loop for w in (frame-windows frame)
                                collect (window-number w)))))))
    (walk root)))

(defun dump-rect (sexp)
  "The rectangle of a dump node, as (x y w h)."
  (rest (if (eq (first sexp) :split)
            (third sexp)
            (second sexp))))

(defun sexp-to-frame-tree (sexp sx sy)
  "Rebuild a frame tree from a dump sexp, scaling x/width by SX and
y/height by SY. The dump's number lists are ignored here; callers
assign windows after the tree is built. A split marked :user t
rebuilds as a user split; an unmarked one does not."
  (let* ((rect (dump-rect sexp))
         (frame (make-frame :x (round (* (first rect) sx))
                            :y (round (* (second rect) sy))
                            :width (max 1 (round (* (third rect) sx)))
                            :height (max 1 (round (* (fourth rect) sy))))))
    (if (eq (first sexp) :split)
        (let* ((direction (second sexp))
               (first (sexp-to-frame-tree (fourth sexp) sx sy))
               (second (sexp-to-frame-tree (fifth sexp) sx sy)))
          (setf (frame-split-direction frame) direction
                (frame-user-split frame) (and (getf (nthcdr 5 sexp) :user)
                                              t)
                (frame-first-child frame) first
                (frame-second-child frame) second
                (frame-parent first) frame
                (frame-parent second) frame)
          frame)
        frame)))

(defun dump-frame (output workspace file)
  "Write the workspace's frame tree to FILE (a printable sexp)."
  (ensure-directories-exist file)
  (with-open-file (s file :direction :output :if-exists :supersede)
    (write (frame-tree-to-sexp (frame-tree-for output workspace))
           :stream s :readably t))
  (message "dumped to ~A" file))

(defun dump-leaf-numbers (sexp)
  "The per-frame window number lists of a dump sexp, in leaf order."
  (if (eq (first sexp) :frame)
      (list (cddr sexp))
      (append (dump-leaf-numbers (fourth sexp))
              (dump-leaf-numbers (fifth sexp)))))

(defun restore-frame (output workspace file)
  "Rebuild the workspace's frame tree from a dump FILE."
  (let ((sexp (with-open-file (s file :direction :input)
                (read s))))
    (restore-workspace-from-sexp output workspace sexp)))

(defun restore-workspace-from-sexp (output workspace sexp)
  "Rebuild the workspace's frame tree from a dump sexp (see
frame-tree-to-sexp). Windows are placed by number; missing ones are
skipped, unmentioned tiled windows pile onto the last frame, and
rectangles scale when the output's content area changed since the
dump."
  (let* ((root-rect (dump-rect sexp))
         (content-w (output-width output))
         (content-h (max 0 (- (output-height output)
                              (bar-reserved-height output))))
         (sx (if (plusp (third root-rect))
                 (/ content-w (third root-rect)) 1))
         (sy (if (plusp (fourth root-rect))
                 (/ content-h (fourth root-rect)) 1))
         (tree (sexp-to-frame-tree sexp sx sy))
         (leaves (frame-leaves tree))
         (number-lists (dump-leaf-numbers sexp))
         (assigned '()))
    ;; Place windows by number, in frame order
    ;; Numbers are pushed in reverse so the first dumped window ends
    ;; up the frame's visible window (frame-push pushes front)
    (loop for leaf in leaves
          for numbers in number-lists
          do (dolist (n (reverse numbers))
                (let ((win (find-window-by-number n output workspace)))
                  (when (and win
                             (not (window-floating-p win))
                             (not (member win assigned :test #'eq)))
                    (frame-remove-window win)
                    (frame-push-window win leaf)
                    (push win assigned)))))
    ;; Tiled windows the dump didn't mention pile onto the last frame
    (let ((last (first (last leaves))))
      (dolist (win (windows-on-workspace output workspace))
        (when (and (not (window-floating-p win))
                   (not (member win assigned :test #'eq)))
          (frame-remove-window win)
          (frame-push-window win last)
          (push win assigned))))
    ;; Commit: swap the tree in; current frame = the first frame
    ;; that has windows, else the first leaf
    (setf (gethash (frame-key output workspace) *frame-trees*) tree
          (gethash (frame-key output workspace) *current-frames*)
          (or (find-if (lambda (l) (frame-windows l)) leaves)
              (first leaves)))
    (request-manage-dirty)
    tree))

;;; --- Tree construction from rectangles ---
;;;
;;; Layout templates (master-stack, even, monocle, custom user
;;; layouts) produce rectangles; these build a frame tree whose
;;; leaves are exactly those rectangles — when they form a valid
;;; guillotine partition. Otherwise the workspace falls back to a
;;; single frame (custom layouts with gaps/overlaps).

(defun frame-find-cut (rects)
  "Find a full cut through RECTS: a vertical line x=POS that no rect
crosses (→ :horizontal split) or a horizontal line y=POS (→ :vertical
split). Returns (DIRECTION POS LEFT/ABOVE RIGHT/BELOW), or NIL."
  (flet ((x2 (r) (+ (first r) (third r)))
         (y2 (r) (+ (second r) (fourth r))))
    (let ((min-x (reduce #'min (mapcar #'first rects)))
          (max-x (reduce #'max (mapcar #'x2 rects)))
          (min-y (reduce #'min (mapcar #'second rects)))
          (max-y (reduce #'max (mapcar #'y2 rects))))
      (dolist (pos (sort (remove-duplicates (mapcar #'first rects)) #'<))
        (when (and (> pos min-x) (< pos max-x))
          (let ((a (remove-if (lambda (r) (>= (first r) pos)) rects))
                (b (remove-if (lambda (r) (<= (x2 r) pos)) rects)))
            (when (= (+ (length a) (length b)) (length rects))
              (return-from frame-find-cut
                (list :horizontal pos a b))))))
      (dolist (pos (sort (remove-duplicates (mapcar #'second rects)) #'<))
        (when (and (> pos min-y) (< pos max-y))
          (let ((a (remove-if (lambda (r) (>= (second r) pos)) rects))
                (b (remove-if (lambda (r) (<= (y2 r) pos)) rects)))
            (when (= (+ (length a) (length b)) (length rects))
              (return-from frame-find-cut
                (list :vertical pos a b))))))
      nil)))

(defun build-tree-from-rects (rects)
  "Build a frame tree whose leaves are RECTS ((x y w h) each), or NIL
when they don't form a guillotine partition."
  (labels ((bounds (rs)
             (list (reduce #'min (mapcar #'first rs))
                   (reduce #'min (mapcar #'second rs))
                   (reduce #'max (mapcar (lambda (r) (+ (first r) (third r))) rs))
                   (reduce #'max (mapcar (lambda (r) (+ (second r) (fourth r))) rs))))
           (build (rs)
             (if (= 1 (length rs))
                 (destructuring-bind (x y w h) (first rs)
                   (make-frame :x x :y y :width w :height h))
                 (let ((cut (frame-find-cut rs)))
                   (when cut
                     (destructuring-bind (dir _pos a b) cut
                       (let* ((bnd (bounds rs))
                              (frame (make-frame
                                       :x (first bnd) :y (second bnd)
                                       :width (- (third bnd) (first bnd))
                                       :height (- (fourth bnd) (second bnd))
                                       :split-direction dir))
                              (fa (build a))
                              (fb (build b)))
                         (setf (frame-first-child frame) fa
                               (frame-second-child frame) fb
                               (frame-parent fa) frame
                               (frame-parent fb) frame)
                         frame)))))))
    (when rects (build rects))))

(defun set-workspace-tree (output workspace rects windows)
  "Rebuild the workspace's frame tree with leaves RECTS, distributing
WINDOWS one per leaf in order (extras pile onto the last leaf).
Falls back to a single frame when RECTS aren't a valid partition."
  (let* ((key (frame-key output workspace))
         (tree (build-tree-from-rects rects))
         (width (output-width output))
         (height (max 0 (- (output-height output)
                          (bar-reserved-height output)))))
    ;; Floats are not part of the tiling: take everyone out of the
    ;; old tree, then distribute the tiled windows across the new one
    (dolist (win windows) (frame-remove-window win))
    (let ((tiled (remove-if #'window-floating-p windows)))
      (cond (tree
             (let ((leaves (frame-leaves tree)))
               (let ((rest tiled))
                 (dolist (leaf leaves)
                   (when rest
                     (frame-push-window (pop rest) leaf)))
                 (when rest
                   (let ((last (first (last leaves))))
                     (setf (frame-windows last)
                           (append (frame-windows last) rest))
                     (dolist (win rest) (setf (window-frame win) last)))))
               (setf (gethash key *frame-trees*) tree
                     (gethash key *current-frames*) (first leaves))))
            (t
             ;; Not a guillotine partition (gaps/overlaps in a custom
             ;; layout): one frame holding everything.
             (let ((root (make-frame :width width :height height)))
               (dolist (win tiled)
                 (frame-push-window win root))
               (setf (gethash key *frame-trees*) root
                     (gethash key *current-frames*) root)))))))

(defun frame-set-rect (frame x y width height)
  "Rescale FRAME (and its whole subtree) to a new rectangle,
preserving each split's dividing line as a ratio of the parent."
  (setf (frame-x frame) x
        (frame-y frame) y
        (frame-width frame) width
        (frame-height frame) height)
  (when (frame-first-child frame)
    (let* ((first (frame-first-child frame))
           (second (frame-second-child frame))
           (x2 (+ x width))
           (y2 (+ y height)))
      (ecase (frame-split-direction frame)
        (:horizontal
         (let* ((total (+ (frame-width first) (frame-width second)))
                (split-x (if (plusp total)
                             (+ x (floor (* width (/ (frame-width first)
                                                      total))))
                             (+ x (floor width 2)))))
           (frame-set-rect first x y (- split-x x) height)
           (frame-set-rect second split-x y (- x2 split-x) height)))
        (:vertical
         (let* ((total (+ (frame-height first) (frame-height second)))
                (split-y (if (plusp total)
                             (+ y (floor (* height (/ (frame-height first)
                                                       total))))
                             (+ y (floor height 2)))))
           (frame-set-rect first x y width (- split-y y))
           (frame-set-rect second x split-y width (- y2 split-y))))))))

(defun refit-output-frame-trees (output)
  "Rescale every existing frame tree of OUTPUT to the output's current
content area (output size minus the bar). Frame trees cache their
geometry at creation, so this runs whenever the reservation or the
output dimensions change."
  (let ((width (output-width output))
        (height (max 0 (- (output-height output)
                          (bar-reserved-height output)))))
    (maphash (lambda (key root)
               (when (eq (car key) output)
                 (frame-set-rect root 0 0 width height)))
             *frame-trees*)))

;;; --- Manage/render sequence integration ---

;;; --- Group-type stubs (redefined by groups.lisp, which loads later) ---

(defun floating-workspace-p (output workspace)
  "T while the workspace's group type floats every window.
Placeholder: redefined by groups.lisp."
  (declare (ignore output workspace))
  nil)

(defun float-adopt-window (win output workspace)
  "Placeholder: redefined by groups.lisp."
  (declare (ignore win output workspace))
  nil)

;; Keep the compiler from deriving the stubs' NULL return type into
;; the adoption dispatch (a stub defined earlier in the same file
;; would otherwise bake an impossible-branch check into the compiled
;; caller, and the real definition's T return would trip it).
(declaim (ftype (function (t t) t) floating-workspace-p)
         (ftype (function (t t t) t) float-adopt-window))

(defun frame-splittable-p (frame)
  "T when FRAME is at least twice *frame-min-size* in both dimensions."
  (and (>= (frame-width frame) (* 2 *frame-min-size*))
       (>= (frame-height frame) (* 2 *frame-min-size*))))

(defun split-frame-for-window (win frame output workspace)
  "Split leaf FRAME in half along its longer axis and push WIN into
the new second half, which becomes the current frame of WORKSPACE on
OUTPUT. FRAME's windows move to the first half. Returns the second
half."
  (let ((second (split-frame frame
                             (if (>= (frame-width frame)
                                     (frame-height frame))
                                 :horizontal
                                 :vertical)
                             1/2))
        (first (frame-first-child frame)))
    (dolist (w (frame-windows frame))
      (setf (window-frame w) first))
    (setf (frame-windows first) (frame-windows frame)
          (frame-windows frame) nil)
    (frame-push-window win second)
    (setf (gethash (frame-key output workspace) *current-frames*)
          second)
    second))

(defun frame-adopt-window (win output workspace)
  "Adopt a frameless WIN into the tiling, in the frame the placement
policy picks (see placement-frame-for-new-window). Dynamic tiling by
default: if that frame is occupied, split it first so every new window
gets its own frame (dwm-style); (:tiling (:auto-split nil)) opts
back into strict StumpWM (one window per frame, hidden behind)."
  (let ((frame (placement-frame-for-new-window win output workspace)))
    (if (and (config-getf '(:tiling) :auto-split :default t)
             (frame-windows frame)
             (frame-splittable-p frame))
        ;; Split along the longer axis so frames stay usable; the new
        ;; window takes the fresh half with the current pointer
        (split-frame-for-window win frame output workspace)
        (frame-push-window win frame))))

(defun frames-preserve-empty-p ()
  "T when empty frames must be kept for a pending restore: expose
floats every window off its frame and puts them back afterwards, so
pruning mid-expose would collapse the tree under the restore."
  (and (boundp '*expose-active*) (symbol-value '*expose-active*)))

(defun frame-prune-policy ()
  "The empty-frame policy from (:frames (:prune-empty ...)).
:auto keeps the empty frames of a user split and prunes those a new
window split open. :never keeps every empty frame. :always prunes
every empty frame. Any other value, or no :frames group, is :auto."
  (let ((value (config-getf '(:frames) :prune-empty :default :auto)))
    (if (member value '(:never :always))
        value
        :auto)))

(defun prune-empty-frames (output workspace)
  "Absorb empty leaf frames into their siblings as the
(:frames (:prune-empty ...)) policy allows: under :never nothing is
pruned; under :always every empty non-root leaf is; under :auto an
empty leaf survives when its parent is a user split. A pruned leaf's
sibling takes over the parent's rectangle and slot, with internal
nodes rescaled to keep their split ratios. The root frame always
survives, so new windows always have a place to land."
  (let ((key (frame-key output workspace))
        (policy (frame-prune-policy)))
    (when (eq policy :never)
      (return-from prune-empty-frames))
    (loop
      (let* ((root (gethash key *frame-trees*))
             (empty (when (and root (frame-first-child root))
                      (find-if (lambda (leaf)
                                 (and (null (frame-windows leaf))
                                      (frame-parent leaf)
                                      (or (eq policy :always)
                                          (not (frame-user-split
                                                (frame-parent leaf))))))
                               (frame-leaves root)))))
        (unless empty
          (return))
        (let* ((parent (frame-parent empty))
               (sibling (if (eq (frame-first-child parent) empty)
                            (frame-second-child parent)
                            (frame-first-child parent)))
               (grand (frame-parent parent)))
          ;; The survivor takes over the parent's rectangle (children
          ;; rescaled, split ratios preserved) and the parent's slot
          (frame-set-rect sibling
                          (frame-x parent) (frame-y parent)
                          (frame-width parent) (frame-height parent))
          (setf (frame-parent sibling) grand)
          (cond (grand
                 (if (eq (frame-first-child grand) parent)
                     (setf (frame-first-child grand) sibling)
                     (setf (frame-second-child grand) sibling)))
                (t
                 (setf (gethash key *frame-trees*) sibling)))
          ;; The current-frame pointer survives: aim it at the survivor
          (when (eq (gethash key *current-frames*) empty)
            (setf (gethash key *current-frames*) sibling)))))))

(defun window-in-frame-tree-p (win output workspace)
  "T when WIN's frame is a leaf of the workspace's tree and lists WIN."
  (let ((frame (window-frame win)))
    (and frame
         (member frame (frame-leaves (frame-tree-for output workspace))
                 :test #'eq)
         (member win (frame-windows frame) :test #'eq)
         t)))

(defun frames-manage-decisions (output workspace wins)
  "Manage-sequence decisions for the workspace's frame tree: clean up
windows that died or moved, prune empty frames as
(:frames (:prune-empty ...)) allows (their neighbours grow; expose
suspends pruning), adopt frameless windows into the current frame, and
propose each leaf's visible window its rectangle.
A tiled window still outside a leaf after adoption (its frame left the
tree, or no longer lists it) is adopted again and logged as
\"; Rhizome: re-placed window <app-id>: saved frame no longer exists\"."
  (let* ((root (frame-tree-for output workspace))
         (leaves (frame-leaves root)))
    ;; Drop dead windows and windows whose frame moved elsewhere
    (dolist (leaf leaves)
      (setf (frame-windows leaf)
            (remove-if-not (lambda (win)
                             (and (gethash (window-proxy win) *windows*)
                                  (eq (window-frame win) leaf)))
                           (frame-windows leaf))))
    ;; Empty frames reclaim as (:frames (:prune-empty ...)) allows;
    ;; expose suspends pruning while everything is floated off
    (unless (frames-preserve-empty-p)
      (prune-empty-frames output workspace))
    ;; New windows (and frameless ones after a hot reload) open into
    ;; the current frame — splitting it when occupied (dynamic
    ;; tiling) — or cascade-float on a floating group-type workspace
    (dolist (win wins)
      (unless (window-frame win)
        (if (floating-workspace-p output workspace)
            (float-adopt-window win output workspace)
            (frame-adopt-window win output workspace))))
    ;; Invariant: every tiled window shown here sits in a leaf.
    ;; Adoption above skips a window that still holds a stale frame;
    ;; without this pass it stays unsized and unplaced.
    (unless (floating-workspace-p output workspace)
      (dolist (win wins)
        (unless (or (window-floating-p win)
                    (window-minimized-p win)
                    (window-in-frame-tree-p win output workspace))
          (frame-remove-window win)
          (frame-adopt-window win output workspace)
          (format t "~&; Rhizome: re-placed window ~A: ~
                     saved frame no longer exists~%"
                  (or (window-app-id win) (window-title win) win)))))
    ;; Each frame proposes its rectangle for its visible window,
    ;; inset by the configured gap (:gaps :inner). Leaves are read
    ;; after adoption: a split replaces a leaf.
    (dolist (leaf (frame-leaves (frame-tree-for output workspace)))
      (let ((win (frame-current-window leaf)))
        (when (and win (not (window-minimized-p win)))
          (multiple-value-bind (_x _y w h)
              (gaps-inset-rect (frame-x leaf) (frame-y leaf)
                               (frame-width leaf) (frame-height leaf))
            (declare (ignore _x _y))
            (mark-window-tiled win)
            (propose-window-dimensions win w h)))))))

(defun frames-render-decisions (output workspace wins)
  "Render-sequence decisions for the frame tree: place each leaf's
visible window at its rectangle, show it if hidden, and stamp its
position. Returns the list of rendered (visible) windows so the
render pass can exclude them from its hide logic."
  (let ((root (frame-tree-for output workspace))
        (rendered nil))
    ;; A frameless window can reach a render pass before the manage
    ;; pass that adopts it (after a hot reload, or an unfloat). Adopt
    ;; it the same way, so an occupied frame splits instead of hiding
    ;; its window, and request the manage pass that sizes the result.
    (dolist (win wins)
      (unless (window-frame win)
        (frame-adopt-window win output workspace)
        (request-manage-dirty)))
    ;; Leaves are read after adoption: a split replaces a leaf
    (dolist (leaf (frame-leaves root))
      (let* ((win (frame-current-window leaf))
             (i (min (gaps-inner)
                     (floor (frame-width leaf) 2)
                     (floor (frame-height leaf) 2)))
             (x (+ (frame-x leaf) i (output-x output)))
             (y (+ (frame-y leaf) i (output-y output)
                    (bar-reserved-height output))))
        (when (and win (not (window-minimized-p win)))
          (make-window-node win)
          ;; The animation engine interpolates from a recorded
          ;; start toward this final position, per frame
          (multiple-value-bind (ax ay) (animation-apply win x y)
            (set-window-position win ax ay))
          (setf (window-x win) x
                (window-y win) y)
          (multiple-value-bind (r g b a)
              (theme-border-rgba32 (window-focused-p win))
            (set-window-borders win '(:top :bottom :left :right)
                                (if (window-focused-p win) 2 1)
                                r g b a))
          ;; Show only on transition: river treats every show/hide
          ;; as a state change and starts a new sequence for it.
          (when (window-hidden-p win)
            (show-window win))
          (push win rendered))))
    (nreverse rendered)))
