;;;; render.lisp — walk the SVG DOM and paint it through gesso.
;;;;
;;;; Shapes become gesso paths, presentation attributes (fill/stroke/width/
;;;; opacity, inherited) become gesso paint state, and `transform` / `viewBox`
;;;; become gesso transforms.  Filling and stroking run on gesso's analytic
;;;; rasterizer; <text> is shaped by scribe via gesso:fill-text.
(in-package #:stencil)

(defun %style-prop (style name)
  "Value of CSS property NAME in an inline STYLE string, or NIL."
  (when style
    (dolist (decl (uiop:split-string style :separator ";"))
      (let ((c (position #\: decl)))
        (when c
          (let ((k (string-trim " " (subseq decl 0 c))))
            (when (string-equal k name)
              (return (string-trim " " (subseq decl (1+ c)))))))))))

(defun %prop (node name)
  "A presentation property: the inline style wins over the attribute of the same
   name, matching CSS specificity for presentation attributes."
  (or (%style-prop (attr node "style") name) (attr node name)))

(defstruct pstate (fill '(0 0 0)) (stroke :none) (stroke-width 1d0) (opacity 1d0)
                  (fill-opacity 1d0) (stroke-opacity 1d0) (color '(0 0 0)) (font-size 16d0)
                  (fill-rule :nonzero) (dash-array nil) (dash-offset 0d0))

;;; ---- paint servers (gradients) --------------------------------------------
(defvar *gradients* nil
  "During a render, a hash of id -> gradient svg-node for url(#id) paints.")

(defvar *defs* nil
  "During a render, a hash of id -> svg-node for every element, for <use href=#id>.")

(defvar *use-stack* nil
  "The <use> targets currently being expanded, innermost first.  A reference that is
   already on it is a cycle: see the guard in RENDER-NODE.")

(defun collect-ids (root)
  "A hash of id -> node for every id'd element under ROOT (for <use>)."
  (let ((tbl (make-hash-table :test 'equal)))
    (map-tree (lambda (n) (let ((id (attr n "id"))) (when id (setf (gethash id tbl) n)))) root)
    tbl))

(defun collect-gradients (root)
  "A hash of id -> node for every gradient element under ROOT."
  (let ((tbl (make-hash-table :test 'equal)))
    (map-tree (lambda (n)
                (when (member (svg-node-name n)
                              '("lineargradient" "radialgradient") :test #'string=)
                  (let ((id (attr n "id"))) (when id (setf (gethash id tbl) n)))))
              root)
    tbl))

(defun %url-id (val)
  "The id in a url(#id) reference (or url('#id')), else NIL."
  (when val
    (let ((p (search "url(" val :test #'char-equal)))
      (when p
        (let* ((open (+ p 4)) (close (position #\) val :start open)))
          (when close (string-trim " '\"#" (subseq val open close))))))))

(defun %resolve-paint (val parent &optional current-color)
  "Resolve a fill/stroke value to a colour list, :none, a (:url . id) reference, or
   the inherited PARENT value when VAL is absent.  `currentColor` resolves to the
   element's computed CSS color (SVG §12.2)."
  (cond ((null val) parent)
        ((and (stringp val) (string-equal (string-trim " " val) "currentcolor"))
         (or current-color '(0 0 0)))
        ((%url-id val) (cons :url (%url-id val)))
        (t (let ((c (parse-color val))) (or c :none)))))

(defun %frac (raw)
  "A gradient coordinate as a fraction: \"50%\" and \"0.5\" both -> 0.5."
  (if (and raw (find #\% raw)) (/ (parse-number raw) 100d0) (parse-number raw)))

(defun %grad-coord (raw obb base size)
  "Resolve a gradient coordinate RAW to user space.  OBB (objectBoundingBox) maps a
   fraction into [BASE, BASE+SIZE]; userSpaceOnUse uses the absolute value."
  (if obb (+ base (* (%frac raw) size))
      (if (and raw (find #\% raw)) (+ base (* (%frac raw) size)) (parse-number raw))))

(defun %grad-radius (raw obb bw bh)
  (if obb (* (%frac raw) (sqrt (/ (+ (* bw bw) (* bh bh)) 2d0))) (parse-number raw)))

(defun %stop-prop (node name)
  (or (%style-prop (attr node "style") name) (attr node name)))

(defun %gradient-stops (node)
  "The colour stops of gradient NODE as (offset r g b a); follows href when NODE has
   no stops of its own."
  (let ((stops '()))
    (loop for c across (svg-node-children node)
          when (string= (svg-node-name c) "stop") do
            (let* ((off (%frac (or (attr c "offset") "0")))
                   (col (or (parse-color (or (%stop-prop c "stop-color") "black")) '(0 0 0)))
                   (op (%stop-prop c "stop-opacity"))
                   (a (if op (parse-number op 1d0) 1d0)))
              (push (list (max 0d0 (min 1d0 off)) (first col) (second col) (third col) a) stops)))
    (setf stops (nreverse stops))
    (or stops
        (let ((href (or (attr node "href") (attr node "xlink:href"))))
          (when (and href (> (length href) 1) (char= (char href 0) #\#))
            (let ((ref (and *gradients* (gethash (subseq href 1) *gradients*))))
              (when ref (%gradient-stops ref))))))))

(defun build-gradient (ctx node)
  "A gesso gradient for gradient NODE, placed for the current path, or NIL."
  (let ((stops (%gradient-stops node)) (kind (svg-node-name node)))
    (when stops
      (let ((obb (not (string-equal (or (attr node "gradientunits") "objectBoundingBox")
                                    "userSpaceOnUse"))))
        (multiple-value-bind (nx ny xx xy)
            (if obb (g:path-user-bounds ctx) (values 0d0 0d0 1d0 1d0))
          (unless nx (setf nx 0d0 ny 0d0 xx 1d0 xy 1d0))
          (let* ((bx nx) (by ny) (bw (- xx nx)) (bh (- xy ny))
                 (grad
                   (cond
                     ((string= kind "lineargradient")
                      (g:make-linear-gradient
                       (%grad-coord (or (attr node "x1") "0%") obb bx bw)
                       (%grad-coord (or (attr node "y1") "0%") obb by bh)
                       (%grad-coord (or (attr node "x2") "100%") obb bx bw)
                       (%grad-coord (or (attr node "y2") "0%") obb by bh)))
                     ((string= kind "radialgradient")
                      (let ((cx (%grad-coord (or (attr node "cx") "50%") obb bx bw))
                            (cy (%grad-coord (or (attr node "cy") "50%") obb by bh))
                            (r  (%grad-radius (or (attr node "r") "50%") obb bw bh)))
                        (g:make-radial-gradient cx cy 0d0 cx cy r)))
                     (t nil))))
            (when grad
              (dolist (s stops)
                (g:add-color-stop grad (first s) (list (second s) (third s) (fourth s)) (fifth s)))
              grad)))))))

;;; ---- paint servers (patterns) ---------------------------------------------
;;;
;;; <pattern> tiles a fragment of SVG over the shape.  It was listed as deferred and
;;; drew NOTHING: url(#id) resolved to no paint and the shape was silently dropped,
;;; which is how a wallpaper built out of two patterns rendered without either of
;;; them and nothing anywhere said so.  0 of the corpus's 31 pattern tests passed.

(defvar *patterns* nil
  "During a render, a hash of id -> pattern svg-node for url(#id) paints.")

(defvar *pattern-depth* 0
  "Nesting depth of pattern tile rendering.  A pattern whose content is painted with
   the same pattern is a cycle, and the corpus contains one; without this the tile
   render recurses until the stack goes.")

(defun collect-patterns (root)
  "A hash of id -> node for every <pattern> under ROOT."
  (let ((tbl (make-hash-table :test 'equal)))
    (map-tree (lambda (n)
                (when (string= (svg-node-name n) "pattern")
                  (let ((id (attr n "id"))) (when id (setf (gethash id tbl) n)))))
              root)
    tbl))

(defun %href-node (node tbl)
  "The node NODE's href/xlink:href names, looked up in TBL."
  (let ((href (or (attr node "href") (attr node "xlink:href"))))
    (when (and href (> (length href) 1) (char= (char href 0) #\#))
      (gethash (subseq href 1) tbl))))

(defun %pattern-attr (node name &optional (depth 0))
  "Attribute NAME on NODE, or inherited from the pattern it hrefs (SVG 1.1 §13.3:
   a pattern with an href takes any attribute it does not itself specify from the
   referenced one).  DEPTH bounds an href cycle."
  (or (attr node name)
      (when (< depth 8)
        (let ((ref (%href-node node *patterns*)))
          (when ref (%pattern-attr ref name (1+ depth)))))))

(defun %pattern-content (node &optional (depth 0))
  "The children to tile: NODE's own, or — when it has none — those of the pattern it
   hrefs, which is how the corpus's href patterns supply their content."
  (if (plusp (length (svg-node-children node)))
      (svg-node-children node)
      (when (< depth 8)
        (let ((ref (%href-node node *patterns*)))
          (if ref (%pattern-content ref (1+ depth)) #())))))

(defun %ctm-scale (ctx)
  "Device pixels per user unit under the current transform, as one number: the square
   root of the absolute determinant.  The tile is rasterized at this resolution so a
   pattern in a scaled-up group is not a grid of visibly enlarged tile pixels."
  (let ((m (g:ctm ctx)))
    (let ((det (abs (- (* (elt m 0) (elt m 3)) (* (elt m 1) (elt m 2))))))
      (max 0.05d0 (min 16d0 (sqrt (max det 1d-9)))))))

(defun build-pattern (ctx node)
  "A gesso pattern for <pattern> NODE, placed for the current path, or NIL when the
   pattern is one that disables painting — a zero or negative width/height, or no
   content at all (SVG 1.1 §13.3: the element is then not rendered)."
  (when (>= *pattern-depth* 4) (return-from build-pattern nil))
  (let* ((obb (not (string-equal (or (%pattern-attr node "patternunits") "objectBoundingBox")
                                 "userSpaceOnUse")))
         (content (%pattern-content node)))
    (when (zerop (length content)) (return-from build-pattern nil))
    (multiple-value-bind (nx ny xx xy) (g:path-user-bounds ctx)
      (unless nx (setf nx 0d0 ny 0d0 xx 1d0 xy 1d0))
      (let* ((bx nx) (by ny) (bw (- xx nx)) (bh (- xy ny))
             (x (%grad-coord (or (%pattern-attr node "x") "0") obb bx bw))
             (y (%grad-coord (or (%pattern-attr node "y") "0") obb by bh))
             ;; Width/height are LENGTHS, not coordinates: under objectBoundingBox
             ;; they are a fraction OF the box, not a point IN it, so they must not
             ;; pick up the box origin the way x and y do.
             (w (if obb (* (%frac (or (%pattern-attr node "width") "0")) bw)
                    (parse-length (or (%pattern-attr node "width") "0") 0d0)))
             (h (if obb (* (%frac (or (%pattern-attr node "height") "0")) bh)
                    (parse-length (or (%pattern-attr node "height") "0") 0d0))))
        (when (or (<= w 0d0) (<= h 0d0)) (return-from build-pattern nil))
        (let* ((s (%ctm-scale ctx))
               (tpw (max 1 (min 2048 (round (* w s)))))
               (tph (max 1 (min 2048 (round (* h s)))))
               (tile (g:make-context tpw tph :alpha t))
               (vb (parse-viewbox (%pattern-attr node "viewbox")))
               (content-obb (string-equal (or (%pattern-attr node "patterncontentunits")
                                              "userSpaceOnUse")
                                          "objectBoundingBox")))
          ;; Into the tile's own space.  The pattern content's origin is the tile's
          ;; corner — NOT (x,y) in user space — so there is no translate by -x/-y here.
          (g:scale tile (/ tpw w) (/ tph h))
          (cond
            (vb (let ((sx (/ w (third vb))) (sy (/ h (fourth vb))))
                  (let ((u (min sx sy)))
                    (g:scale tile u u)
                    (g:translate tile (- (first vb)) (- (second vb))))))
            ;; viewBox wins over patternContentUnits (§13.3), so this is the else.
            (content-obb (g:scale tile bw bh)))
          (let ((*pattern-depth* (1+ *pattern-depth*)))
            (loop for c across content do (render-node tile c (make-pstate))))
          (g:make-pattern :tile (g:context-canvas tile)
                          :x x :y y :w w :h h
                          :inv (let ((pt (%pattern-attr node "patterntransform")))
                                 (when pt (g:mat-invert (parse-transform pt))))))))))

(defun %paint-source (ctx paint)
  "The gesso paint for a pstate fill/stroke value: a solid colour list, a resolved
   gradient or pattern, or NIL (for :none or an unresolvable reference)."
  (cond ((and (consp paint) (eq (car paint) :url))
         (let ((gnode (and *gradients* (gethash (cdr paint) *gradients*)))
               (pnode (and *patterns* (gethash (cdr paint) *patterns*))))
           (cond (gnode (build-gradient ctx gnode))
                 (pnode (build-pattern ctx pnode))
                 (t nil))))
        ((and (consp paint) (numberp (car paint))) paint)
        (t nil)))

(defun %inherit (node parent)
  "Resolve NODE's paint state, inheriting unspecified values from PARENT pstate.
   `color` / fill-opacity / stroke-opacity inherit; `opacity` is the element's OWN
   value (SVG §14.5) and is folded multiplicatively into the parent's so a group's
   opacity carries to non-overlapping descendants."
  (let* ((color-raw (%prop node "color"))
         (color (if color-raw (or (parse-color color-raw) (pstate-color parent))
                    (pstate-color parent)))
         (fill (%prop node "fill")) (stroke (%prop node "stroke"))
         (sw (%prop node "stroke-width")) (fs (%prop node "font-size"))
         (op (%prop node "opacity"))
         (fo (%prop node "fill-opacity")) (so (%prop node "stroke-opacity"))
         (fr (%prop node "fill-rule"))
         (da (%prop node "stroke-dasharray")) (dof (%prop node "stroke-dashoffset")))
    ;; FONT-SIZE FIRST, and then bound, because `em' on any OTHER property of this
    ;; element means this element's own font-size — only on font-size itself does it
    ;; mean the parent's (CSS Values §5.1.1).  Resolving them all at once left
    ;; stroke-dashoffset="1.5em" on a font-size="20" circle measuring against the
    ;; inherited 16, which is the kind of wrong that looks nearly right.
    (let* ((font-size (if fs (parse-length fs 16d0) (pstate-font-size parent)))
           (*font-size* font-size)
           ;; A percentage on a length that lies along no axis resolves against the
           ;; normalised diagonal (SVG 1.1 §7.10) — stroke-width and the dash lengths
           ;; are the ones that reach here.
           (diag (sqrt (/ (+ (* *viewport-width* *viewport-width*)
                             (* *viewport-height* *viewport-height*))
                          2d0))))
      (make-pstate
       :color color
       :fill (%resolve-paint fill (pstate-fill parent) color)
       :stroke (%resolve-paint stroke (pstate-stroke parent) color)
       :stroke-width (if sw (parse-length sw 1d0 diag) (pstate-stroke-width parent))
       :opacity (* (pstate-opacity parent) (if op (parse-number op 1d0) 1d0))
       :fill-opacity (if fo (parse-number fo 1d0) (pstate-fill-opacity parent))
       :stroke-opacity (if so (parse-number so 1d0) (pstate-stroke-opacity parent))
       :fill-rule (if fr (if (string-equal (string-trim " " fr) "evenodd") :evenodd :nonzero)
                      (pstate-fill-rule parent))
       :dash-array (if da (%parse-dasharray da diag) (pstate-dash-array parent))
       :dash-offset (if dof (parse-length dof 0d0 diag) (pstate-dash-offset parent))
       :font-size font-size))))

(defun %parse-dasharray (s &optional (percent-basis nil))
  "Parse an SVG stroke-dasharray value (comma/space separated LENGTHS) to a list of
   doubles, or NIL for `none`/empty (stroke-dasharray is inherited).

   PARSE-LENGTH per entry, not PARSE-NUMBERS over the lot: the entries carry units
   like everything else, and reading them as bare numbers silently turned `2em 4em'
   into a 2-and-4 unit dash."
  (when (and s (not (string-equal (string-trim " " s) "none")))
    (let* ((toks (remove "" (uiop:split-string (substitute #\Space #\, s)
                                               :separator " ")
                         :test #'string=))
           (vals (mapcar (lambda (t*) (parse-length t* 0d0 percent-basis)) toks)))
      (and vals (some #'plusp vals) vals))))

(defun %paint (ctx ps &key stroke-only fill-only)
  "Fill and/or stroke the current gesso path per pstate PS."
  (let ((fill (pstate-fill ps)) (stroke (pstate-stroke ps)))
    (unless stroke-only
      (let ((p (%paint-source ctx fill)))
        (when p (g:set-fill ctx p)
          (g:set-fill-rule ctx (pstate-fill-rule ps))
          (g:set-global-alpha ctx (* (pstate-opacity ps) (pstate-fill-opacity ps)))
          (g:fill-path ctx))))
    (unless fill-only
      (let ((p (%paint-source ctx stroke)))
        (when (and p (> (pstate-stroke-width ps) 0d0))
          (g:set-stroke ctx p) (g:set-line-width ctx (pstate-stroke-width ps))
          (g:set-line-dash ctx (pstate-dash-array ps) (pstate-dash-offset ps))
          (g:set-global-alpha ctx (* (pstate-opacity ps) (pstate-stroke-opacity ps)))
          (g:stroke-path ctx))))))

(defun %pct-basis (attr-name)
  "What a percentage on geometry attribute ATTR-NAME resolves against (SVG 1.1 §7.10):
   the viewport WIDTH for horizontal lengths, its HEIGHT for vertical ones, and for a
   length on neither axis — a circle's r — the normalised diagonal, which is the only
   value that treats the two axes alike."
  (cond ((member attr-name '("x" "x1" "x2" "cx" "rx" "width") :test #'string=)
         *viewport-width*)
        ((member attr-name '("y" "y1" "y2" "cy" "ry" "height") :test #'string=)
         *viewport-height*)
        (t (sqrt (/ (+ (* *viewport-width* *viewport-width*)
                       (* *viewport-height* *viewport-height*))
                    2d0)))))

(defun %rect-radii (rx-raw ry-raw w h)
  "The effective (values rx ry) of a <rect>, per SVG 1.1 §9.2.  Either radius alone
   supplies the other — `rx' with no `ry' is a CIRCULAR corner, not a corner half
   missing — a negative one is invalid and means auto, and both are clamped to half
   the side so a radius larger than the rect cannot fold it inside out."
  (let* ((rx (and rx-raw (parse-length rx-raw 0d0)))
         (ry (and ry-raw (parse-length ry-raw 0d0)))
         (rx (if (and rx (minusp rx)) nil rx))
         (ry (if (and ry (minusp ry)) nil ry))
         (rx (or rx ry 0d0))
         (ry (or ry rx 0d0)))
    (values (max 0d0 (min rx (/ w 2))) (max 0d0 (min ry (/ h 2))))))

(defun %emit-rect (ctx x y w h rx-raw ry-raw)
  "A <rect>, rounded when it asks to be.  rx/ry were IGNORED — every rounded rect in
   every SVG came out with square corners, and nothing said so, because a rect with
   the wrong corners is still a rect.  It showed up as a pattern test whose pattern
   was right and whose container was the wrong shape."
  (multiple-value-bind (rx ry) (%rect-radii rx-raw ry-raw w h)
    (if (or (<= rx 0d0) (<= ry 0d0))
        (g:rect ctx x y w h)
        ;; G:ELLIPSE appends its flattened arc to the open subpath, so the sides are
        ;; LINE-TOs between corner arcs and the whole thing is one closed subpath.
        (let ((x1 (+ x w)) (y1 (+ y h)) (hp (/ pi 2)))
          (g:move-to ctx (+ x rx) y)
          (g:line-to ctx (- x1 rx) y)
          (g:ellipse ctx (- x1 rx) (+ y ry) rx ry 0d0 (- hp) 0d0 nil)
          (g:line-to ctx x1 (- y1 ry))
          (g:ellipse ctx (- x1 rx) (- y1 ry) rx ry 0d0 0d0 hp nil)
          (g:line-to ctx (+ x rx) y1)
          (g:ellipse ctx (+ x rx) (- y1 ry) rx ry 0d0 hp pi nil)
          (g:line-to ctx x (+ y ry))
          (g:ellipse ctx (+ x rx) (+ y ry) rx ry 0d0 pi (* 1.5d0 pi) nil)
          (g:close-path ctx)))))

(defun %emit-shape (ctx node)
  "Emit basic-shape NODE's geometry into the CURRENT gesso path (no begin-path, so
   several shapes can union into one path — used for clipPath).  Returns
   :stroke-only for shapes with no fillable interior, :skip for a non-shape."
  (let ((name (svg-node-name node)))
    (flet ((len (a &optional (d 0d0)) (parse-length (attr node a) d (%pct-basis a))))
      (cond
        ((string= name "rect")
         (let ((w (len "width")) (h (len "height")))
           (if (or (<= w 0d0) (<= h 0d0)) :skip
               (progn (%emit-rect ctx (len "x") (len "y") w h
                                  (attr node "rx") (attr node "ry"))
                      nil))))
        ;; A NEGATIVE radius is an error and a ZERO radius disables rendering (SVG 1.1
        ;; §9.3-9.4) — neither is a shape to be drawn with the absolute value, which is
        ;; what fell out of passing them straight to gesso.
        ((string= name "circle")
         (let ((r (len "r")))
           (if (<= r 0d0) :skip
               (progn (g:arc ctx (len "cx") (len "cy") r 0d0 (* 2d0 pi) nil) nil))))
        ((string= name "ellipse")
         ;; `auto': a missing rx takes ry's value and vice versa (SVG2 §10.4); with
         ;; neither there is no ellipse at all.
         (let* ((rx-raw (attr node "rx")) (ry-raw (attr node "ry"))
                (rx (if rx-raw (len "rx") (and ry-raw (len "ry"))))
                (ry (if ry-raw (len "ry") (and rx-raw (len "rx")))))
           (if (or (null rx) (null ry) (<= rx 0d0) (<= ry 0d0)) :skip
               (progn (g:ellipse ctx (len "cx") (len "cy") rx ry 0d0 0d0 (* 2d0 pi) nil)
                      nil))))
        ((string= name "line")
         (g:move-to ctx (len "x1") (len "y1")) (g:line-to ctx (len "x2") (len "y2")) :stroke-only)
        ((or (string= name "polyline") (string= name "polygon"))
         (let ((nums (parse-numbers (attr node "points"))))
           (loop for (x y) on nums by #'cddr for first = t then nil
                 while y do (if first (g:move-to ctx x y) (g:line-to ctx x y)))
           (when (string= name "polygon") (g:close-path ctx)))
         (if (string= name "polyline") :stroke-only nil))
        ((string= name "path")
         (emit-path-data ctx (attr node "d")) nil)
        (t :skip)))))

(defun %shape-path (ctx node)
  "Build the gesso path for a basic-shape NODE (begins a fresh path).  Returns
   :stroke-only for shapes with no fillable interior (line/polyline), else NIL."
  (g:begin-path ctx)
  (%emit-shape ctx node))

;;; ---- clipping (SVG §14.3) --------------------------------------------------
(defun %clip-ref (node)
  "The clipPath element referenced by NODE's `clip-path: url(#id)`, or NIL."
  (let ((cp (%prop node "clip-path")))
    (when (and cp *defs*)
      (let ((id (%url-id cp)))
        (when id
          (let ((n (gethash id *defs*)))
            (when (and n (string= (svg-node-name n) "clippath")) n)))))))

(defun %apply-clip (ctx clip-node)
  "Intersect the gesso clip with the union of CLIP-NODE's shapes, in the current
   user space (clipPathUnits=userSpaceOnUse; objectBoundingBox is not handled).
   Each shape honours its own `transform` and `clip-rule` (nonzero default)."
  (g:begin-path ctx)
  (let ((rule :nonzero))
    (loop for shape across (svg-node-children clip-node)
          for name = (svg-node-name shape)
          when (member name '("rect" "circle" "ellipse" "polygon" "polyline"
                              "line" "path") :test #'string=)
          do (let ((tf (attr shape "transform"))
                   (cr (%prop shape "clip-rule")))
               (when (and cr (string-equal (string-trim " " cr) "evenodd"))
                 (setf rule :evenodd))
               (g:save ctx)
               (when tf (apply #'g:transform ctx (parse-transform tf)))
               (%emit-shape ctx shape)
               (g:restore ctx)))
    (g:clip ctx rule)))

(defun render-node (ctx node parent-ps)
  "Render NODE and its subtree onto gesso context CTX, inheriting PARENT-PS."
  ;; LET* and in this order: %INHERIT resolves this node's own font-size, and a
  ;; font-size of "2em" means twice the PARENT's — so *FONT-SIZE* must still hold the
  ;; parent's value while %INHERIT runs, and the node's only afterwards.
  (let* ((name (svg-node-name node)) (ps (%inherit node parent-ps))
         (*font-size* (pstate-font-size ps)))
    ;; non-rendered / metadata elements
    (when (member name '("defs" "title" "desc" "metadata" "style" "symbol" "clippath"
                         "lineargradient" "radialgradient" "filter" "mask" "marker")
                  :test #'string=)
      (return-from render-node))
    (g:save ctx)
    (let ((tf (attr node "transform"))) (when tf (apply #'g:transform ctx (parse-transform tf))))
    (let ((clip-node (%clip-ref node))) (when clip-node (%apply-clip ctx clip-node)))
    (cond
      ((member name '("svg" "g" "a" "switch") :test #'string=)
       (loop for c across (svg-node-children node) do (render-node ctx c ps)))
      ((string= name "use")
       ;; SVG §5.6: clone the referenced element at the use's x/y offset.
       (let* ((href (or (attr node "href") (attr node "xlink:href")))
              (ref (and href (> (length href) 1) (char= (char href 0) #\#) *defs*
                        (gethash (subseq href 1) *defs*))))
         ;; A <use> that reaches an element already being expanded is a CYCLE, and SVG
         ;; §5.6 says such a document is in error and the element is not rendered.  There
         ;; was no guard: `<use href="#a">' inside `#a' recursed until the control stack
         ;; went, which took the whole corpus run down with it twice — once as a stack
         ;; exhaustion at test 1304, and once, after unrelated changes shifted the frame
         ;; size, as a hang that never terminated at all.
         (when (and ref (not (member ref *use-stack*)))
           (let ((*use-stack* (cons ref *use-stack*)))
             (g:translate ctx (parse-length (attr node "x") 0d0)
                          (parse-length (attr node "y") 0d0))
             (render-node ctx ref ps)))))
      ((string= name "text")
       (let ((tx (parse-length (attr node "x") 0d0)) (ty (parse-length (attr node "y") 0d0))
             (p (%paint-source ctx (pstate-fill ps))))
         (g:set-font ctx (pstate-font-size ps))
         (when (and (svg-node-text node) p)
           (g:set-fill ctx p) (g:set-global-alpha ctx (pstate-opacity ps))
           (g:fill-text ctx (svg-node-text node) tx ty))
         ;; render tspan children in flow (approximate: at their own x/y)
         (loop for c across (svg-node-children node)
               when (string= (svg-node-name c) "tspan")
                 do (render-node ctx c ps))))
      ((string= name "tspan")
       (let ((p (%paint-source ctx (pstate-fill ps))))
         (g:set-font ctx (pstate-font-size ps))
         (when (and (svg-node-text node) p)
           (g:set-fill ctx p)
           (g:fill-text ctx (svg-node-text node)
                        (parse-length (attr node "x") 0d0) (parse-length (attr node "y") 0d0)))))
      (t
       (let ((kind (%shape-path ctx node)))
         (case kind
           (:skip)
           (:stroke-only (%paint ctx ps :stroke-only t))
           (t (%paint ctx ps))))))
    (g:restore ctx)))

(defun svg-intrinsic-size (root)
  "Best (values width height) in px for ROOT: width/height attrs, else viewBox
   extent, else a 300x150 default."
  (let* ((w (attr root "width")) (h (attr root "height")) (vb (parse-viewbox (attr root "viewbox"))))
    (values (cond (w (parse-length w 300d0)) (vb (third vb)) (t 300d0))
            (cond (h (parse-length h 150d0)) (vb (fourth vb)) (t 150d0)))))

(defun %svg-len-attr (s)
  "A definite (non-percent, positive) length attribute value as a double, or NIL."
  (when (and s (plusp (length s)) (not (find #\% s)))
    (let ((v (parse-length s 0d0))) (and (plusp v) v))))

(defun svg-intrinsic-dimensions (root)
  "Intrinsic (values WIDTH HEIGHT RATIO) of an SVG per CSS/SVG sizing — each NIL when
absent, feeding a consumer's CSS default sizing algorithm.  A definite (non-percent,
positive) width/height attribute is that intrinsic dimension; RATIO is width/height
when both are definite, else the viewBox aspect (vbw/vbh).  RATIO is 0 for a
zero-width viewBox and :INFINITE for a zero-height viewBox — the degenerate ratios
the sizing tests probe."
  (let* ((iw (%svg-len-attr (attr root "width")))
         (ih (%svg-len-attr (attr root "height")))
         (vb (parse-viewbox (attr root "viewbox")))
         (vbw (and vb (third vb))) (vbh (and vb (fourth vb)))
         (ratio (cond ((and iw ih) (/ iw ih))
                      ((and vbw vbh (plusp vbw) (plusp vbh)) (/ vbw vbh))
                      ((and vbw vbh (plusp vbw) (zerop vbh)) :infinite)
                      ((and vbw vbh (zerop vbw) (plusp vbh)) 0)
                      (t nil))))
    (values iw ih ratio)))

(defun render-svg-to-canvas (root &key width height (background '(255 255 255)) canvas)
  "Render SVG DOM ROOT onto a scribe canvas.  WIDTH/HEIGHT override the intrinsic
   size (the layout box); a viewBox is fitted into that box.  Returns the gesso
   context (its canvas is the rendered surface)."
  (multiple-value-bind (iw ih) (svg-intrinsic-size root)
    (let* ((w (round (or width iw))) (h (round (or height ih)))
           (ctx (g:make-context (max 1 w) (max 1 h) :background background :canvas canvas))
           (vb (parse-viewbox (attr root "viewbox"))))
      (when (and vb (> (third vb) 0) (> (fourth vb) 0))
        ;; Fit the viewBox into the WxH box per preserveAspectRatio.  The default
        ;; (xMidYMid meet) scales uniformly to fit and centers, so a viewBox whose
        ;; aspect differs from the box is letterboxed — NOT stretched (HN's votearrow
        ;; is a 32x16 viewBox in a 32x32 box; a non-uniform scale doubled it in y).
        ;; `preserveAspectRatio: none` explicitly asks for the stretch.
        (let ((par (attr root "preserveaspectratio")))
          (if (and par (search "none" par :test #'char-equal))
              (progn (g:scale ctx (/ w (third vb)) (/ h (fourth vb)))
                     (g:translate ctx (- (first vb)) (- (second vb))))
              (let* ((s (min (/ w (third vb)) (/ h (fourth vb))))
                     (offx (/ (- w (* s (third vb))) 2.0)) (offy (/ (- h (* s (fourth vb))) 2.0)))
                (g:translate ctx offx offy)
                (g:scale ctx s s)
                (g:translate ctx (- (first vb)) (- (second vb)))))))
      (let* ((*gradients* (collect-gradients root)) (*defs* (collect-ids root))
             (*patterns* (collect-patterns root))
             ;; The viewport vw/vh/vmin/vmax resolve against, in USER units: the
             ;; viewBox's extent when there is one, since that is what a user unit
             ;; means inside it, and the layout box otherwise.
             (*viewport-width* (if (and vb (plusp (third vb))) (float (third vb) 1d0)
                                   (float w 1d0)))
             (*viewport-height* (if (and vb (plusp (fourth vb))) (float (fourth vb) 1d0)
                                    (float h 1d0)))
             ;; The root's own font-size, for rem/rlh — resolved before any element
             ;; has changed *FONT-SIZE*, so `rem' means the root's and not the
             ;; nearest ancestor's.
             (*root-font-size* (let ((fs (%prop root "font-size")))
                                 (if fs (parse-length fs 16d0) 16d0)))
             (*font-size* *root-font-size*))
        (render-node ctx root (make-pstate)))
      ctx)))

(defun render-svg (source &key width height (background '(255 255 255)))
  "Parse SVG SOURCE and render it.  Returns the gesso context, or NIL if the
   source has no root element."
  (let ((root (parse-svg source)))
    (when root (render-svg-to-canvas root :width width :height height :background background))))
