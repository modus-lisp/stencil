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

(defun %paint-source (ctx paint)
  "The gesso paint for a pstate fill/stroke value: a solid colour list, a resolved
   gradient, or NIL (for :none or an unresolvable reference)."
  (cond ((and (consp paint) (eq (car paint) :url))
         (let ((node (and *gradients* (gethash (cdr paint) *gradients*))))
           (and node (build-gradient ctx node))))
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
    (make-pstate
     :color color
     :fill (%resolve-paint fill (pstate-fill parent) color)
     :stroke (%resolve-paint stroke (pstate-stroke parent) color)
     :stroke-width (if sw (parse-length sw 1d0) (pstate-stroke-width parent))
     :opacity (* (pstate-opacity parent) (if op (parse-number op 1d0) 1d0))
     :fill-opacity (if fo (parse-number fo 1d0) (pstate-fill-opacity parent))
     :stroke-opacity (if so (parse-number so 1d0) (pstate-stroke-opacity parent))
     :fill-rule (if fr (if (string-equal (string-trim " " fr) "evenodd") :evenodd :nonzero)
                    (pstate-fill-rule parent))
     :dash-array (if da (%parse-dasharray da) (pstate-dash-array parent))
     :dash-offset (if dof (parse-length dof 0d0) (pstate-dash-offset parent))
     :font-size (if fs (parse-length fs 16d0) (pstate-font-size parent)))))

(defun %parse-dasharray (s)
  "Parse an SVG stroke-dasharray value (comma/space separated lengths) to a list of
   doubles, or NIL for `none`/empty (stroke-dasharray is inherited)."
  (when (and s (not (string-equal (string-trim " " s) "none")))
    (let ((nums (parse-numbers (substitute #\Space #\, s))))
      (and nums (mapcar (lambda (x) (float x 1d0)) nums)))))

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

(defun %emit-shape (ctx node)
  "Emit basic-shape NODE's geometry into the CURRENT gesso path (no begin-path, so
   several shapes can union into one path — used for clipPath).  Returns
   :stroke-only for shapes with no fillable interior, :skip for a non-shape."
  (let ((name (svg-node-name node)))
    (flet ((len (a &optional (d 0d0)) (parse-length (attr node a) d)))
      (cond
        ((string= name "rect")
         (g:rect ctx (len "x") (len "y") (len "width") (len "height")) nil)
        ((string= name "circle")
         (g:arc ctx (len "cx") (len "cy") (len "r") 0d0 (* 2d0 pi) nil) nil)
        ((string= name "ellipse")
         (g:ellipse ctx (len "cx") (len "cy") (len "rx") (len "ry") 0d0 0d0 (* 2d0 pi) nil) nil)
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
  (let ((name (svg-node-name node)) (ps (%inherit node parent-ps)))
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
         (when ref
           (g:translate ctx (parse-length (attr node "x") 0d0)
                        (parse-length (attr node "y") 0d0))
           (render-node ctx ref ps))))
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
      (let ((*gradients* (collect-gradients root)) (*defs* (collect-ids root)))
        (render-node ctx root (make-pstate)))
      ctx)))

(defun render-svg (source &key width height (background '(255 255 255)))
  "Parse SVG SOURCE and render it.  Returns the gesso context, or NIL if the
   source has no root element."
  (let ((root (parse-svg source)))
    (when root (render-svg-to-canvas root :width width :height height :background background))))
