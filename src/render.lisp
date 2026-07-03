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
                  (font-size 16d0))

(defun %inherit (node parent)
  "Resolve NODE's paint state, inheriting unspecified values from PARENT pstate."
  (let ((fill (%prop node "fill")) (stroke (%prop node "stroke"))
        (sw (%prop node "stroke-width")) (fs (%prop node "font-size")))
    (make-pstate
     :fill (let ((c (and fill (parse-color fill)))) (if fill (or c :none) (pstate-fill parent)))
     :stroke (let ((c (and stroke (parse-color stroke)))) (if stroke (or c :none) (pstate-stroke parent)))
     :stroke-width (if sw (parse-length sw 1d0) (pstate-stroke-width parent))
     :opacity (pstate-opacity parent)
     :font-size (if fs (parse-length fs 16d0) (pstate-font-size parent)))))

(defun %paint (ctx ps &key stroke-only fill-only)
  "Fill and/or stroke the current gesso path per pstate PS."
  (let ((fill (pstate-fill ps)) (stroke (pstate-stroke ps)))
    (unless stroke-only
      (when (and (consp fill))
        (g:set-fill ctx fill) (g:set-global-alpha ctx (pstate-opacity ps)) (g:fill-path ctx)))
    (unless fill-only
      (when (and (consp stroke) (> (pstate-stroke-width ps) 0d0))
        (g:set-stroke ctx stroke) (g:set-line-width ctx (pstate-stroke-width ps))
        (g:set-global-alpha ctx (pstate-opacity ps)) (g:stroke-path ctx)))))

(defun %shape-path (ctx node)
  "Build the gesso path for a basic-shape NODE.  Returns :stroke-only for shapes
   with no fillable interior (line/polyline), else NIL."
  (let ((name (svg-node-name node)))
    (g:begin-path ctx)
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
    (cond
      ((member name '("svg" "g" "a" "switch") :test #'string=)
       (loop for c across (svg-node-children node) do (render-node ctx c ps)))
      ((string= name "text")
       (let ((tx (parse-length (attr node "x") 0d0)) (ty (parse-length (attr node "y") 0d0)))
         (g:set-font ctx (pstate-font-size ps))
         (when (and (svg-node-text node) (consp (pstate-fill ps)))
           (g:set-fill ctx (pstate-fill ps)) (g:set-global-alpha ctx (pstate-opacity ps))
           (g:fill-text ctx (svg-node-text node) tx ty))
         ;; render tspan children in flow (approximate: at their own x/y)
         (loop for c across (svg-node-children node)
               when (string= (svg-node-name c) "tspan")
                 do (render-node ctx c ps))))
      ((string= name "tspan")
       (g:set-font ctx (pstate-font-size ps))
       (when (and (svg-node-text node) (consp (pstate-fill ps)))
         (g:set-fill ctx (pstate-fill ps))
         (g:fill-text ctx (svg-node-text node)
                      (parse-length (attr node "x") 0d0) (parse-length (attr node "y") 0d0))))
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

(defun render-svg-to-canvas (root &key width height (background '(255 255 255)) canvas)
  "Render SVG DOM ROOT onto a scribe canvas.  WIDTH/HEIGHT override the intrinsic
   size (the layout box); a viewBox is fitted into that box.  Returns the gesso
   context (its canvas is the rendered surface)."
  (multiple-value-bind (iw ih) (svg-intrinsic-size root)
    (let* ((w (round (or width iw))) (h (round (or height ih)))
           (ctx (g:make-context (max 1 w) (max 1 h) :background background :canvas canvas))
           (vb (parse-viewbox (attr root "viewbox"))))
      (when (and vb (> (third vb) 0) (> (fourth vb) 0))
        (g:scale ctx (/ w (third vb)) (/ h (fourth vb)))
        (g:translate ctx (- (first vb)) (- (second vb))))
      (render-node ctx root (make-pstate))
      ctx)))

(defun render-svg (source &key width height (background '(255 255 255)))
  "Parse SVG SOURCE and render it.  Returns the gesso context, or NIL if the
   source has no root element."
  (let ((root (parse-svg source)))
    (when root (render-svg-to-canvas root :width width :height height :background background))))
