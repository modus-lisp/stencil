;;;; stencil.asd — SVG in pure Common Lisp.
(asdf:defsystem :stencil
  :description "SVG in pure Common Lisp: an XML/SVG parser, an SVG DOM, and a
renderer that paints shapes, paths and text through gesso (2D vector graphics)
onto scribe's rasterizer.  No FFI, no librsvg, no Cairo."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ("gesso" "cram")   ; cram: gzip, for .svgz (SVG 1.1 appendix on
                                ; compressed documents) — pure CL and dependency-free
  :serial t
  :components
  ((:module "src"
    :serial t
    :components
    ((:file "packages")
     (:file "dom")        ; SVG DOM node kernel + queries
     (:file "xml")        ; minimal XML parser -> SVG DOM
     (:file "units")      ; length/number/color/transform attribute parsing
     (:file "pathdata")   ; the `d` attribute -> gesso path ops
     (:file "render"))))  ; shapes/paths/text -> gesso; viewBox + presentation
  :in-order-to ((test-op (test-op "stencil/test"))))

;; The self-test: parse, DOM, attribute parsers, and rendering checked by pixel.
;; inspect/svg-corpus.lisp grades against Chromium's renderings and is run by hand.
(asdf:defsystem :stencil/test
  :description "stencil's self-test: the parse -> DOM -> render pipeline, checked by pixel."
  :depends-on ("stencil")
  ;; A script of checks that run as it loads; it signals an error if any failed,
  ;; because test-op ignores what PERFORM returns.
  :perform (test-op (o c) (load (asdf:system-relative-pathname c "inspect/self-test.lisp"))))
