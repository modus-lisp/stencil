;;;; units.lisp — parse SVG attribute values (numbers, lengths, colors, transforms).
(in-package #:stencil)

(defun %number-at (s i n)
  "Read a number token starting at I (after separators).  Returns (values value
   end) or (values nil i) if none."
  (let ((start i))
    (when (and (< i n) (member (char s i) '(#\+ #\-))) (incf i))
    (let ((digits nil))
      (loop while (and (< i n) (digit-char-p (char s i))) do (incf i) (setf digits t))
      (when (and (< i n) (char= (char s i) #\.))
        (incf i)
        (loop while (and (< i n) (digit-char-p (char s i))) do (incf i) (setf digits t)))
      (when (and (< i n) (member (char s i) '(#\e #\E)) digits)
        (incf i)
        (when (and (< i n) (member (char s i) '(#\+ #\-))) (incf i))
        (loop while (and (< i n) (digit-char-p (char s i))) do (incf i)))
      (if digits
          (values (let ((*read-default-float-format* 'double-float))
                    (ignore-errors (coerce (read-from-string (subseq s start i)) 'double-float)))
                  i)
          (values nil start)))))

(defun parse-numbers (s)
  "Every number in S (whitespace/comma separated) as a list of double-floats."
  (when s
    (let ((n (length s)) (i 0) (out '()))
      (loop
        (loop while (and (< i n) (member (char s i) '(#\Space #\Tab #\Newline #\Return #\,))) do (incf i))
        (when (>= i n) (return))
        (multiple-value-bind (v e) (%number-at s i n)
          (if v (progn (push v out) (setf i e)) (incf i))))
      (nreverse out))))

(defun parse-number (s &optional (default 0d0))
  (or (first (parse-numbers s)) default))

(defun parse-length (s &optional (default 0d0) (percent-basis nil))
  "A length as user units.  A trailing % resolves against PERCENT-BASIS when
   given; px/unitless are 1:1; pt/pc/mm/cm/in approximated at 96dpi."
  (if (or (null s) (zerop (length s))) default
      (let ((v (parse-number s default)) (str (string-trim " " s)))
        (cond
          ((and percent-basis (find #\% str)) (* percent-basis (/ v 100d0)))
          ((search "pt" str) (* v 96d0 (/ 1d0 72d0)))
          ((search "pc" str) (* v 16d0))
          ((search "mm" str) (* v 96d0 (/ 1d0 25.4d0)))
          ((search "cm" str) (* v 96d0 (/ 1d0 2.54d0)))
          ((search "in" str) (* v 96d0))
          (t v)))))

(defun parse-viewbox (s)
  "A viewBox \"minx miny w h\" as (list minx miny w h) doubles, or NIL."
  (let ((nums (parse-numbers s))) (when (>= (length nums) 4) (subseq nums 0 4))))

;;; ---- colors ---------------------------------------------------------------
(defparameter *svg-colors*
  '(("black" 0 0 0) ("white" 255 255 255) ("red" 255 0 0) ("green" 0 128 0)
    ("blue" 0 0 255) ("yellow" 255 255 0) ("cyan" 0 255 255) ("aqua" 0 255 255)
    ("magenta" 255 0 255) ("fuchsia" 255 0 255) ("gray" 128 128 128)
    ("grey" 128 128 128) ("silver" 192 192 192) ("maroon" 128 0 0)
    ("olive" 128 128 0) ("lime" 0 255 0) ("teal" 0 128 128) ("navy" 0 0 128)
    ("purple" 128 0 128) ("orange" 255 165 0) ("pink" 255 192 203)
    ("brown" 165 42 42) ("gold" 255 215 0) ("indigo" 75 0 130)
    ("violet" 238 130 238) ("darkgray" 169 169 169) ("lightgray" 211 211 211)))

(defun %hex-val (s i k) (ignore-errors (parse-integer s :start i :end (+ i k) :radix 16)))

(defun parse-color (s)
  "Parse an SVG paint value.  Returns an (r g b) list, :none for none/transparent,
   or NIL when unrecognized (caller applies its default)."
  (when (and s (plusp (length s)))
    (let ((str (string-trim '(#\Space #\Tab #\Newline #\Return) (string-downcase s))))
      (cond
        ((or (string= str "none") (string= str "transparent")) :none)
        ((and (> (length str) 0) (char= (char str 0) #\#))
         (case (- (length str) 1)
           (3 (let ((r (%hex-val str 1 1)) (g (%hex-val str 2 1)) (b (%hex-val str 3 1)))
                (when (and r g b) (list (* r 17) (* g 17) (* b 17)))))
           ((6 8) (let ((r (%hex-val str 1 2)) (g (%hex-val str 3 2)) (b (%hex-val str 5 2)))
                    (when (and r g b) (list r g b))))
           (t nil)))
        ((and (>= (length str) 4) (string= (subseq str 0 4) "rgb("))
         (let ((nums (parse-numbers str)))
           (when (>= (length nums) 3)
             (mapcar (lambda (x) (max 0 (min 255 (round x)))) (subseq nums 0 3)))))
        (t (let ((row (assoc str *svg-colors* :test #'string=)))
             (when row (rest row))))))))

;;; ---- transforms -----------------------------------------------------------
(defun parse-transform (s)
  "Parse an SVG transform list into a gesso matrix (identity if none/empty)."
  (if (or (null s) (zerop (length s))) (g:mat-identity)
      (let ((m (g:mat-identity)) (i 0) (n (length s)))
        (loop
          (loop while (and (< i n) (member (char s i) '(#\Space #\Tab #\Newline #\Return #\,))) do (incf i))
          (when (>= i n) (return))
          (let ((op-end (position #\( s :start i)))
            (when (null op-end) (return))
            (let* ((op (string-trim " " (subseq s i op-end)))
                   (close (or (position #\) s :start op-end) n))
                   (args (parse-numbers (subseq s (1+ op-end) close)))
                   (local
                     (cond
                       ((string= op "translate")
                        (g:mat-translate (or (first args) 0d0) (or (second args) 0d0)))
                       ((string= op "scale")
                        (g:mat-scale (or (first args) 1d0) (or (second args) (or (first args) 1d0))))
                       ((string= op "rotate")
                        (if (>= (length args) 3)
                            (g:mat-mul (g:mat-mul (g:mat-translate (second args) (third args))
                                                  (g:mat-rotate (* (first args) (/ pi 180d0))))
                                       (g:mat-translate (- (second args)) (- (third args))))
                            (g:mat-rotate (* (or (first args) 0d0) (/ pi 180d0)))))
                       ((string= op "matrix")
                        (if (>= (length args) 6) (subseq args 0 6) (g:mat-identity)))
                       ((string= op "skewx")
                        (list 1d0 0d0 (tan (* (or (first args) 0d0) (/ pi 180d0))) 1d0 0d0 0d0))
                       ((string= op "skewy")
                        (list 1d0 (tan (* (or (first args) 0d0) (/ pi 180d0))) 0d0 1d0 0d0 0d0))
                       (t (g:mat-identity)))))
              (setf m (g:mat-mul m local))
              (setf i (1+ close)))))
        m)))
