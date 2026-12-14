;;; contour-band-area.lsp
;;; Approximate three-dimensional area of the surface between two contours.
;;; Command: CSAREA

(vl-load-com)

(setq *cba-zero* 1e-10)
(setq *cba-point-eps* 1e-9)

;; ---------------------------------------------------------------------------
;; Result helpers
;; ---------------------------------------------------------------------------

(defun cba:ok (area triangle-count message)
  (list
    (cons 'ok T)
    (cons 'area area)
    (cons 'triangle-count triangle-count)
    (cons 'message message)
  )
)

(defun cba:error (message)
  (list
    (cons 'ok nil)
    (cons 'area nil)
    (cons 'triangle-count 0)
    (cons 'message message)
  )
)

(defun cba:get (key result)
  (cdr (assoc key result))
)

;; ---------------------------------------------------------------------------
;; Safe calls
;; ---------------------------------------------------------------------------

(defun cba:try (fn args / res)
  (setq res (vl-catch-all-apply fn args))
  (if (vl-catch-all-error-p res)
    (cons nil (vl-catch-all-error-message res))
    (cons T res)
  )
)

(defun cba:try-val (fn args / res)
  (setq res (cba:try fn args))
  (if (car res) (cdr res) nil)
)

;; ---------------------------------------------------------------------------
;; Point and geometry helpers
;; ---------------------------------------------------------------------------

(defun cba:coord-z (pt)
  (if (and pt (caddr pt)) (caddr pt) 0.0)
)

(defun cba:distance-2d (p1 p2)
  (distance
    (list (car p1) (cadr p1))
    (list (car p2) (cadr p2))
  )
)

(defun cba:distance-3d (p1 p2 / dx dy dz)
  (setq dx (- (car p2) (car p1))
        dy (- (cadr p2) (cadr p1))
        dz (- (cba:coord-z p2) (cba:coord-z p1))
  )
  (sqrt (+ (* dx dx) (* dy dy) (* dz dz)))
)

(defun cba:points-total-length (pts / total prev p d)
  (setq total 0.0
        prev  (car pts)
  )
  (foreach p (cdr pts)
    (setq d (cba:distance-2d prev p))
    (setq total (+ total d))
    (setq prev p)
  )
  total
)

(defun cba:valid-contour-points-p (pts)
  (and
    (listp pts)
    (>= (length pts) 2)
    (> (cba:points-total-length pts) *cba-point-eps*)
  )
)

(defun cba:resample-points (pts sample-count / segs total prev p d
                                         segment-start segment-end
                                         result i target seg ratio p1 p2 x y z)
  (if (or
        (not (cba:valid-contour-points-p pts))
        (not (numberp sample-count))
        (< sample-count 2)
      )
    nil
    (progn
      (setq segs    nil
            total   0.0
            prev    (car pts)
            segment-start 0.0
      )
      (foreach p (cdr pts)
        (setq d (cba:distance-2d prev p))
        (if (> d *cba-point-eps*)
          (progn
            (setq segment-end (+ segment-start d))
            (setq segs
              (append segs
                (list (list segment-start segment-end prev p d))
              )
            )
            (setq segment-start segment-end)
            (setq total segment-end)
          )
        )
        (setq prev p)
      )
      (if (<= total *cba-point-eps*)
        nil
        (progn
          (setq result nil
                i      0
          )
          (while (< i sample-count)
            (cond
              ((= i 0)
               (setq result (cons (car pts) result))
              )
              ((= i (1- sample-count))
               (setq result (cons (last pts) result))
              )
              (T
               (setq target (* total (/ (float i) (float (1- sample-count))))
                     seg    nil
               )
               (foreach item segs
                 (if
                   (and
                     (null seg)
                     (<= target (+ (cadr item) *cba-point-eps*))
                   )
                   (setq seg item)
                 )
               )
               (if seg
                 (progn
                   (setq p1 (caddr seg)
                         p2 (cadddr seg)
                         ratio (/ (- target (car seg)) (last seg))
                   )
                   (if (< ratio 0.0) (setq ratio 0.0))
                   (if (> ratio 1.0) (setq ratio 1.0))
                   (setq x (+ (car p1) (* ratio (- (car p2) (car p1)))))
                   (setq y (+ (cadr p1) (* ratio (- (cadr p2) (cadr p1)))))
                   (setq z (+ (cba:coord-z p1)
                              (* ratio (- (cba:coord-z p2) (cba:coord-z p1)))))
                   (setq result (cons (list x y z) result))
                 )
               )
              )
            )
            (setq i (1+ i))
          )
          (reverse result)
        )
      )
    )
  )
)

(defun cba:endpoint-pair-cost (a b / first-last)
  (+
    (cba:distance-2d (car a) (car b))
    (cba:distance-2d (last a) (last b))
  )
)

(defun cba:reverse-pair-cost (a b)
  (+
    (cba:distance-2d (car a) (last b))
    (cba:distance-2d (last a) (car b))
  )
)

(defun cba:align-directions (a b / ordered reversed)
  (setq ordered (cba:endpoint-pair-cost a b))
  (setq reversed (cba:reverse-pair-cost a b))
  (if (< reversed ordered)
    (list a (reverse b))
    (list a b)
  )
)

(defun cba:set-elevation (pts elevation)
  (mapcar
    (function
      (lambda (pt)
        (list (car pt) (cadr pt) elevation)
      )
    )
    pts
  )
)

(defun cba:triangle-area-3d (p1 p2 p3 / ux uy uz vx vy vz cx cy cz)
  (setq ux (- (car p2) (car p1))
        uy (- (cadr p2) (cadr p1))
        uz (- (cba:coord-z p2) (cba:coord-z p1))
        vx (- (car p3) (car p1))
        vy (- (cadr p3) (cadr p1))
        vz (- (cba:coord-z p3) (cba:coord-z p1))
        cx (- (* uy vz) (* uz vy))
        cy (- (* uz vx) (* ux vz))
        cz (- (* ux vy) (* uy vx))
  )
  (/ (sqrt (+ (* cx cx) (* cy cy) (* cz cz))) 2.0)
)

(defun cba:calculate-surface
  (a-pts a-elevation b-pts b-elevation sample-count /
   n a b area i p1 p2 p3 p4)
  (cond
    ((not (numberp a-elevation))
     (cba:error "Contour A elevation is missing or invalid.")
    )
    ((not (numberp b-elevation))
     (cba:error "Contour B elevation is missing or invalid.")
    )
    ((or
       (not (cba:valid-contour-points-p a-pts))
       (not (cba:valid-contour-points-p b-pts))
     )
     (cba:error "Both contours need at least two distinct points.")
    )
    ((or
       (not (numberp sample-count))
       (< sample-count 2)
     )
     (cba:error "Surface sampling needs at least two cross-sections.")
    )
    (T
     (setq n sample-count)
     (setq a (cba:resample-points a-pts n))
     (setq b (cba:resample-points b-pts n))
     (cond
       ((or (null a) (null b))
        (cba:error "A contour could not be sampled.")
       )
       (T
        (setq n (length a))
        (setq a (cba:set-elevation a a-elevation))
        (setq b (cba:set-elevation (cadr (cba:align-directions a b)) b-elevation))
        (setq area 0.0
              i    1
        )
        (while (< i n)
          (setq p1 (nth (1- i) a)
                p2 (nth (1- i) b)
                p3 (nth i b)
                p4 (nth i a)
          )
          (setq area
            (+ area
               (cba:triangle-area-3d p1 p2 p3)
               (cba:triangle-area-3d p1 p3 p4)
            )
          )
          (setq i (1+ i))
        )
        (if (<= area 1e-9)
          (cba:error "Surface area is zero or degenerate.")
          (cba:ok area (* 2 (1- n)) "Surface area calculated.")
        )
       )
     )
    )
  )
)

;; ---------------------------------------------------------------------------
;; AutoCAD object helpers
;; ---------------------------------------------------------------------------

(defun cba:object-name (ename)
  (cdr (assoc 0 (entget ename)))
)

(defun cba:supported-contour-p (ename)
  (and
    ename
    (member (cba:object-name ename) '("LINE" "LWPOLYLINE" "POLYLINE"))
  )
)

(defun cba:curve-is-open-p (ename / closed)
  (setq closed (cba:try-val 'vlax-curve-isClosed (list ename)))
  (not closed)
)

(defun cba:curve-sample-count (curve / curve-length text-size value)
  (setq curve-length
    (cba:try-val
      'vlax-curve-getDistAtParam
      (list curve (cba:try-val 'vlax-curve-getEndParam (list curve)))
    )
  )
  (setq text-size (max 1.0 (getvar "TEXTSIZE")))
  (if (and (numberp curve-length) (> curve-length 0.0))
    (setq value (fix (/ curve-length (* 0.5 text-size))))
    (setq value 64)
  )
  (max 32 (min 400 value))
)

(defun cba:curve-points (curve / start-param end-param start-dist end-dist
                                  total-length count i step point result)
  (setq start-param (cba:try-val 'vlax-curve-getStartParam (list curve)))
  (setq end-param (cba:try-val 'vlax-curve-getEndParam (list curve)))
  (setq start-dist
    (cba:try-val 'vlax-curve-getDistAtParam (list curve start-param))
  )
  (setq end-dist
    (cba:try-val 'vlax-curve-getDistAtParam (list curve end-param))
  )
  (if (and (numberp start-dist) (numberp end-dist))
    (progn
      (setq total-length (- end-dist start-dist))
      (if (<= total-length *cba-point-eps*)
        nil
        (progn
          (setq count (cba:curve-sample-count curve))
          (setq step (/ total-length (float (1- count))))
          (setq i 0
                result nil
          )
          (while (< i count)
            (setq point
              (vlax-curve-getPointAtDist
                curve
                (+ start-dist (* step i))
              )
            )
            (if point
              (setq result (cons (list (car point) (cadr point) (caddr point)) result))
            )
            (setq i (1+ i))
          )
          (reverse result)
        )
      )
    )
    nil
  )
)

(defun cba:points-extent-size (pts / minx maxx miny maxy pt)
  (if (null pts)
    0.0
    (progn
      (setq minx (car (car pts))
            maxx minx
            miny (cadr (car pts))
            maxy miny
      )
      (foreach pt (cdr pts)
        (setq minx (min minx (car pt))
              maxx (max maxx (car pt))
              miny (min miny (cadr pt))
              maxy (max maxy (cadr pt))
        )
      )
      (sqrt (+ (* (- maxx minx) (- maxx minx))
               (* (- maxy miny) (- maxy miny))))
    )
  )
)

(defun cba:polygon-area-2d (pts / area prev p first)
  (if (< (length pts) 3)
    0.0
    (progn
      (setq area 0.0
            prev (car pts)
            first prev
      )
      (foreach p (cdr pts)
        (setq area
          (+ area
             (- (* (car prev) (cadr p))
                (* (car p) (cadr prev)))
          )
        )
        (setq prev p)
      )
      (setq area
        (+ area
           (- (* (car prev) (cadr first))
              (* (car first) (cadr prev)))
        )
      )
      (/ (abs area) 2.0)
    )
  )
)

(defun cba:max-distance-to-curve (source-points boundary / tolerance size max-dist
                                                            p closest d)
  (setq size (cba:points-extent-size source-points))
  (setq tolerance (max 1e-4 (* 1e-5 size)))
  (setq max-dist 0.0)
  (foreach p source-points
    (setq closest
      (cba:try-val 'vlax-curve-getClosestPointTo (list boundary p T))
    )
    (if closest
      (progn
        (setq d (cba:distance-2d p closest))
        (if (> d max-dist) (setq max-dist d))
      )
      (setq max-dist 1e99)
    )
  )
  (list max-dist tolerance)
)

(defun cba:text-string (ename / obj value)
  (setq obj (cba:try-val 'vlax-ename->vla-object (list ename)))
  (if obj
    (setq value (cba:try-val 'vla-get-TextString (list obj)))
  )
  (if value value "")
)

(defun cba:clean-mtext (raw)
  (if
    (and
      (eq (type raw) 'STR)
      (member 'sec:clean-mtext (atoms-family 0))
    )
    (sec:clean-mtext raw)
    raw
  )
)

(defun cba:allowed-number-char-p (ch)
  (and
    (= (strlen ch) 1)
    (vl-string-search ch "0123456789+-.eE")
  )
)

(defun cba:parse-elevation-text (raw / text i ch digits value)
  (setq text (vl-string-trim " \t\r\n" (cba:clean-mtext raw)))
  (if (= text "")
    nil
    (progn
      (setq i 1
            digits nil
      )
      (while (<= i (strlen text))
        (setq ch (substr text i 1))
        (if
          (and
            (member ch '("0" "1" "2" "3" "4" "5" "6" "7" "8" "9"))
          )
          (setq digits T)
        )
        (if (not (cba:allowed-number-char-p ch))
          (setq i (+ 1000 (strlen text)))
          (setq i (1+ i))
        )
      )
      (if digits
        (progn
          (setq value (distof text))
          (if (numberp value) value nil)
        )
        nil
      )
    )
  )
)

(defun cba:text-insertion-point (ename / obj point)
  (setq obj (cba:try-val 'vlax-ename->vla-object (list ename)))
  (if obj
    (setq point (cba:try-val 'vla-get-InsertionPoint (list obj)))
  )
  (if point
    (vlax-safearray->list (vlax-variant-value point))
    nil
  )
)

(defun cba:nearest-elevation-text (curve / ss i ename raw value point closest
                                           distance best)
  (setq ss (ssget "_X" '((0 . "TEXT,MTEXT"))))
  (setq best nil)
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ename (ssname ss i))
        (setq raw (cba:text-string ename))
        (setq value (cba:parse-elevation-text raw))
        (setq point (cba:text-insertion-point ename))
        (if (and value point)
          (progn
            (setq closest
              (cba:try-val
                'vlax-curve-getClosestPointTo
                (list curve point T)
              )
            )
            (if closest
              (progn
                (setq distance (cba:distance-2d point closest))
                (if
                  (or (null best) (< distance (car best)))
                  (setq best (list distance value raw ename))
                )
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  best
)

(defun cba:object-elevation (curve / points min-z max-z pt)
  (setq points (cba:curve-points curve))
  (if (< (length points) 1)
    nil
    (progn
      (setq min-z (cba:coord-z (car points))
            max-z min-z
      )
      (foreach pt (cdr points)
        (setq min-z (min min-z (cba:coord-z pt))
              max-z (max max-z (cba:coord-z pt))
        )
      )
      (if (<= (- max-z min-z) 1e-5)
        (/ (+ min-z max-z) 2.0)
        nil
      )
    )
  )
)

(defun cba:get-manual-elevation (label / value)
  (setq value nil)
  (while (not (numberp value))
    (setq value
      (getreal
        (strcat "\nEnter elevation for " label ": ")
      )
    )
  )
  value
)

(defun cba:ask-use-text (candidate label / answer)
  (initget "Yes No")
  (setq answer
    (getkword
      (strcat
        "\nNearby elevation text for "
        label
        " is "
        (rtos (cadr candidate) 2 4)
        ". Use it? [Yes/No] <Yes>: "
      )
    )
  )
  (if (= answer "No")
    nil
    (cadr candidate)
  )
)

(defun cba:resolve-elevation (curve label / object-value text-value answer
                                             default-value)
  (setq object-value (cba:object-elevation curve))
  (setq text-value (cba:nearest-elevation-text curve))
  (cond
    ((and
       (numberp object-value)
       text-value
       (> (abs (- object-value (cadr text-value))) 1e-8)
     )
     (setq default-value
       (if (< (abs object-value) 1e-8) "Text" "Object")
     )
     (prompt
       (strcat
         "\n"
         label
         " has object elevation "
         (rtos object-value 2 4)
         " and nearby text elevation "
         (rtos (cadr text-value) 2 4)
         "."
       )
     )
     (initget "Object Text Manual")
     (setq answer
       (getkword
         (strcat " [Object/Text/Manual] <" default-value ">: ")
       )
     )
     (if (null answer) (setq answer default-value))
     (cond
       ((= answer "Object") object-value)
       ((= answer "Text") (cadr text-value))
       (T (cba:get-manual-elevation label))
     )
    )
    ((numberp object-value)
     object-value
    )
    (text-value
     (setq answer (cba:ask-use-text text-value label))
     (if (numberp answer)
       answer
       (cba:get-manual-elevation label)
     )
    )
    (T
     (cba:get-manual-elevation label)
    )
  )
)

;; ---------------------------------------------------------------------------
;; Boundary recognition
;; ---------------------------------------------------------------------------

(defun cba:add-temp-entity (ename)
  (if ename
    (setq *cba-temp-entities* (cons ename *cba-temp-entities*))
  )
  ename
)

(defun cba:remove-temp-entity (ename)
  (if (and ename (entget ename))
    (entdel ename)
  )
  (setq *cba-temp-entities*
    (vl-remove ename *cba-temp-entities*)
  )
)

(defun cba:detect-boundary (point / before result boundary boundary-points
                                   object-name area)
  (setq before (entlast))
  (setq result (cba:try 'bpoly (list point)))
  (if (not (car result))
    (list nil (strcat "Boundary detection failed: " (cdr result)))
    (progn
      (setq boundary (entlast))
      (cond
        ((equal boundary before)
         (list nil "No closed boundary was found at the selected point.")
        )
        (T
         (cba:add-temp-entity boundary)
         (setq object-name (cba:object-name boundary))
         (if (not (member object-name '("LWPOLYLINE" "POLYLINE")))
           (list nil "The detected boundary is not a closed polyline.")
           (progn
             (setq boundary-points (cba:curve-points boundary))
             (setq area (cba:polygon-area-2d boundary-points))
             (cond
               ((< (length boundary-points) 3)
                (list nil "The detected boundary has too few points.")
               )
               ((<= area 1e-9)
                (list nil "The detected boundary has zero area.")
               )
               (T
                (list T boundary boundary-points)
               )
             )
           )
         )
        )
      )
    )
  )
)

;; ---------------------------------------------------------------------------
;; Output and command handling
;; ---------------------------------------------------------------------------

(defun cba:add-area-label (mspace point area / text height result label)
  (setq text
    (strcat
      "Slope area: "
      (rtos area 2 2)
      " sq drawing units"
    )
  )
  (setq height (max 2.5 (getvar "TEXTSIZE")))
  (setq result
    (cba:try
      'vla-AddMText
      (list mspace (vlax-3d-point point) 0.0 text)
    )
  )
  (if (car result)
    (progn
      (setq label (cdr result))
      (cba:try 'vla-put-Attachment (list label 5))
      (cba:try 'vla-put-Height (list label height))
      T
    )
    nil
  )
)

(defun cba:ask-contour (prompt-text / selection ename)
  (setq ename nil)
  (while (not ename)
    (setq selection (entsel prompt-text))
    (if selection
      (progn
        (setq ename (car selection))
        (cond
          ((not (cba:supported-contour-p ename))
           (prompt "\nSelect a LINE, LWPOLYLINE, or POLYLINE contour.")
           (setq ename nil)
          )
          ((not (cba:curve-is-open-p ename))
           (prompt "\nThe selected contour must be open.")
           (setq ename nil)
          )
          ((< (length (cba:curve-points ename)) 2)
           (prompt "\nThe selected contour has no usable length.")
           (setq ename nil)
          )
        )
      )
      (prompt "\nNo contour selected. Press Esc to cancel.")
    )
  )
  ename
)

(defun cba:choose-sample-count (a-pts b-pts / total-length text-size value)
  (setq total-length
    (+ (cba:points-total-length a-pts)
       (cba:points-total-length b-pts))
  )
  (setq text-size (max 1.0 (getvar "TEXTSIZE")))
  (setq value (fix (/ total-length (* 0.5 text-size))))
  (max 32 (min 200 value))
)

(defun cba:run (mspace / first-ent second-ent a-pts b-pts first-elevation
                          second-elevation point boundary-result boundary
                          boundary-points membership sample-count result)
  (setq first-ent (cba:ask-contour "\nSelect first contour: "))
  (if first-ent
    (progn
      (setq second-ent (cba:ask-contour "\nSelect second contour: "))
      (if (equal first-ent second-ent)
        (prompt "\nThe same contour was selected twice.")
        (progn
          (setq point (getpoint "\nClick inside the closed band: "))
          (if point
            (progn
              (command "._zoom" "_e")
              (setq *cba-zoomed* T)
              (setq boundary-result (cba:detect-boundary point))
              (command "._zoom" "_p")
              (setq *cba-zoomed* nil)
              (if (not (car boundary-result))
                (progn
                  (prompt (strcat "\n" (cadr boundary-result)))
                  nil
                )
                (progn
                  (setq boundary (cadr boundary-result)
                        boundary-points (caddr boundary-result)
                        a-pts (cba:curve-points first-ent)
                        b-pts (cba:curve-points second-ent)
                  )
                  (setq membership
                    (cba:max-distance-to-curve a-pts boundary))
                  (setq membership
                    (list
                      membership
                      (cba:max-distance-to-curve b-pts boundary)
                    )
                  )
                  (if
                    (or
                      (> (car (car membership))
                         (max (cadr (car membership)) 1e-4))
                      (> (car (cadr membership))
                         (max (cadr (cadr membership)) 1e-4))
                    )
                    (progn
                      (prompt "\nA selected contour is not part of the detected boundary.")
                      nil
                    )
                    (progn
                      (setq first-elevation
                        (cba:resolve-elevation first-ent "contour 1"))
                      (setq second-elevation
                        (cba:resolve-elevation second-ent "contour 2"))
                      (setq sample-count
                        (cba:choose-sample-count a-pts b-pts))
                      (setq result
                        (cba:calculate-surface
                          a-pts
                          first-elevation
                          b-pts
                          second-elevation
                          sample-count
                        )
                      )
                      (if (cba:get 'ok result)
                        (progn
                          (princ
                            (strcat
                              "\n"
                              (cba:get 'message result)
                              " Area = "
                              (rtos (cba:get 'area result) 2 2)
                              " sq drawing units."
                            )
                          )
                          (if (not (cba:add-area-label mspace point (cba:get 'area result)))
                            (prompt "\nArea label could not be created.")
                          )
                          T
                        )
                        (progn
                          (prompt (strcat "\n" (cba:get 'message result)))
                          nil
                        )
                      )
                    )
                  )
                )
              )
            )
          )
        )
      )
    )
  )
)

(defun cba:cleanup (abort / item)
  (if *cba-temp-entities*
    (progn
      (foreach item *cba-temp-entities*
        (if (and item (entget item))
          (entdel item)
        )
      )
      (setq *cba-temp-entities* nil)
    )
  )
  (if *cba-zoomed*
    (progn
      (cba:try '(lambda () (command "._zoom" "_p")) nil)
      (setq *cba-zoomed* nil)
    )
  )
  (if *cba-undo-open*
    (progn
      (cba:try '(lambda () (command "._undo" "_end")) nil)
      (setq *cba-undo-open* nil)
      (if (and abort *cba-needs-rollback*)
        (cba:try '(lambda () (command "._u")) nil)
      )
    )
  )
  (if *cba-old-textsize* (setvar "TEXTSIZE" *cba-old-textsize*))
  (if *cba-old-osmode* (setvar "OSMODE" *cba-old-osmode*))
  (if *cba-old-cmdecho* (setvar "CMDECHO" *cba-old-cmdecho*))
  (princ)
)

(defun cba:exec-command (runner / *error* acad-object document mspace
                                  run-result)
  (setq *cba-zoomed* nil
        *cba-temp-entities* nil
        *cba-undo-open* nil
        *cba-needs-rollback* nil
  )
  (defun *error* (message)
    (cond
      ((null message))
      ((wcmatch (strcase message) "*CANCEL*,*QUIT*,*EXIT*,*BREAK*")
       (prompt "\nCSAREA canceled.")
      )
      (T
       (prompt (strcat "\nCSAREA stopped: " message))
      )
    )
    (cba:cleanup T)
    (princ)
  )
  (setq *cba-old-osmode* (getvar "OSMODE"))
  (setq *cba-old-cmdecho* (getvar "CMDECHO"))
  (setq *cba-old-textsize* (getvar "TEXTSIZE"))
  (setvar "OSMODE" 0)
  (setvar "CMDECHO" 0)
  (cba:try '(lambda () (command "._undo" "_begin")) nil)
  (setq *cba-undo-open* T)
  (setq acad-object (cba:try-val 'vlax-get-acad-object nil))
  (setq document
    (if acad-object
      (cba:try-val 'vla-get-ActiveDocument (list acad-object))
      nil
    )
  )
  (setq mspace
    (if document
      (cba:try-val 'vla-get-ModelSpace (list document))
      nil
    )
  )
  (if (or (null acad-object) (null document) (null mspace))
    (progn
      (prompt "\nCSAREA could not access the active AutoCAD drawing.")
      (cba:cleanup T)
    )
    (progn
      (setq *cba-needs-rollback* T)
      (setq run-result (cba:try runner (list mspace)))
      (cond
        ((not (car run-result))
         (prompt (strcat "\nCSAREA failed: " (cdr run-result)))
         (cba:cleanup T)
        )
        ((cdr run-result)
         (setq *cba-needs-rollback* nil)
         (cba:cleanup nil)
        )
        (T
         (cba:cleanup T)
        )
      )
    )
  )
  (princ)
)

(defun c:csarea ()
  (cba:exec-command 'cba:run)
)

(prompt "\n[contour-band-area.lsp] Loaded. Command: CSAREA")
(princ)
