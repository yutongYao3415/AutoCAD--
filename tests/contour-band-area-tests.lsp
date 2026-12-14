;;; Tests for the contour-band slope surface calculator.
;;; Load contour-band-area.lsp first, then load this file and run CSAREA-TEST.

(setq *cba-test-pass* 0)
(setq *cba-test-fail* 0)
(setq *cba-test-failures* nil)

(defun cba-test:record-pass (name)
  (setq *cba-test-pass* (1+ *cba-test-pass*))
  (princ (strcat "\nPASS " name))
)

(defun cba-test:record-fail (name detail)
  (setq *cba-test-fail* (1+ *cba-test-fail*))
  (setq *cba-test-failures* (cons (list name detail) *cba-test-failures*))
  (princ (strcat "\nFAIL " name ": " detail))
)

(defun cba-test:get (key result)
  (cdr (assoc key result))
)

(defun cba-test:check-true (name actual)
  (if actual
    (cba-test:record-pass name)
    (cba-test:record-fail name "expected true")
  )
)

(defun cba-test:check-near (name expected actual tolerance / delta)
  (if (numberp actual)
    (progn
      (setq delta (abs (- expected actual)))
      (if (<= delta tolerance)
        (cba-test:record-pass name)
        (cba-test:record-fail
          name
          (strcat "expected " (rtos expected 2 8)
                  ", got " (rtos actual 2 8)
                  ", delta " (rtos delta 2 8))
        )
      )
    )
    (cba-test:record-fail name "area was not numeric")
  )
)

(defun cba-test:calculate (a-pts a-elev b-pts b-elev sample-count)
  (cba:calculate-surface a-pts a-elev b-pts b-elev sample-count)
)

(defun cba-test:test-flat-band (/ result)
  (setq result
    (cba-test:calculate
      '((0.0 0.0) (10.0 0.0))
      0.0
      '((0.0 10.0) (10.0 10.0))
      0.0
      2
    )
  )
  (cba-test:check-true "flat band succeeds" (cba-test:get 'ok result))
  (cba-test:check-near "flat band area" 100.0 (cba-test:get 'area result) 1e-8)
)

(defun cba-test:test-tilted-band (/ result)
  (setq result
    (cba-test:calculate
      '((0.0 0.0) (10.0 0.0))
      0.0
      '((0.0 10.0) (10.0 10.0))
      10.0
      2
    )
  )
  (cba-test:check-true "tilted band succeeds" (cba-test:get 'ok result))
  (cba-test:check-near
    "tilted band area"
    (* 10.0 (sqrt 200.0))
    (cba-test:get 'area result)
    1e-6
  )
)

(defun cba-test:test-selection-order (/ first second)
  (setq first
    (cba-test:calculate
      '((0.0 0.0) (10.0 0.0))
      0.0
      '((0.0 10.0) (10.0 10.0))
      10.0
      2
    )
  )
  (setq second
    (cba-test:calculate
      '((0.0 10.0) (10.0 10.0))
      10.0
      '((0.0 0.0) (10.0 0.0))
      0.0
      2
    )
  )
  (cba-test:check-near
    "selection order preserves area"
    (cba-test:get 'area first)
    (cba-test:get 'area second)
    1e-8
  )
)

(defun cba-test:test-drawing-direction (/ forward reversed)
  (setq forward
    (cba-test:calculate
      '((0.0 0.0) (10.0 0.0) (20.0 2.0))
      0.0
      '((0.0 10.0) (10.0 10.0) (20.0 12.0))
      10.0
      20
    )
  )
  (setq reversed
    (cba-test:calculate
      '((20.0 2.0) (10.0 0.0) (0.0 0.0))
      0.0
      '((0.0 10.0) (10.0 10.0) (20.0 12.0))
      10.0
      20
    )
  )
  (cba-test:check-near
    "drawing direction preserves area"
    (cba-test:get 'area forward)
    (cba-test:get 'area reversed)
    1e-6
  )
)

(defun cba-test:test-sampling-density (/ sparse dense)
  (setq sparse
    (cba-test:calculate
      '((0.0 0.0) (10.0 2.0) (20.0 0.0))
      5.0
      '((0.0 10.0) (10.0 12.0) (20.0 10.0))
      -5.0
      8
    )
  )
  (setq dense
    (cba-test:calculate
      '((0.0 0.0) (10.0 2.0) (20.0 0.0))
      5.0
      '((0.0 10.0) (10.0 12.0) (20.0 10.0))
      -5.0
      80
    )
  )
  (cba-test:check-near
    "sampling density keeps area near"
    (cba-test:get 'area sparse)
    (cba-test:get 'area dense)
    (* 0.01 (cba-test:get 'area dense))
  )
)

(defun cba-test:test-degenerate-band (/ result)
  (setq result
    (cba-test:calculate
      '((0.0 0.0) (10.0 0.0))
      5.0
      '((0.0 0.0) (10.0 0.0))
      5.0
      10
    )
  )
  (cba-test:check-true "degenerate band fails" (not (cba-test:get 'ok result)))
  (cba-test:check-true "degenerate band reports message" (cba-test:get 'message result))
)

(defun cba-test:test-zero-length-contour (/ result)
  (setq result
    (cba-test:calculate
      '((0.0 0.0) (0.0 0.0))
      5.0
      '((0.0 10.0) (10.0 10.0))
      10.0
      10
    )
  )
  (cba-test:check-true "zero-length contour fails" (not (cba-test:get 'ok result)))
)

(defun cba-test:test-missing-elevation (/ result)
  (setq result
    (cba-test:calculate
      '((0.0 0.0) (10.0 0.0))
      nil
      '((0.0 10.0) (10.0 10.0))
      10.0
      10
    )
  )
  (cba-test:check-true "missing elevation fails" (not (cba-test:get 'ok result)))
)

(defun cba-test:test-input-points-unchanged (/ a b)
  (setq a '((0.0 0.0) (10.0 1.0) (20.0 0.0)))
  (setq b '((0.0 10.0) (10.0 11.0) (20.0 10.0)))
  (cba-test:calculate a 0.0 b 10.0 20)
  (cba-test:check-true
    "input points unchanged"
    (and
      (equal a '((0.0 0.0) (10.0 1.0) (20.0 0.0)))
      (equal b '((0.0 10.0) (10.0 11.0) (20.0 10.0)))
    )
  )
)

(defun c:csarea-test ()
  (setq *cba-test-pass* 0)
  (setq *cba-test-fail* 0)
  (setq *cba-test-failures* nil)
  (cba-test:test-flat-band)
  (cba-test:test-tilted-band)
  (cba-test:test-selection-order)
  (cba-test:test-drawing-direction)
  (cba-test:test-sampling-density)
  (cba-test:test-degenerate-band)
  (cba-test:test-zero-length-contour)
  (cba-test:test-missing-elevation)
  (cba-test:test-input-points-unchanged)
  (princ
    (strcat
      "\nCSAREA tests: "
      (itoa *cba-test-pass*)
      " passed, "
      (itoa *cba-test-fail*)
      " failed."
    )
  )
  (if (= *cba-test-fail* 0)
    (princ "\nAll CSAREA tests passed.")
    (princ "\nCSAREA tests failed.")
  )
  (list
    (cons 'passed *cba-test-pass*)
    (cons 'failed *cba-test-fail*)
    (cons 'failures (reverse *cba-test-failures*))
  )
)

(princ "\n[contour-band-area-tests.lsp] Loaded. Run CSAREA-TEST after loading contour-band-area.lsp.")
(princ)
