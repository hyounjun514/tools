;;; AREARECT - Draw rectangle from area input (100mm grid)
;;; Units: mm / Area input: m2
;;; Shortcut: SSS

(defun round100 (x)
  (* (fix (+ (/ x 100.0) 0.5)) 100)
)

(defun c:AREARECT (/ area area-mm ideal w-base w h
                     best-w best-h best-err best-ratio
                     cur-err cur-ratio tmp i pt1 pt2 pt3 pt4
                     ctr txt-h txt)

  (initget 6)
  (setq area (getreal "\nArea (m2): "))
  (if (null area) (progn (princ "\nCancelled.") (exit)))

  (setq area-mm (* area 1000000.0))
  (setq ideal  (sqrt area-mm))
  (setq w-base (* (fix (/ ideal 100.0)) 100))

  (setq best-w 0  best-h 0  best-err 1.0e18  best-ratio 1.0e18)

  (setq i -30)
  (while (<= i 30)
    (setq w (+ w-base (* i 100)))
    (if (> w 0)
      (progn
        (setq h (round100 (/ area-mm (float w))))
        (if (> h 0)
          (progn
            (setq cur-err   (abs (- (* (float w) (float h)) area-mm)))
            (setq cur-ratio (/ (float (max w h)) (float (min w h))))
            (if (or (< cur-err best-err)
                    (and (= cur-err best-err) (< cur-ratio best-ratio)))
              (progn
                (setq best-err   cur-err)
                (setq best-ratio cur-ratio)
                (setq best-w     w)
                (setq best-h     h)
              )
            )
          )
        )
      )
    )
    (setq i (1+ i))
  )

  (if (= best-w 0)
    (progn (princ "\nNo valid dimensions found.") (exit))
  )

  (if (> best-w best-h)
    (progn
      (setq tmp best-w)
      (setq best-w best-h)
      (setq best-h tmp)
    )
  )

  (setq pt1 (getpoint "\nBase point (bottom-left): "))
  (if (null pt1) (progn (princ "\nCancelled.") (exit)))

  (setq pt2 (list (+ (car pt1) best-w) (cadr pt1)             0.0))
  (setq pt3 (list (+ (car pt1) best-w) (+ (cadr pt1) best-h) 0.0))
  (setq pt4 (list (car pt1)            (+ (cadr pt1) best-h) 0.0))

  (command "_.PLINE" pt1 pt2 pt3 pt4 "C")

  (setq ctr (list (+ (car pt1) (/ best-w 2.0))
                  (+ (cadr pt1) (/ best-h 2.0))
                  0.0))
  (setq txt-h (max 100 (/ (min best-w best-h) 10)))
  (setq txt (strcat (rtos area 2 2) " m2"))
  (command "_.TEXT" "J" "MC" ctr txt-h "0" txt)

  (princ (strcat "\n  W: " (itoa best-w) " mm"))
  (princ (strcat "\n  H: " (itoa best-h) " mm"))
  (princ (strcat "\n  Area: " (rtos (/ (* (float best-w) (float best-h)) 1000000.0) 2 4)
                 " m2  (input: " (rtos area 2 4)
                 " / diff: "     (rtos (/ best-err 1000000.0) 2 4) " m2)"))

  (princ)
)

(defun c:SSS () (c:AREARECT))

(princ "\n[AREARECT loaded] Shortcut: SSS")
(princ)
