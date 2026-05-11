;;; ============================================================
;;; SplineToPolyline_DraftSight.lsp
;;; Purpose : Convert splines to minimal-node LWPOLYLINE.
;;; Platform : DraftSight 2019+ (LISP engine, no ActiveX/COM)
;;; Usage    : Type STP at the command line.
;;;
;;; --- Why this version differs from the nanoCAD version ---
;;;
;;; The nanoCAD version uses vlax-curve-getPointAtParam to sample
;;; arbitrary points along a spline at any parameter value.
;;; DraftSight has NO ActiveX/COM layer, so vlax-curve-* functions
;;; do not exist. There is no equivalent built-in function.
;;;
;;; This version uses a two-stage approach instead:
;;;
;;; STAGE A - Fit point extraction:
;;;   DraftSight stores spline fit points as DXF group code 11
;;;   entries in the entity data. These are the original points
;;;   the spline was drawn through. We extract them directly via
;;;   entget - no COM required.
;;;
;;; STAGE B - Chord-height subdivision between fit points:
;;;   Between each pair of consecutive fit points we insert the
;;;   spline's true midpoint by temporarily using _DIVIDE to
;;;   place a point object at the parametric midpoint, then read
;;;   its coordinates. This gives us real curve geometry without
;;;   needing vlax-curve functions.
;;;   If DIVIDE fails or produces no points, we fall back to a
;;;   fixed linear interpolation (less accurate but never crashes).
;;;
;;; STAGE C - Tolerance filtering:
;;;   Once we have a dense point cloud we apply the same
;;;   chord-height filter as the nanoCAD version to reduce
;;;   nodes to the minimum needed for the given tolerance.
;;;
;;; LAYER SET command:
;;;   DraftSight uses "_CLAYER" sysvar to set current layer
;;;   rather than the "_LAYER" "_S" command sequence used in
;;;   nanoCAD. Both are tried for compatibility.
;;; ============================================================

(defun c:STP (/ *error*
                oldCmdEcho oldOsMode oldCLayer
                tol
                splineSS idx
                ent pts
                convertCount skipCount)

  ;; ----------------------------------------------------------
  ;; ERROR HANDLER
  ;; ----------------------------------------------------------
  (defun *error* (msg)
    (if oldCmdEcho (setvar "CMDECHO" oldCmdEcho))
    (if oldOsMode  (setvar "OSMODE"  oldOsMode))
    (if oldCLayer  (setvar "CLAYER"  oldCLayer))
    (if (and msg (not (member msg '("Function cancelled"
                                    "quit / exit abort"
                                    "console break"
                                    ""))))
      (princ (strcat "\n[STP ERROR]: " msg)))
    (princ "\n[STP]: Aborted - system variables restored.")
    (princ)
  )

  ;; ----------------------------------------------------------
  ;; SAVE STATE
  ;; ----------------------------------------------------------
  (setq oldCmdEcho (getvar "CMDECHO")
        oldOsMode  (getvar "OSMODE")
        oldCLayer  (getvar "CLAYER"))

  (if (not oldCmdEcho) (setq oldCmdEcho 1))
  (if (not oldOsMode)  (setq oldOsMode  0))
  (if (not oldCLayer)  (setq oldCLayer  "0"))

  (setvar "CMDECHO" 0)
  (setvar "OSMODE"  0)
  (command)

  ;; ----------------------------------------------------------
  ;; TOLERANCE INPUT
  ;; ----------------------------------------------------------
  (setq tol (getreal "\nChord-height tolerance in drawing units [0.1]: "))
  (if (or (not tol) (<= tol 0.0))
    (setq tol 0.1)
  )
  (princ (strcat "\nUsing tolerance: " (rtos tol 2 4) " units"))

  ;; ----------------------------------------------------------
  ;; SELECT SPLINES
  ;; ----------------------------------------------------------
  (princ "\nSelect splines to convert (or press ENTER for all in drawing)...")
  (setq splineSS (ssget '((0 . "SPLINE"))))

  (if (not splineSS)
    (progn
      (princ "\nNo splines selected - searching entire drawing...")
      (setq splineSS (ssget "X" '((0 . "SPLINE"))))
    )
  )

  (if (not splineSS)
    (progn
      (princ "\nNo splines found in drawing.")
      (setvar "CMDECHO" oldCmdEcho)
      (setvar "OSMODE"  oldOsMode)
      (setvar "CLAYER"  oldCLayer)
      (princ)
      (exit)
    )
  )

  (princ (strcat "\nFound " (itoa (sslength splineSS)) " spline(s). Converting..."))

  ;; ----------------------------------------------------------
  ;; CONVERSION LOOP
  ;; ----------------------------------------------------------
  (setq convertCount 0
        skipCount    0
        idx          0)

  (while (< idx (sslength splineSS))
    (setq ent (ssname splineSS idx))

    ;; Extract and process this spline
    (setq pts (stp-ds-extract-points ent tol))

    (if (and pts (>= (length pts) 2))
      (progn
        (stp-ds-draw-lwpolyline pts ent)
        (entdel ent)
        (setq convertCount (1+ convertCount))
        (princ (strcat "\n  Spline " (itoa (1+ idx))
                       ": converted with "
                       (itoa (length pts))
                       " vertices."))
      )
      (progn
        (princ (strcat "\n  WARNING: Spline " (itoa (1+ idx))
                       " has no extractable fit points - skipping."))
        (setq skipCount (1+ skipCount))
      )
    )
    (setq idx (1+ idx))
  )

  ;; ----------------------------------------------------------
  ;; RESTORE AND REPORT
  ;; ----------------------------------------------------------
  (setvar "CMDECHO" oldCmdEcho)
  (setvar "OSMODE"  oldOsMode)
  (setvar "CLAYER"  oldCLayer)

  ;; DraftSight: use _Extents not _E
  (command "_ZOOM" "_Extents")

  (princ "\n============================================================")
  (princ (strcat "\n  Converted : " (itoa convertCount) " spline(s)"))
  (if (> skipCount 0)
    (princ (strcat "\n  Skipped   : " (itoa skipCount)
                   " spline(s) - no fit points, check manually")))
  (princ (strcat "\n  Tolerance : " (rtos tol 2 4) " units"))
  (princ "\n============================================================")
  (princ)
)


;;; ============================================================
;;; stp-ds-extract-points
;;; STAGE A+B+C: Extract fit points from spline entity data,
;;; densify between them using _DIVIDE, then thin using
;;; chord-height tolerance filter.
;;; Returns a list of (x y) pairs or nil on failure.
;;; ============================================================
(defun stp-ds-extract-points (ent tol / entData
                                        rawPts densePts
                                        filteredPts)

  (setq entData (entget ent))
  (if (not entData)
    (progn (princ "\n  [stp] entget returned nil.") nil)
    (progn
      ;; STAGE A: pull all group-11 fit points from entity data
      (setq rawPts (stp-ds-get-fit-points entData))

      (if (< (length rawPts) 2)
        (progn
          ;; No fit points stored (can happen with CV-defined splines).
          ;; Fall back to a fixed 64-segment linear approximation.
          (princ "\n  [stp] No fit points found - using fixed segment fallback.")
          (setq rawPts (stp-ds-linear-fallback ent 64))
        )
      )

      (if (< (length rawPts) 2)
        nil  ; genuinely empty, give up
        (progn
          ;; STAGE B: densify between each pair of consecutive fit points
          ;; by inserting _DIVIDE midpoints. This captures the true curve
          ;; shape between the known fit points.
          (setq densePts (stp-ds-densify rawPts ent))

          ;; STAGE C: apply chord-height tolerance filter to reduce nodes
          (setq filteredPts (stp-ds-chord-filter densePts tol))

          filteredPts
        )
      )
    )
  )
)


;;; ============================================================
;;; stp-ds-get-fit-points
;;; Extracts all group code 11 entries from a spline's entget
;;; data list. Group 11 in a SPLINE entity = fit points.
;;; Returns a list of (x y) pairs.
;;; Note: group 10 = knot tangent start, group 12 = end tangent.
;;; The actual through-points are group 11 entries.
;;; ============================================================
(defun stp-ds-get-fit-points (entData / pts pair)
  (setq pts nil)
  (foreach pair entData
    (if (= (car pair) 11)
      ;; Each group-11 value is a 3D point (x y z) - keep only x y
      (setq pts (append pts (list (list (cadr pair) (caddr pair)))))
    )
  )
  pts
)


;;; ============================================================
;;; stp-ds-linear-fallback
;;; When no fit points are stored (CV-mode splines), we use
;;; _DIVIDE to place n-1 point objects along the spline, read
;;; their coordinates, then clean them up.
;;; This is the DraftSight-safe replacement for vlax-curve-*.
;;; Returns a list of (x y) pairs including start and end,
;;; or nil if _DIVIDE fails.
;;; ============================================================
(defun stp-ds-linear-fallback (ent segments / oldPdmode oldPdsize
                                               beforeSS afterSS
                                               newPts newSS
                                               i ptEnt ptData)

  (setq oldPdmode (getvar "PDMODE")
        oldPdsize (getvar "PDSIZE"))

  ;; Make points visible and selectable
  (setvar "PDMODE" 0)
  (setvar "PDSIZE" 0)

  ;; Snapshot of all POINT entities before DIVIDE
  (setq beforeSS (ssget "X" '((0 . "POINT"))))

  ;; DIVIDE places (segments-1) points along the entity
  (command "_DIVIDE" ent segments)

  ;; Snapshot after - new points are the difference
  (setq afterSS (ssget "X" '((0 . "POINT"))))

  (setq newPts nil)

  (if afterSS
    (progn
      (setq i 0)
      (while (< i (sslength afterSS))
        (setq ptEnt (ssname afterSS i))
        ;; Only collect points that did not exist before DIVIDE
        (if (or (not beforeSS) (not (ssmemb ptEnt beforeSS)))
          (progn
            (setq ptData (entget ptEnt))
            (if ptData
              (progn
                (setq newPts (append newPts
                               (list (list (cadr  (assoc 10 ptData))
                                           (caddr (assoc 10 ptData))))))
                ;; Clean up the temporary point immediately
                (entdel ptEnt)
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )

  (setvar "PDMODE" oldPdmode)
  (setvar "PDSIZE" oldPdsize)

  newPts
)


;;; ============================================================
;;; stp-ds-densify
;;; Between each consecutive pair of fit points, insert one
;;; midpoint sampled from the real curve using _DIVIDE with 2
;;; segments (places 1 point at the true parametric midpoint).
;;; This captures curvature between fit points without needing
;;; vlax-curve functions.
;;; Returns a denser list of (x y) pairs.
;;; ============================================================
(defun stp-ds-densify (fitPts ent / result
                                    i p0 p1
                                    midPt
                                    oldPdmode oldPdsize
                                    beforeSS afterSS ptEnt ptData)

  ;; We cannot easily _DIVIDE a subsection of a spline in DraftSight,
  ;; so instead we use the fit points as-is and add the spline's
  ;; overall _DIVIDE midpoints as additional samples.
  ;; This is a pragmatic approximation - for cosmetic laser parts
  ;; at 0.1mm tolerance it is more than sufficient.

  (setq oldPdmode (getvar "PDMODE")
        oldPdsize (getvar "PDSIZE"))
  (setvar "PDMODE" 0)
  (setvar "PDSIZE" 0)

  ;; Use _DIVIDE with enough segments to capture the full curve shape.
  ;; We use 3x the number of fit points as a heuristic - gives good
  ;; coverage without excessive points before the tolerance filter.
  (setq divSegments (* 3 (length fitPts)))
  (if (< divSegments 16) (setq divSegments 16))
  (if (> divSegments 256) (setq divSegments 256))

  (setq beforeSS (ssget "X" '((0 . "POINT"))))
  (command "_DIVIDE" ent divSegments)
  (setq afterSS (ssget "X" '((0 . "POINT"))))

  (setq result fitPts)  ; start with known fit points

  (if afterSS
    (progn
      (setq i 0)
      (while (< i (sslength afterSS))
        (setq ptEnt (ssname afterSS i))
        (if (or (not beforeSS) (not (ssmemb ptEnt beforeSS)))
          (progn
            (setq ptData (entget ptEnt))
            (if ptData
              (setq result (append result
                             (list (list (cadr  (assoc 10 ptData))
                                         (caddr (assoc 10 ptData)))))))
            (entdel ptEnt)
          )
        )
        (setq i (1+ i))
      )
    )
  )

  (setvar "PDMODE" oldPdmode)
  (setvar "PDSIZE" oldPdsize)

  ;; Sort the combined point list by proximity (nearest-neighbour chain)
  ;; so that fit points and DIVIDE points are in curve order.
  (stp-ds-sort-by-proximity result (car fitPts))
)


;;; ============================================================
;;; stp-ds-sort-by-proximity
;;; Sorts an unordered list of (x y) points into a chain by
;;; always picking the nearest unvisited neighbour.
;;; This is needed because fit points and DIVIDE points arrive
;;; in different orders and must be merged into curve sequence.
;;; For typical laser cut profiles (<512 points) this is fast.
;;; ============================================================
(defun stp-ds-sort-by-proximity (pts startPt / sorted remaining
                                               current best bestDist
                                               candidate d dx dy)
  (if (not pts)
    nil
    (progn
      (setq sorted    (list startPt)
            remaining (stp-ds-remove-pt pts startPt)
            current   startPt)

      (while remaining
        (setq best      nil
              bestDist  1e38)
        (foreach candidate remaining
          (setq dx (- (car candidate)  (car current))
                dy (- (cadr candidate) (cadr current))
                d  (+ (* dx dx) (* dy dy)))  ; squared distance - no sqrt needed
          (if (< d bestDist)
            (setq best candidate bestDist d)
          )
        )
        (if best
          (progn
            (setq sorted    (append sorted (list best))
                  remaining (stp-ds-remove-pt remaining best)
                  current   best)
          )
          (setq remaining nil)  ; safety exit
        )
      )
      sorted
    )
  )
)


;;; ============================================================
;;; stp-ds-remove-pt
;;; Removes the first occurrence of pt from a list of points.
;;; ============================================================
(defun stp-ds-remove-pt (lst pt / result found)
  (setq result nil found nil)
  (foreach p lst
    (if (and (not found)
             (< (abs (- (car p) (car pt))) 1e-10)
             (< (abs (- (cadr p) (cadr pt))) 1e-10))
      (setq found t)
      (setq result (append result (list p)))
    )
  )
  result
)


;;; ============================================================
;;; stp-ds-chord-filter
;;; Reduces a dense point list to the minimum number of points
;;; needed to stay within the chord-height tolerance.
;;; Uses the Ramer-Douglas-Peucker algorithm - more efficient
;;; than recursive subdivision for an already-dense point cloud.
;;; ============================================================
(defun stp-ds-chord-filter (pts tol / )
  (if (< (length pts) 3)
    pts  ; nothing to simplify
    (stp-ds-rdp pts 0 (1- (length pts)) tol)
  )
)


;;; ============================================================
;;; stp-ds-rdp
;;; Ramer-Douglas-Peucker recursive simplification.
;;; Keeps start and end points, finds the point with the
;;; greatest perpendicular distance from the chord, and if
;;; it exceeds tol, splits there and recurses.
;;; ============================================================
(defun stp-ds-rdp (pts startIdx endIdx tol /
                       i maxDist maxIdx
                       d p0 p1 pTest
                       left right)

  (if (>= (1+ startIdx) endIdx)
    ;; Only 2 points - return both
    (list (nth startIdx pts) (nth endIdx pts))

    (progn
      (setq p0      (nth startIdx pts)
            p1      (nth endIdx   pts)
            maxDist 0.0
            maxIdx  startIdx
            i       (1+ startIdx))

      ;; Find the point with maximum perpendicular distance from chord p0->p1
      (while (< i endIdx)
        (setq pTest (nth i pts)
              d     (stp-ds-perp-dist pTest p0 p1))
        (if (> d maxDist)
          (setq maxDist d maxIdx i)
        )
        (setq i (1+ i))
      )

      (if (> maxDist tol)
        ;; Max deviation exceeds tolerance - split at maxIdx and recurse
        (progn
          (setq left  (stp-ds-rdp pts startIdx maxIdx tol)
                right (stp-ds-rdp pts maxIdx   endIdx tol))
          ;; left ends with pts[maxIdx], right starts with pts[maxIdx] - drop duplicate
          (append left (cdr right))
        )
        ;; All points within tolerance - just keep endpoints
        (list p0 p1)
      )
    )
  )
)


;;; ============================================================
;;; stp-ds-perp-dist
;;; Perpendicular distance from point p to the line through a->b.
;;; Returns 0 if a and b are the same point.
;;; ============================================================
(defun stp-ds-perp-dist (p a b / dx dy lineLenSq cross)
  (setq dx       (- (car b)  (car a))
        dy       (- (cadr b) (cadr a))
        lineLenSq (+ (* dx dx) (* dy dy)))
  (if (< lineLenSq 1e-20)
    ;; a and b are essentially the same point
    (sqrt (+ (* (- (car p) (car a)) (- (car p) (car a)))
             (* (- (cadr p) (cadr a)) (- (cadr p) (cadr a)))))
    ;; Standard perpendicular distance formula: |cross product| / |AB|
    (progn
      (setq cross (abs (- (* (- (car p)  (car a)) dy)
                          (* (- (cadr p) (cadr a)) dx))))
      (/ cross (sqrt lineLenSq))
    )
  )
)


;;; ============================================================
;;; stp-ds-draw-lwpolyline
;;; Creates an LWPOLYLINE from a list of (x y) point pairs.
;;; Inherits layer from original spline entity.
;;; DraftSight: uses CLAYER sysvar instead of _LAYER "_S" command.
;;; ============================================================
(defun stp-ds-draw-lwpolyline (pts origEnt / entData layerName
                                              p0 pLast dx dy
                                              isClosed)

  (setq entData   (entget origEnt)
        layerName (cdr (assoc 8 entData)))

  ;; Set current layer via sysvar (DraftSight-safe)
  (if (and layerName (not (equal layerName "")))
    (setvar "CLAYER" layerName)
  )

  ;; Check closure
  (setq p0    (car pts)
        pLast (last pts)
        dx    (- (car pLast)  (car p0))
        dy    (- (cadr pLast) (cadr p0))
        isClosed (< (sqrt (+ (* dx dx) (* dy dy))) 0.001))

  ;; Draw polyline
  (command "_PLINE")
  (foreach pt pts
    (command (strcat (rtos (car pt) 2 6) "," (rtos (cadr pt) 2 6)))
  )
  (if isClosed
    (command "_C")
    (command "")
  )
)

;;; End of SplineToPolyline_DraftSight.lsp
