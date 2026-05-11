;;; ============================================================
;;; SmartLaserPrep_DraftSight.lsp
;;; Purpose : Clean a drawing down to a flat 2D cut file
;;;           suitable for laser cutting export.
;;; Platform : DraftSight 2019+ (LISP engine)
;;; Safe     : Yes - re-runnable, error-trapped, undo-friendly
;;;
;;; Changelog:
;;;   v1.4 - Removed all OSMODE/OSNAPCOORD save-set-restore.
;;;          DraftSight stores snap checkbox state in its User
;;;          Preferences profile, not purely in the OSMODE bitmask.
;;;          getvar/setvar round-trips only restore a partial value,
;;;          which was unchecking End/Midpoint/Quadrant/Intersection/
;;;          Perpendicular/Tangent after every run. The script never
;;;          needs OSMODE=0 because it has no interactive coord input.
;;; ============================================================

(defun c:SLX (/ *error*
                            oldCmdEcho oldPickAdd
                            junkEntities junkEntities2 junkEntities3
                            blocks remaining passCount
                            flattenSS flatCount idx
                            ent entData pt newPt gcode
                            partEntities allGeometry)

  ;; ----------------------------------------------------------
  ;; SAVE SYSTEM STATE - MUST BE FIRST, before *error* is defined.
  ;;
  ;; OSMODE AND OSNAPCOORD ARE INTENTIONALLY NOT SAVED OR TOUCHED.
  ;;
  ;; DraftSight stores per-snap checkbox state in its User
  ;; Preferences profile, not purely in the OSMODE bitmask.
  ;; getvar "OSMODE" returns only a partial/rounded representation
  ;; of that state. Writing it back via setvar overwrites the full
  ;; profile with the partial value, which is what was unchecking
  ;; End, Midpoint, Quadrant, Intersection, Perpendicular, Tangent
  ;; after every script run. The script uses no interactive
  ;; coordinate input during its command sequences, so snap
  ;; interference cannot occur and OSMODE does not need to be 0.
  ;; ----------------------------------------------------------
  (setq oldCmdEcho (getvar "CMDECHO")
        oldPickAdd (getvar "PICKADD"))

  (if (not oldCmdEcho) (setq oldCmdEcho 1))
  (if (not oldPickAdd) (setq oldPickAdd 1))

  ;; ----------------------------------------------------------
  ;; LOCAL ERROR HANDLER
  ;; ----------------------------------------------------------
  (defun *error* (msg)
    (setq junkEntities  nil
          junkEntities2 nil
          junkEntities3 nil
          blocks        nil
          flattenSS     nil
          partEntities  nil
          allGeometry   nil)
    (setvar "CMDECHO" oldCmdEcho)
    (setvar "PICKADD" oldPickAdd)
    ;; OSMODE is deliberately NOT restored here - we never changed it
    (if (and msg
             (not (member msg '("Function cancelled"
                                "quit / exit abort"
                                "console break"
                                ""))))
      (princ (strcat "\n[SmartLaserPrep ERROR]: " msg))
    )
    (princ "\n[SmartLaserPrep]: Aborted - system variables restored.")
    (princ)
  )

  ;; ----------------------------------------------------------
  ;; APPLY WORKING STATE
  ;; ----------------------------------------------------------
  (setvar "CMDECHO" 0)
  (setvar "PICKADD" 1)
  ;; OSMODE is deliberately NOT set to 0 here

  (command) ; Flush any active command

  (princ "\n")
  (princ "\n============================================================")
  (princ "\n  SmartLaserPrep - Laser Cut File Prep  [DraftSight]")
  (princ "\n============================================================")


  ;; ----------------------------------------------------------
  ;; STEP 1: DELETE ANNOTATION JUNK
  ;;
  ;; Split into separate ssget calls because DraftSight silently
  ;; returns nil for the entire filter if any single type string
  ;; is unrecognised in the current build.
  ;;
  ;; Each selection set is explicitly released (set to nil) after
  ;; use. This is the fix for cumulative session slowdown:
  ;; DraftSight holds ssget allocations in memory until either
  ;; the session ends or they are explicitly released. Running
  ;; the script multiple times without releasing creates an
  ;; ever-growing pool of live selection set objects.
  ;; ----------------------------------------------------------
  (princ "\n[1/5] Removing annotation entities...")

  ;; Call A: core annotation types (always present in DraftSight)
  (setq junkEntities (ssget "X" '((0 . "DIMENSION,TEXT,MTEXT"))))
  (if junkEntities
    (command "_ERASE" junkEntities "")
  )
  (setq junkEntities nil)  ; explicit release

  ;; Call B: hatches and leaders
  (setq junkEntities2 (ssget "X" '((0 . "HATCH,LEADER"))))
  (if junkEntities2
    (command "_ERASE" junkEntities2 "")
  )
  (setq junkEntities2 nil)  ; explicit release

  ;; Call C: OLE objects, embedded images, viewports.
  ;; OLE2FRAME = embedded logos/images from SolidWorks title blocks.
  ;; VIEWPORT  = paper space viewports that survive other filters.
  ;; These are invisible to the geometry erase in Step 4.
  (setq junkEntities3
    (ssget "X" '((0 . "OLE2FRAME,VIEWPORT,OLEFRAME,IMAGE,WIPEOUT"))))
  (if junkEntities3
    (progn
      (princ (strcat "\n      Removing "
                     (itoa (sslength junkEntities3))
                     " embedded object(s) (OLE/image/viewport)..."))
      (command "_ERASE" junkEntities3 "")
    )
  )
  (setq junkEntities3 nil)  ; explicit release

  (princ " Done.")


  ;; ----------------------------------------------------------
  ;; STEP 2: EXPLODE BLOCKS (up to 4 passes)
  ;; After the loop, any INSERT that still could not be exploded
  ;; (non-uniform scale, locked layer) is force-erased.
  ;; The selection set is released before each re-query.
  ;; ----------------------------------------------------------
  (princ "\n[2/5] Exploding blocks...")

  (setq remaining 0
        passCount 0
        blocks    (ssget "X" '((0 . "INSERT"))))

  (if (not blocks)
    (princ " No blocks found - skipping.")
    (progn
      (while (and blocks (< passCount 4))
        (setq passCount (1+ passCount))
        (princ (strcat "\n      Pass " (itoa passCount) "..."))
        (command "_EXPLODE" blocks "")
        (setq blocks nil)       ; release before re-querying
        (setq blocks (ssget "X" '((0 . "INSERT"))))
      )
      (if blocks
        (progn
          (setq remaining (sslength blocks))
          (princ (strcat "\n      " (itoa remaining)
                         " block(s) could not be exploded - force-erasing..."))
          (command "_ERASE" blocks "")
          (princ " Done.")
        )
        (princ "\n      All blocks exploded successfully.")
      )
      (setq blocks nil)  ; final release
    )
  )


  ;; ----------------------------------------------------------
  ;; STEP 3: FLATTEN Z COORDINATES TO ZERO
  ;;
  ;; flattenSS is the largest allocation in the script (all
  ;; entities). It is released immediately after the loop.
  ;; entData is also explicitly cleared each iteration to avoid
  ;; accumulating large list references on the LISP stack.
  ;; ----------------------------------------------------------
  (princ "\n[3/5] Flattening Z coordinates to 0...")

  (setq flattenSS (ssget "X"))

  (if (not flattenSS)
    (princ " Drawing is empty - skipping.")
    (progn
      (setq flatCount 0
            idx       0)
      (while (< idx (sslength flattenSS))
        (setq ent     (ssname flattenSS idx)
              entData (entget ent))

        (if entData
          (progn
            ;; Group 38 - elevation
            (if (assoc 38 entData)
              (setq entData (subst (cons 38 0.0)
                                   (assoc 38 entData)
                                   entData))
            )
            ;; Group 210 - extrusion vector
            (if (assoc 210 entData)
              (setq entData (subst (cons 210 '(0.0 0.0 1.0))
                                   (assoc 210 entData)
                                   entData))
            )
            ;; Groups 10-16 - coordinate points (Z component only)
            (foreach gcode '(10 11 12 13 14 15 16)
              (if (assoc gcode entData)
                (progn
                  (setq pt    (cdr (assoc gcode entData))
                        newPt (list (car pt) (cadr pt) 0.0))
                  (setq entData (subst (cons gcode newPt)
                                       (assoc gcode entData)
                                       entData))
                )
              )
            )
            (entmod entData)
            (setq flatCount (1+ flatCount))
          )
        )
        (setq entData nil    ; release per-iteration to avoid stack buildup
              idx     (1+ idx))
      )
      (setq flattenSS nil)  ; release largest selection set
      (princ (strcat " Flattened " (itoa flatCount) " entity/entities."))
    )
  )


  ;; ----------------------------------------------------------
  ;; STEP 4: USER SELECTS GEOMETRY TO KEEP
  ;; ----------------------------------------------------------
  (princ "\n")
  (princ "\n------------------------------------------------------------")
  (princ "\n[4/5] ISOLATION STEP - Manual selection required")
  (princ "\n------------------------------------------------------------")
  (princ "\n  Select ONLY the geometry of the final flat part to KEEP.")
  (princ "\n  Everything else will be erased.")
  (princ "\n  Press ENTER with no selection to SKIP this step safely.")
  (princ "\n------------------------------------------------------------")

  (setq partEntities (ssget))

  (if (not partEntities)
    (princ "\n      No selection made - isolation step skipped.")
    (progn
      (setq allGeometry
        (ssget "X" '((0 . "LINE,ARC,CIRCLE,LWPOLYLINE,POLYLINE,ELLIPSE,SPLINE,XLINE,RAY"))))

      (if (not allGeometry)
        (princ "\n      No geometry found to erase - skipping.")
        (progn
          (command "_ERASE" allGeometry "R" partEntities "")
          (princ "\n      Isolation complete.")
        )
      )
      (setq allGeometry  nil)  ; explicit release
      (setq partEntities nil)  ; explicit release
    )
  )


  ;; ----------------------------------------------------------
  ;; STEP 5: FINAL CLEANUP
  ;; ----------------------------------------------------------
  (princ "\n[5/5] Purging and zooming...")

  (foreach purgeType '("_Blocks"
                        "_LAyers"
                        "_LTypes"
                        "_DimStyles"
                        "_TStyles")
    (command "_PURGE" purgeType "*" "_No")
  )

  (command "_ZOOM" "_Extents")

  ;; ----------------------------------------------------------
  ;; RESTORE SYSTEM STATE
  ;; Only CMDECHO and PICKADD are restored - these are the only
  ;; sysvars the script changed. OSMODE is never touched.
  ;; ----------------------------------------------------------
  (setvar "CMDECHO" oldCmdEcho)
  (setvar "PICKADD" oldPickAdd)

  (princ "\n============================================================")
  (princ "\n  SmartLaserPrep complete.")
  (princ "\n  Your drawing is ready for DXF/laser cut export.")
  (princ "\n============================================================\n")
  (princ)
)
;;; End of SmartLaserPrep_DraftSight.lsp  v1.4
