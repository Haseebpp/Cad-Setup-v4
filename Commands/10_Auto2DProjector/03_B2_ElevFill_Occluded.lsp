;;; ============================================================================
;;; 03_B2_ElevFill_Occluded.lsp - Algorithm 1: True 2D ACIS Occlusion (Default)
;;; Suite  : Auto2DProjector Modular Drafting Software
;;; Role   : Level 3B - Non-Overlapping Front-to-Back 2D Region Subtraction
;;; Requires: 03_B1_ElevFill_Core.lsp
;;; ============================================================================

(vl-load-com)

;; ALGORITHM 1: OCCLUDED (True 2D ACIS Occlusion — Default)
;; 1. Sorts all projected solid silhouette AcDbRegions front-to-back along +W.
;; 2. Seeds occluders with any Section cut-face regions (strictly in front of background).
;; 3. For each solid front-to-back:
;;    - O(1) instant full-containment cull if any solid-rectangle front occluder encloses it.
;;    - Exact ACIS vla-Boolean acSubtraction against every bbox-overlapping front occluder.
;;    - Survives only if visible area > 1e-4 (zero stacked/overlapping hatches!).
;; Returns list of (list regObj colorSpec) ordered back-to-front for clean block packaging.
(defun elev:algo-occluded (doc mspace solidRecs cutRegionsOrNil /
                           validRecs sorted occluders cutR cBB cFull
                           rec curReg curBB curFull alive
                           occ occReg occBB occFull occCopy newBB outPairs)
  (setq validRecs (vl-remove-if-not
                    (function (lambda (r) (util:live-vla-p (cdr (assoc 'region r)))))
                    solidRecs)
        sorted    (elev:sort-recs validRecs 'elev:rec-in-front-p)
        occluders nil
        outPairs  nil)

  ;; Seed occluders with section cut-face regions (sit on cut plane in front of all bgSolids)
  (foreach cutR cutRegionsOrNil
    (if (and (util:live-vla-p cutR) (setq cBB (elev:get-bbox-2d cutR)))
      (progn
        (setq cFull (elev:region-full-rect-p cutR cBB))
        (setq occluders (cons (list cutR cBB cFull) occluders))
      )
    )
  )

  ;; Front-to-back exact occlusion subtraction with O(1) bbox & full-rect fast-path culling
  (foreach rec sorted
    (setq curReg  (cdr (assoc 'region rec))
          curBB   (elev:get-bbox-2d curReg)
          curFull (cdr (assoc 'is-full-rect rec))
          alive   (and (util:live-vla-p curReg) curBB (> (elev:region-area curReg) 1e-4)))

    (if alive
      (foreach occ occluders
        (if alive
          (progn
            (setq occReg  (nth 0 occ)
                  occBB   (nth 1 occ)
                  occFull (nth 2 occ))
            (if (elev:bbox2d-overlap-p curBB occBB 1e-2)
              (cond
                ;; O(1) fast cull: solid unholed rectangular occluder fully encloses curBB!
                ((and occFull (elev:bbox2d-contains-p occBB curBB 1e-2))
                  (elev:diag-inc 'culled-fast 1)
                  (setq alive nil)
                )
                ;; Exact ACIS boolean subtraction against overlapping front occluder
                (T
                  (setq occCopy (vl-catch-all-apply 'vla-Copy (list occReg)))
                  (if (util:live-vla-p occCopy)
                    (progn
                      (elev:region-bool curReg acSubtraction occCopy)
                      (setq newBB (elev:get-bbox-2d curReg))
                      (if (and newBB (> (elev:region-area curReg) 1e-4))
                        (setq curBB newBB curFull nil)
                        (progn
                          (elev:diag-inc 'culled-bool 1)
                          (setq alive nil)
                        )
                      )
                    )
                    (elev:diag-err "OCC-COPY" occCopy)
                  )
                )
              )
            )
          )
        )
      )
    )

    (if alive
      (progn
        (setq curFull   (if curFull curFull (elev:region-full-rect-p curReg curBB))
              occluders (cons (list curReg curBB curFull) occluders)
              outPairs  (cons (list curReg (cdr (assoc 'color rec))) outPairs))
      )
      (util:safe-delete curReg)
    )
  )

  ;; outPairs was consed front-to-back, so car = backmost, last = frontmost
  outPairs
)

(princ)
