;;; ============================================================================
;;; 03_B3_ElevFill_Painter.lsp - Algorithm 2: Painter's-Order Stacked Silhouettes
;;; Suite  : Auto2DProjector Modular Drafting Software
;;; Role   : Level 3B - Back-to-Front Unclipped Full Solid Silhouettes
;;; Requires: 03_B1_ElevFill_Core.lsp
;;; ============================================================================

(vl-load-com)

;; ALGORITHM 2: PAINTER (Painter's-Order Back-to-Front Full Silhouettes)
;; Keeps every visible 3D solid's complete unclipped 2D silhouette AcDbRegion + SOLID hatch,
;; ordered strictly back-to-front along camera depth +W so front solids paint cleanly over
;; back solids inside the A2D-ELEVATION block (zero ACIS boolean subtraction overhead).
;; Returns list of (list regObj colorSpec) ordered back-to-front (car=backmost, last=frontmost).
(defun elev:algo-painter (doc mspace solidRecs cutRegionsOrNil /
                          validRecs sorted outPairs rec curReg)
  (setq validRecs (vl-remove-if-not
                    (function (lambda (r) (util:live-vla-p (cdr (assoc 'region r)))))
                    solidRecs)
        sorted    (elev:sort-recs validRecs 'elev:rec-in-front-p)
        outPairs  nil)

  ;; sorted is front-to-back; consing onto outPairs yields strict back-to-front order!
  (foreach rec sorted
    (setq curReg (cdr (assoc 'region rec)))
    (if (> (elev:region-area curReg) 1e-4)
      (setq outPairs (cons (list curReg (cdr (assoc 'color rec))) outPairs))
      (util:safe-delete curReg)
    )
  )

  outPairs
)

(princ)
