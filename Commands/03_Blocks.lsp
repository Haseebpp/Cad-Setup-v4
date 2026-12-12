;;; ==========================================================================
;;; 03_Blocks.lsp - Unified Block-In-Place Engine, Transforms & Editor Tools
;;; Layer: Commands (Priority 03)
;;; Author   : Haseeb
;;; ==========================================================================

(vl-load-com)

;;; --------------------------------------------------------------------------
;;; 1. CORE BLOCK-IN-PLACE ENGINE (BIP, DB, GB, DSL)
;;; --------------------------------------------------------------------------

;; CadSetup:PadHandle - Upper-cases and left-pads a hex handle to 16 chars for comparison
(defun CadSetup:PadHandle (h)
  (setq h (strcase h))
  (while (< (strlen h) 16) (setq h (strcat "0" h)))
  h
)

;; CadSetup:HandleGreaterP - T if hex handle h1 was created after hex handle h2
(defun CadSetup:HandleGreaterP (h1 h2)
  (> (CadSetup:PadHandle h1) (CadSetup:PadHandle h2))
)

;; CadSetup:SelectUnlocked - Uses PickFirst selection or prompts, rejecting locked layers
(defun CadSetup:SelectUnlocked (promptMsg)
  (if (not (cadr (ssgetfirst)))
    (princ promptMsg)
  )
  (ssget ":L")
)

;; CadSetup:BlockInPlace - Unified core block creation via CUTBASE + PASTEBLOCK.
;; Wraps cut/paste in an atomic Undo transaction, keeps OSnaps disabled during paste,
;; retains selection on the newly created block reference, and returns its ename (or nil).
(defun CadSetup:BlockInPlace (ss basePt / oldCmd oldOsm lastBefore lastHandle newEnt newEd)
  (if (and ss (= (type ss) 'PICKSET) (> (sslength ss) 0) basePt)
    (progn
      (setq oldCmd     (getvar 'cmdecho)
            oldOsm     (getvar 'osmode)
            lastBefore (entlast)
            lastHandle (if lastBefore (cdr (assoc 5 (entget lastBefore))) nil))
      (setvar 'cmdecho 0)

      (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (setvar 'osmode 0) ; Prevent PASTEBLOCK from snapping to nearby geometry
      (command "_.CUTBASE" basePt ss ""
               "_.PASTEBLOCK" basePt)
      (setvar 'osmode oldOsm)
      (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))

      (setvar 'cmdecho oldCmd)
      (setq newEnt (entlast)
            newEd  (if newEnt (entget newEnt) nil))
      (if (and newEnt
               newEd
               (not (eq newEnt lastBefore))
               (= (cdr (assoc 0 newEd)) "INSERT")
               (or (null lastHandle)
                   (CadSetup:HandleGreaterP (cdr (assoc 5 newEd)) lastHandle)))
        (progn
          (sssetfirst nil (ssadd newEnt (ssadd)))
          newEnt
        )
        nil
      )
    )
    nil
  )
)

;; BIP : Block In-Place - Creates block in-place via CUTBASE / PASTEBLOCK with
;; selectable bounding-box corner/center or custom base point (Default = BottomLeft).
(defun c:BIP ( / *error* ss bbox minX minY maxX maxY kw basePt oldCmd oldOsm newEnt )
  (defun *error* (msg)
    (if oldOsm (setvar 'osmode oldOsm))
    (if oldCmd (setvar 'cmdecho oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[BIP] Error: " msg))
    )
    (princ)
  )

  (setq oldCmd (getvar 'cmdecho)
        oldOsm (getvar 'osmode))
  (setvar 'cmdecho 0)

  (if (setq ss (CadSetup:SelectUnlocked "\nSelect objects to convert to block in-place [BIP]: "))
    (progn
      (setq bbox (CadSetup:GetBoundingBoxUcs ss))
      (if bbox
        (progn
          (setq minX (car (car bbox))
                minY (cadr (car bbox))
                maxX (car (cadr bbox))
                maxY (cadr (cadr bbox)))

          (initget "BottomLeft BottomRight TopLeft TopRight Center Custom")
          (setq kw (getkword "\nSpecify base point [BottomLeft/BottomRight/TopLeft/TopRight/Center/Custom] <BottomLeft>: "))
          (if (not kw) (setq kw "BottomLeft"))

          (setq basePt
            (cond
              ((= kw "BottomLeft")  (list minX minY 0.0))
              ((= kw "BottomRight") (list maxX minY 0.0))
              ((= kw "TopRight")    (list maxX maxY 0.0))
              ((= kw "TopLeft")     (list minX maxY 0.0))
              ((= kw "Center")      (list (/ (+ minX maxX) 2.0) (/ (+ minY maxY) 2.0) 0.0))
              ((= kw "Custom")      (getpoint "\nPick custom base point: "))
            )
          )
        )
        (setq basePt (getpoint "\n[BIP] Could not compute bounding box. Pick custom base point: "))
      )

      (if basePt
        (if (setq newEnt (CadSetup:BlockInPlace ss basePt))
          (princ (strcat "\n[BIP] Block \"" (cdr (assoc 2 (entget newEnt))) "\" created in-place."))
          (princ "\n[BIP] Error: Failed to create block in-place.")
        )
        (princ "\n[BIP] Command cancelled: No base point specified.")
      )
    )
    (princ "\n[BIP] No valid objects selected.")
  )

  (setvar 'osmode oldOsm)
  (setvar 'cmdecho oldCmd)
  (princ)
)

;; DB : Zero-prompt Block In-Place at Bottom-Left (Current UCS)
(defun c:DB ( / *error* ss bbox basePt oldCmd oldOsm newEnt )
  (defun *error* (msg)
    (if oldOsm (setvar 'osmode oldOsm))
    (if oldCmd (setvar 'cmdecho oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[DB] Error: " msg))
    )
    (princ)
  )

  (setq oldCmd (getvar 'cmdecho)
        oldOsm (getvar 'osmode))
  (setvar 'cmdecho 0)

  (if (setq ss (CadSetup:SelectUnlocked "\nSelect objects to convert into Block at Bottom-Left [DB]: "))
    (progn
      (setq bbox   (CadSetup:GetBoundingBoxUcs ss)
            basePt (if bbox
                     (list (car (car bbox)) (cadr (car bbox)) 0.0)
                     (getvar 'insbase)))
      (if (setq newEnt (CadSetup:BlockInPlace ss basePt))
        (princ (strcat "\n[DB] Block \"" (cdr (assoc 2 (entget newEnt))) "\" created at Bottom-Left."))
        (princ "\n[DB] Error: Failed to create block in-place.")
      )
    )
    (princ "\n[DB] No valid objects selected.")
  )

  (setvar 'osmode oldOsm)
  (setvar 'cmdecho oldCmd)
  (princ)
)

;; GB : Zero-prompt Block In-Place anchored at World Origin (0,0,0)
(defun c:GB ( / *error* ss basePt oldCmd oldOsm newEnt )
  (defun *error* (msg)
    (if oldOsm (setvar 'osmode oldOsm))
    (if oldCmd (setvar 'cmdecho oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[GB] Error: " msg))
    )
    (princ)
  )

  (setq oldCmd (getvar 'cmdecho)
        oldOsm (getvar 'osmode))
  (setvar 'cmdecho 0)

  (if (setq ss (CadSetup:SelectUnlocked "\nSelect objects to convert into Block at World Origin [GB]: "))
    (progn
      (setq basePt (trans '(0.0 0.0 0.0) 0 1))
      (if (setq newEnt (CadSetup:BlockInPlace ss basePt))
        (princ (strcat "\n[GB] Block \"" (cdr (assoc 2 (entget newEnt))) "\" created at World Origin (0,0,0)."))
        (princ "\n[GB] Error: Failed to create block in-place.")
      )
    )
    (princ "\n[GB] No valid objects selected.")
  )

  (setvar 'osmode oldOsm)
  (setvar 'cmdecho oldCmd)
  (princ)
)

;; --------------------------------------------------------------------------
;; DSL Helpers : Midpoint (EQ/EQ) Detection & Distance Multiplier Assignment
;; --------------------------------------------------------------------------

;; CadSetup:DSL:GetEntBBox - Safe ActiveX bounding box ((minX minY minZ) (maxX maxY maxZ))
(defun CadSetup:DSL:GetEntBBox (ename / obj res pMin pMax)
  (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ename)))
  (if (and obj (not (vl-catch-all-error-p obj)))
    (progn
      (setq res (vl-catch-all-apply 'vla-getboundingbox (list obj 'pMin 'pMax)))
      (if (and (not (vl-catch-all-error-p res)) pMin pMax)
        (list (vlax-safearray->list pMin) (vlax-safearray->list pMax))
        nil
      )
    )
    nil
  )
)

;; CadSetup:DSL:HasMidVertex - T if ename has a vertex/endpoint within midTol of midVal on axis (0=X, 1=Y)
(defun CadSetup:DSL:HasMidVertex (ename axis midVal midTol / ed etype found pair vEnt vEd sp ep)
  (setq ed    (entget ename)
        etype (if ed (cdr (assoc 0 ed)) "")
        found nil)
  (cond
    ((= etype "LINE")
     (if (or (<= (abs (- (nth axis (cdr (assoc 10 ed))) midVal)) midTol)
             (<= (abs (- (nth axis (cdr (assoc 11 ed))) midVal)) midTol))
       (setq found T)
     )
    )
    ((= etype "LWPOLYLINE")
     (foreach pair ed
       (if (and (not found) (= (car pair) 10))
         (if (<= (abs (- (nth axis (cdr pair)) midVal)) midTol)
           (setq found T)
         )
       )
     )
    )
    ((= etype "POLYLINE")
     (setq vEnt (entnext ename))
     (while (and vEnt (not found) (/= (cdr (assoc 0 (setq vEd (entget vEnt)))) "SEQEND"))
       (if (and (= (cdr (assoc 0 vEd)) "VERTEX")
                (assoc 10 vEd)
                (<= (abs (- (nth axis (cdr (assoc 10 vEd))) midVal)) midTol))
         (setq found T)
       )
       (setq vEnt (entnext vEnt))
     )
    )
    ((= etype "ARC")
     (setq sp (vl-catch-all-apply 'vlax-curve-getStartPoint (list ename))
           ep (vl-catch-all-apply 'vlax-curve-getEndPoint (list ename)))
     (if (or (and sp (not (vl-catch-all-error-p sp)) (<= (abs (- (nth axis sp) midVal)) midTol))
             (and ep (not (vl-catch-all-error-p ep)) (<= (abs (- (nth axis ep) midVal)) midTol)))
       (setq found T)
     )
    )
    ((= etype "SPLINE")
     (foreach pair ed
       (if (and (not found) (member (car pair) '(10 11)))
         (if (<= (abs (- (nth axis (cdr pair)) midVal)) midTol)
           (setq found T)
         )
       )
     )
    )
    ((= etype "MLINE")
     (foreach pair ed
       (if (and (not found) (= (car pair) 11))
         (if (<= (abs (- (nth axis (cdr pair)) midVal)) midTol)
           (setq found T)
         )
       )
     )
    )
    ((member etype '("SOLID" "3DFACE" "TRACE"))
     (foreach code '(10 11 12 13)
       (if (and (not found) (assoc code ed))
         (if (<= (abs (- (nth axis (cdr (assoc code ed))) midVal)) midTol)
           (setq found T)
         )
       )
     )
    )
    ((= etype "DIMENSION")
     (foreach code '(10 13 14)
       (if (and (not found) (assoc code ed))
         (if (<= (abs (- (nth axis (cdr (assoc code ed))) midVal)) midTol)
           (setq found T)
         )
       )
     )
    )
  )
  found
)

;; CadSetup:DSL:SetActionMultiplier - Sets Distance Multiplier (e.g. 0.5) on a Dynamic Block action
(defun CadSetup:DSL:SetActionMultiplier (actEnt mult / ed)
  (if (and actEnt (entget actEnt))
    (progn
      ;; Primary: AutoCAD property system (2012+)
      (vl-catch-all-apply 'setpropertyvalue (list actEnt "DistanceMultiplier" mult))
      ;; Fallback: DXF group code 141 (Distance Multiplier on Move/Stretch actions)
      (setq ed (entget actEnt))
      (if (and ed (assoc 141 ed) (> (abs (- (cdr (assoc 141 ed)) mult)) 1e-6))
        (entmod (subst (cons 141 mult) (assoc 141 ed) ed))
      )
    )
  )
)

;; CadSetup:DSL:ClassifyAxis - Splits block geometry on one axis (0=X, 1=Y) into:
;;   (list ssRigid ssMidVert ssOuter)
;;   - ssRigid   : Compact entities centered at totalSpan/2 -> 0.5x Move (excluded from 1.0x Stretch)
;;   - ssMidVert : Spanning entities with vertices at totalSpan/2 -> 0.5x Stretch
;;   - ssOuter   : All non-rigid entities -> eligible for 1.0x outer Stretch
(defun CadSetup:DSL:ClassifyAxis (ssGeom axis totalSpan midTol
                                  / midVal ssRigid ssMidVert ssOuter i e ebbox eMin eMax eCenter eSpan)
  (setq midVal    (/ totalSpan 2.0)
        ssRigid   (ssadd)
        ssMidVert (ssadd)
        ssOuter   (ssadd)
        i         0)
  (if ssGeom
    (while (< i (sslength ssGeom))
      (setq e     (ssname ssGeom i)
            ebbox (CadSetup:DSL:GetEntBBox e))
      (if ebbox
        (progn
          (setq eMin    (nth axis (car ebbox))
                eMax    (nth axis (cadr ebbox))
                eCenter (/ (+ eMin eMax) 2.0)
                eSpan   (- eMax eMin))
          ;; Centered rigid interior feature: centered within midTol, fits inside middle half (< 50% span),
          ;; and does not touch outer edges (protects outer/inset frames from being moved rigidly)
          (if (and (<= (abs (- eCenter midVal)) midTol)
                   (< eSpan (* 0.5 totalSpan))
                   (> eMin midTol)
                   (< eMax (- totalSpan midTol)))
            (ssadd e ssRigid)
            (progn
              (ssadd e ssOuter)
              (if (CadSetup:DSL:HasMidVertex e axis midVal midTol)
                (ssadd e ssMidVert)
              )
            )
          )
        )
        (ssadd e ssOuter)
      )
      (setq i (1+ i))
    )
  )
  (list ssRigid ssMidVert ssOuter)
)

;; DSL : Dynamic Stretch Linear - Creates base block via BlockInPlace (Bottom-Left)
;; and attaches Width & Height linear stretch (+ optional EQ/EQ midpoint centering
;; via 0.5x Distance Multiplier + optional Top-Right Rotation grip).
(defun c:DSL (/ *error* ss bbox minPt maxPt basePt w h tol dimOffset
                blkName oldCmd oldAtt oldOsm oldBlkLock oldCmdDia oldActionBar
                addEq eqChoice addRot rotChoice eqReport
                midTolX midTolY ssGeom clsX clsY
                ssRigidX ssMidVertX ssOuterX hasEqX
                ssRigidY ssMidVertY ssOuterY hasEqY
                ptCenter ptTopRight ptLabelRot ptActRot ptRotSel1 ptRotSel2 entBeforeRot pRot
                ptLabelX ptFrameX1 ptFrameX2 ptActX ptMidFrameX1 ptMidFrameX2 ptActMidMoveX ptActMidStretchX
                ptLabelY ptFrameY1 ptFrameY2 ptActY ptMidFrameY1 ptMidFrameY2 ptActMidMoveY ptActMidStretchY
                entBefore entActBefore pX pY newEnt)
  (defun *error* (msg)
    ;; If trapped inside Block Editor on failure, close and discard
    (if (and (getvar "BLOCKEDITOR") (= (getvar "BLOCKEDITOR") 1))
      (vl-catch-all-apply 'vl-cmdf (list "._BCLOSE" "_Discard"))
    )
    (if oldActionBar (setvar 'bactionbarmode oldActionBar))
    (if oldAtt (setvar 'attreq oldAtt))
    (if oldCmd (setvar 'cmdecho oldCmd))
    (if oldOsm (setvar 'osmode oldOsm))
    (if oldBlkLock (setvar 'blockeditlock oldBlkLock))
    (if oldCmdDia (setvar 'cmddia oldCmdDia))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[DSL] Error: " msg))
    )
    (princ)
  )

  (setq oldCmd       (getvar 'cmdecho)
        oldAtt       (getvar 'attreq)
        oldOsm       (getvar 'osmode)
        oldBlkLock   (getvar 'blockeditlock)
        oldCmdDia    (getvar 'cmddia)
        oldActionBar (if (getvar 'bactionbarmode) (getvar 'bactionbarmode) 0))

  (setvar 'cmdecho 0)
  (setvar 'attreq 0)

  (if (setq ss (CadSetup:SelectUnlocked "\nSelect objects to convert into Dynamic Stretch Block [DSL]: "))
    (progn
      (setq bbox (CadSetup:GetBoundingBoxUcs ss))
      (if (not bbox)
        (princ "\n[DSL] Error: Could not determine bounding box for selection.")
        (progn
          (setq minPt  (car bbox)
                maxPt  (cadr bbox)
                basePt (list (car minPt) (cadr minPt) 0.0)
                w      (- (car maxPt) (car minPt))
                h      (- (cadr maxPt) (cadr minPt)))

          (if (or (<= w 0.001) (<= h 0.001))
            (princ "\n[DSL] Error: Objects must have 2D extent (Width and Height > 0.001).")
            (progn
              ;; Optional EQ/EQ midpoint centering prompt (default Yes)
              (initget "Yes No")
              (setq eqChoice (getkword "\nKeep midpoints centered (EQ/EQ)? [Yes/No] <Yes>: "))
              (setq addEq (or (null eqChoice) (= (strcase eqChoice) "YES")))

              ;; Optional Top-Right Rotation grip prompt (default No to keep pure 2-axis stretch fast)
              (initget "Yes No")
              (setq rotChoice (getkword "\nInclude Top-Right Rotation grip? [Yes/No] <No>: "))
              (setq addRot (and rotChoice (= (strcase rotChoice) "YES")))

              (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))

              ;; Create base block in-place at Bottom-Left via unified CUTBASE/PASTEBLOCK engine
              (setq newEnt (CadSetup:BlockInPlace ss basePt))
              (if (not newEnt)
                (progn
                  (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
                  (princ "\n[DSL] Error: Failed to create base block in-place.")
                )
                (progn
                  (setq blkName (cdr (assoc 2 (entget newEnt))))

                  ;; Prepare dynamic block parameters & action geometry (inside Block Editor, basePt is at 0,0,0)
                  (setq tol       0.001
                        dimOffset (max 1.0 (* 0.08 (max w h)))
                        midTolX   (max 0.01 (* 0.01 w))
                        midTolY   (max 0.01 (* 0.01 h))
                        hasEqX    nil
                        hasEqY    nil)

                  (if addRot
                    (setq ptCenter   (list (/ w 2.0) (/ h 2.0) 0.0)
                          ptTopRight (list w h 0.0)
                          ptLabelRot (list (+ w dimOffset) (+ h dimOffset) 0.0)
                          ptActRot   (list (+ w (* 1.5 dimOffset)) (+ h (* 1.5 dimOffset)) 0.0)
                          ptRotSel1  (list (* -2.0 dimOffset) (* -2.0 dimOffset) 0.0)
                          ptRotSel2  (list (+ w (* 2.0 dimOffset)) (+ h (* 2.0 dimOffset)) 0.0))
                  )

                  ;; Horizontal (Width) Stretch & optional 0.5x EQ/EQ geometry along bottom edge
                  (setq ptLabelX         (list (/ w 2.0) (- 0.0 dimOffset) 0.0)
                        ptFrameX1        (list (- (/ w 2.0) tol) (- 0.0 tol) 0.0)
                        ptFrameX2        (list (+ w tol) (+ h tol) 0.0)
                        ptActX           (list (* 0.75 w) (* -1.5 dimOffset) 0.0)
                        ptMidFrameX1     (list (- (/ w 2.0) midTolX) (- 0.0 tol) 0.0)
                        ptMidFrameX2     (list (+ (/ w 2.0) midTolX) (+ h tol) 0.0)
                        ptActMidStretchX (list (* 0.5 w) (* -1.5 dimOffset) 0.0)
                        ptActMidMoveX    (list (* 0.25 w) (* -1.5 dimOffset) 0.0))

                  ;; Vertical (Height) Stretch & optional 0.5x EQ/EQ geometry along left edge
                  (setq ptLabelY         (list (- 0.0 dimOffset) (/ h 2.0) 0.0)
                        ptFrameY1        (list (- 0.0 tol) (- (/ h 2.0) tol) 0.0)
                        ptFrameY2        (list (+ w tol) (+ h tol) 0.0)
                        ptActY           (list (* -1.5 dimOffset) (* 0.75 h) 0.0)
                        ptMidFrameY1     (list (- 0.0 tol) (- (/ h 2.0) midTolY) 0.0)
                        ptMidFrameY2     (list (+ w tol) (+ (/ h 2.0) midTolY) 0.0)
                        ptActMidStretchY (list (* -1.5 dimOffset) (* 0.5 h) 0.0)
                        ptActMidMoveY    (list (* -1.5 dimOffset) (* 0.25 h) 0.0))

                  ;; Lock BACTIONBARMODE=0, unlock BEDIT, suppress dialogs
                  (if (getvar 'bactionbarmode) (setvar 'bactionbarmode 0))
                  (setvar 'blockeditlock 0)
                  (setvar 'cmddia 0)
                  (setvar 'osmode 0)

                  (command "._BEDIT" blkName)

                  (if (= (getvar "BLOCKEDITOR") 1)
                    (progn
                      (command "._ZOOM" "_Window"
                               (list (* -3.5 dimOffset) (* -3.5 dimOffset) 0.0)
                               (list (+ w (* 3.5 dimOffset)) (+ h (* 3.5 dimOffset)) 0.0))

                      ;; Detect midpoint geometry on X & Y BEFORE adding any parameters/actions
                      (if addEq
                        (progn
                          (setq ssGeom (ssget "_C"
                                              (list (- 0.0 dimOffset) (- 0.0 dimOffset) 0.0)
                                              (list (+ w dimOffset) (+ h dimOffset) 0.0)))
                          (if ssGeom
                            (progn
                              (setq clsX       (CadSetup:DSL:ClassifyAxis ssGeom 0 w midTolX)
                                    ssRigidX   (nth 0 clsX)
                                    ssMidVertX (nth 1 clsX)
                                    ssOuterX   (nth 2 clsX)
                                    hasEqX     (or (> (sslength ssRigidX) 0) (> (sslength ssMidVertX) 0)))

                              (setq clsY       (CadSetup:DSL:ClassifyAxis ssGeom 1 h midTolY)
                                    ssRigidY   (nth 0 clsY)
                                    ssMidVertY (nth 1 clsY)
                                    ssOuterY   (nth 2 clsY)
                                    hasEqY     (or (> (sslength ssRigidY) 0) (> (sslength ssMidVertY) 0)))

                              ;; Shift 1.0x outer stretch frames past the midpoint band on axes with EQ/EQ
                              (if hasEqX
                                (setq ptFrameX1 (list (+ (/ w 2.0) midTolX tol) (- 0.0 tol) 0.0))
                              )
                              (if hasEqY
                                (setq ptFrameY1 (list (- 0.0 tol) (+ (/ h 2.0) midTolY tol) 0.0))
                              )
                            )
                          )
                        )
                      )

                      ;; 1. Optional Rotation Parameter ("Angle") centered at (W/2, H/2, 0)
                      (setq pRot nil)
                      (if addRot
                        (progn
                          (setq entBeforeRot (entlast))
                          (if (not (vl-cmdf "._BPARAMETER" "_Rotation" "_Name" "Angle" ptCenter ptTopRight ptTopRight ptLabelRot 1))
                            (command "._BPARAMETER" "_Rotation" ptCenter ptTopRight ptTopRight ptLabelRot 1)
                          )
                          (setq pRot (entlast))
                        )
                      )

                      ;; 2. Horizontal Linear Parameter ("Width") + 1.0x Outer Stretch + optional 0.5x EQ/EQ
                      (setq entBefore (entlast))
                      (if (not (vl-cmdf "._BPARAMETER" "_Linear" "_Name" "Width" '(0.0 0.0 0.0) (list w 0.0 0.0) ptLabelX 1))
                        (command "._BPARAMETER" "_Linear" '(0.0 0.0 0.0) (list w 0.0 0.0) ptLabelX 1)
                      )
                      (setq pX (entlast))

                      (if (and pX (not (eq pX entBefore)))
                        (progn
                          (if hasEqX
                            (progn
                              ;; 1.0x Outer Stretch excluding rigid centered entities
                              (if (and ssOuterX (> (sslength ssOuterX) 0))
                                (command "._BACTIONTOOL" "_Stretch"
                                         (list pX (list (/ w 2.0) 0.0 0.0))
                                         (list w 0.0 0.0)
                                         ptFrameX1
                                         ptFrameX2
                                         ssOuterX ""
                                         ptActX)
                              )
                              ;; 0.5x Move for centered rigid entities
                              (if (and ssRigidX (> (sslength ssRigidX) 0))
                                (progn
                                  (setq entActBefore (entlast))
                                  (command "._BACTIONTOOL" "_Move"
                                           (list pX (list (/ w 2.0) 0.0 0.0))
                                           (list w 0.0 0.0)
                                           ssRigidX ""
                                           ptActMidMoveX)
                                  (if (not (eq (entlast) entActBefore))
                                    (CadSetup:DSL:SetActionMultiplier (entlast) 0.5)
                                  )
                                )
                              )
                              ;; 0.5x Stretch for midpoint vertices on spanning entities
                              (if (and ssMidVertX (> (sslength ssMidVertX) 0))
                                (progn
                                  (setq entActBefore (entlast))
                                  (command "._BACTIONTOOL" "_Stretch"
                                           (list pX (list (/ w 2.0) 0.0 0.0))
                                           (list w 0.0 0.0)
                                           ptMidFrameX1
                                           ptMidFrameX2
                                           ssMidVertX ""
                                           ptActMidStretchX)
                                  (if (not (eq (entlast) entActBefore))
                                    (CadSetup:DSL:SetActionMultiplier (entlast) 0.5)
                                  )
                                )
                              )
                            )
                            ;; Standard 1.0x Stretch when no X-midpoint geometry detected or EQ/EQ disabled
                            (command "._BACTIONTOOL" "_Stretch"
                                     (list pX (list (/ w 2.0) 0.0 0.0))
                                     (list w 0.0 0.0)
                                     ptFrameX1
                                     ptFrameX2
                                     "_C" ptFrameX1 ptFrameX2 ""
                                     ptActX)
                          )
                        )
                      )

                      ;; 3. Vertical Linear Parameter ("Height") + 1.0x Outer Stretch + optional 0.5x EQ/EQ
                      (setq entBefore (entlast))
                      (if (not (vl-cmdf "._BPARAMETER" "_Linear" "_Name" "Height" '(0.0 0.0 0.0) (list 0.0 h 0.0) ptLabelY 1))
                        (command "._BPARAMETER" "_Linear" '(0.0 0.0 0.0) (list 0.0 h 0.0) ptLabelY 1)
                      )
                      (setq pY (entlast))

                      (if (and pY (not (eq pY entBefore)))
                        (progn
                          (if hasEqY
                            (progn
                              ;; 1.0x Outer Stretch excluding rigid centered entities
                              (if (and ssOuterY (> (sslength ssOuterY) 0))
                                (command "._BACTIONTOOL" "_Stretch"
                                         (list pY (list 0.0 (/ h 2.0) 0.0))
                                         (list 0.0 h 0.0)
                                         ptFrameY1
                                         ptFrameY2
                                         ssOuterY ""
                                         ptActY)
                              )
                              ;; 0.5x Move for centered rigid entities
                              (if (and ssRigidY (> (sslength ssRigidY) 0))
                                (progn
                                  (setq entActBefore (entlast))
                                  (command "._BACTIONTOOL" "_Move"
                                           (list pY (list 0.0 (/ h 2.0) 0.0))
                                           (list 0.0 h 0.0)
                                           ssRigidY ""
                                           ptActMidMoveY)
                                  (if (not (eq (entlast) entActBefore))
                                    (CadSetup:DSL:SetActionMultiplier (entlast) 0.5)
                                  )
                                )
                              )
                              ;; 0.5x Stretch for midpoint vertices on spanning entities
                              (if (and ssMidVertY (> (sslength ssMidVertY) 0))
                                (progn
                                  (setq entActBefore (entlast))
                                  (command "._BACTIONTOOL" "_Stretch"
                                           (list pY (list 0.0 (/ h 2.0) 0.0))
                                           (list 0.0 h 0.0)
                                           ptMidFrameY1
                                           ptMidFrameY2
                                           ssMidVertY ""
                                           ptActMidStretchY)
                                  (if (not (eq (entlast) entActBefore))
                                    (CadSetup:DSL:SetActionMultiplier (entlast) 0.5)
                                  )
                                )
                              )
                            )
                            ;; Standard 1.0x Stretch when no Y-midpoint geometry detected or EQ/EQ disabled
                            (command "._BACTIONTOOL" "_Stretch"
                                     (list pY (list 0.0 (/ h 2.0) 0.0))
                                     (list 0.0 h 0.0)
                                     ptFrameY1
                                     ptFrameY2
                                     "_C" ptFrameY1 ptFrameY2 ""
                                     ptActY)
                          )
                        )
                      )

                      ;; 4. Rotate Action on "Angle" parameter (if requested)
                      (if (and addRot pRot (not (eq pRot entBeforeRot)))
                        (command "._BACTIONTOOL" "_Rotate"
                                 (list pRot ptTopRight)
                                 "_C" ptRotSel1 ptRotSel2 ""
                                 ptActRot)
                      )

                      (command "._BSAVE")
                      (command "._BCLOSE")
                      (if (= (getvar "BLOCKEDITOR") 1)
                        (command "._BCLOSE" "_Yes")
                      )
                    )
                  )

                  ;; Refresh and keep the existing in-place block reference selected
                  (if (entget newEnt)
                    (progn
                      (vl-catch-all-apply 'vla-update (list (vlax-ename->vla-object newEnt)))
                      (sssetfirst nil (ssadd newEnt (ssadd)))
                    )
                  )

                  (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
                  (setq eqReport
                    (cond
                      ((and hasEqX hasEqY) " (+ EQ/EQ: W & H)")
                      (hasEqX              " (+ EQ/EQ: W)")
                      (hasEqY              " (+ EQ/EQ: H)")
                      (addEq               " (EQ/EQ: no midpoints detected)")
                      (T                   "")
                    )
                  )
                  (princ (strcat "\n[DSL] Dynamic Stretch Block created: \"" blkName "\" [W: " (rtos w 2 2) " x H: " (rtos h 2 2) "]"
                                 eqReport
                                 (if addRot " (+ Top-Right Rotation)" "") "."))
                )
              )
            )
          )
        )
      )
    )
    (princ "\n[DSL] No valid objects selected.")
  )

  (if (getvar 'bactionbarmode) (setvar 'bactionbarmode oldActionBar))
  (setvar 'attreq oldAtt)
  (setvar 'cmdecho oldCmd)
  (setvar 'osmode oldOsm)
  (setvar 'blockeditlock oldBlkLock)
  (setvar 'cmddia oldCmdDia)
  (princ)
)

;;; --------------------------------------------------------------------------
;;; 1a. UNIQUE BLOCK ENGINE (UB)
;;; --------------------------------------------------------------------------

;; CadSetup:NextUniqueBlockName - Generates sequential unique block name (<name>_1, _2...)
(defun CadSetup:NextUniqueBlockName (blkName / baseName count pUnd numPart candidate)
  (setq baseName blkName
        count    1
        pUnd     (vl-string-position (ascii "_") blkName 0 T))
  (if (and pUnd (> pUnd 0) (< pUnd (1- (strlen blkName))))
    (progn
      (setq numPart (substr blkName (+ pUnd 2)))
      (if (vl-every '(lambda (c) (and (>= c 48) (<= c 57))) (vl-string->list numPart))
        (setq baseName (substr blkName 1 pUnd)
              count    (1+ (atoi numPart)))
      )
    )
  )
  (setq candidate (strcat baseName "_" (itoa count)))
  (while (tblsearch "BLOCK" candidate)
    (setq count     (1+ count)
          candidate (strcat baseName "_" (itoa count)))
  )
  candidate
)

;; CadSetup:CloneBlockDefinition - Duplicates an existing block definition to a new unique name.
;; Employs fast in-memory ActiveX deep-cloning for static blocks and WBLOCK/INSERT for dynamic blocks.
(defun CadSetup:CloneBlockDefinition (sourceName destName isDynamic / acadApp doc blocks srcDef
                                             newDef origin objList sa res tempDwg oldDia oldEcho oldExp subObj)
  (setq acadApp (vlax-get-acad-object)
        doc     (vla-get-ActiveDocument acadApp)
        blocks  (vla-get-Blocks doc))

  ;; 1. If static block, attempt fast in-memory ActiveX DeepClone
  (if (not isDynamic)
    (progn
      (setq srcDef (vl-catch-all-apply 'vla-Item (list blocks sourceName)))
      (if (and (not (vl-catch-all-error-p srcDef)) srcDef)
        (progn
          (setq origin (vla-get-Origin srcDef)
                newDef (vl-catch-all-apply 'vla-Add (list blocks origin destName)))
          (if (and (not (vl-catch-all-error-p newDef)) newDef)
            (progn
              (setq objList nil)
              (vlax-for subObj srcDef
                (setq objList (cons subObj objList))
              )
              (if objList
                (progn
                  (setq sa (vlax-make-safearray vlax-vbObject (cons 0 (1- (length objList)))))
                  (vlax-safearray-fill sa (reverse objList))
                  (setq res (vl-catch-all-apply 'vla-CopyObjects (list doc sa newDef)))
                  (if (or (vl-catch-all-error-p res) (= (vla-get-Count newDef) 0))
                    (progn
                      ;; DeepClone failed or empty: delete incomplete definition to allow WBLOCK fallback
                      (vl-catch-all-apply 'vla-Delete (list newDef))
                      (setq newDef nil)
                    )
                  )
                )
                ;; If source definition had 0 entities, empty newDef is valid
                T
              )
            )
          )
        )
      )
    )
  )

  ;; 2. If dynamic block or if ActiveX DeepClone failed: clone via full DWG database WBLOCK/INSERT
  (if (or isDynamic (null newDef))
    (progn
      (setq tempDwg (vl-filename-mktemp "cs_blk_" (getvar "tempprefix") ".dwg")
            oldDia  (getvar "FILEDIA")
            oldEcho (getvar "CMDECHO")
            oldExp  (getvar "EXPERT"))
      (if (findfile tempDwg) (vl-file-delete tempDwg))
      (setvar "FILEDIA" 0)
      (setvar "CMDECHO" 0)
      (setvar "EXPERT" 2)

      ;; Write out complete source block definition (preserves all dynamic actions/parameters/metadata)
      (command "._-wblock" tempDwg sourceName)

      ;; Read into drawing as new block definition destName
      (if (findfile tempDwg)
        (progn
          (command "._-insert" (strcat destName "=" tempDwg))
          (while (> (getvar "CMDACTIVE") 0)
            (command)
          )
          (if (findfile tempDwg)
            (vl-file-delete tempDwg)
          )
        )
      )

      (setvar "EXPERT" oldExp)
      (setvar "FILEDIA" oldDia)
      (setvar "CMDECHO" oldEcho)
    )
  )

  (if (tblsearch "BLOCK" destName) T nil)
)

;; CadSetup:ReassignBlockReference - Updates the selected block reference to point to newName
;; Preserves position, scales, rotation, layer, color, linetype, lineweight, transparency,
;; dynamic block parameters, and attribute text values.
(defun CadSetup:ReassignBlockReference (ent newName isDynamic / acadApp doc obj inPlaceDone
                                              d insPt xScale yScale zScale rot lay col lt lw tr
                                              owner hasAtt dynPropValues attValues newRef match)
  (setq acadApp (vlax-get-acad-object)
        doc     (vla-get-ActiveDocument acadApp)
        obj     (vlax-ename->vla-object ent))

  (setq inPlaceDone nil)

  ;; 1. For static blocks, attempt in-place block definition redirection
  (if (not isDynamic)
    (progn
      (vl-catch-all-apply 'vla-put-Name (list obj newName))
      (if (= (strcase (vla-get-Name obj)) (strcase newName))
        (progn
          (vla-update obj)
          (setq inPlaceDone T)
        )
      )
      (if (not inPlaceDone)
        (progn
          (setq d (entget ent))
          (setq d (subst (cons 2 newName) (assoc 2 d) d))
          (if (entmod d)
            (progn
              (entupd ent)
              (setq inPlaceDone T)
            )
          )
        )
      )
    )
  )

  ;; 2. If dynamic or in-place was not supported: perform seamless replacement
  (if inPlaceDone
    ent
    (progn
      (setq insPt   (vla-get-InsertionPoint obj)
            xScale  (vla-get-XScaleFactor obj)
            yScale  (vla-get-YScaleFactor obj)
            zScale  (vla-get-ZScaleFactor obj)
            rot     (vla-get-Rotation obj)
            lay     (vla-get-Layer obj)
            col     (if (vlax-property-available-p obj 'Color) (vla-get-Color obj) nil)
            lt      (if (vlax-property-available-p obj 'Linetype) (vla-get-Linetype obj) nil)
            lw      (if (vlax-property-available-p obj 'Lineweight) (vla-get-Lineweight obj) nil)
            tr      (if (vlax-property-available-p obj 'Transparency) (vla-get-Transparency obj) nil)
            owner   (vla-ObjectIdToObject doc (vla-get-OwnerID obj))
            hasAtt  (= (vla-get-HasAttributes obj) :vlax-true))

      ;; Capture dynamic property values if dynamic block
      (setq dynPropValues nil)
      (if isDynamic
        (vl-catch-all-apply
          '(lambda ()
             (foreach p (vlax-invoke obj 'GetDynamicBlockProperties)
               (if (= (vla-get-ReadOnly p) :vlax-false)
                 (setq dynPropValues (cons (cons (vla-get-PropertyName p) (vlax-get p 'Value)) dynPropValues))
               )
             )
           )
        )
      )

      ;; Capture attribute values if block has attributes
      (setq attValues nil)
      (if hasAtt
        (vl-catch-all-apply
          '(lambda ()
             (foreach att (vlax-invoke obj 'GetAttributes)
               (setq attValues (cons (cons (strcase (vla-get-TagString att)) (vla-get-TextString att)) attValues))
             )
           )
        )
      )

      ;; Insert new instance of newName in same space
      (setq newRef (vl-catch-all-apply 'vla-InsertBlock
                     (list owner insPt newName xScale yScale zScale rot)))

      (if (and (not (vl-catch-all-error-p newRef)) newRef)
        (progn
          (vla-put-Layer newRef lay)
          (if col (vl-catch-all-apply 'vla-put-Color (list newRef col)))
          (if lt  (vl-catch-all-apply 'vla-put-Linetype (list newRef lt)))
          (if lw  (vl-catch-all-apply 'vla-put-Lineweight (list newRef lw)))
          (if (and tr (vlax-property-available-p newRef 'Transparency))
            (vl-catch-all-apply 'vla-put-Transparency (list newRef tr))
          )

          ;; Reapply dynamic properties
          (if (and isDynamic dynPropValues)
            (vl-catch-all-apply
              '(lambda ()
                 (foreach dp (vlax-invoke newRef 'GetDynamicBlockProperties)
                   (if (and (= (vla-get-ReadOnly dp) :vlax-false)
                            (setq match (assoc (vla-get-PropertyName dp) dynPropValues)))
                     (vl-catch-all-apply 'vlax-put (list dp 'Value (cdr match)))
                   )
                 )
               )
            )
          )

          ;; Reapply attribute values
          (if (and attValues (= (vla-get-HasAttributes newRef) :vlax-true))
            (vl-catch-all-apply
              '(lambda ()
                 (foreach nAtt (vlax-invoke newRef 'GetAttributes)
                   (setq match (assoc (strcase (vla-get-TagString nAtt)) attValues))
                   (if match
                     (vla-put-TextString nAtt (cdr match))
                   )
                 )
               )
            )
          )

          ;; Delete the old block reference
          (vla-Delete obj)

          ;; Return the newly created block reference ename
          (vlax-vla-object->ename newRef)
        )
        nil
      )
    )
  )
)

;; CadSetup:MakeBlockUnique - Makes block reference(s) unique by creating duplicate definition(s)
;; and redirecting selected block references to the new definition.
;; If multiple references of the same block definition are selected, all of them receive the SAME updated name.
;; Accepts: an entity name (ename), a list of enames, or a selection set (pickset).
;; Returns: (list (list updatedEnts originalName uniqueName) ...) for multiple entities/selection set,
;;          or (list updatedEnt originalName uniqueName) for single entity name input.
(defun CadSetup:MakeBlockUnique (input / isSingleInput rawList i entList seen ent d obj
                                        blkName layRec isDynamic match blkGroups results
                                        grp grpEnts newName cloneOk updatedList updatedEnt)
  (cond
    ((= (type input) 'ENAME)
     (setq isSingleInput T
           rawList (list input)))
    ((= (type input) 'PICKSET)
     (setq isSingleInput nil
           rawList nil
           i 0)
     (while (< i (sslength input))
       (setq rawList (cons (ssname input i) rawList)
             i (1+ i)))
     (setq rawList (reverse rawList)))
    ((= (type input) 'LIST)
     (setq isSingleInput nil
           rawList input))
    (T
     (setq isSingleInput nil
           rawList nil))
  )

  (if rawList
    (progn
      ;; Filter unique ENAME elements
      (setq entList nil
            seen    nil)
      (foreach ent rawList
        (if (and ent (= (type ent) 'ENAME) (not (vl-position ent seen)))
          (setq seen    (cons ent seen)
                entList (cons ent entList))
        )
      )
      (setq entList (reverse entList))

      ;; Validate and group references by effective block definition name
      (setq blkGroups nil)
      (foreach ent entList
        (setq d (entget ent))
        (if (and d (= (cdr (assoc 0 d)) "INSERT"))
          (progn
            (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
            (if (and (not (vl-catch-all-error-p obj)) obj)
              (progn
                ;; Retrieve effective block definition name (resolves dynamic block anonymous *U names)
                (setq blkName
                  (if (vlax-property-available-p obj 'EffectiveName)
                    (vla-get-EffectiveName obj)
                    (vla-get-Name obj)
                  )
                )
                (if (or (null blkName) (= blkName ""))
                  (setq blkName (cdr (assoc 2 d)))
                )

                ;; Check if layer is locked
                (setq layRec (tblsearch "LAYER" (cdr (assoc 8 d))))
                (if (and layRec (= (logand (cdr (assoc 70 layRec)) 4) 4))
                  (princ (strcat "\n[UB] Warning: Block reference on locked layer \"" (cdr (assoc 8 d)) "\" skipped."))
                  ;; Check if Xref
                  (if (or (and (tblsearch "BLOCK" blkName)
                               (= (logand (cdr (assoc 70 (tblsearch "BLOCK" blkName))) 4) 4))
                          (and (vlax-property-available-p obj 'IsXref)
                               (= (vla-get-IsXref obj) :vlax-true)))
                    (princ (strcat "\n[UB] Warning: Block reference \"" blkName "\" is an External Reference (Xref) and cannot be made unique."))
                    ;; Valid block reference -> add to blkGroups
                    (progn
                      (setq isDynamic (and (vlax-property-available-p obj 'IsDynamicBlock)
                                           (= (vla-get-IsDynamicBlock obj) :vlax-true)))
                      (setq match (assoc blkName blkGroups))
                      (if match
                        (setq blkGroups
                          (subst (list blkName (cadr match) (cons ent (caddr match)))
                                 match
                                 blkGroups))
                        (setq blkGroups (cons (list blkName isDynamic (list ent)) blkGroups))
                      )
                    )
                  )
                )
              )
              (princ "\n[UB] Error: Failed to access block reference COM object.")
            )
          )
          (princ "\n[UB] Selected entity is not a block reference.")
        )
      )

      ;; Preserve selection order for groups and their entity lists
      (setq blkGroups
        (mapcar '(lambda (g) (list (car g) (cadr g) (reverse (caddr g))))
                (reverse blkGroups)))

      ;; Process each block definition group
      (setq results nil)
      (foreach grp blkGroups
        (setq blkName   (car grp)
              isDynamic (cadr grp)
              grpEnts   (caddr grp)
              newName   (CadSetup:NextUniqueBlockName blkName))

        (if newName
          (progn
            ;; Clone block definition ONCE for all selected instances of this block
            (setq cloneOk (CadSetup:CloneBlockDefinition blkName newName isDynamic))
            (if cloneOk
              (progn
                (setq updatedList nil)
                ;; Reassign ALL selected block references in this group to the same newName
                (foreach e grpEnts
                  (setq updatedEnt (CadSetup:ReassignBlockReference e newName isDynamic))
                  (if updatedEnt
                    (setq updatedList (cons updatedEnt updatedList))
                    (princ (strcat "\n[UB] Error: Failed to reassign block reference to \"" newName "\"."))
                  )
                )
                (if updatedList
                  (setq results (cons (list (reverse updatedList) blkName newName) results))
                )
              )
              (princ (strcat "\n[UB] Error: Failed to clone block definition \"" blkName "\" to \"" newName "\"."))
            )
          )
        )
      )

      (if isSingleInput
        (if results
          (list (car (caar results)) (cadar results) (caddar results))
          nil
        )
        (reverse results)
      )
    )
    nil
  )
)

;; UB : Unique Block - Creates a unique copy of the block definition and updates the selected block only.
;; If multiple blocks are selected, all instances of the same block definition receive the same update name.
(defun c:UB (/ *error* ss count newEnts res oldCmd grp updatedEnts origName uName ent)
  (defun *error* (msg)
    (if oldCmd (setvar 'cmdecho oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[UB] Error: " msg))
    )
    (princ)
  )

  (setq oldCmd (getvar 'cmdecho))
  (setvar 'cmdecho 0)

  ;; Check pre-selection or prompt for block reference(s)
  (setq ss (ssget "_I" '((0 . "INSERT"))))
  (if (and ss (> (sslength ss) 0))
    nil ; ss already contains pre-selected block reference(s)
    (progn
      (setvar 'cmdecho oldCmd)
      (princ "\nSelect block reference(s) to make unique [UB]: ")
      (setq ss (ssget '((0 . "INSERT"))))
      (setvar 'cmdecho 0)
    )
  )

  (if (and ss (> (sslength ss) 0))
    (progn
      (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (setq count 0
            newEnts (ssadd))
      (setq res (CadSetup:MakeBlockUnique ss))
      (if res
        (foreach grp res
          (setq updatedEnts (car grp)
                origName    (cadr grp)
                uName       (caddr grp))
          (foreach ent updatedEnts
            (setq count (1+ count))
            (ssadd ent newEnts)
          )
          (if (= (length updatedEnts) 1)
            (princ (strcat "\n[UB] Block made unique (selected block reference updated):"))
            (princ (strcat "\n[UB] Block made unique (" (itoa (length updatedEnts)) " block references updated to same name):"))
          )
          (princ (strcat "\n     Original: \"" origName "\""))
          (princ (strcat "\n     Unique  : \"" uName "\""))
        )
      )
      (if (> count 0)
        (sssetfirst nil newEnts)
      )
      (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
      (if (> count 1)
        (princ (strcat "\n[UB] Successfully made " (itoa count) " block references unique."))
      )
    )
    (princ "\n[UB] No block reference(s) selected.")
  )

  (setvar 'cmdecho oldCmd)
  (princ)
)

;; Command Aliases for Unique Block
(defun c:UNIQUEBLOCK  () (c:UB))
(defun c:UNIQUE-BLOCK () (c:UB))
(defun c:UBLK         () (c:UB))


;;; --------------------------------------------------------------------------
;;; 1b. GROUP ISOLATE EDIT SESSION (GIS, GUN)
;;; --------------------------------------------------------------------------
;; Workflow:
;;   GIS : Validate a single non-dynamic block -> Explode (X) in place -> Isolate (IS)
;;         the exploded objects. Edit freely (draw / copy / paste / delete).
;;   GUN : Re-group surviving exploded objects + ANY objects created during the session
;;         via BlockInPlace at Bottom-Left (preserving original layer) -> Unisolate (UN).
;; Session data lives in memory per drawing (*CadSetup-GIS-Session*); it is lost on close.

;; Do not reset an active session when the suite is hot-reloaded (RCS)
(if (not (boundp '*CadSetup-GIS-Session*)) (setq *CadSetup-GIS-Session* nil))

;; CadSetup:GetCurrentSpaceName - Returns the DXF 410 value of the active space ("Model" or layout name)
(defun CadSetup:GetCurrentSpaceName ()
  (if (or (= (getvar 'tilemode) 1) (> (getvar 'cvport) 1))
    "Model"
    (getvar 'ctab)
  )
)

;; CadSetup:GisValidateInsert - Returns nil if the entity can be group-isolated,
;; otherwise a string describing why it was rejected.
(defun CadSetup:GisValidateInsert (ent / d obj blkName blkRec layRec cols rows sx sy sz e hasEnt hasAttDef)
  (setq d (entget ent))
  (if (/= (cdr (assoc 0 d)) "INSERT")
    "Selected object is not a block reference."
    (progn
      (setq obj     (vlax-ename->vla-object ent)
            blkName (cdr (assoc 2 d))
            blkRec  (tblsearch "BLOCK" blkName)
            layRec  (tblsearch "LAYER" (cdr (assoc 8 d)))
            cols    (cdr (assoc 70 d))
            rows    (cdr (assoc 71 d))
            sx      (cond ((cdr (assoc 41 d))) (1.0))
            sy      (cond ((cdr (assoc 42 d))) (1.0))
            sz      (cond ((cdr (assoc 43 d))) (1.0)))
      ;; Scan definition for content and constant/hidden attribute definitions
      (if blkRec
        (progn
          (setq e (cdr (assoc -2 blkRec)))
          (while e
            (setq hasEnt T)
            (if (= (cdr (assoc 0 (entget e))) "ATTDEF") (setq hasAttDef T))
            (setq e (entnext e))
          )
        )
      )
      (cond
        ((or (and blkRec (= (logand (cdr (assoc 70 blkRec)) 4) 4))
             (and (vlax-property-available-p obj 'IsXref)
                  (= (vla-get-IsXref obj) :vlax-true)))
         "Selected block is an External Reference (Xref).")
        ((and (vlax-property-available-p obj 'IsDynamicBlock)
              (= (vla-get-IsDynamicBlock obj) :vlax-true))
         "Selected block is a Dynamic Block. GIS works on static blocks only.")
        ((or (and cols (> cols 1)) (and rows (> rows 1)))
         "Selected block is a MINSERT (array block) and cannot be exploded.")
        ((or (= (cdr (assoc 66 d)) 1) hasAttDef)
         "Selected block contains attributes (exploding would turn values back into tags).")
        ((not (and (equal sx sy 1e-8) (equal sx sz 1e-8) (> sx 0.0)))
         "Selected block is non-uniformly scaled or mirrored (explode could distort geometry).")
        ((and layRec (= (logand (cdr (assoc 70 layRec)) 4) 4))
         (strcat "Selected block is on locked layer \"" (cdr (assoc 8 d)) "\"."))
        ((not hasEnt)
         "Selected block definition is empty.")
        (T nil)
      )
    )
  )
)

;; CadSetup:ExecuteGis - Core execution of Group Isolate on a single validated block entity
(defun CadSetup:ExecuteGis (ent / *error* oldCmd reason d obj res expEnts marker ssIso h)
  (defun *error* (msg)
    (if oldCmd (setvar 'cmdecho oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[GIS] Error: " msg))
    )
    (princ)
  )

  (setq oldCmd (getvar 'cmdecho))
  (setvar 'cmdecho 0)

  (cond
    (*CadSetup-GIS-Session*
     (princ (strcat "\n[WARN] [GIS] A group-isolate session is already active for \""
                    (cdr (assoc 'NAME *CadSetup-GIS-Session*))
                    "\". Run GUN (or UN) to finish it first."))
    )
    ((not ent)
     (princ "\n[GIS] No block selected.")
    )
    ((setq reason (CadSetup:GisValidateInsert ent))
     (princ (strcat "\n[GIS] " reason))
    )
    (T
     (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))

     (setq d   (entget ent)
           obj (vlax-ename->vla-object ent)
           res (vl-catch-all-apply 'vla-Explode (list obj)))

     (if (or (vl-catch-all-error-p res)
             (vl-catch-all-error-p
               (setq expEnts (vl-catch-all-apply
                               '(lambda (v) (mapcar 'vlax-vla-object->ename
                                                    (vlax-safearray->list (vlax-variant-value v))))
                               (list res))))
             (null expEnts))
       (progn
         (princ (strcat "\n[GIS] Error: Failed to explode block"
                        (if (vl-catch-all-error-p res) (strcat ": " (vl-catch-all-error-message res)) ".")))
         (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
       )
       (progn
         ;; Highest handle among exploded objects = marker for objects created later
         (setq marker "0" ssIso (ssadd))
         (foreach e expEnts
           (ssadd e ssIso)
           (setq h (cdr (assoc 5 (entget e))))
           (if (CadSetup:HandleGreaterP h marker) (setq marker h))
         )

         ;; Remove the original block reference (vla-Explode keeps the source)
         (vla-Delete obj)

         (setq *CadSetup-GIS-Session*
                (list (cons 'NAME   (cdr (assoc 2 d)))
                      (cons 'LAYER  (cdr (assoc 8 d)))
                      (cons 'SPACE  (cond ((cdr (assoc 410 d))) ((CadSetup:GetCurrentSpaceName))))
                      (cons 'ENTS   expEnts)
                      (cons 'MARKER marker)))

         (command "_.ISOLATEOBJECTS" ssIso "")

         (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
         (princ (strcat "\n[IS/GIS] Exploded and isolated \"" (cdr (assoc 2 d)) "\" ("
                        (itoa (length expEnts)) " object(s)). Edit, then run UN (or GUN) to regroup."))
       )
     )
    )
  )

  (setvar 'cmdecho oldCmd)
  (princ)
)

;; GIS : Group Isolate - Explode a single static block in place and isolate its contents for editing
(defun c:GIS (/ oldCmd ss ent)
  (setq oldCmd (getvar 'cmdecho))
  (setvar 'cmdecho 0)

  (if *CadSetup-GIS-Session*
    (princ (strcat "\n[WARN] [GIS] A group-isolate session is already active for \""
                   (cdr (assoc 'NAME *CadSetup-GIS-Session*))
                   "\". Run GUN (or UN) to finish it first."))
    (progn
      ;; 1. Resolve a single selected object (pre-selection or pick)
      (setq ss (ssget "_I"))
      (cond
        ((and ss (> (sslength ss) 1))
         (princ (strcat "\n[GIS] Select a single block only (" (itoa (sslength ss)) " objects selected)."))
        )
        (ss (setq ent (ssname ss 0)))
        (T
         (setvar 'cmdecho oldCmd)
         (setq ent (car (entsel "\nSelect a single block to group-isolate [GIS]: ")))
         (setvar 'cmdecho 0)
         (if (not ent) (princ "\n[GIS] No block selected."))
        )
      )
      (sssetfirst nil nil)

      ;; 2. Run GIS core
      (if ent (CadSetup:ExecuteGis ent))
    )
  )

  (setvar 'cmdecho oldCmd)
  (princ)
)

;; GUN : Group Unisolate - Regroup the GIS session objects via BlockInPlace at Bottom-Left and unisolate
(defun c:GUN (/ *error* oldCmd sess space marker seed ss all i e d bbox basePt newEnt newName layName)
  (defun *error* (msg)
    (if oldCmd (setvar 'cmdecho oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[GUN] Error: " msg))
    )
    (princ)
  )

  (setq oldCmd (getvar 'cmdecho)
        sess   *CadSetup-GIS-Session*)
  (setvar 'cmdecho 0)

  (cond
    ;; No session: behave like plain UN
    ((null sess)
     (princ "\n[Notice] [GUN] No active group-isolate session. Running UNISOLATEOBJECTS.")
     (command "_.UNISOLATEOBJECTS")
    )

    ;; Session belongs to a different space
    ((/= (strcase (setq space (cdr (assoc 'SPACE sess)))) (strcase (CadSetup:GetCurrentSpaceName)))
     (princ (strcat "\n[WARN] [GUN] The active session was started in \"" space
                    "\". Switch to that space and run GUN again."))
    )

    (T
     ;; 1. Collect surviving exploded objects and track the last surviving entity as tail seed
     (setq marker (cdr (assoc 'MARKER sess))
           ss     (ssadd))
     (foreach e (cdr (assoc 'ENTS sess))
       (if (entget e)
         (progn
           (ssadd e ss)
           (setq seed e)
         )
       )
     )

     ;; 2. Collect objects created after the explode via O(k) entnext tail walk
     ;;    (falls back to ssget "_X" only if all original exploded objects were deleted)
     (if seed
       (while (setq seed (entnext seed))
         (setq d (entget seed))
         (if (and (not (member (cdr (assoc 0 d)) '("ATTRIB" "VERTEX" "SEQEND" "VIEWPORT")))
                  (= (strcase (cdr (assoc 410 d))) (strcase space))
                  (CadSetup:HandleGreaterP (cdr (assoc 5 d)) marker))
           (ssadd seed ss)
         )
       )
       (if (setq all (ssget "_X" (list (cons 410 space))))
         (repeat (setq i (sslength all))
           (setq e (ssname all (setq i (1- i)))
                 d (entget e))
           (if (and (/= (cdr (assoc 0 d)) "VIEWPORT")
                    (CadSetup:HandleGreaterP (cdr (assoc 5 d)) marker))
             (ssadd e ss)
           )
         )
       )
     )

     (if (= (sslength ss) 0)
       (progn
         (princ "\n[WARN] [GUN] Nothing left to regroup (all session objects were deleted). Session closed.")
         (command "_.UNISOLATEOBJECTS")
         (setq *CadSetup-GIS-Session* nil)
       )
       (progn
         (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))

         ;; 3. Regroup via BlockInPlace at Bottom-Left (current UCS)
         (setq bbox   (CadSetup:GetBoundingBoxUcs ss)
               basePt (if bbox
                        (list (car (car bbox)) (cadr (car bbox)) 0.0)
                        (trans '(0.0 0.0 0.0) 0 1))
               newEnt (CadSetup:BlockInPlace ss basePt))

         (if (not newEnt)
           (progn
             (princ "\n[GUN] Error: Failed to regroup objects in-place. Session kept; fix and retry GUN.")
             (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
           )
           (progn
             (setq newName (cdr (assoc 2 (entget newEnt))))

             ;; Restore the original block reference layer
             (setq layName (cdr (assoc 'LAYER sess)))
             (if (and layName (tblsearch "LAYER" layName))
               (vl-catch-all-apply 'vla-put-Layer (list (vlax-ename->vla-object newEnt) layName))
             )

             (command "_.UNISOLATEOBJECTS")
             (setq *CadSetup-GIS-Session* nil)

             (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
             (princ (strcat "\n[GUN] Regrouped " (itoa (sslength ss)) " object(s):"))
             (princ (strcat "\n     Original: \"" (cdr (assoc 'NAME sess)) "\""))
             (princ (strcat "\n     New     : \"" newName "\""))
             (sssetfirst nil (ssadd newEnt (ssadd)))
           )
         )
       )
     )
    )
  )

  (setvar 'cmdecho oldCmd)
  (princ)
)

;; Command Aliases for Group Isolate / Unisolate
(defun c:GROUPISOLATE    () (c:GIS))
(defun c:GROUP-ISOLATE   () (c:GIS))
(defun c:GROUPUNISOLATE  () (c:GUN))
(defun c:GROUP-UNISOLATE () (c:GUN))


;;; --------------------------------------------------------------------------
;;; 1c. IN-PLACE BLOCK ISOLATION / SKETCHUP-STYLE COMPONENT EDITING (IB)
;;; --------------------------------------------------------------------------
;; Workflow:
;;   IB       : SketchUp-style In-Place Block / Component / Xref editing powered by
;;              AutoCAD native -REFEDIT orchestrated with a true nesting stack
;;              (DotNet_IsolateBlock.cs -> RefEditIbEngine):
;;              - Single-level click workflow (Root -> A -> B -> C):
;;                * At Root: click a block/Xref to open it in -REFEDIT.
;;                * Inside -REFEDIT: click (or double-click) a child block in the
;;                  active working set to close the current block and drill into
;;                  the child block in -REFEDIT.
;;                * Inside -REFEDIT: click a faded outer block (or faded parent)
;;                  to close the current block and switch to that root/parent block.
;;              - Dynamic Blocks, non-uniformly scaled local blocks, MINSERT, and
;;                anonymous (*U) blocks automatically open in BEDIT (and auto-resume
;;                the parent -REFEDIT level on UN / BCLOSE).
;;              - Uneditable Xrefs (XEDIT=0 or non-uniformly scaled) prompt to open
;;                directly via XOPEN.
;;   UN       : Step out 1 level (C -> B -> A -> Root), also on double-click outside.
;;   UNA      : Cascade exit all levels straight back to Root.
;;   IBD      : Discard current IB level edits and step back 1 level.
;;   IBH      : Toggle "Hide Rest of Model" inside active IB session.
;;   IBSTATUS : Display current IB nesting stack status.

;; Helper: Case-insensitive check that active REFEDITNAME matches target block name
(defun CadSetup:IbNameMatches ( actualName expectedName / a e )
  (setq a (strcase (cond (actualName) ("")))
        e (strcase (cond (expectedName) (""))))
  (and (/= a "")
       (or (= e "")
           (= a e)
           (wcmatch e (strcat "*|" a))
           (wcmatch a (strcat "*|" e))))
)

;; Helper: Probe AutoCAD's viewport pickbox at UCS point `pt` via (nentselp pt).
;; Returns the exact 0-based _Next count needed to reach `targetRefEnt` inside `rootEnt`,
;; or nil if `pt` does not hit `targetRefEnt` inside `rootEnt` at the current zoom.
(defun CadSetup:IbProbeNentsel ( pt rootEnt targetRefEnt / nres containers idx found )
  (if pt
    (progn
      (setq nres (vl-catch-all-apply 'nentselp (list pt)))
      (if (and (not (vl-catch-all-error-p nres))
               nres
               (listp nres)
               (= (length nres) 4)
               (listp (nth 3 nres)))
        (progn
          ;; (nth 3 nres) is (innermostContainer ... outermostContainer)
          (setq containers (reverse (nth 3 nres)))
          (if (or (null rootEnt) (eq (car containers) rootEnt))
            (if (or (null targetRefEnt) (eq targetRefEnt rootEnt))
              0
              (progn
                (setq idx   0
                      found nil)
                (foreach c (cdr containers)
                  (setq idx (1+ idx))
                  (if (and (null found) (eq c targetRefEnt))
                    (setq found idx)
                  )
                )
                found
              )
            )
            nil
          )
        )
        nil
      )
    )
    nil
  )
)

;; Helper: Silently discard an unintended -REFEDIT session if a pick landed on the wrong nesting level
(defun CadSetup:IbCancelWrongRefedit ( )
  (if (/= (getvar "REFEDITNAME") "")
    (progn
      (sssetfirst nil nil)
      (command "_.refclose" "_D")
      (while (> (getvar "CMDACTIVE") 0)
        (command "_Y")
      )
    )
  )
)

;; Helper: Silently save & close an active native RefEdit session
(defun CadSetup:IbCloseActiveRefedit ( / oldCmd oldExp )
  (if (/= (getvar "REFEDITNAME") "")
    (progn
      (if (and (fboundp 'CadSetup:NetRefIbIsHideRest) (CadSetup:NetRefIbIsHideRest))
        (command "_.UNISOLATEOBJECTS")
      )
      (if (fboundp 'CadSetup:NetRefIbBeforeClose)
        (CadSetup:NetRefIbBeforeClose)
      )
      (setq oldCmd (getvar "CMDECHO")
            oldExp (getvar "EXPERT"))
      (setvar "CMDECHO" 0)
      (setvar "EXPERT" 5)
      (sssetfirst nil nil)
      (command "_.refclose" "_S")
      (while (> (getvar "CMDACTIVE") 0)
        (command "_Y")
      )
      (setvar "EXPERT" oldExp)
      (setvar "CMDECHO" oldCmd)
    )
  )
  (= (getvar "REFEDITNAME") "")
)

;; Helper: Silently discard & close an active native RefEdit session
(defun CadSetup:IbDiscardActiveRefedit ( / oldCmd oldExp )
  (if (/= (getvar "REFEDITNAME") "")
    (progn
      (if (and (fboundp 'CadSetup:NetRefIbIsHideRest) (CadSetup:NetRefIbIsHideRest))
        (command "_.UNISOLATEOBJECTS")
      )
      (setq oldCmd (getvar "CMDECHO")
            oldExp (getvar "EXPERT"))
      (setvar "CMDECHO" 0)
      (setvar "EXPERT" 5)
      (sssetfirst nil nil)
      (command "_.refclose" "_D")
      (while (> (getvar "CMDACTIVE") 0)
        (command "_Y")
      )
      (setvar "EXPERT" oldExp)
      (setvar "CMDECHO" oldCmd)
    )
  )
  (= (getvar "REFEDITNAME") "")
)

;; Helper: Isolate active -REFEDIT working set when IBH "Hide Rest of Model" is enabled
(defun CadSetup:IbApplyHideRest ( / ss )
  (if (and (fboundp 'CadSetup:NetRefIbGetWorkSetSs)
           (setq ss (CadSetup:NetRefIbGetWorkSetSs)))
    (progn
      (sssetfirst nil nil)
      (command "_.ISOLATEOBJECTS" ss "")
      T
    )
    nil
  )
)

;; Helper: Live prompt state from the .NET prompt tracker -> (seq kind message) or nil.
;; LASTPROMPT only holds the last *completed* line, so while -REFEDIT waits at
;; "Select nesting level [Ok/Next]" it can still read "Select reference:" (stale).
;; The tracker reports the prompt AutoCAD is really waiting at.
(defun CadSetup:IbPromptState ( / r )
  (if (fboundp 'CadSetup:NetIbPromptState)
    (progn
      (setq r (vl-catch-all-apply 'CadSetup:NetIbPromptState nil))
      (if (and r (not (vl-catch-all-error-p r)) (listp r) (numberp (car r)))
        r
        nil
      )
    )
    nil
  )
)

;; Helper: Classify a -REFEDIT prompt / message string
;; -> REF | NEST | NESTSEL | METHOD | ATT | YESNO | ERR | nil
(defun CadSetup:IbClassifyPrompt ( s )
  (setq s (strcase (cond (s) (""))))
  (cond
    ((= s "") nil)
    ((wcmatch s "*NOT A VALID*,*NOT FOUND*,*INVALID*,*CANNOT*,*ERROR*,*NOT ALLOWED*,*UNABLE*") 'ERR)
    ((wcmatch s "*SELECT REFERENCE*") 'REF)
    ((or (wcmatch s "*NESTING LEVEL*") (and (wcmatch s "*OK*") (wcmatch s "*NEXT*"))) 'NEST)
    ((wcmatch s "*SELECT NESTED*") 'NESTSEL)
    ((and (wcmatch s "*ALL*") (wcmatch s "*NESTED*")) 'METHOD)
    ((wcmatch s "*ATTRIBUTE*") 'ATT)
    ((and (wcmatch s "*YES*") (wcmatch s "*NO*")) 'YESNO)
    (T nil)
  )
)

;; Global: plain-language attempt log of the last CadSetup:IbRunRefEdit call ("\n"-separated)
(setq *CadSetup:IbLastAttemptTrace* nil)

;; Helper: Verified, prompt-driven native -REFEDIT launcher.
;; Drives -REFEDIT with a phase state machine (REF -> NEST -> METHOD -> ATT) that is confirmed by
;; the live .NET prompt tracker when available, and never cancels on a stale LASTPROMPT.
;; Returns T when the target block is open in REFEDIT; otherwise records a narrated attempt log in
;; *CadSetup:IbLastAttemptTrace* (printed later as ONE grouped report, not as scattered errors).
(defun CadSetup:IbRunRefEdit ( targetEnt pt nextCount hasAtt targetRefEnt targetBlkName ptCandidates
                               / *error* tryOnce oldCmd oldExp oldOs oldNomutt oldPickFirst
                                 reqNext candPts ok allTraces zoomed probeNext tracker idx )
  (defun *error* (msg)
    (if zoomed       (vl-catch-all-apply 'command (list "_.ZOOM" "_P")))
    (if oldPickFirst (setvar "PICKFIRST" oldPickFirst))
    (if oldNomutt    (setvar "NOMUTT" oldNomutt))
    (if oldOs        (setvar "OSMODE" oldOs))
    (if oldExp       (setvar "EXPERT" oldExp))
    (if oldCmd       (setvar "CMDECHO" oldCmd))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[IB] RefEdit driver error: " msg))
    )
    (princ)
  )

  ;; One -REFEDIT attempt. mode: "PT" (pick point) or "LIST" (entity + pick point).
  (defun tryOnce ( mode curPt effNext doZoom label / steps maxSteps remNext refSent oldSize
                   probedAfterZoom activeRefName st lastSeq live liveKind kind lpKind lp phase
                   reachedNest reason outcome )
    (setq remNext  (if effNext effNext 0)
          steps    0
          refSent  nil
          zoomed   nil
          phase    'REF
          reachedNest nil
          reason   nil
          outcome  nil)

    (if (and doZoom curPt)
      (progn
        (setq oldSize (getvar "VIEWSIZE"))
        (command "_.ZOOM" "_C" curPt (max 0.25 (* 0.015 oldSize)))
        (setq zoomed T)
        ;; Re-probe with (nentselp curPt) after zooming so remNext is exact for this view
        (if (> reqNext 0)
          (progn
            (setq probedAfterZoom (CadSetup:IbProbeNentsel curPt targetEnt targetRefEnt))
            (if probedAfterZoom
              (setq remNext probedAfterZoom)
            )
          )
        )
      )
    )

    (setq maxSteps (+ 12 remNext)
          st       (CadSetup:IbPromptState)
          lastSeq  (if st (car st)))

    (cond
      ((and (= mode "LIST") targetEnt curPt) (setq refSent T) (command "_.-refedit" (list targetEnt curPt)))
      (curPt                                 (setq refSent T) (command "_.-refedit" curPt))
      (T                                     (command "_.-refedit"))
    )

    (while (and (> (getvar "CMDACTIVE") 0) (< steps maxSteps) (null outcome))
      (setq steps  (1+ steps)
            st     (CadSetup:IbPromptState)
            live   (and st lastSeq (/= (car st) lastSeq))
            liveKind (if live (CadSetup:IbClassifyPrompt (caddr st)))
            lp     (cond ((getvar "LASTPROMPT")) (""))
            lpKind (CadSetup:IbClassifyPrompt lp))
      (if st (setq lastSeq (car st)))

      ;; Decide which prompt AutoCAD is waiting at
      (setq kind
        (cond
          ;; Live tracker saw a brand-new prompt: trust it completely
          (liveKind liveKind)
          (live 'OTHER)
          ;; No fresh tracker info: explicit error text right after our pick = rejected
          ((and (eq phase 'REF) refSent (eq lpKind 'ERR)) 'ERR)
          ;; LASTPROMPT clearly shows a later -REFEDIT prompt: use it
          ((member lpKind '(METHOD ATT YESNO NESTSEL)) lpKind)
          ;; Otherwise follow the documented -REFEDIT order (stale-proof)
          ((and (eq phase 'REF) (not refSent)) 'REF)
          ((member phase '(REF NEST)) 'NEST)
          ((eq phase 'METHOD) 'METHOD)
          ((eq phase 'ATT) 'ATT)
          (T 'OTHER)
        )
      )

      (cond
        ((eq kind 'REF)
         (if refSent
           ;; Live re-prompt for a reference = AutoCAD refused our pick
           (progn
             (setq outcome 'REJECTED
                   reason  (if (eq lpKind 'ERR) lp nil))
             (command)
           )
           (progn
             (setq refSent T)
             (cond
               ((and (= mode "LIST") targetEnt curPt) (command (list targetEnt curPt)))
               (curPt                                 (command curPt))
               (T (setq outcome 'REJECTED) (command))
             )
           )
         )
        )
        ((eq kind 'ERR)
         (setq outcome 'REJECTED
               reason  lp)
         (command)
        )
        ((eq kind 'NEST)
         (setq reachedNest T
               phase       'NEST)
         (if (> remNext 0)
           (progn (setq remNext (1- remNext)) (command "_Next"))
           (progn (setq phase 'METHOD) (command "_Ok"))
         )
        )
        ((eq kind 'METHOD)
         (setq phase 'ATT)
         (command "_All")
        )
        ((eq kind 'ATT)
         (setq phase 'DONE)
         (command (if (and hasAtt (> hasAtt 0)) "_Yes" "_No"))
        )
        ((eq kind 'YESNO)
         (command "_Yes")
        )
        ((eq kind 'NESTSEL)
         (command "")
        )
        (T
         (command "")
        )
      )
    )

    ;; Never leave a half-answered -REFEDIT running
    (if (> (getvar "CMDACTIVE") 0)
      (progn
        (if (null outcome) (setq outcome 'TIMEOUT))
        (command)
      )
    )

    (if zoomed
      (progn
        (setq zoomed nil)
        (command "_.ZOOM" "_P")
      )
    )

    (setq activeRefName (getvar "REFEDITNAME"))
    (cond
      ((= activeRefName "")
       (setq allTraces
         (cons
           (strcat label " -> "
             (cond
               ((eq outcome 'REJECTED)
                (strcat "AutoCAD rejected the pick"
                        (if (and reason (/= reason ""))
                          (strcat ": \"" (vl-string-trim " \t\r\n" reason) "\"")
                          " (AutoCAD gave no reason)")))
               ((eq outcome 'TIMEOUT)
                "-REFEDIT kept asking unexpected questions; cancelled safely")
               (reachedNest
                "reached the nesting prompt but AutoCAD did not start the edit session")
               (T
                "-REFEDIT ended without opening anything")
             )
           )
           allTraces))
       nil
      )
      ((CadSetup:IbNameMatches activeRefName targetBlkName)
       T
      )
      (T
       ;; Opened the wrong nesting level (e.g. parent instead of child): discard and retry
       (setq allTraces
         (cons (strcat label " -> opened wrong block \"" activeRefName "\" instead of \""
                       (cond (targetBlkName) ("")) "\" (discarded automatically)")
               allTraces))
       (CadSetup:IbCancelWrongRefedit)
       nil
      )
    )
  )

  (setq oldCmd       (getvar "CMDECHO")
        oldExp       (getvar "EXPERT")
        oldOs        (getvar "OSMODE")
        oldNomutt    (getvar "NOMUTT")
        oldPickFirst (getvar "PICKFIRST")
        reqNext      (if nextCount nextCount 0)
        tracker      (fboundp 'CadSetup:NetIbPromptState)
        candPts      (cond
                       ((and ptCandidates (listp ptCandidates)) ptCandidates)
                       (pt (list pt))
                       (T nil)))

  ;; Ensure AutoCAD locks non-working objects and dims background visibly
  (vl-catch-all-apply 'vl-registry-write
    (list
      (strcat "HKEY_CURRENT_USER\\" (vlax-product-key) "\\Profiles\\" (getvar "CPROFILE") "\\Dialogs\\RefeditDialog")
      "LockObjects"
      "1"))
  (if (or (null (getvar "XFADECTL")) (<= (getvar "XFADECTL") 0))
    (setvar "XFADECTL" 50)
  )

  (sssetfirst nil nil)
  (setvar "EXPERT" 5)
  (setvar "OSMODE" 0)
  (if tracker
    ;; Live tracker reads prompts directly: keep the command line clean (no echo / native noise)
    (progn (setvar "CMDECHO" 0) (setvar "NOMUTT" 1))
    ;; Pure LISP: LASTPROMPT is the only prompt source, so keep echo on
    (progn (setvar "CMDECHO" 1) (setvar "NOMUTT" 0))
  )

  (setq ok        nil
        allTraces nil
        *CadSetup:IbLastAttemptTrace* nil)

  (if (= reqNext 0)
    ;; Root Level (0 _Nexts): open outermost reference directly.
    ;; Pick point first (what -REFEDIT expects); entity+point second; then zoomed retries.
    (progn
      (setq idx 0)
      (foreach candPt candPts
        (setq idx (1+ idx))
        (if (and (not ok) (<= idx 3))
          (setq ok (tryOnce "PT" candPt 0 nil (strcat "Pick point #" (itoa idx))))
        )
      )
      (if (and (not ok) targetEnt (car candPts))
        (setq ok (tryOnce "LIST" (car candPts) 0 nil "Pick point #1 + entity"))
      )
      (setq idx 0)
      (foreach candPt candPts
        (setq idx (1+ idx))
        (if (and (not ok) (<= idx 2))
          (setq ok (tryOnce "PT" candPt 0 T (strcat "Zoomed-in pick point #" (itoa idx))))
        )
      )
    )
    ;; Nested Level (> 0 _Nexts): probe candidate points with (nentselp) & verify targetBlkName
    (progn
      ;; Pass 1: candidate points that already hit targetRefEnt in the current view
      (setq idx 0)
      (foreach candPt candPts
        (setq idx (1+ idx))
        (if (not ok)
          (progn
            (setq probeNext (CadSetup:IbProbeNentsel candPt targetEnt targetRefEnt))
            (if (and probeNext (> probeNext 0))
              (progn
                (setq ok (tryOnce "PT" candPt probeNext nil (strcat "Pick point #" (itoa idx))))
                (if (not ok)
                  (setq ok (tryOnce "LIST" candPt probeNext nil (strcat "Pick point #" (itoa idx) " + entity")))
                )
              )
            )
          )
        )
      )
      ;; Pass 2: zoom tightly onto each candidate point, re-probe, open -REFEDIT, restore view
      (setq idx 0)
      (foreach candPt candPts
        (setq idx (1+ idx))
        (if (not ok)
          (progn
            (setq ok (tryOnce "PT" candPt reqNext T (strcat "Zoomed-in pick point #" (itoa idx))))
            (if (not ok)
              (setq ok (tryOnce "LIST" candPt reqNext T (strcat "Zoomed-in pick point #" (itoa idx) " + entity")))
            )
          )
        )
      )
    )
  )

  (if (and (not ok) (null candPts))
    (setq allTraces (cons "No pickable point could be computed on the block (it may be empty, off-screen or on hidden layers)" allTraces))
  )

  (setvar "PICKFIRST" oldPickFirst)
  (setvar "NOMUTT" oldNomutt)
  (setvar "OSMODE" oldOs)
  (setvar "EXPERT" oldExp)
  (setvar "CMDECHO" oldCmd)

  (if (and (not ok) allTraces)
    (setq *CadSetup:IbLastAttemptTrace*
      (substr
        (apply 'strcat (mapcar '(lambda (s) (strcat "\n" s)) (reverse allTraces)))
        2))
  )
  ok
)

;; Helper: Print a grouped, narrated report for the pure-LISP path (no .NET engine loaded)
(defun CadSetup:IbPrintLispFailure ( blkName / lines )
  (princ "\n------------------------------------------------------------")
  (princ (strcat "\n[IB] Could not open \"" (cond (blkName) ("?")) "\" for in-place editing (AutoCAD -REFEDIT)."))
  (if *CadSetup:IbLastAttemptTrace*
    (progn
      (princ "\n  What was tried:")
      (setq lines 0)
      (foreach s (CadSetup:IbSplitLines *CadSetup:IbLastAttemptTrace*)
        (setq lines (1+ lines))
        (princ (strcat "\n    " (itoa lines) ". " s))
      )
    )
  )
  (princ (strcat "\n  Next: "
                 (if (and blkName (not (wcmatch blkName "*|*")))
                   (strcat "Opening \"" blkName "\" in the Block Editor instead (BCLOSE to save & return).")
                   "Blocks from an Xref can only be edited in the Xref file: use XOPEN.")))
  (princ "\n------------------------------------------------------------")
  (princ)
)

;; Helper: Split a "\n"-separated string into a list of non-empty lines
(defun CadSetup:IbSplitLines ( str / pos out )
  (while (setq pos (vl-string-search "\n" str))
    (if (> pos 0) (setq out (cons (substr str 1 pos) out)))
    (setq str (substr str (+ pos 2)))
  )
  (if (/= str "") (setq out (cons str out)))
  (reverse out)
)

;; Helper: Open a local block definition in the Block Editor (BLOCKEDITLOCK temporarily off)
(defun CadSetup:IbOpenBedit ( blkName / oldBlkLock )
  (if (and blkName (/= blkName "") (tblsearch "BLOCK" blkName))
    (progn
      (setq oldBlkLock (getvar "BLOCKEDITLOCK"))
      (setvar "BLOCKEDITLOCK" 0)
      (command "._BEDIT" blkName)
      (if oldBlkLock (setvar "BLOCKEDITLOCK" oldBlkLock))
    )
  )
  (= (getvar "BLOCKEDITOR") 1)
)

;; Helper: Execute -REFEDIT open from NetRefIb tuple:
;; (verb rootHandle ptUcs nextCount hasAtt targetName rehide breadcrumb level targetRefHandle pt1 pt2 ...)
(defun CadSetup:RefIbOpenFromParams ( res quiet / hnd target ptUcs nextCount hasAtt blkName rehide
                                                  targetRefHnd targetRefEnt ptCandidates tail ok afterRes )
  (if (and res (listp res)
           (or (= (car res) "OPEN_REFEDIT") (= (car res) "REOPEN")))
    (progn
      (setq hnd          (cadr res)
            ptUcs        (caddr res)
            nextCount    (cadddr res)
            hasAtt       (nth 4 res)
            blkName      (nth 5 res)
            rehide       (nth 6 res)
            targetRefHnd (nth 9 res)
            target       (if (and hnd (/= hnd "")) (handent hnd) nil)
            targetRefEnt (if (and targetRefHnd (/= targetRefHnd "")) (handent targetRefHnd) target)
            tail         (cdr (cdr (cdr (cdr (cdr (cdr (cdr (cdr (cdr (cdr res)))))))))))
      (setq ptCandidates nil)
      (foreach p tail
        (if (and p (listp p))
          (setq ptCandidates (append ptCandidates (list p)))
        )
      )
      (if (and (null ptCandidates) ptUcs)
        (setq ptCandidates (list ptUcs))
      )

      (setq ok (CadSetup:IbRunRefEdit target ptUcs nextCount hasAtt targetRefEnt blkName ptCandidates))
      (setq afterRes (if (fboundp 'CadSetup:NetRefIbAfterOpen)
                       (if ok
                         (CadSetup:NetRefIbAfterOpen 1)
                         ;; Failure: hand the attempt log to .NET for ONE grouped report.
                         ;; Block Editor fallback only for user-initiated opens (not quiet step-backs).
                         (CadSetup:NetRefIbAfterOpen 0
                                                     (cond (*CadSetup:IbLastAttemptTrace*) (""))
                                                     (if quiet 0 1)))
                       nil))
      (if (and ok rehide)
        (CadSetup:IbApplyHideRest)
      )
      (cond
        ;; -REFEDIT refused the block: print ONE grouped report, then open it in the Block Editor
        ((and afterRes (listp afterRes) (= (car afterRes) "FALLBACK_BEDIT"))
         (if (and (cadr afterRes) (/= (cadr afterRes) ""))
           (princ (strcat "\n" (vl-string-left-trim "\r\n" (cadr afterRes))))
         )
         (CadSetup:IbOpenBedit (caddr afterRes))
         (setq ok (= (getvar "BLOCKEDITOR") 1))
         (if (not ok)
           (princ (strcat "\n[IB] Block Editor could not open \"" (cond ((caddr afterRes)) ("?")) "\" either."))
         )
        )
        ;; Failure reports are always shown; success banners only when not quiet
        ((and afterRes (listp afterRes) (cadr afterRes) (/= (cadr afterRes) "")
              (or (not quiet) (= (car afterRes) "ERR")))
         (princ (strcat "\n" (vl-string-left-trim "\r\n" (cadr afterRes))))
        )
        ((and (not ok) (not (fboundp 'CadSetup:NetRefIbAfterOpen)))
         (CadSetup:IbPrintLispFailure blkName)
         (if (and blkName (not (wcmatch blkName "*|*")))
           (setq ok (CadSetup:IbOpenBedit blkName))
         )
        )
      )
      ok
    )
    (progn
      (if (and res (listp res) (= (car res) "ERR") (cadr res))
        (princ (strcat "\n" (cadr res)))
      )
      nil
    )
  )
)

;; Helper: Dispatch structured instruction list returned by RefEditIbEngine
(defun CadSetup:RefIbDispatchResult ( res / code a1 oldBlkLock )
  (if (and res (listp res))
    (progn
      (setq code (car res)
            a1   (cadr res))
      (cond
        ((or (= code "OPEN_REFEDIT") (= code "REOPEN"))
         (CadSetup:RefIbOpenFromParams res nil)
        )
        ((= code "CLOSE_TO_DRILL")
         (if (CadSetup:IbCloseActiveRefedit)
           (if (fboundp 'CadSetup:NetRefIbResolvePending)
             (CadSetup:RefIbOpenFromParams (CadSetup:NetRefIbResolvePending) nil)
           )
           (princ "\n[IB] Failed to save current level before drilling inward.")
         )
        )
        ((= code "CLOSE_TO_SWITCH")
         (if (CadSetup:IbCloseActiveRefedit)
           (if (fboundp 'CadSetup:NetRefIbResolvePending)
             (CadSetup:RefIbOpenFromParams (CadSetup:NetRefIbResolvePending) nil)
           )
           (princ "\n[IB] Failed to save current level before switching blocks.")
         )
        )
        ((= code "CLOSE_TO_BEDIT")
         (if (CadSetup:IbCloseActiveRefedit)
           (progn
             (setq oldBlkLock (getvar "BLOCKEDITLOCK"))
             (setvar "BLOCKEDITLOCK" 0)
             (command "._BEDIT" a1)
             (if oldBlkLock (setvar "BLOCKEDITLOCK" oldBlkLock))
           )
           (princ "\n[IB] Failed to save current level before opening BEDIT.")
         )
        )
        ((= code "CLOSE_TO_XOPEN")
         (if (CadSetup:IbCloseActiveRefedit)
           (progn
             (if (fboundp 'CadSetup:NetRefIbAfterCloseOne)
               (CadSetup:NetRefIbAfterCloseOne)
             )
             (if (and a1 (/= a1 ""))
               (command "._XOPEN" a1)
             )
           )
         )
        )
        ((= code "BEDIT")
         (setq oldBlkLock (getvar "BLOCKEDITLOCK"))
         (setvar "BLOCKEDITLOCK" 0)
         (if (and a1 (/= a1 ""))
           (command "._BEDIT" a1)
           (command "._BEDIT")
         )
         (if oldBlkLock (setvar "BLOCKEDITLOCK" oldBlkLock))
        )
        ((= code "XOPEN")
         (if (and a1 (/= a1 ""))
           (command "._XOPEN" a1)
         )
        )
        ((= code "OK")
         (if a1 (princ a1))
        )
        ((= code "ERR")
         (if a1 (princ (strcat "\n" (vl-string-left-trim "\r\n" a1))))
        )
        ((= code "NOOP")
         nil
        )
      )
    )
  )
)

;; Pure-LISP emergency fallback if DotNet_IsolateBlock.cs is not loaded
(defun CadSetup:IbFallbackLisp ( / *error* GetGeomPt GetBlkName IsDynamicBlk wasInRefedit ss ent d cols rows
                                   hnd bname isDyn pt sel target oldCmd oldBlkLock )
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[IB] Error: " msg))
    )
    (princ)
  )

  (defun IsDynamicBlk (e / obj)
    (if (and e (entget e) (= (cdr (assoc 0 (entget e))) "INSERT"))
      (progn
        (setq obj (vlax-ename->vla-object e))
        (and (vlax-property-available-p obj 'IsDynamicBlock)
             (= (vla-get-IsDynamicBlock obj) :vlax-true))
      )
    )
  )

  (defun GetBlkName (e / obj)
    (setq obj (vlax-ename->vla-object e))
    (if (vlax-property-available-p obj 'EffectiveName)
      (vla-get-EffectiveName obj)
      (vla-get-Name obj)
    )
  )

  (defun GetGeomPt (insEnt / insData bName b0 dxf10 dxf210 dxf41 dxf42 dxf43 dxf50
                             blkDef subEnt subType pStart pEnd midParam ptLocal
                             c s x1 y1 z1 vx vy vz pWCS minPt maxPt)
    (setq insData (entget insEnt)
          bName   (cdr (assoc 2 insData))
          dxf10   (cdr (assoc 10 insData))
          dxf210  (cdr (assoc 210 insData))
          dxf41   (cdr (assoc 41 insData))
          dxf42   (cdr (assoc 42 insData))
          dxf43   (cdr (assoc 43 insData))
          dxf50   (cdr (assoc 50 insData))
          blkDef  (tblobjname "BLOCK" bName)
          b0      (cdr (assoc 10 (entget blkDef)))
          subEnt  (entnext blkDef))
    (while (and subEnt (not ptLocal))
      (setq subType (cdr (assoc 0 (entget subEnt))))
      (if (and (not (member subType '("ATTDEF" "SEQEND")))
               (/= (cdr (assoc 60 (entget subEnt))) 1))
        (if (and (not (vl-catch-all-error-p
                        (setq pStart (vl-catch-all-apply 'vlax-curve-getStartParam (list subEnt)))))
                 (not (vl-catch-all-error-p
                        (setq pEnd (vl-catch-all-apply 'vlax-curve-getEndParam (list subEnt)))))
                 pStart pEnd)
          (progn
            (setq midParam (if (wcmatch subType "*POLYLINE")
                             (+ pStart (min 0.5 (* 0.5 (- pEnd pStart))))
                             (* 0.5 (+ pStart pEnd))))
            (setq ptLocal (vl-catch-all-apply 'vlax-curve-getPointAtParam (list subEnt midParam)))
            (if (vl-catch-all-error-p ptLocal) (setq ptLocal nil))
          )
        )
      )
      (setq subEnt (entnext subEnt))
    )
    (if ptLocal
      (progn
        (setq ptLocal (mapcar '- ptLocal b0)
              x1 (* (car ptLocal) dxf41) y1 (* (cadr ptLocal) dxf42) z1 (* (caddr ptLocal) dxf43)
              c (cos dxf50) s (sin dxf50)
              vx (- (* x1 c) (* y1 s)) vy (+ (* x1 s) (* y1 c)) vz z1
              pWCS (trans (mapcar '+ dxf10 (list vx vy vz)) dxf210 0))
        (trans pWCS 0 1)
      )
      (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-getboundingbox (list (vlax-ename->vla-object insEnt) 'minPt 'maxPt))))
        (trans (mapcar '(lambda (a b) (* 0.5 (+ a b))) (vlax-safearray->list minPt) (vlax-safearray->list maxPt)) 0 1)
        (trans dxf10 dxf210 1)
      )
    )
  )

  (setq oldCmd (getvar "CMDECHO"))
  (cond
    ((setq ss (ssget "_I" '((0 . "INSERT"))))
     (setq ent (ssname ss 0)
           pt  (GetGeomPt ent))
    )
    ((setq sel (entsel "\n[IB] Select block or Xref to isolate: "))
     (if (= (cdr (assoc 0 (entget (car sel)))) "INSERT")
       (setq ent (car sel)
             pt  (cadr sel))
       (princ "\n[IB] Selected object is not a block or Xref.")
     )
    )
  )

  (if ent
    (progn
      (setq d     (entget ent)
            hnd   (cdr (assoc 5 d))
            cols  (cdr (assoc 70 d))
            rows  (cdr (assoc 71 d))
            bname (GetBlkName ent)
            isDyn (IsDynamicBlk ent))
      (setq wasInRefedit (/= (getvar "REFEDITNAME") ""))
      (if wasInRefedit (CadSetup:IbCloseActiveRefedit))
      (if (or isDyn (and cols (> cols 1)) (and rows (> rows 1)))
        (progn
          (setq oldBlkLock (getvar "BLOCKEDITLOCK"))
          (setvar "BLOCKEDITLOCK" 0)
          (command "._BEDIT" bname)
          (if oldBlkLock (setvar "BLOCKEDITLOCK" oldBlkLock))
        )
        (if (not (if (and hnd (setq target (handent hnd)) (entget target))
                   (CadSetup:IbRunRefEdit target pt 0 0 target bname (if pt (list pt) nil))
                   (CadSetup:IbRunRefEdit nil pt 1 0 nil bname (if pt (list pt) nil))))
          (progn
            (CadSetup:IbPrintLispFailure bname)
            (if (and (not (wcmatch bname "*|*"))
                     (not (CadSetup:IbOpenBedit bname)))
              (princ (strcat "\n[IB] Block Editor could not open \"" bname "\" either."))
            )
          )
        )
      )
    )
  )
  (if oldCmd (setvar "CMDECHO" oldCmd))
  (princ)
)

;; IB : Isolate Block — Native -REFEDIT-orchestrated SketchUp-style component editor
(defun c:IB ( / *error* oldCmd res )
  (vl-load-com)
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[IB] Error: " msg))
    )
    (princ)
  )

  (setq oldCmd (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  (if (fboundp 'CadSetup:NetRefIbEnter)
    (progn
      (setq res (CadSetup:NetRefIbEnter))
      (CadSetup:RefIbDispatchResult res)
    )
    (CadSetup:IbFallbackLisp)
  )

  (setvar "CMDECHO" oldCmd)
  (princ)
)

;; IB-RESUME : Internal idle callback to resume suspended -REFEDIT stack after manual BCLOSE
(defun c:IB-RESUME ( / *error* oldCmd res )
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (princ)
  )
  (setq oldCmd (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (if (and (fboundp 'CadSetup:NetRefIbResumeBedit)
           (= (getvar "REFEDITNAME") "")
           (/= (getvar "BLOCKEDITOR") 1)
           (setq res (CadSetup:NetRefIbResumeBedit)))
    (CadSetup:RefIbOpenFromParams res nil)
  )
  (setvar "CMDECHO" oldCmd)
  (princ)
)

;; IBD : Discard edits in active IB level and step back 1 level
(defun c:IBD ( / *error* oldCmd discRes )
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[IBD] Error: " msg))
    )
    (princ)
  )

  (setq oldCmd (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  (if (/= (getvar "REFEDITNAME") "")
    (if (CadSetup:IbDiscardActiveRefedit)
      (if (and (fboundp 'CadSetup:NetRefIbAfterDiscard)
               (setq discRes (CadSetup:NetRefIbAfterDiscard)))
        (if (= (car discRes) "REOPEN")
          (if (CadSetup:RefIbOpenFromParams discRes T)
            (princ (strcat "\n[IBD] Discarded changes -> stepped back to \"" (nth 5 discRes) "\" (" (nth 7 discRes) ")."))
            (princ (strcat "\n[IBD] Discarded changes, but failed to reopen parent \"" (nth 5 discRes) "\"."))
          )
          (princ (strcat "\n[IBD] Discarded changes & exited \"" (cadr discRes) "\" to Root."))
        )
        (princ "\n[IBD] Discarded native RefEdit session.")
      )
      (princ "\n[IBD] Failed to discard active RefEdit session.")
    )
    (princ "\n[IBD] No active IB session to discard.")
  )

  (setvar "CMDECHO" oldCmd)
  (princ)
)

;; IBH : Toggle SketchUp-style "Hide Rest of Model" during active IB session
(defun c:IBH ( / *error* oldCmd res )
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (princ)
  )

  (setq oldCmd (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  (if (and (/= (getvar "REFEDITNAME") "")
           (fboundp 'CadSetup:NetRefIbHasStack)
           (CadSetup:NetRefIbHasStack)
           (fboundp 'CadSetup:NetRefIbToggleHideRest))
    (progn
      (setq res (CadSetup:NetRefIbToggleHideRest))
      (if (and res (car res))
        (progn
          (CadSetup:IbApplyHideRest)
          (princ "\n[IBH] Hide Rest of Model: ON.")
        )
        (progn
          (command "_.UNISOLATEOBJECTS")
          (princ "\n[IBH] Hide Rest of Model: OFF.")
        )
      )
    )
    (princ "\n[IBH] No active IB session.")
  )

  (setvar "CMDECHO" oldCmd)
  (princ)
)

;; IBSTATUS : Display current IB nesting stack status
(defun c:IBSTATUS ( / st refName )
  (setq refName (getvar "REFEDITNAME"))
  (cond
    ((and (fboundp 'CadSetup:NetRefIbStatus) (setq st (CadSetup:NetRefIbStatus)))
     (princ (strcat "\n[IB -REFEDIT] Level " (itoa (car st)) ": " (cadr st)
                    " | Hide Rest: " (if (caddr st) "ON" "OFF")
                    (if (cadddr st) " [Suspended in BEDIT]" "")))
    )
    ((and refName (/= refName ""))
     (princ (strcat "\n[IB -REFEDIT] Native RefEdit active: \"" refName "\"."))
    )
    (T
     (princ "\n[IB] At root canvas (no active IB session).")
    )
  )
  (princ)
)

;; Command Aliases for Isolate Block
(defun c:ISOLATEBLOCK  () (c:IB))
(defun c:ISOLATE-BLOCK () (c:IB))
(defun c:REFEDITALL    () (c:IB))
(defun c:REFEDIT-ALL   () (c:IB))
(defun c:IB-DISCARD    () (c:IBD))
(defun c:IB-HIDE       () (c:IBH))


;;; --------------------------------------------------------------------------
;;; 1d. IN-PLACE -REFEDIT-STYLE BLOCK EDITOR (KB, UKB, DKB, KBH, KBF, KBL,
;;;     KBADD, KBREM, KBB, KBSTATUS)
;;; --------------------------------------------------------------------------
;; Workflow (backed by DotNet_KbBlockEdit.cs):
;;   KB       : Explode a static block IN-PLACE right where it sits (supports
;;              any rotation, uniform scale, and mirrored uniform blocks with
;;              zero deformation). Surrounding geometry stays visible, faded
;;              (KBF=ON), and locked (KBL=ON) while OSNAPs still work on walls.
;;              - Inside KB: run KB on a child block to drill in (L1 -> L2 -> L3).
;;              - Inside KB: run KB on a faded outside block to auto-save & switch.
;;   UKB / UN : Inverse-transform working set back to block definition space,
;;              redefine the block (updating all instances), restore the edited
;;              block reference in-place, and step back 1 level (UNA cascades all).
;;   DKB      : Discard current level edits (restores original block untouched)
;;              and step back 1 level.
;;   KBH      : Toggle Hide Rest of Model ON/OFF (default: OFF / visible).
;;   KBF      : Toggle Fade Rest of Model ON/OFF (default: ON  / faded).
;;   KBL      : Toggle Lock Rest of Model ON/OFF (default: ON  / locked).
;;   KBADD    : Pull existing outside objects into the active block (REFSET Add).
;;   KBREM    : Push objects out of the active block into parent/drawing (REFSET Remove).
;;   KBB      : Pick a new base point for the active block (or Reset to original).
;;   KBSTATUS : Display current KB nesting depth, breadcrumb, and toggle states.

;; Helper: Returns T if the active drawing has an open KB editing stack
(defun CadSetup:KbHasStack ()
  (and (fboundp 'CadSetup:NetKbHasStack)
       (CadSetup:NetKbHasStack))
)

;; Helper: Ensure DotNet_KbBlockEdit.cs is loaded; prints actionable message if missing
(defun CadSetup:KbEnsureLoaded (tag)
  (if (fboundp 'CadSetup:NetKbEnter)
    T
    (progn
      (princ (strcat "\n[" tag "] DotNet_KbBlockEdit module is not loaded. Run DNB (or RCS) to build & load it."))
      nil
    )
  )
)

;; Helper: Trigger a silent viewport REGEN safely from LISP (never inside .NET LispFunction or UndoStart)
(defun CadSetup:KbRegenSilent ( / oldCmd )
  (setq oldCmd (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (if (fboundp 'command-s)
    (vl-catch-all-apply 'command-s (list "_.REGEN"))
    (vl-cmdf "_.REGEN")
  )
  (setvar "CMDECHO" oldCmd)
)

;; Helper: Save & pop 1 KB level (shared by UKB, UN, UNA)
;; Returns (T statusMsg), (nil errMsg), or nil when stack is empty.
(defun CadSetup:KbSaveOne ( / *error* oldCmd res )
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[UKB] Error: " msg))
    )
    (princ)
  )

  (if (not (CadSetup:KbHasStack))
    nil
    (progn
      (setq oldCmd (getvar "CMDECHO"))
      (setvar "CMDECHO" 0)
      (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (setq res (CadSetup:NetKbSaveOne))
      (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
      (if (and res (car res))
        (CadSetup:KbRegenSilent)
      )
      (setvar "CMDECHO" oldCmd)
      res
    )
  )
)

;; Helper: Cascade-save all active KB levels (shared by UNA and QS/SV)
;; Returns list of (okFlag statusMsg) pairs, or nil when stack is empty.
(defun CadSetup:KbSaveAll ( / *error* oldCmd res )
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[KB] Error: " msg))
    )
    (princ)
  )

  (if (not (CadSetup:KbHasStack))
    nil
    (progn
      (setq oldCmd (getvar "CMDECHO"))
      (setvar "CMDECHO" 0)
      (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (setq res (CadSetup:NetKbSaveAll))
      (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
      (if res
        (CadSetup:KbRegenSilent)
      )
      (setvar "CMDECHO" oldCmd)
      res
    )
  )
)

;; Helper: Discard & pop 1 KB level (shared by DKB)
;; Returns (T statusMsg), (nil errMsg), or nil when stack is empty.
(defun CadSetup:KbDiscardOne ( / *error* oldCmd res )
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[DKB] Error: " msg))
    )
    (princ)
  )

  (if (not (CadSetup:KbHasStack))
    nil
    (progn
      (setq oldCmd (getvar "CMDECHO"))
      (setvar "CMDECHO" 0)
      (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (setq res (CadSetup:NetKbDiscardOne))
      (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
      (if (and res (car res))
        (CadSetup:KbRegenSilent)
      )
      (setvar "CMDECHO" oldCmd)
      res
    )
  )
)

;; Helper: Print standard (okFlag msg) response from NetKb* functions
(defun CadSetup:KbPrintResult (tag res)
  (if (and res (listp res) (cadr res) (/= (cadr res) ""))
    (princ (strcat "\n[" tag "] " (vl-string-right-trim "." (cadr res)) "."))
  )
)

;; KB : In-Place -REFEDIT-Style Block Editor (Enter, Drill In, or Switch Block)
(defun c:KB ( / *error* oldCmd ss ent res )
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[KB] Error: " msg))
    )
    (princ)
  )

  (if (CadSetup:KbEnsureLoaded "KB")
    (progn
      (setq oldCmd (getvar "CMDECHO"))
      (setvar "CMDECHO" 0)

      ;; Check PickFirst selection
      (setq ss  (ssget "_I")
            ent nil)
      (cond
        ((and ss (> (sslength ss) 1))
         (sssetfirst nil nil)
         (princ (strcat "\n[KB] Select a single block only (" (itoa (sslength ss)) " objects selected)."))
        )
        (T
         (if ss
           (progn
             (setq ent (ssname ss 0))
             (sssetfirst nil nil)
           )
         )
         (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
         (setq res (if ent
                     (CadSetup:NetKbEnter ent)
                     (CadSetup:NetKbEnter)))
         (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
         (if (and res (car res))
           (CadSetup:KbRegenSilent)
         )
         (CadSetup:KbPrintResult "KB" res)
        )
      )

      (setvar "CMDECHO" oldCmd)
    )
  )
  (princ)
)

;; UKB : Save & redefine top KB block level in-place and step back 1 level
(defun c:UKB ( / res )
  (if (CadSetup:KbEnsureLoaded "UKB")
    (progn
      (setq res (CadSetup:KbSaveOne))
      (if res
        (CadSetup:KbPrintResult "UKB" res)
        (princ "\n[UKB] No active KB session.")
      )
    )
  )
  (princ)
)

;; DKB : Discard top KB block level edits (restore original block untouched) and step back 1 level
(defun c:DKB ( / res )
  (if (CadSetup:KbEnsureLoaded "DKB")
    (progn
      (setq res (CadSetup:KbDiscardOne))
      (if res
        (CadSetup:KbPrintResult "DKB" res)
        (princ "\n[DKB] No active KB session.")
      )
    )
  )
  (princ)
)

;; KBH : Toggle Hide Rest of Model ON/OFF during active KB session (default: OFF)
(defun c:KBH ( / res )
  (if (CadSetup:KbEnsureLoaded "KBH")
    (progn
      (setq res (CadSetup:NetKbToggleHide))
      (if (and res (car res)) (CadSetup:KbRegenSilent))
      (CadSetup:KbPrintResult "KBH" res)
    )
  )
  (princ)
)

;; KBF : Toggle Fade Rest of Model ON/OFF during active KB session (default: ON)
(defun c:KBF ( / res )
  (if (CadSetup:KbEnsureLoaded "KBF")
    (progn
      (setq res (CadSetup:NetKbToggleFade))
      (if (and res (car res)) (CadSetup:KbRegenSilent))
      (CadSetup:KbPrintResult "KBF" res)
    )
  )
  (princ)
)

;; KBL : Toggle Lock Rest of Model ON/OFF during active KB session (default: ON)
(defun c:KBL ( / res )
  (if (CadSetup:KbEnsureLoaded "KBL")
    (progn
      (setq res (CadSetup:NetKbToggleLock))
      (if (and res (car res)) (CadSetup:KbRegenSilent))
      (CadSetup:KbPrintResult "KBL" res)
    )
  )
  (princ)
)

;; KBADD : Pull existing outside objects into the active KB block working set (REFSET Add)
(defun c:KBADD ( / res )
  (if (CadSetup:KbEnsureLoaded "KBADD")
    (progn
      (sssetfirst nil nil)
      (setq res (CadSetup:NetKbAdd))
      (if (and res (car res)) (CadSetup:KbRegenSilent))
      (CadSetup:KbPrintResult "KBADD" res)
    )
  )
  (princ)
)

;; KBREM : Push objects out of the active KB block into parent/drawing (REFSET Remove)
(defun c:KBREM ( / res )
  (if (CadSetup:KbEnsureLoaded "KBREM")
    (progn
      (sssetfirst nil nil)
      (setq res (CadSetup:NetKbRemove))
      (if (and res (car res)) (CadSetup:KbRegenSilent))
      (CadSetup:KbPrintResult "KBREM" res)
    )
  )
  (princ)
)

;; KBB : Pick a new base point for the active KB block (or Reset to original)
(defun c:KBB ( / res )
  (if (CadSetup:KbEnsureLoaded "KBB")
    (progn
      (setq res (CadSetup:NetKbSetBase))
      (CadSetup:KbPrintResult "KBB" res)
    )
  )
  (princ)
)

;; KBSTATUS : Display current KB nesting depth, breadcrumb, and visual/lock toggle states
(defun c:KBSTATUS ( / st )
  (if (and (fboundp 'CadSetup:NetKbStatus) (setq st (CadSetup:NetKbStatus)))
    (princ (strcat "\n[KB] Level " (itoa (nth 0 st))
                   ": " (nth 1 st)
                   " (" (itoa (nth 6 st)) " obj, Space: " (nth 2 st) ")"
                   " | Fade: " (if (nth 4 st) "ON" "OFF")
                   " | Lock: " (if (nth 5 st) "ON" "OFF")
                   " | Hide: " (if (nth 3 st) "ON" "OFF")))
    (princ "\n[KB] At root canvas (no active KB session).")
  )
  (princ)
)

;; Command Aliases for KB In-Place Block Editor
(defun c:KBBASE     () (c:KBB))
(defun c:KB-DISCARD () (c:DKB))
(defun c:KB-HIDE    () (c:KBH))
(defun c:KB-FADE    () (c:KBF))
(defun c:KB-LOCK    () (c:KBL))
(defun c:KB-ADD     () (c:KBADD))
(defun c:KB-REM     () (c:KBREM))
(defun c:KB-BASE    () (c:KBB))


;;; --------------------------------------------------------------------------
;;; 2. FAST IN-PLACE BLOCK TRANSFORMS (RB, RBH, RBV)
;;; --------------------------------------------------------------------------

;; Helper: Extract Bounding Box Center using Geometry Helpers
(defun _FastMidPt (obj / bbox insPt)
  (setq bbox (CadSetup:GetBoundingBox obj))
  (if bbox
    (CadSetup:MidPoint (car bbox) (cadr bbox))
    (progn
      (setq insPt (vl-catch-all-apply 'vla-get-InsertionPoint (list obj)))
      (if (and (not (vl-catch-all-error-p insPt)) insPt)
        (vlax-safearray->list (vlax-variant-value insPt))
        nil
      )
    )
  )
)

;; Master Transform Engine
(defun _ExecTransform (mode / *error* echo ss i ent obj mid rot vecH vecV pt2 new-obj res)
  (defun *error* (msg)
    (if echo (setvar 'CMDECHO echo))
    (CadSetup:UndoReset)
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\nError: " msg))
    )
    (princ)
  )

  (setq echo (getvar 'CMDECHO))
  (setvar 'CMDECHO 0)

  (CadSetup:UndoStart)

  ;; Check pre-selection first, fallback to prompt with locked-layer filter
  (setq ss (ssget "_I" '((0 . "INSERT"))))
  (if (not ss)
    (setq ss (ssget "_:L" '((0 . "INSERT"))))
  )

  (if ss
    (repeat (setq i (sslength ss))
      (setq ent (ssname ss (setq i (1- i)))
            obj (vlax-ename->vla-object ent))
      
      (if (setq mid (_FastMidPt obj))
        (cond
          ;; 90-Degree Clockwise Rotation around center
          ((eq mode 'ROTATE)
           (setq res (vl-catch-all-apply 'vla-rotate (list obj (vlax-3d-point mid) (- (/ pi 2.0)))))
           (if (not (vl-catch-all-error-p res))
             (vla-update obj)
           )
          )

          ;; Flip Horizontal: Mirror across block's local vertical axis (flips along original horizontal)
          ((eq mode 'FLIP_H)
           (setq rot (vl-catch-all-apply 'vla-get-Rotation (list obj)))
           (if (or (vl-catch-all-error-p rot) (null rot))
             (setq rot (cdr (assoc 50 (entget ent))))
           )
           (if (null rot) (setq rot 0.0))

           ;; Vector along block's local vertical axis in WCS
           (setq vecV (vl-catch-all-apply 'trans (list (list (- (sin rot)) (cos rot) 0.0) ent 0 1)))
           (if (or (vl-catch-all-error-p vecV) (null vecV))
             (setq vecV (list (- (sin rot)) (cos rot) 0.0))
           )

           (setq pt2 (mapcar '+ mid (mapcar '(lambda (x) (* x 100.0)) vecV)))
           (setq new-obj (vl-catch-all-apply 'vla-mirror (list obj (vlax-3d-point mid) (vlax-3d-point pt2))))
           (if (not (vl-catch-all-error-p new-obj))
             (progn
               (vla-delete obj)
               (vla-update new-obj)
             )
           )
          )

          ;; Flip Vertical: Mirror across block's local horizontal axis (flips along original vertical)
          ((eq mode 'FLIP_V)
           (setq rot (vl-catch-all-apply 'vla-get-Rotation (list obj)))
           (if (or (vl-catch-all-error-p rot) (null rot))
             (setq rot (cdr (assoc 50 (entget ent))))
           )
           (if (null rot) (setq rot 0.0))

           ;; Vector along block's local horizontal axis in WCS
           (setq vecH (vl-catch-all-apply 'trans (list (list (cos rot) (sin rot) 0.0) ent 0 1)))
           (if (or (vl-catch-all-error-p vecH) (null vecH))
             (setq vecH (list (cos rot) (sin rot) 0.0))
           )

           (setq pt2 (mapcar '+ mid (mapcar '(lambda (x) (* x 100.0)) vecH)))
           (setq new-obj (vl-catch-all-apply 'vla-mirror (list obj (vlax-3d-point mid) (vlax-3d-point pt2))))
           (if (not (vl-catch-all-error-p new-obj))
             (progn
               (vla-delete obj)
               (vla-update new-obj)
             )
           )
          )
        )
      )
    )
  )

  (CadSetup:UndoEnd)
  (setvar 'CMDECHO echo)
  (princ)
)

;; Command Shortcuts (short aliases RH, RV consolidated in 99_Aliases.lsp)
(defun c:RB  () (_ExecTransform 'ROTATE))
(defun c:RBH () (_ExecTransform 'FLIP_H))
(defun c:RBV () (_ExecTransform 'FLIP_V))


;;; --------------------------------------------------------------------------
;;; 2b. RECURSIVE BLOCK EXPLODE (EXPLODE-BLOCKS, XX)
;;; --------------------------------------------------------------------------

;; CadSetup:ExplodeSingleInsert - Attempts to explode one INSERT entity in place.
;; Returns (status children) where status is 'OK or a skip reason symbol.
(defun CadSetup:ExplodeSingleInsert (ent blocks / d obj blkName blkRec layRec cols rows blkDef res sa expEnts lastBefore e)
  (setq d (if ent (entget ent) nil))
  (cond
    ((or (null d) (/= (cdr (assoc 0 d)) "INSERT"))
     (list 'FAILED nil)
    )
    (T
     (setq obj     (vlax-ename->vla-object ent)
           blkName (cdr (assoc 2 d))
           blkRec  (if blkName (tblsearch "BLOCK" blkName) nil)
           layRec  (tblsearch "LAYER" (cdr (assoc 8 d)))
           cols    (cdr (assoc 70 d))
           rows    (cdr (assoc 71 d)))
     (cond
       ((or (and blkRec (= (logand (cdr (assoc 70 blkRec)) 4) 4))
            (and (vlax-property-available-p obj 'IsXref)
                 (= (vla-get-IsXref obj) :vlax-true)))
        (list 'XREF nil)
       )
       ((and layRec (= (logand (cdr (assoc 70 layRec)) 4) 4))
        (list 'LOCKED nil)
       )
       ((or (and cols (> cols 1)) (and rows (> rows 1)))
        (list 'MINSERT nil)
       )
       ((and blocks blkName
             (not (vl-catch-all-error-p (setq blkDef (vl-catch-all-apply 'vla-Item (list blocks blkName)))))
             (vlax-property-available-p blkDef 'Explodable)
             (= (vla-get-Explodable blkDef) :vlax-false))
        (list 'UNEXPLODABLE nil)
       )
       (T
        (setq res (vl-catch-all-apply 'vla-Explode (list obj)))
        (if (not (vl-catch-all-error-p res))
          (progn
            (setq sa (vlax-variant-value res))
            (if (and (= (type sa) 'SAFEARRAY)
                     (>= (vlax-safearray-get-u-bound sa 1) (vlax-safearray-get-l-bound sa 1)))
              (setq expEnts (mapcar 'vlax-vla-object->ename (vlax-safearray->list sa)))
              (setq expEnts nil)
            )
            (vl-catch-all-apply 'vla-Delete (list obj))
            (if (or (null (entget ent)) (vlax-erased-p obj))
              (list 'OK expEnts)
              (list 'FAILED nil)
            )
          )
          ;; Fallback for blocks ActiveX cannot explode directly (e.g. non-uniform scale)
          (progn
            (setq lastBefore (entlast))
            (vl-cmdf "_.EXPLODE" ent)
            (if (> (getvar 'cmdactive) 0) (vl-cmdf ""))
            (if (or (null (entget ent)) (vlax-erased-p obj))
              (progn
                (setq expEnts nil
                      e (if lastBefore (entnext lastBefore) (entnext)))
                (while e
                  (setq expEnts (cons e expEnts)
                        e (entnext e))
                )
                (list 'OK (reverse expEnts))
              )
              (list 'FAILED nil)
            )
          )
        )
       )
     )
    )
  )
)

;; EXPLODE-BLOCKS (XX) : Recursively explode blocks in selection until no blocks remain
(defun c:EXPLODE-BLOCKS ( / *error* oldCmd oldExpl ss i ent queue nextQueue doc blocks
                            explodedCount levels passExploded res status children child cd
                            skipXref skipLocked skipMinsert skipUnexplodable skipOther
                            skipParts skipStr )
  (defun *error* (msg)
    (if oldExpl (setvar 'explmode oldExpl))
    (if oldCmd (setvar 'cmdecho oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[XX] Error: " msg))
    )
    (princ)
  )

  (setq oldCmd  (getvar 'cmdecho)
        oldExpl (getvar 'explmode))
  (setvar 'cmdecho 0)
  (if oldExpl (setvar 'explmode 1))

  (setq ss (ssget "_I"))
  (if (not ss)
    (progn
      (princ "\nSelect blocks to explode until no blocks remain [XX]: ")
      (setq ss (ssget))
    )
  )

  (if ss
    (progn
      (sssetfirst nil nil)
      (setq i 0 queue nil)
      (while (< i (sslength ss))
        (setq ent (ssname ss i))
        (if (= (cdr (assoc 0 (entget ent))) "INSERT")
          (setq queue (cons ent queue))
        )
        (setq i (1+ i))
      )
      (setq queue (reverse queue))

      (if queue
        (progn
          (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))

          (setq doc    (vla-get-activedocument (vlax-get-acad-object))
                blocks (vla-get-blocks doc)
                explodedCount 0
                levels 0
                skipXref 0
                skipLocked 0
                skipMinsert 0
                skipUnexplodable 0
                skipOther 0)

          (while queue
            (setq nextQueue nil
                  passExploded 0)
            (foreach ent queue
              (setq res    (CadSetup:ExplodeSingleInsert ent blocks)
                    status (car res))
              (cond
                ((eq status 'OK)
                 (setq explodedCount (1+ explodedCount)
                       passExploded  (1+ passExploded)
                       children      (cadr res))
                 (foreach child children
                   (if (and child (setq cd (entget child)) (= (cdr (assoc 0 cd)) "INSERT"))
                     (setq nextQueue (cons child nextQueue))
                   )
                 )
                )
                ((eq status 'XREF)         (setq skipXref (1+ skipXref)))
                ((eq status 'LOCKED)       (setq skipLocked (1+ skipLocked)))
                ((eq status 'MINSERT)      (setq skipMinsert (1+ skipMinsert)))
                ((eq status 'UNEXPLODABLE) (setq skipUnexplodable (1+ skipUnexplodable)))
                (T                         (setq skipOther (1+ skipOther)))
              )
            )
            (if (> passExploded 0) (setq levels (1+ levels)))
            (setq queue (reverse nextQueue))
          )

          (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))

          (setq skipParts nil)
          (if (> skipXref 0)         (setq skipParts (cons (strcat (itoa skipXref) " Xref") skipParts)))
          (if (> skipLocked 0)       (setq skipParts (cons (strcat (itoa skipLocked) " locked-layer") skipParts)))
          (if (> skipMinsert 0)      (setq skipParts (cons (strcat (itoa skipMinsert) " MINSERT") skipParts)))
          (if (> skipUnexplodable 0) (setq skipParts (cons (strcat (itoa skipUnexplodable) " non-explodable") skipParts)))
          (if (> skipOther 0)        (setq skipParts (cons (strcat (itoa skipOther) " unexplodable") skipParts)))
          (setq skipParts (reverse skipParts)
                skipStr   "")
          (if skipParts
            (progn
              (setq skipStr (car skipParts))
              (foreach part (cdr skipParts)
                (setq skipStr (strcat skipStr ", " part))
              )
              (setq skipStr (strcat " (Skipped: " skipStr ")"))
            )
          )

          (princ (strcat "\n[XX] Exploded " (itoa explodedCount) " block(s) across "
                         (itoa levels) " level(s)." skipStr))
        )
        (princ "\n[XX] No block(s) found in selection.")
      )
    )
    (princ "\n[XX] No objects selected.")
  )

  (if oldExpl (setvar 'explmode oldExpl))
  (setvar 'cmdecho oldCmd)
  (princ)
)

(defun c:EXPLODEBLOCKS () (c:EXPLODE-BLOCKS))


;;; --------------------------------------------------------------------------
;;; 3. STANDARD JOINERY BLOCK PROCEDURAL ENGINE & PALETTE BRIDGE
;;; --------------------------------------------------------------------------

;; CadSetup:EnsureStandardBlock - Generates standard block on layer "0" with BYBLOCK properties
(defun CadSetup:EnsureStandardBlock (blkName / acadApp doc blocks blkObj bData geom entStr p1 p2 r pList closed ptArr polyObj lObj cObj dbPath)
  ;; Ensure Database/Db_Blocks.lsp is loaded in memory
  (if (or (not (boundp 'CadSetup:GetBlockData)) (null *CadSetup-Standard-Blocks-Data*))
    (if (setq dbPath (if (fboundp 'CadSetup:ResolveRepoFile)
                       (CadSetup:ResolveRepoFile "Database" "Db_Blocks.lsp")
                       (findfile "Db_Blocks.lsp")))
      (load dbPath)
    )
  )

  (setq acadApp (vlax-get-acad-object)
        doc     (vla-get-ActiveDocument acadApp)
        blocks  (vla-get-Blocks doc))

  ;; Check if block exists in drawing
  (setq blkObj (vl-catch-all-apply 'vla-Item (list blocks blkName)))
  (if (or (vl-catch-all-error-p blkObj) (null blkObj))
    ;; Block doesn't exist: create it in drawing database
    (setq blkObj (vl-catch-all-apply 'vla-Add (list blocks (vlax-3d-point '(0.0 0.0 0.0)) blkName)))
  )

  (if (and (not (vl-catch-all-error-p blkObj)) blkObj)
    (progn
      ;; Standard block data lookup
      (setq bData (if (boundp 'CadSetup:GetBlockData) (CadSetup:GetBlockData blkName) nil))
      (if (and bData (setq geom (nth 6 bData)))
        (progn
          ;; Self-healing: If block has 0 entities or fewer than defined, clear and re-populate!
          (if (< (vla-get-Count blkObj) (length geom))
            (progn
              ;; Clear any stale or corrupt entities from earlier runs
              (vlax-for ent blkObj
                (vl-catch-all-apply 'vla-Delete (list ent))
              )

              (foreach elem geom
                (setq entStr (strcase (vl-princ-to-string (car elem))))
                (cond
                  ;; Line primitive
                  ((wcmatch entStr "*LINE*")
                   (setq p1 (cadr elem)
                         p2 (caddr elem))
                   (setq lObj (vl-catch-all-apply 'vla-AddLine
                                (list blkObj
                                      (vlax-3d-point (list (float (car p1)) (float (cadr p1)) 0.0))
                                      (vlax-3d-point (list (float (car p2)) (float (cadr p2)) 0.0)))))
                   (if (and (not (vl-catch-all-error-p lObj)) lObj)
                     (progn
                       (vla-put-Layer lObj "0")
                       (vla-put-Color lObj 0) ; BYBLOCK
                     )
                   )
                  )

                  ;; Circle primitive
                  ((wcmatch entStr "*CIRC*")
                   (setq p1 (cadr elem)
                         r  (caddr elem))
                   (setq cObj (vl-catch-all-apply 'vla-AddCircle
                                (list blkObj
                                      (vlax-3d-point (list (float (car p1)) (float (cadr p1)) 0.0))
                                      (float r))))
                   (if (and (not (vl-catch-all-error-p cObj)) cObj)
                     (progn
                       (vla-put-Layer cObj "0")
                       (vla-put-Color cObj 0) ; BYBLOCK
                     )
                   )
                  )

                  ;; Rectangle primitive
                  ((wcmatch entStr "*RECT*")
                   (setq p1 (cadr elem)
                         p2 (caddr elem))
                   (setq ptArr (vlax-make-safearray vlax-vbDouble '(0 . 7)))
                   (vlax-safearray-fill ptArr
                     (list (float (car p1)) (float (cadr p1))
                           (float (car p2)) (float (cadr p1))
                           (float (car p2)) (float (cadr p2))
                           (float (car p1)) (float (cadr p2))))
                   (setq polyObj (vl-catch-all-apply 'vla-AddLightWeightPolyline (list blkObj ptArr)))
                   (if (vl-catch-all-error-p polyObj)
                     (setq polyObj (vl-catch-all-apply 'vla-AddLightWeightPolyline
                                     (list blkObj (vlax-make-variant ptArr (logior vlax-vbarray vlax-vbDouble))))))
                   (if (and (not (vl-catch-all-error-p polyObj)) polyObj)
                     (progn
                       (vla-put-Closed polyObj :vlax-true)
                       (vla-put-Layer polyObj "0")
                       (vla-put-Color polyObj 0) ; BYBLOCK
                     )
                   )
                  )

                  ;; Closed or open polygon primitive
                  ((wcmatch entStr "*POLY*")
                   (setq pList  (cadr elem)
                         closed (caddr elem))
                   (setq ptArr (vlax-make-safearray vlax-vbDouble (cons 0 (1- (* (length pList) 2)))))
                   (vlax-safearray-fill ptArr (mapcar 'float (apply 'append pList)))
                   (setq polyObj (vl-catch-all-apply 'vla-AddLightWeightPolyline (list blkObj ptArr)))
                   (if (vl-catch-all-error-p polyObj)
                     (setq polyObj (vl-catch-all-apply 'vla-AddLightWeightPolyline
                                     (list blkObj (vlax-make-variant ptArr (logior vlax-vbarray vlax-vbDouble))))))
                   (if (and (not (vl-catch-all-error-p polyObj)) polyObj)
                     (progn
                       (if closed (vla-put-Closed polyObj :vlax-true))
                       (vla-put-Layer polyObj "0")
                       (vla-put-Color polyObj 0) ; BYBLOCK
                     )
                   )
                  )
                )
              )
              (if *CadSetup-Debug*
                (princ (strcat "\n[BL Debug] Populated " (itoa (vla-get-Count blkObj)) " entities in \"" blkName "\"."))
              )
            )
          )
        )
      )
      T
    )
    nil
  )
)

;; CadSetup:InsertBlockInteractive - Interactive placement loop with auto-layer & undo wrapping
(defun CadSetup:InsertBlockInteractive (blkName targetLayer scaleVal rotVal continuousMode smartLayerMode /
                                        *error* oldEcho oldLayer pt loop acadApp acadDoc ms insPt blkRef)
  (defun *error* (msg)
    (if oldEcho  (setvar "CMDECHO" oldEcho))
    (if oldLayer (setvar "CLAYER" oldLayer))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[BL] Error: " msg))
    )
    (princ)
  )

  (setq oldEcho  (getvar "CMDECHO")
        oldLayer (getvar "CLAYER"))
  (setvar "CMDECHO" 0)

  ;; 1. Ensure standard block exists and has geometry in the drawing database (with self-healing)
  (if (boundp 'CadSetup:EnsureStandardBlock)
    (CadSetup:EnsureStandardBlock blkName)
  )

  ;; 2. Ensure target layer exists in drawing if smartLayerMode is active
  (if (and smartLayerMode targetLayer (/= targetLayer "") (/= targetLayer "0"))
    (progn
      (if (boundp 'CadSetup:EnsureLayerFromDb)
        (CadSetup:EnsureLayerFromDb targetLayer)
      )
      (CadSetup:SetCurrentLayerSafe targetLayer)
      (princ (strcat "\n[BL] Target layer: " targetLayer))
    )
  )

  (princ (strcat "\n[BL] Inserting \"" blkName "\" (Scale: " (rtos scaleVal 2 2) ", Rot: " (rtos rotVal 2 1) " deg)..."))
  (if continuousMode
    (princ "\n[BL] Continuous mode active: Click points to place components, press Enter or Esc to finish.")
  )

  (setq acadApp (vlax-get-acad-object)
        acadDoc (vla-get-ActiveDocument acadApp)
        ms      (vla-get-ModelSpace acadDoc))

  (setq loop T)
  (while loop
    (setq pt (getpoint (if continuousMode "\nSpecify insertion point [or Enter to finish]: " "\nSpecify insertion point: ")))
    (if pt
      (progn
        (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
        
        ;; Insert using ActiveX for rock-solid reliability across all UCS, units, and OSNAP
        (setq insPt (vlax-3d-point (trans pt 1 0))) ; Transform picked point from Current UCS to WCS
        (setq blkRef (vl-catch-all-apply 'vla-InsertBlock
                       (list ms insPt blkName (float scaleVal) (float scaleVal) (float scaleVal)
                             (* (float rotVal) (/ pi 180.0)))))
        
        (if (and (not (vl-catch-all-error-p blkRef)) blkRef)
          (progn
            (if (and smartLayerMode targetLayer (/= targetLayer "") (/= targetLayer "0"))
              (vla-put-Layer blkRef targetLayer)
            )
            (vla-Update blkRef)
            ;; Highlight placed entity for immediate visual confirmation
            (vl-catch-all-apply 'redraw (list (vlax-vla-object->ename blkRef) 3))
            (princ (strcat "\n[BL] Placed \"" blkName "\" on layer [" (vla-get-Layer blkRef) "]."))
          )
          ;; Fallback to native command if COM had any issue
          (progn
            (setvar "CMDECHO" 1)
            (command "._-insert" blkName "_non" pt scaleVal scaleVal rotVal)
            (setvar "CMDECHO" 0)
            (princ (strcat "\n[BL] Placed \"" blkName "\" via command."))
          )
        )

        (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
        (if (not continuousMode)
          (setq loop nil)
        )
      )
      (setq loop nil)
    )
  )

  ;; Restore original layer & echo
  (setvar "CLAYER" oldLayer)
  (setvar "CMDECHO" oldEcho)
  (princ (strcat "\n[BL] Finished insertion. Restored active layer to " oldLayer "."))
  (princ)
)


;; CadSetup:OpenBlockPalette - Invokes UI/BLOCK-PALETTE-CTRL.lsp and inserts chosen block
(defun CadSetup:OpenBlockPalette ( / res )
  (if (fboundp 'CadSetup:ShowBlockPaletteDialog)
    (if (setq res (CadSetup:ShowBlockPaletteDialog))
      (CadSetup:InsertBlockInteractive
        (nth 0 res)
        (nth 1 res)
        (nth 2 res)
        (nth 3 res)
        (nth 4 res)
        (nth 5 res)
      )
    )
    (princ "\n[BL] Block Palette UI controller not loaded.")
  )
  (princ)
)

(defun c:BLOCK-PALETTE () (CadSetup:OpenBlockPalette))

(if *CadSetup-Debug*
  (princ "\n[03_Blocks.lsp] BlockInPlace engine (BIP, DB, GB, DSL), UB, GIS/GUN, IB, transforms (RB, RBH, RBV), EXPLODE-BLOCKS & Joinery Palette bridge loaded.")
)
(princ)
