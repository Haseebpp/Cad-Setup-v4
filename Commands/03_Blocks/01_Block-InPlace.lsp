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

;; CUTPASTEBLOCK : Minimal raw CUTBASE + PASTEBLOCK macro at a picked base point
(defun c:CUTPASTEBLOCK ( / ss pt )
  (if (and (setq ss (ssget ":L"))
           (setq pt (getpoint "\nSpecify base point: ")))
    (command "_.CUTBASE" "_non" pt ss "" "_.PASTEBLOCK" "_non" pt)
  )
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


(princ)
