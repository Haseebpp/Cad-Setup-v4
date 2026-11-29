;;; ==========================================================================
;;; Help_Geometry.lsp - Geometric Math, Bounding Boxes & Curve Length Engine
;;; Layer: Helpers (Level 1)
;;; ==========================================================================

(vl-load-com)

;; ===========================================================================
;; BOUNDING BOX CALCULATIONS
;; ===========================================================================

;; CadSetup:GetBoundingBoxDxf - Extracts tight WCS bounding box via DXF group codes
;; Fallback for environments where ActiveX COM automation server is unreachable
(defun CadSetup:GetBoundingBoxDxf (ent / d eType pts p10 p11 r)
  (if (and ent (= (type ent) 'ENAME))
    (progn
      (setq d (entget ent)
            eType (cdr (assoc 0 d)))
      (cond
        ((= eType "LINE")
         (setq p10 (cdr (assoc 10 d))
               p11 (cdr (assoc 11 d)))
         (list (list (min (car p10) (car p11)) (min (cadr p10) (cadr p11)) (min (caddr p10) (caddr p11)))
               (list (max (car p10) (car p11)) (max (cadr p10) (cadr p11)) (max (caddr p10) (caddr p11))))
        )
        ((= eType "LWPOLYLINE")
         (setq pts (mapcar 'cdr (vl-remove-if-not '(lambda (x) (= (car x) 10)) d)))
         (if pts
           (list (list (apply 'min (mapcar 'car pts)) (apply 'min (mapcar 'cadr pts)) 0.0)
                 (list (apply 'max (mapcar 'car pts)) (apply 'max (mapcar 'cadr pts)) 0.0))
         )
        )
        ((= eType "CIRCLE")
         (setq p10 (cdr (assoc 10 d))
               r   (cdr (assoc 40 d)))
         (list (list (- (car p10) r) (- (cadr p10) r) (caddr p10))
               (list (+ (car p10) r) (+ (cadr p10) r) (caddr p10)))
        )
        ((= eType "ARC")
         (setq p10 (cdr (assoc 10 d))
               r   (cdr (assoc 40 d)))
         (list (list (- (car p10) r) (- (cadr p10) r) (caddr p10))
               (list (+ (car p10) r) (+ (cadr p10) r) (caddr p10)))
        )
        ((or (= eType "POINT") (= eType "INSERT") (= eType "TEXT") (= eType "MTEXT"))
         (if (setq p10 (cdr (assoc 10 d)))
           (list p10 p10)
           nil
         )
        )
        (t
         (if (setq p10 (cdr (assoc 10 d)))
           (list p10 p10)
           nil
         )
        )
      )
    )
    nil
  )
)

;; CadSetup:GetBoundingBox - Gets WCS bounding box for a VLA-Object or ENAME
;; Returns ((minX minY minZ) (maxX maxY maxZ)) or nil
(defun CadSetup:GetBoundingBox (obj / minPt maxPt res)
  (cond
    ((and obj (= (type obj) 'VLA-OBJECT))
     (setq res (vl-catch-all-apply 'vla-getboundingbox (list obj 'minPt 'maxPt)))
     (if (not (vl-catch-all-error-p res))
       (list (vlax-safearray->list minPt)
             (vlax-safearray->list maxPt))
       (if (vlax-vla-object->ename obj)
         (CadSetup:GetBoundingBoxDxf (vlax-vla-object->ename obj))
         nil
       )
     )
    )
    ((and obj (= (type obj) 'ENAME))
     (setq res (vl-catch-all-apply 'vlax-ename->vla-object (list obj)))
     (if (and (not (vl-catch-all-error-p res)) res)
       (CadSetup:GetBoundingBox res)
       (CadSetup:GetBoundingBoxDxf obj)
     )
    )
    (t nil)
  )
)

;; CadSetup:GetBoundingBoxUcs - Collective Bounding Box in Current UCS
;; Takes an AutoCAD selection set (PICKSET) and computes the tightest
;; bounding rectangle transformed into the active UCS coordinate frame.
;; Returns ((minX minY minZ) (maxX maxY maxZ)) in UCS or nil.
(defun CadSetup:GetBoundingBoxUcs (ss / i ent obj bbox pMinW pMaxW ptU allUcsX allUcsY)
  (if (and ss (= (type ss) 'PICKSET) (> (sslength ss) 0))
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (setq bbox (if (and (not (vl-catch-all-error-p obj)) obj)
                     (CadSetup:GetBoundingBox obj)
                     (CadSetup:GetBoundingBox ent)))
        (if bbox
          (progn
            (setq pMinW (car bbox)
                  pMaxW (cadr bbox))
            ;; Evaluate all 4 box corners transformed from WCS (0) to Current UCS (1)
            (foreach ptW (list pMinW
                               (list (car pMaxW) (cadr pMinW) (caddr pMinW))
                               pMaxW
                               (list (car pMinW) (cadr pMaxW) (caddr pMinW)))
              (setq ptU (trans ptW 0 1))
              (setq allUcsX (cons (car ptU) allUcsX)
                    allUcsY (cons (cadr ptU) allUcsY))
            )
          )
        )
        (setq i (1+ i))
      )
      (if (and allUcsX allUcsY)
        (list
          (list (apply 'min allUcsX) (apply 'min allUcsY) 0.0)
          (list (apply 'max allUcsX) (apply 'max allUcsY) 0.0)
        )
        nil
      )
    )
    nil
  )
)

;; CadSetup:GetBoundingBoxWcs - Collective Bounding Box in World Coordinates (WCS)
;; Accepts a PICKSET or a list of ENAME / VLA-OBJECTs and computes the tightest
;; overall WCS bounding box: ((minX minY minZ) (maxX maxY maxZ)) or nil.
(defun CadSetup:GetBoundingBoxWcs (items / entList i bbox pMin pMax minZVal maxZVal
                                           minX minY minZ maxX maxY maxZ)
  (setq entList
    (cond
      ((and items (= (type items) 'PICKSET) (> (sslength items) 0))
       (setq i (sslength items) entList nil)
       (while (> i 0)
         (setq i (1- i)
               entList (cons (ssname items i) entList))
       )
       entList
      )
      ((and items (listp items)) items)
      (t nil)
    )
  )
  (foreach ent entList
    (if (setq bbox (CadSetup:GetBoundingBox ent))
      (progn
        (setq pMin    (car bbox)
              pMax    (cadr bbox)
              minZVal (if (caddr pMin) (caddr pMin) 0.0)
              maxZVal (if (caddr pMax) (caddr pMax) 0.0))
        (setq minX (if minX (min minX (car pMin))  (car pMin))
              minY (if minY (min minY (cadr pMin)) (cadr pMin))
              minZ (if minZ (min minZ minZVal)    minZVal)
              maxX (if maxX (max maxX (car pMax))  (car pMax))
              maxY (if maxY (max maxY (cadr pMax)) (cadr pMax))
              maxZ (if maxZ (max maxZ maxZVal)    maxZVal))
      )
    )
  )
  (if minX
    (list (list minX minY minZ) (list maxX maxY maxZ))
    nil
  )
)

;; ===========================================================================
;; CURVE LENGTH INQUIRIES
;; ===========================================================================

;; CadSetup:GetCurveLength - Returns the true length of any curve object
(defun CadSetup:GetCurveLength (obj / endParam len)
  (if (and obj (= (type obj) 'VLA-OBJECT))
    (progn
      (setq endParam (vl-catch-all-apply 'vlax-curve-getendparam (list obj)))
      (if (not (vl-catch-all-error-p endParam))
        (progn
          (setq len (vl-catch-all-apply 'vlax-curve-getdistatparam (list obj endParam)))
          (if (not (vl-catch-all-error-p len)) len 0.0)
        )
        0.0
      )
    )
    0.0
  )
)

;; CadSetup:GetTotalCurveLength - Sums length of all curve objects in selection set
(defun CadSetup:GetTotalCurveLength (ss / i ent obj total len)
  (setq total 0.0)
  (if (and ss (= (type ss) 'PICKSET))
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              obj (vlax-ename->vla-object ent))
        (setq len (CadSetup:GetCurveLength obj))
        (setq total (+ total len))
        (setq i (1+ i))
      )
    )
  )
  total
)

;; ===========================================================================
;; POINT & VECTOR MATH
;; ===========================================================================

;; CadSetup:MidPoint - Returns the geometric midpoint between two points
(defun CadSetup:MidPoint (p1 p2)
  (if (and p1 p2)
    (list
      (/ (+ (car p1)  (car p2))  2.0)
      (/ (+ (cadr p1) (cadr p2)) 2.0)
      (/ (+ (if (caddr p1) (caddr p1) 0.0)
            (if (caddr p2) (caddr p2) 0.0)) 2.0)
    )
    nil
  )
)

;; ===========================================================================
;; ANNOTATIVE SCALE & MULTIPLIER UTILITIES
;; ===========================================================================

;; CadSetup:GetAnnoScaleRatio - Computes modelspace scale multiplier
;; Derives scale factor from CANNOSCALEVALUE (drawing units per paper unit),
;; falling back to DIMSCALE or 1.0.
(defun CadSetup:GetAnnoScaleRatio ( / cVal dimSc )
  (setq cVal (CadSetup:SafeGetVar "CANNOSCALEVALUE" nil))
  (cond
    ((and (numberp cVal) (> cVal 0.0))
     (/ 1.0 cVal))
    ((and (setq dimSc (CadSetup:SafeGetVar "DIMSCALE" nil)) (numberp dimSc) (> dimSc 0.0))
     dimSc)
    (t 1.0)
  )
)

;; CadSetup:GetAnnoScaleName - Returns active annotative scale name string
(defun CadSetup:GetAnnoScaleName ( / scName )
  (setq scName (CadSetup:SafeGetVar "CANNOSCALE" nil))
  (if (and scName (= (type scName) 'STR) (> (strlen scName) 0))
    scName
    "1:1"
  )
)


;; CadSetup:GetScaleListNames - Returns list of registered annotative scale names
(defun CadSetup:GetScaleListNames ( / dict names item ent name )
  (setq dict (dictsearch (namedobjdict) "ACAD_SCALELIST"))
  (if dict
    (foreach item dict
      (if (= (car item) 350)
        (progn
          (setq ent (entget (cdr item)))
          (setq name (cdr (assoc 300 ent)))
          (if (and name (= (type name) 'STR))
            (setq names (cons name names))
          )
        )
      )
    )
  )
  (reverse names)
)

;; CadSetup:FormatScaleNumber - Formats positive numeric scale component cleanly (e.g. 50 -> "50", 2.5 -> "2.5")
(defun CadSetup:FormatScaleNumber (val / s)
  (if (and (numberp val) (> val 0.0))
    (if (equal val (float (fix (+ val 0.5))) 1e-6)
      (itoa (fix (+ val 0.5)))
      (progn
        (setq s (rtos (float val) 2 6))
        (if (vl-string-search "." s)
          (setq s (vl-string-right-trim "." (vl-string-right-trim "0" s)))
        )
        (if (= (substr s 1 1) ".")
          (setq s (strcat "0" s))
        )
        s
      )
    )
    ""
  )
)

;; CadSetup:FindCanonicalScaleName - Returns exact scale name in ACAD_SCALELIST matching scaleName (case-insensitive)
(defun CadSetup:FindCanonicalScaleName (scaleName / names match)
  (if (and scaleName (= (type scaleName) 'STR))
    (progn
      (setq names (CadSetup:GetScaleListNames))
      (foreach n names
        (if (and (not match) (= (strcase n) (strcase scaleName)))
          (setq match n)
        )
      )
      match
    )
    nil
  )
)

;; CadSetup:ScaleExistsP - Fast predicate checking if scale name exists in drawing
(defun CadSetup:ScaleExistsP (scaleName)
  (if (CadSetup:FindCanonicalScaleName scaleName) T nil)
)

;; CadSetup:EnsureAnnoScale - Ensures scale exists in drawing; registers it if missing
;; Returns T if newly registered, nil if it already existed
(defun CadSetup:EnsureAnnoScale (scaleName paperUnits drawingUnits / oldEcho ratioStr colonPos pStr dStr)
  (if (not (CadSetup:ScaleExistsP scaleName))
    (progn
      (setq oldEcho (getvar "CMDECHO"))
      (setvar "CMDECHO" 0)
      (if (and (or (null paperUnits) (null drawingUnits) (and (= paperUnits 1) (= drawingUnits 1)))
               (setq colonPos (vl-string-search ":" scaleName)))
        (progn
          (setq pStr (substr scaleName 1 colonPos)
                dStr (substr scaleName (+ colonPos 2)))
          (setq paperUnits (atof pStr)
                drawingUnits (atof dStr))
        )
      )
      (if (or (null paperUnits) (<= paperUnits 0.0)) (setq paperUnits 1.0))
      (if (or (null drawingUnits) (<= drawingUnits 0.0)) (setq drawingUnits 1.0))
      (setq ratioStr (strcat (CadSetup:FormatScaleNumber paperUnits)
                             ":"
                             (CadSetup:FormatScaleNumber drawingUnits)))
      (command "._-scalelistedit" "_add" scaleName ratioStr "_exit")
      (while (> (getvar "CMDACTIVE") 0)
        (command "_exit")
      )
      (setvar "CMDECHO" oldEcho)
      T
    )
    nil
  )
)

;; CadSetup:SetAnnoScale - Safely applies active annotative scale (CANNOSCALE)
(defun CadSetup:SetAnnoScale (scaleName / res)
  (if (and scaleName (= (type scaleName) 'STR))
    (progn
      (setq res (vl-catch-all-apply 'setvar (list "CANNOSCALE" scaleName)))
      (not (vl-catch-all-error-p res))
    )
    nil
  )
)

;; CadSetup:GetScaleRatioFromList - Resolves paperUnits/drawingUnits ratio for a scale name
;; Reads DXF 140/141 from ACAD_SCALELIST, falling back to parsing "P:D" directly.
(defun CadSetup:GetScaleRatioFromList (scaleName / dict item sEnt sName pUnit dUnit ratio colonPos pVal dVal)
  (if (and scaleName (= (type scaleName) 'STR) (> (strlen scaleName) 0))
    (progn
      (setq dict (dictsearch (namedobjdict) "ACAD_SCALELIST"))
      (if dict
        (foreach item dict
          (if (and (null ratio) (= (car item) 350))
            (progn
              (setq sEnt  (entget (cdr item))
                    sName (cdr (assoc 300 sEnt))
                    pUnit (cdr (assoc 140 sEnt))
                    dUnit (cdr (assoc 141 sEnt)))
              (if (and sName (= (strcase sName) (strcase scaleName))
                       (numberp pUnit) (numberp dUnit) (> pUnit 0.0) (> dUnit 0.0))
                (setq ratio (/ (float pUnit) (float dUnit)))
              )
            )
          )
        )
      )
      (if (and (null ratio) (setq colonPos (vl-string-search ":" scaleName)))
        (progn
          (setq pVal (atof (substr scaleName 1 colonPos))
                dVal (atof (substr scaleName (+ colonPos 2))))
          (if (and (> pVal 0.0) (> dVal 0.0))
            (setq ratio (/ (float pVal) (float dVal)))
          )
        )
      )
      ratio
    )
    nil
  )
)

;; CadSetup:ResizeViewportFrame - Proportionally scales a viewport's Paper Space frame (or clipped boundary)
;; by (newRatio / oldRatio) around its Paper Space center so the same Model Space area remains framed.
;; Returns T if resized, nil otherwise.
(defun CadSetup:ResizeViewportFrame (vpEnt vpObj oldRatio newRatio
                                     / scaleFactor ed clipEnt clipEd clipLay clipObj vpCenter oldW oldH)
  (if (and vpObj (not (vl-catch-all-error-p vpObj))
           (numberp oldRatio) (> oldRatio 1e-9)
           (numberp newRatio) (> newRatio 1e-9))
    (progn
      (setq scaleFactor (/ (float newRatio) (float oldRatio)))
      (if (and (> scaleFactor 1e-6) (not (equal scaleFactor 1.0 1e-6)))
        (progn
          (if (not (and vpEnt (= (type vpEnt) 'ENAME)))
            (setq vpEnt (vl-catch-all-apply 'vlax-vla-object->ename (list vpObj)))
          )
          (setq ed      (if (and vpEnt (not (vl-catch-all-error-p vpEnt)) (= (type vpEnt) 'ENAME))
                          (entget vpEnt)
                          nil)
                clipEnt (if ed (cdr (assoc 340 ed)) nil))
          (if (and clipEnt (= (type clipEnt) 'ENAME) (setq clipEd (entget clipEnt)))
            ;; Clipped/polygonal viewport: scale the linked clipping boundary entity
            (progn
              (setq clipLay (tblsearch "LAYER" (cdr (assoc 8 clipEd))))
              (if (not (and clipLay (= (logand (cdr (assoc 70 clipLay)) 4) 4)))
                (progn
                  (setq clipObj  (vl-catch-all-apply 'vlax-ename->vla-object (list clipEnt))
                        vpCenter (cdr (assoc 10 ed)))
                  (if (and clipObj (not (vl-catch-all-error-p clipObj)) vpCenter)
                    (progn
                      (vl-catch-all-apply 'vla-scaleentity
                        (list clipObj (vlax-3d-point vpCenter) scaleFactor))
                      T
                    )
                    nil
                  )
                )
                nil
              )
            )
            ;; Standard rectangular viewport: scale Width and Height around viewport Center
            (progn
              (setq oldW (vl-catch-all-apply 'vla-get-width (list vpObj))
                    oldH (vl-catch-all-apply 'vla-get-height (list vpObj)))
              (if (and (not (vl-catch-all-error-p oldW)) (numberp oldW) (> oldW 1e-6)
                       (not (vl-catch-all-error-p oldH)) (numberp oldH) (> oldH 1e-6))
                (progn
                  (vl-catch-all-apply 'vla-put-width  (list vpObj (* oldW scaleFactor)))
                  (vl-catch-all-apply 'vla-put-height (list vpObj (* oldH scaleFactor)))
                  T
                )
                nil
              )
            )
          )
        )
        nil
      )
    )
    nil
  )
)

;; CadSetup:SyncViewToAnnoScale - Syncs active Model Space CANNOSCALE or zooms active floating Viewport
;; Inside a floating viewport (TILEMODE=0, CVPORT>1), sets CANNOSCALE and zooms CustomScale to match,
;; optionally resizes the viewport's Paper Space frame proportionally (when resizeFrame is T),
;; and temporarily unlocks/re-locks locked viewports automatically.
;; Returns: 'MODEL | 'VIEWPORT | 'VIEWPORT-RELOCKED | 'PSPACE | nil
(defun CadSetup:SyncViewToAnnoScale (scaleName resizeFrame
                                     / tile cv actVP vpEnt oldRatio lockVal wasLocked ratio zoomErr oldEcho)
  (if (and scaleName (= (type scaleName) 'STR) (> (strlen scaleName) 0))
    (progn
      (setq tile (getvar "TILEMODE")
            cv   (getvar "CVPORT"))
      (cond
        ;; 1. Active floating Layout Viewport (TILEMODE=0, CVPORT>1)
        ((and (= tile 0) (> cv 1))
         (setq actVP     (CadSetup:GetActiveViewportObject)
               ratio     (CadSetup:GetScaleRatioFromList scaleName)
               wasLocked nil
               oldRatio  nil)
         (if actVP
           (progn
             ;; Capture original CustomScale before modifying viewport
             (setq oldRatio (vl-catch-all-apply 'vla-get-customscale (list actVP)))
             (if (or (vl-catch-all-error-p oldRatio) (not (numberp oldRatio)) (<= oldRatio 1e-9))
               (setq oldRatio nil)
             )
             (setq lockVal (vl-catch-all-apply 'vla-get-displaylocked (list actVP)))
             (if (and (not (vl-catch-all-error-p lockVal)) (= lockVal :vlax-true))
               (progn
                 (setq wasLocked T)
                 (vl-catch-all-apply 'vla-put-displaylocked (list actVP :vlax-false))
               )
             )
           )
         )
         ;; Apply annotative scale and zoom viewport to exact custom scale ratio
         (CadSetup:SetAnnoScale scaleName)
         (if (and ratio (> ratio 1e-9))
           (progn
             (if actVP
               (setq zoomErr (vl-catch-all-apply 'vla-put-customscale (list actVP ratio)))
               (setq zoomErr (vl-catch-all-apply 'error (list "no-vp")))
             )
             (if (vl-catch-all-error-p zoomErr)
               (progn
                 (setq oldEcho (getvar "CMDECHO"))
                 (setvar "CMDECHO" 0)
                 (command "_.ZOOM" (strcat (rtos ratio 2 10) "xp"))
                 (setvar "CMDECHO" oldEcho)
               )
             )
             ;; Ensure CANNOSCALE stays synced after CustomScale zoom
             (if (/= (strcase (CadSetup:GetAnnoScaleName)) (strcase scaleName))
               (CadSetup:SetAnnoScale scaleName)
             )
             ;; Proportionally resize active viewport's Paper Space frame if enabled
             (if (and resizeFrame actVP oldRatio)
               (progn
                 (setq vpEnt (vl-catch-all-apply 'vlax-vla-object->ename (list actVP)))
                 (if (vl-catch-all-error-p vpEnt) (setq vpEnt nil))
                 (CadSetup:ResizeViewportFrame vpEnt actVP oldRatio ratio)
                 (vl-catch-all-apply 'vla-update (list actVP))
                 (if (and vpEnt (= (type vpEnt) 'ENAME)) (entupd vpEnt))
               )
             )
           )
         )
         ;; Always restore viewport display lock if it was locked
         (if (and wasLocked actVP)
           (vl-catch-all-apply 'vla-put-displaylocked (list actVP :vlax-true))
         )
         (if wasLocked 'VIEWPORT-RELOCKED 'VIEWPORT)
        )

        ;; 2. Model Space (TILEMODE=1)
        ((= tile 1)
         (if (CadSetup:SetAnnoScale scaleName) 'MODEL nil)
        )

        ;; 3. Paper Space outside viewports (TILEMODE=0, CVPORT=1)
        (t
         (if (CadSetup:SetAnnoScale scaleName) 'PSPACE nil)
        )
      )
    )
    nil
  )
)

;; CadSetup:GetActiveViewportObject - Gets active floating viewport VLA-object
(defun CadSetup:GetActiveViewportObject ( / doc actVP ss )
  (setq doc (if (boundp 'CadSetup:GetDoc)
              (CadSetup:GetDoc)
              (vla-get-activedocument (vlax-get-acad-object))))
  (if (and doc (= (getvar "TILEMODE") 0) (> (getvar "CVPORT") 1))
    (progn
      ;; Primary: ActivePViewport property
      (setq actVP (vl-catch-all-apply 'vla-get-activepviewport (list doc)))
      (if (and (not (vl-catch-all-error-p actVP)) actVP)
        actVP
        ;; Fallback: query viewport matching current layout & CVPORT ID
        (progn
          (setq ss (ssget "_X" (list '(0 . "VIEWPORT")
                                     (cons 410 (getvar "CTAB"))
                                     (cons 69 (getvar "CVPORT")))))
          (if (and ss (> (sslength ss) 0))
            (vlax-ename->vla-object (ssname ss 0))
            nil
          )
        )
      )
    )
    nil
  )
)

;; CadSetup:CalculateZoomScaleRatio - Derives raw zoom scale ratio from current view
;; Returns raw float ratio or nil if in pure Paper Space (cvport=1)
(defun CadSetup:CalculateZoomScaleRatio ( / tile cv actVP custSc vpH viewSz scrn wScreen hScreen viewW viewH sc )
  (setq tile (getvar "TILEMODE")
        cv   (getvar "CVPORT"))
  (cond
    ;; 1. Layout Viewport (Floating Model Space: tilemode=0 and cvport>1)
    ((and (= tile 0) (> cv 1))
     (setq actVP (CadSetup:GetActiveViewportObject))
     (cond
       ;; A. Query CustomScale on Viewport object
       ((and actVP
             (setq custSc (vl-catch-all-apply 'vla-get-customscale (list actVP)))
             (not (vl-catch-all-error-p custSc))
             (numberp custSc)
             (> custSc 1e-6))
        (/ 1.0 custSc))
       ;; B. Query Viewport Paper Height vs Model VIEWSIZE
       ((and actVP
             (setq vpH (vl-catch-all-apply 'vla-get-height (list actVP)))
             (not (vl-catch-all-error-p vpH))
             (numberp vpH)
             (> vpH 1e-6)
             (setq viewSz (getvar "VIEWSIZE"))
             (> viewSz 1e-6))
        (/ viewSz vpH))
       ;; C. Fallback: VIEWSIZE vs default viewport height (150mm)
       (t
        (setq viewSz (getvar "VIEWSIZE"))
        (if (and (numberp viewSz) (> viewSz 0.0))
          (/ viewSz 150.0)
          1.0
        ))
     )
    )

    ;; 2. Model Space (tilemode=1 or cvport>1 on Model tab)
    ((or (= tile 1) (and (= tile 0) (> cv 1) (= (strcase (getvar "CTAB")) "MODEL")))
     (setq viewH   (getvar "VIEWSIZE")
           scrn    (getvar "SCREENSIZE")
           wScreen (float (car scrn))
           hScreen (float (cadr scrn)))
     (if (and (numberp viewH) (> viewH 0.0) (> hScreen 0.0))
       (progn
         (setq viewW (* viewH (/ wScreen hScreen)))
         ;; ISO A3 Sheet reference bounds (420mm x 297mm)
         (if (>= viewW viewH)
           (setq sc (max (/ viewW 420.0) (/ viewH 297.0)))
           (setq sc (max (/ viewW 297.0) (/ viewH 420.0)))
         )
         (if (< sc 1.0) 1.0 sc)
       )
       1.0
     )
    )

    ;; 3. Paper Space outside viewports (tilemode=0 and cvport=1)
    (t nil)
  )
)

;; CadSetup:CalculateZoomScaleInteger - Calculates nearest integer scale (1:N, minimum 1)
(defun CadSetup:CalculateZoomScaleInteger (rawRatio)
  (if (and rawRatio (numberp rawRatio) (> rawRatio 0.0))
    (max 1 (fix (+ rawRatio 0.5)))
    1
  )
)

;; CadSetup:ExtractScaleNameFromContext - Extracts scale name string from scale record or sub-entity
(defun CadSetup:ExtractScaleNameFromContext (subEnt / subData name ref)
  (if (and subEnt (= (type subEnt) 'ENAME))
    (progn
      (setq subData (entget subEnt))
      (cond
        ((setq name (cdr (assoc 300 subData)))
         name)
        ((and (setq ref (cdr (assoc 340 subData)))
              (setq name (cdr (assoc 300 (entget ref)))))
         name)
        (t nil)
      )
    )
    nil
  )
)

;; CadSetup:GetEntityAnnoScales - Retrieves list of all annotative scale names assigned to an entity
(defun CadSetup:GetEntityAnnoScales (ent / entObj exd xdEn cdmDict scalesDict itm subEnt scaleName scaleList safeCnt)
  (if (and ent (= (type ent) 'ENAME))
    (progn
      (setq entObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
      (if (and (not (vl-catch-all-error-p entObj)) entObj)
        (if (= (vlax-get-property entObj 'HasExtensionDictionary) :vlax-true)
          (progn
            (setq exd (vl-catch-all-apply 'vla-getextensiondictionary (list entObj)))
            (if (and (not (vl-catch-all-error-p exd)) exd)
              (setq xdEn (vlax-vla-object->ename exd))
            )
          )
        )
      )
      (if (not xdEn)
        (setq xdEn (cdr (assoc 360 (entget ent))))
      )
      (if (and xdEn
               (setq cdmDict (dictsearch xdEn "AcDbContextDataManager"))
               (setq scalesDict (dictsearch (cdr (assoc -1 cdmDict)) "ACDB_ANNOTATIONSCALES")))
        (progn
          (setq itm nil
                safeCnt 0)
          (while (and (< safeCnt 500)
                      (setq itm (dictnext (cdr (assoc -1 scalesDict)) (null itm))))
            (setq safeCnt (1+ safeCnt))
            (if (setq subEnt (cdr (assoc 340 itm)))
              (progn
                (setq scaleName (CadSetup:ExtractScaleNameFromContext subEnt))
                (if (and scaleName (not (member scaleName scaleList)))
                  (setq scaleList (cons scaleName scaleList))
                )
              )
            )
          )
        )
      )
      (reverse scaleList)
    )
    nil
  )
)

;; CadSetup:GetViewportScaleName - Resolves exact annotative scale name of a Viewport entity or VLA-Object
(defun CadSetup:GetViewportScaleName (vpEnt / vpObj annoProp scName cScale dict item sEnt sName pUnit dUnit matchName intN scaleStr)
  (if vpEnt
    (progn
      (setq vpObj (if (= (type vpEnt) 'VLA-OBJECT)
                    vpEnt
                    (vl-catch-all-apply 'vlax-ename->vla-object (list vpEnt))))
      (if (and vpObj (not (vl-catch-all-error-p vpObj)))
        (progn
          ;; 1. Try reading AnnotationScale property directly
          (if (vlax-property-available-p vpObj 'AnnotationScale)
            (setq annoProp (vl-catch-all-apply 'vlax-get-property (list vpObj 'AnnotationScale)))
          )
          (if (and annoProp (not (vl-catch-all-error-p annoProp)))
            (cond
              ((= (type annoProp) 'VLA-OBJECT)
               (setq scName (vl-catch-all-apply 'vla-get-name (list annoProp)))
               (if (and scName (not (vl-catch-all-error-p scName)) (= (type scName) 'STR))
                 (setq matchName scName)
               )
              )
              ((= (type annoProp) 'STR)
               (setq matchName annoProp)
              )
            )
          )

          ;; 2. Match CustomScale against ACAD_SCALELIST dictionary
          (if (not matchName)
            (progn
              (setq cScale (vl-catch-all-apply 'vla-get-customscale (list vpObj)))
              (if (and (not (vl-catch-all-error-p cScale)) (numberp cScale) (> cScale 1e-6))
                (progn
                  (setq dict (dictsearch (namedobjdict) "ACAD_SCALELIST"))
                  (if dict
                    (foreach item dict
                      (if (and (not matchName) (= (car item) 350))
                        (progn
                          (setq sEnt  (entget (cdr item)))
                          (setq sName (cdr (assoc 300 sEnt))
                                pUnit (cdr (assoc 140 sEnt))
                                dUnit (cdr (assoc 141 sEnt)))
                          (if (and (numberp pUnit) (numberp dUnit) (> dUnit 0.0))
                            (if (equal cScale (/ (float pUnit) (float dUnit)) 1e-4)
                              (setq matchName sName)
                            )
                          )
                        )
                      )
                    )
                  )
                  ;; 3. Calculate 1:N integer scale if not found in dictionary
                  (if (not matchName)
                    (progn
                      (setq intN (max 1 (fix (+ (/ 1.0 cScale) 0.5))))
                      (setq scaleStr (strcat "1:" (itoa intN)))
                      (CadSetup:EnsureAnnoScale scaleStr 1 intN)
                      (setq matchName scaleStr)
                    )
                  )
                )
              )
            )
          )
        )
      )
      matchName
    )
    nil
  )
)

;; CadSetup:SetViewportAnnoScale - Applies an annotative & custom scale to a Paper Space Viewport entity
;; Temporarily unlocks DisplayLocked viewports, sets AnnotationScale (from ACAD_SCALELIST) and CustomScale,
;; optionally resizes the viewport frame (or clipped boundary) by (newRatio / oldRatio) around its center
;; so the same Model Space area remains framed, and automatically re-locks if it was locked.
;; Returns: 'UPDATED | 'UPDATED-RELOCKED | 'FAILED
(defun CadSetup:SetViewportAnnoScale (vpEnt scaleName resizeFrame
                                      / ed vpObj lockVal wasLocked oldRatio ratio scaleFactor
                                        propRes curCustom custRes clipEnt clipEd clipLay clipObj
                                        vpCenter oldW oldH ok)
  (if (and vpEnt
           (= (type vpEnt) 'ENAME)
           (setq ed (entget vpEnt))
           (= (cdr (assoc 0 ed)) "VIEWPORT")
           (> (cdr (assoc 69 ed)) 1)
           scaleName
           (= (type scaleName) 'STR)
           (> (strlen scaleName) 0))
    (progn
      (setq vpObj     (vl-catch-all-apply 'vlax-ename->vla-object (list vpEnt))
            wasLocked nil
            ok        nil)
      (if (and vpObj (not (vl-catch-all-error-p vpObj)))
        (progn
          ;; Capture original CustomScale before any modification (for proportional frame resize)
          (setq oldRatio (vl-catch-all-apply 'vla-get-customscale (list vpObj)))
          (if (or (vl-catch-all-error-p oldRatio) (not (numberp oldRatio)) (<= oldRatio 1e-9))
            (setq oldRatio nil)
          )

          ;; 1. Temporarily unlock viewport if DisplayLocked is enabled
          (setq lockVal (vl-catch-all-apply 'vla-get-displaylocked (list vpObj)))
          (if (and (not (vl-catch-all-error-p lockVal)) (= lockVal :vlax-true))
            (progn
              (setq wasLocked T)
              (vl-catch-all-apply 'vla-put-displaylocked (list vpObj :vlax-false))
            )
          )

          ;; 2. Select the exact scale from the viewport's AnnotationScale list
          (if (fboundp 'setpropertyvalue)
            (progn
              (setq propRes (vl-catch-all-apply 'setpropertyvalue (list vpEnt "AnnotationScale" scaleName)))
              (if (not (vl-catch-all-error-p propRes))
                (setq ok T)
              )
            )
          )

          ;; 3. Ensure CustomScale matches the exact paperUnits/drawingUnits ratio
          (setq ratio (CadSetup:GetScaleRatioFromList scaleName))
          (if (and ratio (> ratio 1e-9))
            (progn
              (setq curCustom (vl-catch-all-apply 'vla-get-customscale (list vpObj)))
              (if (or (vl-catch-all-error-p curCustom)
                      (not (numberp curCustom))
                      (not (equal curCustom ratio 1e-6)))
                (progn
                  (setq custRes (vl-catch-all-apply 'vla-put-customscale (list vpObj ratio)))
                  (if (not (vl-catch-all-error-p custRes))
                    (setq ok T)
                  )
                  ;; Re-bind AnnotationScale name if CustomScale update changed it
                  (if (fboundp 'setpropertyvalue)
                    (vl-catch-all-apply 'setpropertyvalue (list vpEnt "AnnotationScale" scaleName))
                  )
                )
              )
            )
          )

          ;; 4. Proportionally resize viewport frame (or clipped boundary) around its Paper Space center
          (if (and ok resizeFrame oldRatio ratio (> ratio 1e-9))
            (CadSetup:ResizeViewportFrame vpEnt vpObj oldRatio ratio)
          )

          (vl-catch-all-apply 'vla-update (list vpObj))
          (entupd vpEnt)

          ;; 5. Restore DisplayLocked if it was originally locked
          (if wasLocked
            (vl-catch-all-apply 'vla-put-displaylocked (list vpObj :vlax-true))
          )
        )
      )
      (cond
        ((and ok wasLocked) 'UPDATED-RELOCKED)
        (ok                 'UPDATED)
        (t                  'FAILED)
      )
    )
    'FAILED
  )
)

;; CadSetup:GetEntityPrimaryAnnoScale - Returns the primary/first annotative scale name of an entity
;; Supports floating VIEWPORT entities (DXF 69 > 1) and any annotative entity.
(defun CadSetup:GetEntityPrimaryAnnoScale (ent / ed etype vpId scs sc)
  (if (and ent (= (type ent) 'ENAME) (setq ed (entget ent)))
    (progn
      (setq etype (cdr (assoc 0 ed)))
      (cond
        ((and (= etype "VIEWPORT")
              (setq vpId (cdr (assoc 69 ed)))
              (> vpId 1))
         (setq sc (CadSetup:GetViewportScaleName ent))
         (if (and sc (= (type sc) 'STR) (> (strlen sc) 0)) sc nil)
        )
        ((CadSetup:IsEntityAnnotative ent)
         (setq scs (CadSetup:GetEntityAnnoScales ent)
               sc  (if scs (car scs) nil))
         (if (and sc (= (type sc) 'STR) (> (strlen sc) 0)) sc nil)
        )
        (t nil)
      )
    )
    nil
  )
)

;; CadSetup:IsEntityAnnotative - Reliably checks whether an entity is currently annotative
;; Supports DIMENSION, LEADER, MULTILEADER, TEXT, MTEXT, TOLERANCE, HATCH, ATTDEF, INSERT
(defun CadSetup:IsEntityAnnotative (ent / propVal vlaEnt annoProp xd appData)
  (if (and ent (= (type ent) 'ENAME))
    (progn
      ;; 1. Modern AutoCAD property accessor (covers Dims, MLeaders, Text, MText, Hatch, Blocks)
      (if (fboundp 'getpropertyvalue)
        (setq propVal (vl-catch-all-apply 'getpropertyvalue (list ent "Annotative")))
      )
      (cond
        ((and (not (vl-catch-all-error-p propVal)) (numberp propVal))
         (= propVal 1))
        ((and (not (vl-catch-all-error-p propVal)) (= (type propVal) 'STR))
         (= (strcase propVal) "YES"))
        (t
         ;; 2. ActiveX Annotative property fallback
         (setq vlaEnt (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
         (if (and vlaEnt (not (vl-catch-all-error-p vlaEnt))
                  (vlax-property-available-p vlaEnt 'Annotative))
           (progn
             (setq annoProp (vl-catch-all-apply 'vla-get-annotative (list vlaEnt)))
             (and (not (vl-catch-all-error-p annoProp)) (= annoProp :vlax-true))
           )
           ;; 3. Extension dictionary scales or AcadAnnotative XDATA fallback
           (or
             (> (length (CadSetup:GetEntityAnnoScales ent)) 0)
             (and (setq xd (assoc -3 (entget ent '("AcadAnnotative"))))
                  (setq appData (assoc "AcadAnnotative" (cdr xd)))
                  (= (cdr (assoc 1070 (cdr appData))) 1))
           )
         )
        )
      )
    )
    nil
  )
)

;; CadSetup:SetEntityAnnotative - Enables or disables the Annotative property on an entity
;; Never call on INSERT (block references inherit annotativity from their block definition).
(defun CadSetup:SetEntityAnnotative (ent flag / intVal res vlaEnt)
  (if (and ent (= (type ent) 'ENAME))
    (progn
      (setq intVal (if flag 1 0))
      (if (fboundp 'setpropertyvalue)
        (setq res (vl-catch-all-apply 'setpropertyvalue (list ent "Annotative" intVal)))
        (setq res (vl-catch-all-apply 'error (list "no-setpropertyvalue")))
      )
      (if (vl-catch-all-error-p res)
        (progn
          (setq vlaEnt (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
          (if (and vlaEnt (not (vl-catch-all-error-p vlaEnt))
                   (vlax-property-available-p vlaEnt 'Annotative))
            (vl-catch-all-apply 'vla-put-annotative
              (list vlaEnt (if flag :vlax-true :vlax-false)))
          )
        )
      )
      (if flag
        (CadSetup:IsEntityAnnotative ent)
        (not (CadSetup:IsEntityAnnotative ent))
      )
    )
    nil
  )
)

;; CadSetup:ModifyEntityAnnoScales - Replace, add, or remove annotative scales on an entity
;; mode: 'REPLACE | 'ADD | 'REMOVE
;; targetScales: list of canonical scale name strings (must already exist in drawing for REPLACE/ADD)
;; autoConvert: T to enable Annotative=Yes on non-annotative non-block entities (ignored in REMOVE)
;; Returns status symbol: 'UPDATED | 'UNCHANGED | 'SKIPPED-NON-ANNO | 'PROTECTED-LAST-SCALE | 'PARTIAL-PROTECTED | 'FAILED
(defun CadSetup:ModifyEntityAnnoScales (ent mode targetScales autoConvert
                                         / etype isAnno converted curScales added removed
                                           sc hasAnyTarget toRemove matches keepScale curCanno)
  (if (and ent (= (type ent) 'ENAME) (listp targetScales) (> (length targetScales) 0))
    (progn
      (setq etype     (cdr (assoc 0 (entget ent)))
            isAnno    (CadSetup:IsEntityAnnotative ent)
            converted nil
            added     0
            removed   0)

      ;; 1. Annotative guard & optional auto-conversion
      (cond
        ;; Already annotative
        (isAnno nil)
        ;; Non-annotative in REMOVE mode or INSERT block -> always skip
        ((or (eq mode 'REMOVE) (= etype "INSERT") (not autoConvert))
         (setq isAnno nil))
        ;; Non-annotative with autoConvert enabled -> turn Annotative ON
        (t
         (if (CadSetup:SetEntityAnnotative ent T)
           (setq isAnno T converted T)
           (setq isAnno nil)
         )
        )
      )

      (cond
        ((not isAnno)
         (if (and autoConvert (/= etype "INSERT") (not (eq mode 'REMOVE)))
           'FAILED
           'SKIPPED-NON-ANNO
         )
        )

        ;; 2. REPLACE mode: add all targetScales, then delete all other scales
        ((eq mode 'REPLACE)
         (setq curScales (CadSetup:GetEntityAnnoScales ent))
         (foreach sc targetScales
           (if (not (vl-some '(lambda (x) (= (strcase x) (strcase sc))) curScales))
             (progn
               (command "._-objectscale" ent "" "_Add" sc "")
               (while (> (getvar "CMDACTIVE") 0) (command ""))
               (setq added (1+ added))
             )
           )
         )
         ;; Refresh and verify at least one target scale is attached before deleting others
         (setq curScales (CadSetup:GetEntityAnnoScales ent))
         (setq hasAnyTarget
           (vl-some '(lambda (c)
                       (vl-some '(lambda (tSc) (= (strcase c) (strcase tSc))) targetScales))
                    curScales))
         (if hasAnyTarget
           (progn
             (setq toRemove
               (vl-remove-if
                 '(lambda (c)
                    (vl-some '(lambda (tSc) (= (strcase c) (strcase tSc))) targetScales))
                 curScales))
             (foreach sc toRemove
               (command "._-objectscale" ent "" "_Delete" sc "")
               (while (> (getvar "CMDACTIVE") 0) (command ""))
               (setq removed (1+ removed))
             )
             (if (or converted (> added 0) (> removed 0))
               (progn (entupd ent) 'UPDATED)
               'UNCHANGED
             )
           )
           'FAILED
         )
        )

        ;; 3. ADD mode: append targetScales without removing existing scales
        ((eq mode 'ADD)
         (setq curScales (CadSetup:GetEntityAnnoScales ent))
         (foreach sc targetScales
           (if (not (vl-some '(lambda (x) (= (strcase x) (strcase sc))) curScales))
             (progn
               (command "._-objectscale" ent "" "_Add" sc "")
               (while (> (getvar "CMDACTIVE") 0) (command ""))
               (setq added (1+ added))
             )
           )
         )
         (if (or converted (> added 0))
           (progn (entupd ent) 'UPDATED)
           'UNCHANGED
         )
        )

        ;; 4. REMOVE mode: delete matching targetScales while preserving at least 1 scale
        ((eq mode 'REMOVE)
         (setq curScales (CadSetup:GetEntityAnnoScales ent))
         (setq matches
           (vl-remove-if-not
             '(lambda (c)
                (vl-some '(lambda (tSc) (= (strcase c) (strcase tSc))) targetScales))
             curScales))
         (cond
           ((null matches)
            'UNCHANGED)
           ;; All attached scales matched -> protect at least 1 scale (AutoCAD requires >= 1)
           ((>= (length matches) (length curScales))
            (if (<= (length curScales) 1)
              'PROTECTED-LAST-SCALE
              (progn
                (setq curCanno (CadSetup:GetAnnoScaleName))
                (setq keepScale
                  (if (vl-some '(lambda (x) (= (strcase x) (strcase curCanno))) curScales)
                    (car (vl-remove-if-not '(lambda (x) (= (strcase x) (strcase curCanno))) curScales))
                    (car curScales)
                  ))
                (setq toRemove (vl-remove-if '(lambda (x) (= (strcase x) (strcase keepScale))) matches))
                (foreach sc toRemove
                  (command "._-objectscale" ent "" "_Delete" sc "")
                  (while (> (getvar "CMDACTIVE") 0) (command ""))
                  (setq removed (1+ removed))
                )
                (if (> removed 0) (entupd ent))
                'PARTIAL-PROTECTED
              )
            )
           )
           ;; Safe to delete all matched scales
           (t
            (foreach sc matches
              (command "._-objectscale" ent "" "_Delete" sc "")
              (while (> (getvar "CMDACTIVE") 0) (command ""))
              (setq removed (1+ removed))
            )
            (entupd ent)
            'UPDATED
           )
         )
        )

        (t 'FAILED)
      )
    )
    'FAILED
  )
)

;; CadSetup:SetEntitySingleAnnoScale - Sets entity's annotative scale to targetScale and deletes all other scales
(defun CadSetup:SetEntitySingleAnnoScale (ent targetScale / canon status)
  (if (and ent (= (type ent) 'ENAME) targetScale (= (type targetScale) 'STR))
    (progn
      (if (not (CadSetup:ScaleExistsP targetScale))
        (CadSetup:EnsureAnnoScale targetScale nil nil)
      )
      (setq canon (CadSetup:FindCanonicalScaleName targetScale))
      (if (not canon) (setq canon targetScale))
      (setq status (CadSetup:ModifyEntityAnnoScales ent 'REPLACE (list canon) T))
      (or (eq status 'UPDATED) (eq status 'UNCHANGED))
    )
    nil
  )
)

(if *CadSetup-Debug*
  (princ "\n[Helpers/Help_Geometry.lsp] Geometry, bounding box & curve math loaded.")
)
(princ)
