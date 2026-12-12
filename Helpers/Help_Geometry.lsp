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

;; CadSetup:VecDot - 3D vector dot product (handles 2D points safely via 0.0 Z fallback)
(defun CadSetup:VecDot (u v)
  (+ (* (float (car u))  (float (car v)))
     (* (float (cadr u)) (float (cadr v)))
     (* (float (if (caddr u) (caddr u) 0.0))
        (float (if (caddr v) (caddr v) 0.0))))
)

;; CadSetup:VecCross - 3D vector cross product u x v
(defun CadSetup:VecCross (u v / uz vz)
  (setq uz (float (if (caddr u) (caddr u) 0.0))
        vz (float (if (caddr v) (caddr v) 0.0)))
  (list
    (- (* (float (cadr u)) vz)             (* uz             (float (cadr v))))
    (- (* uz               (float (car v))) (* (float (car u)) vz))
    (- (* (float (car u))  (float (cadr v))) (* (float (cadr u)) (float (car v))))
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

;; ===========================================================================
;; CURVE & POLYLINE TESSELLATION ENGINE (Non-Mutating)
;; ===========================================================================

;; CadSetup:DedupePoints - Removes consecutive duplicate points within tolerance
;; Preserves original start-to-end point order.
(defun CadSetup:DedupePoints (pts tol / res prev pt)
  (if (not (and (numberp tol) (> tol 0.0)))
    (setq tol 1e-4)
  )
  (foreach pt pts
    (if (or (null prev) (not (equal pt prev tol)))
      (progn
        (setq res  (cons pt res)
              prev pt)
      )
    )
  )
  (reverse res)
)

;; CadSetup:_PointToSegDist - Shortest 3D distance from point pt to segment a->b
(defun CadSetup:_PointToSegDist (pt a b / abx aby abz apx apy apz abLenSq tParam proj)
  (setq abx (- (car b)  (car a))
        aby (- (cadr b) (cadr a))
        abz (- (if (caddr b) (caddr b) 0.0) (if (caddr a) (caddr a) 0.0))
        apx (- (car pt)  (car a))
        apy (- (cadr pt) (cadr a))
        apz (- (if (caddr pt) (caddr pt) 0.0) (if (caddr a) (caddr a) 0.0))
        abLenSq (+ (* abx abx) (* aby aby) (* abz abz)))
  (if (< abLenSq 1e-12)
    (distance pt a)
    (progn
      (setq tParam (/ (+ (* apx abx) (* apy aby) (* apz abz)) abLenSq))
      (if (< tParam 0.0) (setq tParam 0.0))
      (if (> tParam 1.0) (setq tParam 1.0))
      (setq proj (list (+ (car a) (* tParam abx))
                       (+ (cadr a) (* tParam aby))
                       (+ (if (caddr a) (caddr a) 0.0) (* tParam abz))))
      (distance pt proj)
    )
  )
)

;; CadSetup:_VecAngle - Angle in radians between two 3D vectors (safe against zero vectors)
(defun CadSetup:_VecAngle (v1 v2 / l1 l2 dot cosA)
  (setq l1 (distance '(0.0 0.0 0.0) v1)
        l2 (distance '(0.0 0.0 0.0) v2))
  (if (or (< l1 1e-12) (< l2 1e-12))
    0.0
    (progn
      (setq dot  (+ (* (car v1) (car v2))
                    (* (cadr v1) (cadr v2))
                    (* (if (caddr v1) (caddr v1) 0.0)
                       (if (caddr v2) (caddr v2) 0.0)))
            cosA (/ dot (* l1 l2)))
      (if (> cosA 1.0)  (setq cosA 1.0))
      (if (< cosA -1.0) (setq cosA -1.0))
      ;; acos(x) = atan(sqrt(1 - x^2), x)
      (atan (sqrt (max 0.0 (- 1.0 (* cosA cosA)))) cosA)
    )
  )
)

;; CadSetup:TessellateArcBulge - Pure bulge-to-points arc tessellation
;; sp, ep : Start and end points in ECS (2D or 3D; Z taken from sp)
;; bulge  : Polyline bulge factor = tan(included_angle / 4)
;; mode   : 'DEVIATION (val = max chord-height sagitta) or 'ANGLE (val = max deg/segment)
;; Returns: Ordered list of 3D points from sp to ep inclusive.
(defun CadSetup:TessellateArcBulge (sp ep bulge mode val
                                    / x1 y1 z1 x2 y2 sp3 ep3 cotbce cx cy ra
                                      theta maxAng ratio qty sa sweep k ang pts)
  (setq x1  (float (car sp))
        y1  (float (cadr sp))
        z1  (float (if (caddr sp) (caddr sp) 0.0))
        x2  (float (car ep))
        y2  (float (cadr ep))
        sp3 (list x1 y1 z1)
        ep3 (list x2 y2 z1))
  (if (or (null bulge)
          (not (numberp bulge))
          (< (abs bulge) 1e-9)
          (< (distance sp3 ep3) 1e-9))
    (list sp3 ep3)
    (progn
      ;; Bulge center & radius (Duff Kurland formula)
      (setq cotbce (/ (- (/ 1.0 (float bulge)) (float bulge)) 2.0)
            cx     (/ (+ x1 x2 (- (* (- y2 y1) cotbce))) 2.0)
            cy     (/ (+ y1 y2    (* (- x2 x1) cotbce))  2.0)
            ra     (distance (list cx cy 0.0) (list x1 y1 0.0))
            theta  (* 4.0 (atan (abs (float bulge)))))

      ;; Compute chord count from mode ('DEVIATION or 'ANGLE)
      (cond
        ((eq mode 'DEVIATION)
         (if (not (and (numberp val) (> val 0.0))) (setq val 1.0))
         (if (<= ra 1e-9)
           (setq qty 2)
           (progn
             (setq ratio (- 1.0 (/ (float val) ra)))
             (if (<= ratio -1.0)
               (setq maxAng pi)
               (setq maxAng (* 2.0 (atan (sqrt (max 0.0 (- 1.0 (* ratio ratio)))) ratio)))
             )
             (if (<= maxAng 1e-6)
               (setq qty 1024)
               (setq qty (fix (+ 0.999999 (/ theta maxAng))))
             )
           )
         )
        )
        (t ;; 'ANGLE mode (degrees per segment)
         (if (not (and (numberp val) (> val 0.0))) (setq val 15.0))
         (setq maxAng (* (float val) (/ pi 180.0)))
         (if (<= maxAng 1e-6)
           (setq qty 1024)
           (setq qty (fix (+ 0.999999 (/ theta maxAng))))
         )
        )
      )

      (setq qty (max 2 (min 1024 qty))
            sa  (atan (- y1 cy) (- x1 cx))
            sweep (if (minusp bulge) (- theta) theta)
            k   0
            pts nil)

      (while (<= k qty)
        (cond
          ((= k 0)   (setq pts (cons sp3 pts)))
          ((= k qty) (setq pts (cons ep3 pts)))
          (t
           (setq ang (+ sa (* sweep (/ (float k) (float qty))))
                 pts (cons (list (+ cx (* ra (cos ang)))
                                 (+ cy (* ra (sin ang)))
                                 z1)
                           pts))
          )
        )
        (setq k (1+ k))
      )
      (reverse pts)
    )
  )
)

;; CadSetup:_TessellateParamSpan - Recursive adaptive tessellation for SPLINE/ELLIPSE
;; Returns points in (ta, tb] (excluding pa, including pb) so spans concatenate cleanly.
(defun CadSetup:_TessellateParamSpan (obj ta tb pa pb mode val maxDepth depth
                                      / tm pm err d1 d2 d3 ang1 ang2 needSplit leftPts rightPts)
  (setq tm (/ (+ ta tb) 2.0)
        pm (vl-catch-all-apply 'vlax-curve-getpointatparam (list obj tm)))
  (if (or (vl-catch-all-error-p pm) (null pm))
    (list pb)
    (progn
      (setq needSplit nil)
      (if (< depth maxDepth)
        (cond
          ((eq mode 'DEVIATION)
           (setq err (CadSetup:_PointToSegDist pm pa pb))
           (if (> err val) (setq needSplit T))
          )
          (t ;; 'ANGLE mode (val is radians here)
           (setq d1 (vl-catch-all-apply 'vlax-curve-getfirstderiv (list obj ta))
                 d2 (vl-catch-all-apply 'vlax-curve-getfirstderiv (list obj tm))
                 d3 (vl-catch-all-apply 'vlax-curve-getfirstderiv (list obj tb)))
           (if (and (not (vl-catch-all-error-p d1)) d1
                    (not (vl-catch-all-error-p d2)) d2
                    (not (vl-catch-all-error-p d3)) d3)
             (progn
               (setq ang1 (CadSetup:_VecAngle d1 d2)
                     ang2 (CadSetup:_VecAngle d2 d3))
               (if (> (+ ang1 ang2) val)
                 (setq needSplit T)
               )
             )
           )
          )
        )
      )
      (if needSplit
        (progn
          (setq leftPts  (CadSetup:_TessellateParamSpan obj ta tm pa pm mode val maxDepth (1+ depth))
                rightPts (CadSetup:_TessellateParamSpan obj tm tb pm pb mode val maxDepth (1+ depth)))
          (append leftPts rightPts)
        )
        (list pb)
      )
    )
  )
)

;; CadSetup:_TessellateParamCurve - Samples a VLA curve (SPLINE/ELLIPSE) into WCS points
(defun CadSetup:_TessellateParamCurve (obj mode val / t0 t1 seedN dt i ta tb pa pb pStart
                                                      pts spanPts effVal)
  (setq t0 (vl-catch-all-apply 'vlax-curve-getstartparam (list obj))
        t1 (vl-catch-all-apply 'vlax-curve-getendparam   (list obj)))
  (if (or (vl-catch-all-error-p t0) (vl-catch-all-error-p t1)
          (null t0) (null t1) (<= (abs (- t1 t0)) 1e-12))
    nil
    (progn
      (setq effVal
        (if (eq mode 'DEVIATION)
          (if (and (numberp val) (> val 0.0)) (float val) 1.0)
          (* (if (and (numberp val) (> val 0.0)) (float val) 15.0) (/ pi 180.0))
        )
      )
      ;; Use 16 initial seed spans so closed curves & S-inflections never collapse
      (setq seedN 16
            dt    (/ (- t1 t0) (float seedN))
            pStart (vl-catch-all-apply 'vlax-curve-getpointatparam (list obj t0)))
      (if (or (vl-catch-all-error-p pStart) (null pStart))
        nil
        (progn
          (setq pts (list pStart)
                pa  pStart
                ta  t0
                i   1)
          (while (<= i seedN)
            (setq tb (if (= i seedN) t1 (+ t0 (* (float i) dt)))
                  pb (vl-catch-all-apply 'vlax-curve-getpointatparam (list obj tb)))
            (if (and (not (vl-catch-all-error-p pb)) pb)
              (progn
                (setq spanPts (CadSetup:_TessellateParamSpan obj ta tb pa pb mode effVal 10 0)
                      pts     (append pts spanPts)
                      pa      pb
                      ta      tb)
              )
            )
            (setq i (1+ i))
          )
          (CadSetup:DedupePoints pts 1e-4)
        )
      )
    )
  )
)

;; CadSetup:_ExtractLwPolyVerts - Reads LWPOLYLINE DXF directly without mutation
;; Returns list of ((x y elev) . bulge) pairs in OCS/ECS.
(defun CadSetup:_ExtractLwPolyVerts (ed / elev item curPt curBulge verts)
  (setq elev (cdr (assoc 38 ed)))
  (if (not (numberp elev)) (setq elev 0.0))
  (setq curPt nil curBulge 0.0 verts nil)
  (foreach item ed
    (cond
      ((= (car item) 10)
       (if curPt
         (setq verts (cons (cons curPt curBulge) verts))
       )
       (setq curPt    (list (float (cadr item)) (float (caddr item)) (float elev))
             curBulge 0.0)
      )
      ((= (car item) 42)
       (setq curBulge (float (cdr item)))
      )
    )
  )
  (if curPt
    (setq verts (cons (cons curPt curBulge) verts))
  )
  (reverse verts)
)

;; CadSetup:_ExtractHeavyPolyVerts - Walks VERTEX sub-entities of 2D/3D POLYLINE
;; Properly handles spline-fit (bit 4) and curve-fit (bit 2) flags without legacy bugs.
;; Returns list of ((x y z) . bulge) pairs (ECS for 2D, WCS for 3D).
(defun CadSetup:_ExtractHeavyPolyVerts (ent plFlg / isSpline isCurve is3d subEnt subEd
                                                   subType vp bf vf includeV verts)
  (setq isCurve  (= (logand plFlg 2) 2)
        isSpline (= (logand plFlg 4) 4)
        is3d     (= (logand plFlg 8) 8)
        subEnt   (entnext ent)
        verts    nil)
  (while (and subEnt
              (setq subEd (entget subEnt))
              (setq subType (cdr (assoc 0 subEd)))
              (/= subType "SEQEND"))
    (if (= subType "VERTEX")
      (progn
        (setq vp (cdr (assoc 10 subEd))
              bf (cdr (assoc 42 subEd))
              vf (cdr (assoc 70 subEd)))
        (if (not (numberp bf)) (setq bf 0.0))
        (if (not (numberp vf)) (setq vf 0))
        ;; Filter control-frame vertices vs fitted vertices accurately:
        ;; Bit 16 = spline frame control point; Bit 8 = spline-fit vertex; Bit 1 = curve-fit vertex
        (setq includeV
          (cond
            (isSpline
             ;; Include spline-fit vertices and non-frame vertices; exclude control frame (bit 16)
             (/= (logand vf 16) 16)
            )
            (isCurve
             ;; Include all vertices except spline control frames
             (/= (logand vf 16) 16)
            )
            (t
             ;; Plain 2D/3D polyline: exclude spline-fit (bit 8) and control frame (bit 16)
             (and (/= (logand vf 8) 8)
                  (/= (logand vf 16) 16))
            )
          )
        )
        (if (and includeV vp)
          (setq verts (cons (cons (list (float (car vp))
                                        (float (cadr vp))
                                        (float (if (caddr vp) (caddr vp) 0.0)))
                                  (if is3d 0.0 (float bf)))
                            verts))
        )
      )
    )
    (setq subEnt (entnext subEnt))
  )
  (reverse verts)
)

;; CadSetup:_TessellateVertPairs - Converts ((pt . bulge) ...) list into flat point list
(defun CadSetup:_TessellateVertPairs (verts isClosed is3d mode val
                                      / n i vCur vNext p1 p2 b segPts outPts)
  (setq n (length verts))
  (cond
    ((= n 0) nil)
    ((= n 1) (list (caar verts)))
    (t
     (setq i 0 outPts nil)
     (while (< i n)
       (setq vCur (nth i verts)
             p1   (car vCur)
             b    (cdr vCur))
       (cond
         ;; Segment to next vertex
         ((< (1+ i) n)
          (setq vNext (nth (1+ i) verts)
                p2    (car vNext))
          (if (and (not is3d) (> (abs b) 1e-9))
            (progn
              (setq segPts (CadSetup:TessellateArcBulge p1 p2 b mode val))
              (foreach pt segPts (setq outPts (cons pt outPts)))
            )
            (setq outPts (cons p2 (cons p1 outPts)))
          )
         )
         ;; Closing segment from last vertex back to first
         (isClosed
          (setq p2 (caar verts))
          (if (and (not is3d) (> (abs b) 1e-9))
            (progn
              (setq segPts (CadSetup:TessellateArcBulge p1 p2 b mode val))
              (foreach pt segPts (setq outPts (cons pt outPts)))
            )
            (setq outPts (cons p2 (cons p1 outPts)))
          )
         )
         ;; Open polyline final vertex (no outgoing segment)
         (t
          (setq outPts (cons p1 outPts))
         )
       )
       (setq i (1+ i))
     )
     (CadSetup:DedupePoints (reverse outPts) 1e-4)
    )
  )
)

;; CadSetup:CurveToPoints - Unified, non-mutating curve-to-points tessellation engine
;; Supports: LWPOLYLINE, 2D/3D POLYLINE (rejects meshes), ARC, CIRCLE, ELLIPSE, SPLINE.
;; ent  : Entity name (ENAME)
;; mode : 'DEVIATION (val = max chord-height) or 'ANGLE (val = max degrees/segment)
;; val  : Numeric tolerance/angle (optional; defaults to 1.0 for DEVIATION, 15.0 for ANGLE)
;; Returns an alist on success, or nil on unsupported/invalid entity:
;;   ((pts    . ((x y z) ...)) ; ECS points when is3d=nil, WCS points when is3d=T
;;    (closed . T/nil)
;;    (is3d   . T/nil)
;;    (normal . (nx ny nz))
;;    (elev   . z)
;;    (etype  . "LWPOLYLINE"|...))
(defun CadSetup:CurveToPoints (ent mode val
                               / ed eType plFlg isClosed is3d norm elev verts pts
                                 ce ra sa ea ia maxAng ratio qty k ang obj wcsPts
                                 ecsPts z0 zDiff maxZDiff isPlanar)
  (if (not (and ent (= (type ent) 'ENAME) (setq ed (entget ent))))
    nil
    (progn
      (setq eType (cdr (assoc 0 ed))
            norm  (cdr (assoc 210 ed)))
      (if (not norm) (setq norm '(0.0 0.0 1.0)))

      (cond
        ;; 1. LWPOLYLINE (pure DXF read, zero mutation)
        ((= eType "LWPOLYLINE")
         (setq plFlg    (if (assoc 70 ed) (cdr (assoc 70 ed)) 0)
               isClosed (= (logand plFlg 1) 1)
               elev     (if (assoc 38 ed) (float (cdr (assoc 38 ed))) 0.0)
               verts    (CadSetup:_ExtractLwPolyVerts ed)
               pts      (CadSetup:_TessellateVertPairs verts isClosed nil mode val))
         (if (and pts (>= (length pts) 2))
           (list (cons 'pts pts) (cons 'closed isClosed) (cons 'is3d nil)
                 (cons 'normal norm) (cons 'elev elev) (cons 'etype eType))
           nil
         )
        )

        ;; 2. Heavy POLYLINE (2D, 3D, curve-fit, spline-fit; rejects 3D/polyface meshes)
        ((= eType "POLYLINE")
         (setq plFlg (if (assoc 70 ed) (cdr (assoc 70 ed)) 0))
         (if (or (= (logand plFlg 16) 16) (= (logand plFlg 64) 64))
           nil ;; Reject 3D polygon mesh (16) and polyface mesh (64)
           (progn
             (setq isClosed (= (logand plFlg 1) 1)
                   is3d     (= (logand plFlg 8) 8)
                   elev     (if (and (not is3d) (assoc 10 ed) (caddr (cdr (assoc 10 ed))))
                              (float (caddr (cdr (assoc 10 ed))))
                              0.0)
                   verts    (CadSetup:_ExtractHeavyPolyVerts ent plFlg)
                   pts      (CadSetup:_TessellateVertPairs verts isClosed is3d mode val))
             (if (and pts (>= (length pts) 2))
               (list (cons 'pts pts) (cons 'closed isClosed) (cons 'is3d is3d)
                     (cons 'normal norm) (cons 'elev elev) (cons 'etype eType))
               nil
             )
           )
         )
        )

        ;; 3. ARC / CIRCLE (exact analytical OCS tessellation)
        ((or (= eType "ARC") (= eType "CIRCLE"))
         (setq ce       (cdr (assoc 10 ed))
               ra       (float (cdr (assoc 40 ed)))
               elev     (float (if (caddr ce) (caddr ce) 0.0))
               isClosed (= eType "CIRCLE")
               sa       (if isClosed 0.0 (float (cdr (assoc 50 ed))))
               ea       (if isClosed (* 2.0 pi) (float (cdr (assoc 51 ed)))))
         (if (and (not isClosed) (<= ea sa))
           (setq ea (+ ea (* 2.0 pi)))
         )
         (setq ia (- ea sa))
         (cond
           ((eq mode 'DEVIATION)
            (if (not (and (numberp val) (> val 0.0))) (setq val 1.0))
            (if (<= ra 1e-9)
              (setq qty (if isClosed 8 2))
              (progn
                (setq ratio (- 1.0 (/ (float val) ra)))
                (if (<= ratio -1.0)
                  (setq maxAng pi)
                  (setq maxAng (* 2.0 (atan (sqrt (max 0.0 (- 1.0 (* ratio ratio)))) ratio)))
                )
                (if (<= maxAng 1e-6)
                  (setq qty 1024)
                  (setq qty (fix (+ 0.999999 (/ ia maxAng))))
                )
              )
            )
           )
           (t
            (if (not (and (numberp val) (> val 0.0))) (setq val 15.0))
            (setq maxAng (* (float val) (/ pi 180.0)))
            (if (<= maxAng 1e-6)
              (setq qty 1024)
              (setq qty (fix (+ 0.999999 (/ ia maxAng))))
            )
           )
         )
         (setq qty (max (if isClosed 8 2) (min 1024 qty))
               k   0
               pts nil)
         (while (<= k qty)
           (setq ang (+ sa (* ia (/ (float k) (float qty))))
                 pts (cons (list (+ (float (car ce))  (* ra (cos ang)))
                                 (+ (float (cadr ce)) (* ra (sin ang)))
                                 elev)
                           pts)
                 k   (1+ k))
         )
         (setq pts (CadSetup:DedupePoints (reverse pts) 1e-4))
         (if (and pts (>= (length pts) 2))
           (list (cons 'pts pts) (cons 'closed isClosed) (cons 'is3d nil)
                 (cons 'normal norm) (cons 'elev elev) (cons 'etype eType))
           nil
         )
        )

        ;; 4. ELLIPSE & SPLINE (adaptive parametric tessellation via vlax-curve)
        ((or (= eType "ELLIPSE") (= eType "SPLINE"))
         (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
         (if (or (vl-catch-all-error-p obj) (null obj))
           nil
           (progn
             (setq wcsPts   (CadSetup:_TessellateParamCurve obj mode val)
                   isClosed (vl-catch-all-apply 'vlax-curve-isclosed (list obj)))
             (if (vl-catch-all-error-p isClosed) (setq isClosed nil))
             (if (and wcsPts (>= (length wcsPts) 2))
               (progn
                 ;; Determine planarity and OCS mapping
                 (setq isPlanar nil)
                 (cond
                   ((= eType "ELLIPSE")
                    (setq isPlanar T)
                   )
                   ((= eType "SPLINE")
                    ;; DXF 70 bit 8 indicates planar spline; verify normal vector & Z flatness
                    (if (and (assoc 210 ed)
                             (> (distance '(0.0 0.0 0.0) (cdr (assoc 210 ed))) 1e-6))
                      (setq norm (cdr (assoc 210 ed))
                            isPlanar (= (logand (if (assoc 70 ed) (cdr (assoc 70 ed)) 0) 8) 8))
                      (setq norm '(0.0 0.0 1.0)
                            isPlanar nil)
                    )
                   )
                 )

                 ;; Double-check planarity in candidate OCS so 3D curves are never flattened
                 (if (not isPlanar)
                   (progn
                     ;; Check if WCS Z is constant (planar in WCS XY)
                     (setq z0 (caddr (car wcsPts)) maxZDiff 0.0)
                     (foreach pt wcsPts
                       (setq zDiff (abs (- (if (caddr pt) (caddr pt) 0.0) z0)))
                       (if (> zDiff maxZDiff) (setq maxZDiff zDiff))
                     )
                     (if (< maxZDiff 1e-4)
                       (setq norm '(0.0 0.0 1.0) isPlanar T)
                     )
                   )
                 )

                 (if isPlanar
                   (progn
                     (setq ecsPts (mapcar '(lambda (p) (trans p 0 norm)) wcsPts)
                           z0     (caddr (car ecsPts))
                           maxZDiff 0.0)
                     (foreach pt ecsPts
                       (setq zDiff (abs (- (if (caddr pt) (caddr pt) 0.0) z0)))
                       (if (> zDiff maxZDiff) (setq maxZDiff zDiff))
                     )
                     (if (< maxZDiff 1e-4)
                       (list (cons 'pts ecsPts) (cons 'closed isClosed) (cons 'is3d nil)
                             (cons 'normal norm) (cons 'elev z0) (cons 'etype eType))
                       (list (cons 'pts wcsPts) (cons 'closed isClosed) (cons 'is3d T)
                             (cons 'normal '(0.0 0.0 1.0)) (cons 'elev 0.0) (cons 'etype eType))
                     )
                   )
                   (list (cons 'pts wcsPts) (cons 'closed isClosed) (cons 'is3d T)
                         (cons 'normal '(0.0 0.0 1.0)) (cons 'elev 0.0) (cons 'etype eType))
                 )
               )
               nil
             )
           )
         )
        )

        (t nil)
      )
    )
  )
)

;; CadSetup:PolylineToPoints - Drop-in non-mutating replacement for legacy findpath
;; Returns ordered list of ECS (2D) or WCS (3D) points for any supported curve/polyline, or nil.
;; Optional mode ('DEVIATION or 'ANGLE) and val; defaults to 'ANGLE 15.0 when nil.
(defun CadSetup:PolylineToPoints (ent mode val / res)
  (if (null mode) (setq mode 'ANGLE))
  (if (null val)  (setq val (if (eq mode 'DEVIATION) 1.0 15.0)))
  (setq res (CadSetup:CurveToPoints ent mode val))
  (if res (cdr (assoc 'pts res)) nil)
)

;; ===========================================================================
;; CIRCULAR-ARC APPROXIMATION ENGINE (NURBS / ELLIPSE -> LWPOLYLINE BULGES)
;; ===========================================================================

;; CadSetup:_Fit3PtArc2D - Fits a circular arc through 2D points pa -> pm -> pb
;; Returns (bulge cx cy radius sweepAbs) or nil if points are collinear/degenerate.
(defun CadSetup:_Fit3PtArc2D (pa pm pb / ax ay mx my bx by det ux uy cx cy ra
                                        a1 am a2 d1m d12 sweep bulge)
  (setq ax  (float (car pa)) ay (float (cadr pa))
        mx  (float (car pm)) my (float (cadr pm))
        bx  (float (car pb)) by (float (cadr pb))
        det (* 2.0 (- (* (- ax bx) (- my by)) (* (- ay by) (- mx bx)))))
  (if (< (abs det) 1e-10)
    nil
    (progn
      (setq ux (- (+ (* ax ax) (* ay ay)) (+ (* bx bx) (* by by)))
            uy (- (+ (* mx mx) (* my my)) (+ (* bx bx) (* by by)))
            cx (/ (- (* ux (- my by)) (* uy (- ay by))) det)
            cy (/ (- (* (- ax bx) uy) (* (- mx bx) ux)) det)
            ra (distance (list cx cy 0.0) (list ax ay 0.0)))
      ;; Treat astronomically large radius as straight line
      (if (> ra 1e7)
        nil
        (progn
          (setq a1  (atan (- ay cy) (- ax cx))
                am  (atan (- my cy) (- mx cx))
                a2  (atan (- by cy) (- bx cx))
                d1m (- am a1)
                d12 (- a2 a1))
          (while (< d1m 0.0) (setq d1m (+ d1m (* 2.0 pi))))
          (while (>= d1m (* 2.0 pi)) (setq d1m (- d1m (* 2.0 pi))))
          (while (< d12 0.0) (setq d12 (+ d12 (* 2.0 pi))))
          (while (>= d12 (* 2.0 pi)) (setq d12 (- d12 (* 2.0 pi))))
          (if (< d1m d12)
            (setq sweep d12)
            (setq sweep (- d12 (* 2.0 pi)))
          )
          (setq bulge (/ (sin (/ sweep 4.0)) (cos (/ sweep 4.0))))
          (list bulge cx cy ra (abs sweep))
        )
      )
    )
  )
)

;; CadSetup:_FitArcSpanOcs - Recursively fits circular-arc segments to VLA curve span [ta, tb]
;; Returns list of directed segments: ((pStart2d pEnd2d bulge) ...) in OCS 2D.
(defun CadSetup:_FitArcSpanOcs (obj norm ta tb pa pb tol maxDepth depth
                                / tm t25 t75 pmW p25W p75W pm p25 p75
                                  arcInfo bulge cx cy ra sweepAbs err1 err2 maxErr
                                  needSplit leftSegs rightSegs)
  (setq tm   (/ (+ ta tb) 2.0)
        pmW  (vl-catch-all-apply 'vlax-curve-getpointatparam (list obj tm)))
  (if (or (vl-catch-all-error-p pmW) (null pmW))
    (list (list pa pb 0.0))
    (progn
      (setq pm      (trans pmW 0 norm)
            pm      (list (float (car pm)) (float (cadr pm)))
            t25     (+ ta (* 0.25 (- tb ta)))
            t75     (+ ta (* 0.75 (- tb ta)))
            p25W    (vl-catch-all-apply 'vlax-curve-getpointatparam (list obj t25))
            p75W    (vl-catch-all-apply 'vlax-curve-getpointatparam (list obj t75))
            p25     (if (and (not (vl-catch-all-error-p p25W)) p25W)
                      (progn (setq p25 (trans p25W 0 norm)) (list (float (car p25)) (float (cadr p25))))
                      pm)
            p75     (if (and (not (vl-catch-all-error-p p75W)) p75W)
                      (progn (setq p75 (trans p75W 0 norm)) (list (float (car p75)) (float (cadr p75))))
                      pm)
            arcInfo (CadSetup:_Fit3PtArc2D pa pm pb)
            needSplit nil)

      (if arcInfo
        (progn
          (setq bulge    (nth 0 arcInfo)
                cx       (nth 1 arcInfo)
                cy       (nth 2 arcInfo)
                ra       (nth 3 arcInfo)
                sweepAbs (nth 4 arcInfo)
                err1     (abs (- (distance (list cx cy) p25) ra))
                err2     (abs (- (distance (list cx cy) p75) ra))
                maxErr   (max err1 err2))
          ;; Subdivide if deviation exceeds tolerance or arc sweep exceeds 120 deg
          (if (and (< depth maxDepth)
                   (or (> maxErr tol) (> sweepAbs (* (/ 2.0 3.0) pi))))
            (setq needSplit T)
          )
        )
        (progn
          ;; Nearly collinear -> check chord deviation at pm, p25, p75
          (setq bulge  0.0
                maxErr (max (CadSetup:_PointToSegDist pm  pa pb)
                            (CadSetup:_PointToSegDist p25 pa pb)
                            (CadSetup:_PointToSegDist p75 pa pb)))
          (if (and (< depth maxDepth) (> maxErr tol))
            (setq needSplit T)
          )
        )
      )

      (if needSplit
        (progn
          (setq leftSegs  (CadSetup:_FitArcSpanOcs obj norm ta tm pa pm tol maxDepth (1+ depth))
                rightSegs (CadSetup:_FitArcSpanOcs obj norm tm tb pm pb tol maxDepth (1+ depth)))
          (append leftSegs rightSegs)
        )
        (list (list pa pb bulge))
      )
    )
  )
)

;; CadSetup:FitCurveToArcSegments - Approximates a VLA curve (SPLINE/ELLIPSE) with circular arcs
;; obj  : VLA-OBJECT curve
;; norm : Target OCS normal vector (e.g. (0.0 0.0 1.0))
;; tol  : Max deviation tolerance in drawing units (default 0.5)
;; Returns alist: ((segs . ((p1 p2 bulge) ...)) (elev . z) (closed . T/nil)) or nil
(defun CadSetup:FitCurveToArcSegments (obj norm tol
                                       / t0 t1 isClosed seedN dt p0W p0E elev
                                         pa ta i tb pbW pbE pb segs spanSegs)
  (if (not (and (numberp tol) (> tol 0.0))) (setq tol 0.5))
  (if (not norm) (setq norm '(0.0 0.0 1.0)))
  (setq t0 (vl-catch-all-apply 'vlax-curve-getstartparam (list obj))
        t1 (vl-catch-all-apply 'vlax-curve-getendparam   (list obj)))
  (if (or (vl-catch-all-error-p t0) (vl-catch-all-error-p t1)
          (null t0) (null t1) (<= (abs (- t1 t0)) 1e-12))
    nil
    (progn
      (setq isClosed (vl-catch-all-apply 'vlax-curve-isclosed (list obj)))
      (if (vl-catch-all-error-p isClosed) (setq isClosed nil))
      (setq p0W (vl-catch-all-apply 'vlax-curve-getpointatparam (list obj t0)))
      (if (or (vl-catch-all-error-p p0W) (null p0W))
        nil
        (progn
          (setq p0E   (trans p0W 0 norm)
                elev  (float (if (caddr p0E) (caddr p0E) 0.0))
                pa    (list (float (car p0E)) (float (cadr p0E)))
                ta    t0
                seedN 8
                dt    (/ (- t1 t0) (float seedN))
                segs  nil
                i     1)
          (while (<= i seedN)
            (setq tb  (if (= i seedN) t1 (+ t0 (* (float i) dt)))
                  pbW (vl-catch-all-apply 'vlax-curve-getpointatparam (list obj tb)))
            (if (and (not (vl-catch-all-error-p pbW)) pbW)
              (progn
                (setq pbE      (trans pbW 0 norm)
                      pb       (list (float (car pbE)) (float (cadr pbE)))
                      spanSegs (CadSetup:_FitArcSpanOcs obj norm ta tb pa pb tol 9 0)
                      segs     (append segs spanSegs)
                      pa       pb
                      ta       tb)
              )
            )
            (setq i (1+ i))
          )
          (if segs
            (list (cons 'segs segs) (cons 'elev elev) (cons 'closed isClosed))
            nil
          )
        )
      )
    )
  )
)

(if *CadSetup-Debug*
  (princ "\n[Helpers/Help_Geometry.lsp] Geometry, bounding box & curve math loaded.")
)
(princ)
