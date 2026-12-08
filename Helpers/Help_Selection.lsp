;;; ==========================================================================
;;; Help_Selection.lsp - Selection Set Utilities & Entity Filter Engine
;;; Layer: Helpers (Level 1)
;;; ==========================================================================

(vl-load-com)

;; ===========================================================================
;; SELECTION SET CONVERSION & ITERATION
;; ===========================================================================

;; CadSetup:SsToList - Converts an AutoCAD selection set into a standard LISP list
(defun CadSetup:SsToList (ss / i lst)
  (if (and ss (= (type ss) 'PICKSET))
    (progn
      (setq i (sslength ss))
      (while (> i 0)
        (setq i (1- i))
        (setq lst (cons (ssname ss i) lst))
      )
      lst
    )
    nil
  )
)

;; CadSetup:IterateSelectionSet - Iterates over every entity in a selection set
(defun CadSetup:IterateSelectionSet (ss func / i ent)
  (if (and ss (= (type ss) 'PICKSET) func)
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i))
        (apply func (list ent))
        (setq i (1+ i))
      )
    )
  )
)

;; ===========================================================================
;; DETECTION PREDICATES
;; ===========================================================================

;; CadSetup:IsRevcloud - Checks if an entity is a Revision Cloud polyline
(defun CadSetup:IsRevcloud (ent / el etype xd)
  (if (and ent (= (type ent) 'ENAME))
    (progn
      (setq el    (entget ent '("*"))
            etype (cdr (assoc 0 el)))
      (if (= etype "LWPOLYLINE")
        (and
          (setq xd (assoc -3 el))
          (vl-some
            '(lambda (app)
               (wcmatch (strcase (car app)) "*REVCLOUD*,*CLOUD*,*REVISION*")
             )
            (cdr xd)
          )
        )
      )
    )
    nil
  )
)

;; CadSetup:IsAnnotation - Checks if an entity is an annotation or revision cloud
(defun CadSetup:IsAnnotation (ent / etype)
  (if (and ent (= (type ent) 'ENAME))
    (progn
      (setq etype (cdr (assoc 0 (entget ent))))
      (or
        (wcmatch etype "DIMENSION,LEADER,MULTILEADER,TEXT,MTEXT,TOLERANCE,TABLE")
        (CadSetup:IsRevcloud ent)
      )
    )
    nil
  )
)

;; CadSetup:IsXref - Checks if an entity is an external reference (Xref)
(defun CadSetup:IsXref (ent / el blkName blkRec)
  (if (and ent (= (type ent) 'ENAME))
    (progn
      (setq el (entget ent))
      (if (= (cdr (assoc 0 el)) "INSERT")
        (progn
          (setq blkName (cdr (assoc 2 el)))
          (if (and blkName (setq blkRec (tblsearch "BLOCK" blkName)))
            (/= 0 (logand 4 (cdr (assoc 70 blkRec))))
            nil
          )
        )
        nil
      )
    )
    nil
  )
)

;; CadSetup:IsVertical - Checks if an entity is taller than wide (Height > Width in WCS)
(defun CadSetup:IsVertical (ent / bbox pMin pMax w h)
  (if (and ent
           (= (type ent) 'ENAME)
           (setq bbox (cond
                        ((boundp 'CadSetup:GetBoundingBox) (CadSetup:GetBoundingBox ent))
                        ((boundp 'CadSetup:GetBoundingBoxDxf) (CadSetup:GetBoundingBoxDxf ent))
                        (t nil))))
    (progn
      (setq pMin (car bbox)
            pMax (cadr bbox)
            w    (abs (- (car pMax) (car pMin)))
            h    (abs (- (cadr pMax) (cadr pMin))))
      (> (- h w) 0.0001)
    )
    nil
  )
)

;; CadSetup:IsHorizontal - Checks if an entity is wider than tall (Width > Height in WCS)
(defun CadSetup:IsHorizontal (ent / bbox pMin pMax w h)
  (if (and ent
           (= (type ent) 'ENAME)
           (setq bbox (cond
                        ((boundp 'CadSetup:GetBoundingBox) (CadSetup:GetBoundingBox ent))
                        ((boundp 'CadSetup:GetBoundingBoxDxf) (CadSetup:GetBoundingBoxDxf ent))
                        (t nil))))
    (progn
      (setq pMin (car bbox)
            pMax (cadr bbox)
            w    (abs (- (car pMax) (car pMin)))
            h    (abs (- (cadr pMax) (cadr pMin))))
      (> (- w h) 0.0001)
    )
    nil
  )
)

;; ===========================================================================
;; GENERALIZED SELECTION FILTER ENGINE
;; ===========================================================================

;; CadSetup:FilterSelection
;; Filters the current pickfirst set or prompts user for selection.
;; Parameters:
;;   cmd      : Command calling identifier string (e.g., "SD", "SL")
;;   criteria : DXF 0 match pattern (string) or predicate function taking ENAME
;;   isolate  : T to keep matching entities, nil to exclude them
;;   label    : Human-readable entity description (e.g., "Dimension", "Block")
(defun CadSetup:FilterSelection (cmd criteria isolate label / *error* oldCmd ss newSS i ent match)
  (setq oldCmd (getvar 'cmdecho))

  ;; Localized Error Handler & Variable Restoration
  (defun *error* (msg)
    (if oldCmd (setvar 'cmdecho oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[" cmd "] Error: " msg))
    )
    (princ)
  )

  (setvar 'cmdecho 0)
  (setq ss (ssget "_I"))
  (if (not ss)
    (progn
      (princ (strcat "\nSelect objects to "
                     (if isolate (strcat "isolate " label "(s): ")
                                 (strcat "remove " label "(s) from: "))))
      (setq ss (ssget))
    )
  )

  (if ss
    (progn
      (setq newSS (ssadd)
            i     0)
      (while (< i (sslength ss))
        (setq ent   (ssname ss i)
              match (if (= (type criteria) 'STR)
                      (wcmatch (cdr (assoc 0 (entget ent))) criteria)
                      (apply criteria (list ent))))
        (if (if isolate match (not match))
          (ssadd ent newSS)
        )
        (setq i (1+ i))
      )
      (if (> (sslength newSS) 0)
        (progn
          (sssetfirst nil newSS)
          (princ (strcat "\n[" cmd "] " (itoa (sslength newSS))
                         (if isolate (strcat " " label "(s) selected.") " Object(s) retained.")))
        )
        (progn
          (sssetfirst nil nil)
          (princ (strcat "\n[" cmd "] No "
                         (if isolate (strcat label "(s) found in selection.")
                                     (strcat "objects remaining after removing " label "(s)."))))
        )
      )
    )
    (princ (strcat "\n[" cmd "] No objects selected."))
  )
  (setvar 'cmdecho oldCmd)
  (princ)
)

;; ===========================================================================
;; VIEWPORT MODEL-SPACE OBJECT SELECTION
;; ===========================================================================

;; CadSetup:GetViewportClipPoints
;; Extracts Paper Space boundary points from a clipped viewport boundary entity.
;; Straight LWPOLYLINEs return exact vertices; curved boundaries sample 72 points.
(defun CadSetup:GetViewportClipPoints (ent / edata typ len step dist pList)
  (if (and ent (= (type ent) 'ENAME) (setq edata (entget ent)))
    (progn
      (setq typ (cdr (assoc 0 edata)))
      (cond
        ;; Straight-edged polyline: use exact vertices
        ((and (= typ "LWPOLYLINE")
              (not (vl-some '(lambda (x) (and (= (car x) 42) (/= (cdr x) 0.0))) edata)))
         (foreach x edata
           (if (= (car x) 10)
             (setq pList (cons (trans (list (cadr x) (caddr x) 0.0) ent 0) pList))
           )
         )
         (reverse pList)
        )
        ;; Curved boundary (Circle, Ellipse, Spline, Arc-Polyline): sample 72 points
        ((member typ '("LWPOLYLINE" "POLYLINE" "CIRCLE" "ELLIPSE" "SPLINE"))
         (setq len (vl-catch-all-apply
                     'vlax-curve-getDistAtParam
                     (list ent (vlax-curve-getEndParam ent))))
         (if (and (not (vl-catch-all-error-p len)) (numberp len) (> len 0.0))
           (progn
             (setq step (/ len 72.0)
                   dist 0.0)
             (repeat 72
               (setq pList (cons (vlax-curve-getPointAtDist ent dist) pList)
                     dist  (+ dist step))
             )
             (reverse pList)
           )
         )
        )
      )
    )
  )
)

;; CadSetup:SelectViewportObjects
;; Selects all visible Model Space objects within a Layout viewport boundary
;; using a Crossing Polygon (_CP).
;; Supports:
;;   1. Already inside a floating viewport (auto-targets active viewport)
;;   2. Single pre-selected viewport in Paper Space (pickfirst)
;;   3. Interactive viewport pick prompt in Paper Space
(defun CadSetup:SelectViewportObjects (cmd / *error* oldCmd vpMax doc vpObj activeVpNum
                                             vpSS vp vpData vpNum clipEnt pts ctr w h msPts selSS)
  (defun *error* (msg)
    (if oldCmd (setvar 'cmdecho oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*,*break*")))
      (princ (strcat "\n[" cmd "] Error: " msg))
    )
    (princ)
  )

  (setq oldCmd (getvar 'cmdecho))
  (setvar 'cmdecho 0)

  (if (= (getvar "TILEMODE") 1)
    (princ (strcat "\n[" cmd "] Switch to a Layout tab (Paper Space) to run this command."))
    (progn
      (setq vpMax (and (getvar "VPMAXSTATE") (= (getvar "VPMAXSTATE") 1)))

      (cond
        ;; 1. Already inside a floating viewport -> auto-target active viewport
        ((> (getvar "CVPORT") 1)
         (setq activeVpNum (getvar "CVPORT")
               doc         (vla-get-ActiveDocument (vlax-get-acad-object))
               vpObj       (vl-catch-all-apply 'vla-get-ActivePViewport (list doc)))
         (if (and (not (vl-catch-all-error-p vpObj)) (= (type vpObj) 'VLA-OBJECT))
           (setq vp (vlax-vla-object->ename vpObj))
         )
         (if (not vp)
           (if (setq vpSS (ssget "_X" (list '(0 . "VIEWPORT")
                                            (cons 69 activeVpNum)
                                            (cons 410 (getvar "CTAB")))))
             (setq vp (ssname vpSS 0))
           )
         )
         (if (not vpMax)
           (command "_.PSPACE")
         )
        )

        ;; 2. Paper Space with a single pre-selected viewport (pickfirst)
        ((and (setq vpSS (ssget "_I" '((0 . "VIEWPORT"))))
              (= (sslength vpSS) 1))
         (setq vp (ssname vpSS 0))
         (sssetfirst nil nil)
        )

        ;; 3. Paper Space prompt to pick a viewport
        (T
         (sssetfirst nil nil)
         (princ (strcat "\n[" cmd "] Select a viewport: "))
         (if (setq vpSS (ssget ":S:E" '((0 . "VIEWPORT"))))
           (setq vp (ssname vpSS 0))
         )
        )
      )

      (if vp
        (progn
          (setq vpData  (entget vp)
                vpNum   (cdr (assoc 69 vpData))
                clipEnt (cdr (assoc 340 vpData)))

          ;; Verify the viewport is turned on
          (if (<= (cdr (assoc 68 vpData)) 0)
            (princ (strcat "\n[" cmd "] The selected viewport is turned off."))
            (progn
              ;; Get Paper Space boundary points (clipped or rectangular)
              (if clipEnt
                (setq pts (CadSetup:GetViewportClipPoints clipEnt))
              )
              (if (not pts)
                (setq ctr (cdr (assoc 10 vpData))
                      w   (/ (cdr (assoc 40 vpData)) 2.0)
                      h   (/ (cdr (assoc 41 vpData)) 2.0)
                      pts (list
                            (list (- (car ctr) w) (- (cadr ctr) h) 0.0)
                            (list (+ (car ctr) w) (- (cadr ctr) h) 0.0)
                            (list (+ (car ctr) w) (+ (cadr ctr) h) 0.0)
                            (list (- (car ctr) w) (+ (cadr ctr) h) 0.0)
                          ))
              )

              ;; Zoom to viewport in Paper Space so off-screen objects aren't missed, then enter Model Space
              (if (not vpMax)
                (progn
                  (command "_.ZOOM" "_O" vp "")
                  (command "_.MSPACE")
                  (setvar "CVPORT" vpNum)
                )
              )

              ;; Convert points from Paper Space DCS (3) -> Model Space DCS (2) -> Current UCS (1)
              (setq msPts (mapcar '(lambda (p) (trans (trans p 3 2) 2 1)) pts))

              ;; Select visible objects using Crossing Polygon (_CP)
              (if (setq selSS (ssget "_CP" msPts))
                (progn
                  (sssetfirst nil selSS)
                  (princ (strcat "\n[" cmd "] " (itoa (sslength selSS)) " object(s) selected."))
                )
                (princ (strcat "\n[" cmd "] No visible objects found in the selected viewport."))
              )
            )
          )
        )
        (princ (strcat "\n[" cmd "] No viewport selected."))
      )
    )
  )

  (setvar 'cmdecho oldCmd)
  (princ)
)

(if *CadSetup-Debug*
  (princ "\n[Helpers/Help_Selection.lsp] Selection filter & iteration engine loaded.")
)
(princ)
