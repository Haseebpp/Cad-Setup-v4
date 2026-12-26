;;; ============================================================================
;;; 00_A2D_Config.lsp - Configuration, LISP Table Engine, Profiles & Reloader
;;; Suite  : Auto2DProjector Modular Drafting Software
;;; Role   : Level 0 - Config & Pure-Data LISP Seam
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; SECTION 1: DEFAULT RUNTIME CONFIGURATION & FALLBACK TABLES
;;; ----------------------------------------------------------------------------
(setq *A2D-CFG*
  (list
    ;; Sheet & Scale geometry in millimeters (synced with Config/A2D_PaperSizes.lsp)
    (cons 'paper-id           "ISO_A1_L")
    (cons 'custom-sheet-w     841.0)
    (cons 'custom-sheet-h     594.0)
    (cons 'sheet-w            841.0)
    (cons 'sheet-h            594.0)
    (cons 'margin-left        20.0)
    (cons 'margin-other       10.0)
    (cons 'tb-w               185.0)
    (cons 'tb-h               58.0)
    (cons 'sheet-2d-suffix    "_2D")
    (cons 'scale-mode         "AUTO")
    (cons 'fixed-scale        "1:10")
    (cons 'proj-angle         3)
    (cons 'titleblock-mode    "PROCEDURAL")
    (cons 'titleblock-block   "NONE")
    (cons 'auto-pdf-setup     1)

    ;; Views & Color Controls
    (cons 'views-enabled      "FRONT|TOP|RIGHT|ISO")
    (cons 'show-hidden        0)
    (cons 'hidden-transparency 90)
    (cons 'enable-elev-fill   0)
    (cons 'elev-fill-mode     "OCCLUDED")
    (cons 'elev-fill-transparency 50)
    (cons 'color-mode         "SOLID_COLOR")
    (cons 'enable-2d-sheets   0)
    (cons 'enable-3d-sheet    0)
    (cons 'vs-3d-primary      "Shaded with edges")
    (cons 'max-explode-depth  16)
    (cons 'max-color-solprof  48)

    ;; Algorithmic Section Cut parameters
    (cons 'auto-sections      1)
    (cons 'section-axes       "X|Y")
    (cons 'kde-samples        64)
    (cons 'section-min-occ    2)
    (cons 'section-thresh     1.30)
    (cons 'max-sections       3)
    (cons 'hatch-pattern      "ANSI31")
    (cons 'hatch-scale-mm     1.8)

    ;; Algorithmic Detail Cutout parameters
    (cons 'auto-details       1)
    (cons 'detail-shape       "BOX")
    (cons 'micro-ratio        0.20)
    (cons 'dbscan-eps-ratio   0.12)
    (cons 'dbscan-minpts      3)
    (cons 'detail-thresh      10.5)
    (cons 'max-details        3)
    (cons 'detail-default-mag 3.0)
    (cons 'clip-segments      36)

    ;; Auto-Dimensioning & Density parameters
    (cons 'dim-density        0)
    (cons 'dim-style-mode     "ARCH_TICK")
    (cons 'dim-scopes         "PRIMARY|HOLES")
    (cons 'dim-txt-h          2.8)
    (cons 'dim-arrow-sz       2.5)
    (cons 'dim-tier1-off      15.0)
    (cons 'dim-tier2-off      26.0)
    (cons 'dim-min-gap-mm     13.0)
    (cons 'dim-max-chains     6)
    (cons 'dim-max-cyls       3)

    ;; Automated Leader Generation parameters
    (cons 'enable-leaders     0)
    (cons 'leader-mode        "MATERIAL_THK")
    (cons 'leader-scopes      "PRIMARY|SECTION")
    (cons 'leader-dedup       1)
    (cons 'leader-max-per-view 8)
    (cons 'leader-bom-table   0)

    ;; Entropy, Simulated Annealing Packing & Whitespace Relaxation
    (cons 'voxel-res          5)
    (cons 'pack-gap-mm        16.0)
    (cons 'ms-model-gap-ratio 1.35)
    (cons 'target-fill-ratio  0.76)
    (cons 'sa-iterations      48)
    (cons 'relax-iterations   16)
  )
)

(setq *A2D-PAPERS*
  '(("ISO_A1_L" "ISO A1 Landscape (841x594)" 841.0 594.0 "Landscape" 20.0 10.0 185.0 58.0 "DWG To PDF.pc3" "ISO_full_bleed_A1_(841.00_x_594.00_MM)")
    ("ISO_A3_L" "ISO A3 Landscape (420x297)" 420.0 297.0 "Landscape" 15.0  8.0 155.0 48.0 "DWG To PDF.pc3" "ISO_full_bleed_A3_(420.00_x_297.00_MM)"))
)

(setq *A2D-LAYERS*
  '(("VISIBLE"   "A2D-VISIBLE"   4   "0;110;150"   "Continuous" 25 1 1 "Visible Projected Edges")
    ("HIDDEN"    "A2D-HIDDEN"    9   "110;115;120" "HIDDEN"     15 1 1 "Hidden Occluded Edges")
    ("ELEVATION" "A2D-ELEVATION" 8   "200;200;200" "Continuous"  5 1 1 "Elevation Solid Color Fills")
    ("SECTION"   "A2D-SECTION"   3   "0;120;50"    "Continuous" 30 1 1 "Section Cut Face Boundaries and Hatching")
    ("DETAIL"  "A2D-DETAIL"  4   "0;127;95"    "DASHED"     18 1 1 "Popup Detail Callout Frames")
    ("CUTLINE" "A2D-CUTLINE" 1   "180;0;0"     "CENTER"     35 1 1 "Section Cutting Plane Lines")
    ("DIM"     "A2D-DIM"     20  "180;75;0"    "Continuous" 18 1 1 "Auto-Generated Dimensions")
    ("LEDR"    "A2D-LEDR"    252 "80;80;80"    "Continuous" 15 1 1 "Auto-Generated MLeaders and Balloons")
    ("ANNO"    "A2D-ANNO"    2   "170;115;0"   "Continuous" 25 1 1 "View Titles Tags and Schedules")
    ("BORDER"  "A2D-BORDER"  7   "0;0;0"       "Continuous" 35 1 0 "Sheet Margin Border")
    ("TITLE"   "A2D-TITLE"   3   "0;120;50"    "Continuous" 35 1 0 "Titleblock Geometry")
    ("VPFRAME" "A2D-VPFRAME" 250 "30;30;30"    "Continuous"  5 0 1 "Non-Plotting Viewport and View Meta Frames")
    ("STAGE"   "A2D-STAGE"   6   "200;80;200"  "Continuous" 25 0 1 "Interactive 3D Staging Gizmos (Non-Plotting)")
    ("ZONE"    "A2D-ZONE"    40  "245;185;60"  "DASHED"     18 0 1 "3-Level Assembly & 2D Canonical Grid Zone Boxes (Hidden by Default)"))
)

(setq *A2D-SETTINGS-DATA* nil)
(setq *A2D-SETTINGS-SCHEMA-DATA* nil)
(setq *A2D-SETTINGS-PROFILES* '("Current" "Profile_Auto_Balanced" "Profile_Shop_Dense" "Profile_Research_Lab"))
(setq *A2D-PROFILES* '("Current" "Profile_Auto_Balanced" "Profile_Shop_Dense" "Profile_Research_Lab"))
(setq *A2D-ACTIVE-PROFILE* "Current")
(setq *A2D-CFG-STACK* nil)
(setq *A2D-BOOL-KEYS*
  '(auto-cluster-loose auto-report-log auto-telemetry-csv auto-paper-select
    auto-pdf-setup auto-adaptive-views auto-add-asym-views show-hidden
    enable-elev-fill enable-2d-sheets enable-3d-sheet auto-adaptive-budget
    auto-sections auto-details auto-adaptive-dim enable-leaders
    leader-dedup leader-bom-table))

;; Fallback stage baseline seeding data (overwritten by Config/A2D_Stage.lsp)
(setq *A2D-STAGE-SEED-CONFIG*
  '((seed-mode    "PROMPT"   "")
    (seed-default "Baseline" "")))
(setq *A2D-STAGE-VIEWS-DATA*
  '(("FRONT"  T "") ("TOP" T "") ("RIGHT" T "") ("LEFT" T "")
    ("BACK"   T "") ("BOTTOM" T "") ("ISO" T "")))
(setq *A2D-STAGE-SECTIONS-DATA*
  '(("X" 0.50 nil T "")
    ("Y" 0.50 nil T "")))

(defun a2d:cfg (key) (cdr (assoc key *A2D-CFG*)))

(defun a2d:cfg-or (key defVal / pair)
  (setq pair (assoc key *A2D-CFG*))
  (if (and pair (not (null (cdr pair))))
    (cdr pair)
    defVal
  )
)

(defun a2d:set-cfg (key val / pair)
  (if (setq pair (assoc key *A2D-CFG*))
    (setq *A2D-CFG* (subst (cons key val) pair *A2D-CFG*))
    (setq *A2D-CFG* (cons (cons key val) *A2D-CFG*))
  )
  val
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: PATH RESOLUTION, UNDO WRAPPERS & STRING HELPERS
;;; ----------------------------------------------------------------------------

(defun a2d:root-dir ( / p )
  (cond
    ((and (fboundp 'CadSetup:GetDir)
          (setq p (CadSetup:GetDir))
          (vl-file-directory-p (strcat p "\\Commands\\10_Auto2DProjector")))
     (strcat p "\\Commands\\10_Auto2DProjector"))
    ((and (setq p (findfile "00_A2D_Config.lsp"))
          (setq p (vl-filename-directory p))
          (vl-file-directory-p p))
     (vl-string-right-trim "\\/" p))
    (T nil)
  )
)

(defun a2d:config-path (fileName / root)
  (setq root (a2d:root-dir))
  (if root (strcat root "\\Config\\" fileName) nil)
)

(defun a2d:schema-path (fileName / root)
  (setq root (a2d:root-dir))
  (if root (strcat root "\\Schemas\\" fileName) nil)
)

(defun a2d:ui-path (fileName / root)
  (setq root (a2d:root-dir))
  (if root (strcat root "\\UI\\" fileName) nil)
)

(defun a2d:undo-start (doc)
  (if (fboundp 'CadSetup:UndoStart)
    (CadSetup:UndoStart)
    (if doc (vl-catch-all-apply 'vla-StartUndoMark (list doc)))
  )
)

(defun a2d:undo-end (doc)
  (if (fboundp 'CadSetup:UndoEnd)
    (CadSetup:UndoEnd)
    (if doc (vl-catch-all-apply 'vla-EndUndoMark (list doc)))
  )
)

(defun a2d:undo-reset (doc)
  (if (fboundp 'CadSetup:UndoReset)
    (CadSetup:UndoReset)
    (if doc (vl-catch-all-apply 'vla-EndUndoMark (list doc)))
  )
)

(defun a2d:split-delim (str delim / res pos ch acc)
  (if (or (null str) (= str ""))
    nil
    (progn
      (setq acc "" res nil pos 1)
      (while (<= pos (strlen str))
        (setq ch (substr str pos 1))
        (if (= ch delim)
          (setq res (cons acc res) acc "")
          (setq acc (strcat acc ch))
        )
        (setq pos (1+ pos))
      )
      (reverse (cons acc res))
    )
  )
)

(defun a2d:pipe-split (str)
  (vl-remove "" (a2d:split-delim str "|"))
)

(defun a2d:pipe-join (lst / out item)
  (setq out "")
  (foreach item lst
    (if (and item (/= item ""))
      (setq out (if (= out "") item (strcat out "|" item)))
    )
  )
  out
)

(defun a2d:parse-scale-str (str / parts a b)
  (if (or (null str) (= str ""))
    0.1
    (progn
      (setq parts (a2d:split-delim (vl-string-trim " " str) ":"))
      (if (= (length parts) 2)
        (progn
          (setq a (atof (car parts))
                b (atof (cadr parts)))
          (if (and (> a 0.0) (> b 0.0)) (/ a b) 0.1)
        )
        (progn
          (setq a (atof str))
          (if (> a 0.0) a 0.1)
        )
      )
    )
  )
)

(defun a2d:layer-name (roleKey / row)
  (setq row (assoc (strcase roleKey) *A2D-LAYERS*))
  (if row (nth 1 row) (strcat "A2D-" (strcase roleKey)))
)

(defun a2d:freeze-3d-layers-csv ( / names row out)
  (setq names nil)
  (foreach row *A2D-LAYERS*
    (if (= (nth 7 row) 1)
      (setq names (cons (nth 1 row) names))
    )
  )
  (setq names (reverse names) out "")
  (foreach row names
    (setq out (if (= out "") row (strcat out "," row)))
  )
  out
)

(defun a2d:apply-paper (paperId / rec sw sh)
  (setq rec (assoc (strcase paperId) *A2D-PAPERS*))
  (if rec
    (progn
      (a2d:set-cfg 'paper-id (nth 0 rec))
      (if (= (strcase (nth 0 rec)) "CUSTOM")
        (setq sw (a2d:cfg 'custom-sheet-w)
              sh (a2d:cfg 'custom-sheet-h))
        (setq sw (nth 2 rec)
              sh (nth 3 rec))
      )
      (a2d:set-cfg 'sheet-w      (if (and sw (> sw 50.0)) sw 841.0))
      (a2d:set-cfg 'sheet-h      (if (and sh (> sh 50.0)) sh 594.0))
      (a2d:set-cfg 'margin-left  (nth 5 rec))
      (a2d:set-cfg 'margin-other (nth 6 rec))
      (a2d:set-cfg 'tb-w         (nth 7 rec))
      (a2d:set-cfg 'tb-h         (nth 8 rec))
    )
  )
  rec
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: PURE-DATA LISP CONFIG LOADER, WRITER & PROFILE MANAGEMENT
;;; ----------------------------------------------------------------------------

;; Retained for Logs/a2d-auto_telemetry.csv in 10_A2D_Orchestrator.lsp
(defun a2d:csv-escape (val / s i ch out needsQ)
  (setq s (vl-princ-to-string val)
        needsQ (or (vl-string-search "," s)
                   (vl-string-search "\"" s)
                   (vl-string-search "\n" s)))
  (if (not needsQ)
    s
    (progn
      (setq out "\"" i 1)
      (while (<= i (strlen s))
        (setq ch (substr s i 1))
        (setq out (strcat out (if (= ch "\"") "\"\"" ch)))
        (setq i (1+ i))
      )
      (strcat out "\"")
    )
  )
)

;; Normalize LISP T/nil (or 1/0) to integer 1/0 for internal engine compatibility
(defun a2d:bool->int (val)
  (cond
    ((eq val T) 1)
    ((null val) 0)
    ((numberp val) (if (/= val 0) 1 0))
    ((= (type val) 'STR)
     (if (member (strcase (vl-string-trim " \t" val)) '("T" "1" "TRUE" "YES" "ON")) 1 0))
    (T 0)
  )
)

;; Look up a key's schema row in *A2D-SETTINGS-SCHEMA-DATA*: (Key Category Type Constraint Default)
(defun a2d:settings-schema-find (keySym)
  (if (and keySym (boundp '*A2D-SETTINGS-SCHEMA-DATA*) (listp *A2D-SETTINGS-SCHEMA-DATA*))
    (assoc keySym *A2D-SETTINGS-SCHEMA-DATA*)
    nil
  )
)

;; Detect whether a settings table row represents a boolean key (schema-first, with fallback)
(defun a2d:settings-row-bool-p (rec / keySym sRow v i isBool)
  (setq keySym (car rec)
        sRow   (a2d:settings-schema-find keySym)
        isBool (cond
                 (sRow (eq (nth 2 sRow) 'BOOL))
                 ((member keySym *A2D-BOOL-KEYS*) T)
                 (T nil)))
  (if (and (null sRow) (not isBool))
    (progn
      (setq i 1)
      (while (and (not isBool) (<= i 4) (< i (length rec)))
        (setq v (nth i rec))
        (if (or (eq v T) (null v)) (setq isBool T))
        (setq i (1+ i))
      )
    )
  )
  isBool
)

;; Validate a hand-edited Config/A2D_Settings.lsp value against *A2D-SETTINGS-SCHEMA-DATA*.
;; Returns normalized runtime value (BOOL -> 1/0). Warns & falls back to schema Default if invalid.
(defun a2d:validate-setting-value (keySym rawVal / sRow typ lim defVal ok errReason u parts a b)
  (setq sRow (a2d:settings-schema-find keySym))
  (if (null sRow)
    (if (member keySym *A2D-BOOL-KEYS*) (a2d:bool->int rawVal) rawVal)
    (progn
      (setq typ    (nth 2 sRow)
            lim    (nth 3 sRow)
            defVal (nth 4 sRow)
            ok     T
            errReason nil)
      (cond
        ((eq typ 'BOOL)
         (if (or (eq rawVal T) (null rawVal) (and (numberp rawVal) (or (= rawVal 0) (= rawVal 1))))
           (setq rawVal (a2d:bool->int rawVal))
           (setq ok nil errReason "expected T or nil")
         ))
        ((eq typ 'INT)
         (if (and (numberp rawVal)
                  (or (null lim) (and (>= rawVal (nth 0 lim)) (<= rawVal (nth 1 lim)))))
           (setq rawVal (fix rawVal))
           (setq ok nil errReason (if lim (strcat "expected INT in [" (itoa (nth 0 lim)) ".." (itoa (nth 1 lim)) "]") "expected INT"))
         ))
        ((eq typ 'REAL)
         (if (and (numberp rawVal)
                  (or (null lim) (and (>= (float rawVal) (float (nth 0 lim))) (<= (float rawVal) (float (nth 1 lim))))))
           (setq rawVal (float rawVal))
           (setq ok nil errReason (if lim (strcat "expected REAL in [" (rtos (nth 0 lim) 2 3) ".." (rtos (nth 1 lim) 2 3) "]") "expected REAL"))
         ))
        ((eq typ 'ENUM)
         (if (and (= (type rawVal) 'STR)
                  (setq u (strcase (vl-string-trim " \t" rawVal)))
                  (or (null lim) (member u lim)))
           (setq rawVal u)
           (setq ok nil errReason "invalid ENUM option")
         ))
        ((eq typ 'PAPER)
         (if (and (= (type rawVal) 'STR)
                  (setq u (strcase (vl-string-trim " \t" rawVal)))
                  (or (null *A2D-PAPERS*) (assoc u *A2D-PAPERS*)))
           (setq rawVal u)
           (setq ok nil errReason "unknown PaperID")
         ))
        ((eq typ 'SCALE)
         (if (= (type rawVal) 'STR)
           (progn
             (setq parts (a2d:split-delim (vl-string-trim " \t" rawVal) ":"))
             (cond
               ((and (= (length parts) 2)
                     (> (setq a (atof (nth 0 parts))) 0.0)
                     (> (setq b (atof (nth 1 parts))) 0.0))
                (setq rawVal (vl-string-trim " \t" rawVal)))
               ((and (= (length parts) 1) (> (atof rawVal) 0.0))
                (setq rawVal (vl-string-trim " \t" rawVal)))
               (T (setq ok nil errReason "expected scale like 1:10"))
             )
           )
           (setq ok nil errReason "expected scale string")
         ))
        ((eq typ 'STR)
         (if (= (type rawVal) 'STR)
           (setq rawVal rawVal)
           (setq ok nil errReason "expected string")
         ))
      )
      (if ok
        rawVal
        (progn
          (princ (strcat "\n[A2D CFG WARN] " (strcase (vl-symbol-name keySym) T)
                         " = " (vl-prin1-to-string rawVal)
                         " (" errReason "); using default " (vl-prin1-to-string defVal) "."))
          (if (eq typ 'BOOL) (a2d:bool->int defVal) defVal)
        )
      )
    )
  )
)

;; Load all pure-data Schemas/*.lsp files (called before Config/*.lsp)
(defun a2d:load-all-schemas ()
  (a2d:safe-load-config-lsp (a2d:schema-path "A2D_Settings_Schema.lsp"))
  (a2d:safe-load-config-lsp (a2d:schema-path "A2D_StageCard_Schema.lsp"))
  (a2d:safe-load-config-lsp (a2d:schema-path "A2D_R2L_Schema.lsp"))
  (a2d:safe-load-config-lsp (a2d:schema-path "A2D_MasterCache_Schema.lsp"))
  T
)

;; Safe file loader for pure-data Config/*.lsp files
(defun a2d:safe-load-config-lsp (path / res)
  (if (and path (findfile path))
    (progn
      (setq res (vl-catch-all-apply 'load (list path)))
      (if (vl-catch-all-error-p res)
        (progn
          (princ (strcat "\n[A2D CFG ERR] " path ": " (vl-catch-all-error-message res)))
          nil
        )
        T
      )
    )
    nil
  )
)

;; Load Config/A2D_PaperSizes.lsp -> *A2D-PAPERS*
(defun a2d:load-papers-lsp ( / p rec out)
  (setq p (a2d:config-path "A2D_PaperSizes.lsp"))
  (if (and (a2d:safe-load-config-lsp p)
           (boundp '*A2D-PAPERS-DATA*)
           (listp *A2D-PAPERS-DATA*))
    (progn
      (setq out nil)
      (foreach rec *A2D-PAPERS-DATA*
        (if (>= (length rec) 11)
          (setq out
            (cons
              (list (strcase (vl-princ-to-string (nth 0 rec)))
                    (vl-princ-to-string (nth 1 rec))
                    (float (nth 2 rec))
                    (float (nth 3 rec))
                    (vl-princ-to-string (nth 4 rec))
                    (float (nth 5 rec))
                    (float (nth 6 rec))
                    (float (nth 7 rec))
                    (float (nth 8 rec))
                    (vl-princ-to-string (nth 9 rec))
                    (vl-princ-to-string (nth 10 rec)))
              out))
        )
      )
      (if out (setq *A2D-PAPERS* (reverse out)))
      T
    )
    nil
  )
)

;; Load Config/A2D_Layers.lsp -> *A2D-LAYERS* (normalizing Plot & FreezeIn3D T/nil -> 1/0)
(defun a2d:load-layers-lsp ( / p rec out)
  (setq p (a2d:config-path "A2D_Layers.lsp"))
  (if (and (a2d:safe-load-config-lsp p)
           (boundp '*A2D-LAYERS-DATA*)
           (listp *A2D-LAYERS-DATA*))
    (progn
      (setq out nil)
      (foreach rec *A2D-LAYERS-DATA*
        (if (>= (length rec) 9)
          (setq out
            (cons
              (list (strcase (vl-princ-to-string (nth 0 rec)))
                    (vl-princ-to-string (nth 1 rec))
                    (fix (nth 2 rec))
                    (vl-princ-to-string (nth 3 rec))
                    (vl-princ-to-string (nth 4 rec))
                    (fix (nth 5 rec))
                    (a2d:bool->int (nth 6 rec))
                    (a2d:bool->int (nth 7 rec))
                    (vl-princ-to-string (nth 8 rec)))
              out))
        )
      )
      (if out (setq *A2D-LAYERS* (reverse out)))
      T
    )
    nil
  )
)

;; Load Config/A2D_Stage.lsp (baseline seeding prompt, views & sections)
(defun a2d:load-stage-lsp ( / p)
  (setq p (a2d:config-path "A2D_Stage.lsp"))
  (a2d:safe-load-config-lsp p)
)

;; Stage baseline accessors (read from Config/A2D_Stage.lsp with safe defaults)
(defun a2d:stage-seed-mode ( / row v)
  (setq row (if (boundp '*A2D-STAGE-SEED-CONFIG*) (assoc 'seed-mode *A2D-STAGE-SEED-CONFIG*) nil)
        v   (if row (strcase (vl-string-trim " \t" (vl-princ-to-string (nth 1 row)))) "PROMPT"))
  (if (member v '("PROMPT" "BASELINE" "AUTOKDE")) v "PROMPT")
)

(defun a2d:stage-seed-default ( / row v)
  (setq row (if (boundp '*A2D-STAGE-SEED-CONFIG*) (assoc 'seed-default *A2D-STAGE-SEED-CONFIG*) nil)
        v   (if row (strcase (vl-string-trim " \t" (vl-princ-to-string (nth 1 row)))) "BASELINE"))
  (if (= v "AUTOKDE") "AutoKDE" "Baseline")
)

(defun a2d:stage-baseline-views ( / row out)
  (setq out nil)
  (if (and (boundp '*A2D-STAGE-VIEWS-DATA*) (listp *A2D-STAGE-VIEWS-DATA*))
    (foreach row *A2D-STAGE-VIEWS-DATA*
      (if (and (>= (length row) 2) (= (a2d:bool->int (nth 1 row)) 1))
        (setq out (cons (strcase (vl-princ-to-string (nth 0 row))) out))
      )
    )
  )
  (if out (reverse out) '("FRONT" "TOP" "RIGHT" "LEFT" "BACK" "BOTTOM" "ISO"))
)

(defun a2d:stage-baseline-sections ( / row ax ratio flip out)
  (setq out nil)
  (if (and (boundp '*A2D-STAGE-SECTIONS-DATA*) (listp *A2D-STAGE-SECTIONS-DATA*))
    (foreach row *A2D-STAGE-SECTIONS-DATA*
      (if (and (>= (length row) 4) (= (a2d:bool->int (nth 3 row)) 1))
        (progn
          (setq ax    (strcase (vl-princ-to-string (nth 0 row)))
                ratio (if (numberp (nth 1 row)) (max 0.0 (min 1.0 (float (nth 1 row)))) 0.5)
                flip  (= (a2d:bool->int (nth 2 row)) 1))
          (if (member ax '("X" "Y" "Z"))
            (setq out (cons (list ax ratio flip) out))
          )
        )
      )
    )
  )
  (if out (reverse out) '(("X" 0.50 nil) ("Y" 0.50 nil)))
)

(defun a2d:stage-dismantle-cfg (keySym defVal / row)
  (setq row (if (and (boundp '*A2D-STAGE-DISMANTLE-CONFIG*)
                     (listp *A2D-STAGE-DISMANTLE-CONFIG*))
              (assoc keySym *A2D-STAGE-DISMANTLE-CONFIG*)
              nil))
  (if (and row (>= (length row) 2))
    (nth 1 row)
    defVal
  )
)

;; Extract profile column values from *A2D-SETTINGS-DATA* into a cfg alist
(defun a2d:extract-settings-profile (tableData profList profName /
                                     colIdx idx pName rec keySym rawVal val outCfg isBool)
  (setq colIdx nil idx 1)
  (foreach pName profList
    (if (and (null colIdx) profName (= (strcase pName) (strcase profName)))
      (setq colIdx idx)
    )
    (setq idx (1+ idx))
  )
  (if (null colIdx) (setq colIdx 1))
  (setq outCfg nil)
  (foreach rec tableData
    (if (> (length rec) colIdx)
      (progn
        (setq keySym (car rec)
              isBool (a2d:settings-row-bool-p rec)
              rawVal (nth colIdx rec))
        (if (and isBool (not (member keySym *A2D-BOOL-KEYS*)))
          (setq *A2D-BOOL-KEYS* (cons keySym *A2D-BOOL-KEYS*))
        )
        (if (and keySym (= (type keySym) 'SYM))
          (progn
            (setq val (a2d:validate-setting-value keySym rawVal))
            (setq outCfg (cons (cons keySym val) outCfg))
          )
        )
      )
    )
  )
  (reverse outCfg)
)

(defun a2d:merge-cfg-alist (baseCfg overrideCfg / res pair existing)
  (setq res baseCfg)
  (foreach pair overrideCfg
    (if (setq existing (assoc (car pair) res))
      (setq res (subst pair existing res))
      (setq res (cons pair res))
    )
  )
  res
)

;; Format a LISP value literal for aligned Config/A2D_Settings.lsp output
(defun a2d:lisp-escape-str (s / i len ch out)
  (setq out "\"" i 1 len (strlen s))
  (while (<= i len)
    (setq ch (substr s i 1))
    (cond
      ((= ch "\\") (setq out (strcat out "\\\\")))
      ((= ch "\"") (setq out (strcat out "\\\"")))
      (T           (setq out (strcat out ch)))
    )
    (setq i (1+ i))
  )
  (strcat out "\"")
)

(defun a2d:format-lisp-cell (val isBool / s)
  (cond
    (isBool
     (if (= (a2d:bool->int val) 1) "T" "nil"))
    ((eq val T) "T")
    ((null val) "nil")
    ((= (type val) 'STR) (a2d:lisp-escape-str val))
    ((= (type val) 'INT) (itoa val))
    ((= (type val) 'REAL)
     (setq s (rtos val 2 4))
     (if (and (vl-string-search "." s) (> (strlen s) 1))
       (progn
         (while (and (> (strlen s) 2) (= (substr s (strlen s) 1) "0")
                     (/= (substr s (1- (strlen s)) 1) "."))
           (setq s (substr s 1 (1- (strlen s))))
         )
         s
       )
       (strcat s ".0")
     ))
    (T (vl-princ-to-string val))
  )
)

(defun a2d:pad-right (str width / pad)
  (setq pad (- width (strlen str)))
  (if (> pad 0)
    (progn
      (while (> pad 0)
        (setq str (strcat str " ")
              pad (1- pad))
      )
      str
    )
    (strcat str " ")
  )
)

(defun a2d:settings-category-of (keySym / sRow)
  (setq sRow (a2d:settings-schema-find keySym))
  (if sRow
    (nth 1 sRow)
    (cdr (assoc keySym
           '((auto-select-mode   . "AutoPipeline")
             (paper-id           . "Sheet")
             (views-enabled      . "Views")
             (auto-gci-w-entropy . "AutoMath")
             (auto-sections      . "Sections")
             (auto-details       . "Details")
             (dim-density        . "Dims")
             (enable-leaders     . "Leaders")
             (voxel-res          . "Optimizer"))))
  )
)

;; Write *A2D-SETTINGS-DATA* (with updated Current values from cfgAlist) as aligned .lsp
(defun a2d:write-settings-lsp (targetPath cfgAlist tableData profList /
                               fp updatedRows rec keySym isBool pair newCur newRec
                               wKey wC1 wC2 wC3 wC4 sKey s1 s2 s3 s4 sDesc
                               catName prevCat line p item)
  (if (and targetPath tableData (setq fp (open targetPath "w")))
    (progn
      ;; Build updated rows and measure column widths for clean space-padded alignment
      (setq updatedRows nil
            wKey 26 wC1 32 wC2 28 wC3 23 wC4 32)
      (foreach rec tableData
        (setq keySym (car rec)
              isBool (a2d:settings-row-bool-p rec)
              pair   (assoc keySym cfgAlist)
              newCur (if pair
                       (if isBool (= (a2d:bool->int (cdr pair)) 1) (cdr pair))
                       (nth 1 rec))
              newRec (list keySym
                           newCur
                           (nth 2 rec)
                           (nth 3 rec)
                           (nth 4 rec)
                           (if (>= (length rec) 6) (nth 5 rec) ""))
              sKey   (strcase (vl-symbol-name keySym) T)
              s1     (a2d:format-lisp-cell (nth 1 newRec) isBool)
              s2     (a2d:format-lisp-cell (nth 2 newRec) isBool)
              s3     (a2d:format-lisp-cell (nth 3 newRec) isBool)
              s4     (a2d:format-lisp-cell (nth 4 newRec) isBool))
        (if (> (+ (strlen sKey) 2) wKey) (setq wKey (+ (strlen sKey) 2)))
        (if (> (+ (strlen s1) 2)   wC1)  (setq wC1  (+ (strlen s1) 2)))
        (if (> (+ (strlen s2) 2)   wC2)  (setq wC2  (+ (strlen s2) 2)))
        (if (> (+ (strlen s3) 2)   wC3)  (setq wC3  (+ (strlen s3) 2)))
        (if (> (+ (strlen s4) 2)   wC4)  (setq wC4  (+ (strlen s4) 2)))
        (setq updatedRows (cons (list newRec isBool sKey s1 s2 s3 s4) updatedRows))
      )
      (setq updatedRows (reverse updatedRows))

      (write-line ";;; ==========================================================================" fp)
      (write-line ";;; A2D_Settings.lsp - Master Auto2DProjector Settings & Profiles Dictionary" fp)
      (write-line ";;; Suite : Auto2DProjector Modular Drafting Software" fp)
      (write-line ";;; Role  : Config (Pure Data - Hot-Reloaded on A2D / A2S / A2B / A2D-RELOAD)" fp)
      (write-line ";;; ==========================================================================" fp)
      (write-line "" fp)
      (write-line ";; ===========================================================================" fp)
      (write-line ";; MASTER SETTINGS TABLE" fp)
      (write-line ";; Columns: (Key | Current | Profile_Auto_Balanced | Profile_Shop_Dense | Profile_Research_Lab | Description)" fp)
      (write-line ";; Booleans use idiomatic LISP T / nil (normalized to 1 / 0 at load time)." fp)
      (write-line ";; ===========================================================================" fp)
      (write-line "(setq *A2D-SETTINGS-PROFILES*" fp)
      (setq line "  '(")
      (foreach p profList
        (setq line (strcat line (if (= line "  '(") "" " ") (a2d:lisp-escape-str p)))
      )
      (write-line (strcat line ")") fp)
      (write-line ")" fp)
      (write-line "" fp)
      (write-line "(setq *A2D-SETTINGS-DATA* '(" fp)

      (setq prevCat nil)
      (foreach item updatedRows
        (setq newRec  (nth 0 item)
              keySym  (car newRec)
              sKey    (nth 2 item)
              s1      (nth 3 item)
              s2      (nth 4 item)
              s3      (nth 5 item)
              s4      (nth 6 item)
              sDesc   (a2d:lisp-escape-str (if (nth 5 newRec) (vl-princ-to-string (nth 5 newRec)) ""))
              catName (a2d:settings-category-of keySym))
        (if (and catName (/= catName prevCat))
          (progn
            (write-line "" fp)
            (write-line (strcat "  ;; " catName) fp)
            (setq prevCat catName)
          )
        )
        (write-line
          (strcat "  ("
                  (a2d:pad-right sKey wKey)
                  (a2d:pad-right s1   wC1)
                  (a2d:pad-right s2   wC2)
                  (a2d:pad-right s3   wC3)
                  (a2d:pad-right s4   wC4)
                  sDesc ")")
          fp)
      )
      (write-line "" fp)
      (write-line "))" fp)
      (write-line "(princ)" fp)
      (close fp)
      (mapcar 'car updatedRows)
    )
    nil
  )
)

(defun a2d:load-settings-lsp ( / p prof profList parsedCfg)
  (setq p    (a2d:config-path "A2D_Settings.lsp")
        prof (if *A2D-ACTIVE-PROFILE* *A2D-ACTIVE-PROFILE* "Current"))
  (if (and (a2d:safe-load-config-lsp p)
           (boundp '*A2D-SETTINGS-DATA*)
           (listp *A2D-SETTINGS-DATA*))
    (progn
      (setq profList  (if (and (boundp '*A2D-SETTINGS-PROFILES*) (listp *A2D-SETTINGS-PROFILES*))
                        *A2D-SETTINGS-PROFILES*
                        '("Current" "Profile_Auto_Balanced" "Profile_Shop_Dense" "Profile_Research_Lab"))
            *A2D-PROFILES* profList
            parsedCfg (a2d:extract-settings-profile *A2D-SETTINGS-DATA* profList prof)
            *A2D-CFG* (a2d:merge-cfg-alist *A2D-CFG* parsedCfg))
      (a2d:apply-paper (a2d:cfg 'paper-id))
      T
    )
    nil
  )
)

(defun a2d:load-all-configs ()
  (a2d:load-all-schemas)
  (a2d:load-papers-lsp)
  (a2d:load-layers-lsp)
  (a2d:load-stage-lsp)
  (a2d:load-settings-lsp)
)

(defun a2d:load-profile (profName / p profList parsedCfg)
  (setq p (a2d:config-path "A2D_Settings.lsp"))
  (if (and (a2d:safe-load-config-lsp p)
           (boundp '*A2D-SETTINGS-DATA*)
           (listp *A2D-SETTINGS-DATA*))
    (progn
      (setq profList             (if (and (boundp '*A2D-SETTINGS-PROFILES*) (listp *A2D-SETTINGS-PROFILES*))
                                   *A2D-SETTINGS-PROFILES*
                                   *A2D-PROFILES*)
            *A2D-ACTIVE-PROFILE* profName
            *A2D-PROFILES*       profList
            parsedCfg            (a2d:extract-settings-profile *A2D-SETTINGS-DATA* profList profName)
            *A2D-CFG*            (a2d:merge-cfg-alist *A2D-CFG* parsedCfg))
      (a2d:apply-paper (a2d:cfg 'paper-id))
      T
    )
    nil
  )
)

;; Scoped Config Refresh for A2D-AUTO / A2S / A2B:
;; Saves previous *A2D-CFG* onto *A2D-CFG-STACK* and reloads all 4 Config/*.lsp files fresh.
(defun a2d:begin-auto-cfg ()
  (setq *A2D-CFG-STACK* (cons *A2D-CFG* *A2D-CFG-STACK*))
  (a2d:load-all-configs)
  (a2d:apply-paper (a2d:cfg 'paper-id))
  *A2D-CFG*
)

(defun a2d:end-auto-cfg ()
  (if *A2D-CFG-STACK*
    (progn
      (setq *A2D-CFG*       (car *A2D-CFG-STACK*)
            *A2D-CFG-STACK* (cdr *A2D-CFG-STACK*))
      (a2d:apply-paper (a2d:cfg 'paper-id))
    )
  )
)

(defun a2d:save-settings-lsp (targetPathOrNil / p written)
  (setq p (if targetPathOrNil targetPathOrNil (a2d:config-path "A2D_Settings.lsp")))
  (if (null *A2D-SETTINGS-DATA*) (a2d:load-settings-lsp))
  (setq written (a2d:write-settings-lsp p *A2D-CFG* *A2D-SETTINGS-DATA* *A2D-PROFILES*))
  (if written
    (progn
      (if (null targetPathOrNil) (setq *A2D-SETTINGS-DATA* written))
      T
    )
    nil
  )
)

(defun a2d:import-settings-lsp (path / prevData prevProfs parsedCfg ok)
  (if (and path (findfile path))
    (progn
      (setq prevData  *A2D-SETTINGS-DATA*
            prevProfs *A2D-SETTINGS-PROFILES*
            ok        nil)
      (if (and (a2d:safe-load-config-lsp path)
               (boundp '*A2D-SETTINGS-DATA*)
               (listp *A2D-SETTINGS-DATA*))
        (progn
          (setq parsedCfg (a2d:extract-settings-profile *A2D-SETTINGS-DATA*
                            (if (listp *A2D-SETTINGS-PROFILES*) *A2D-SETTINGS-PROFILES* *A2D-PROFILES*)
                            "Current")
                *A2D-CFG* (a2d:merge-cfg-alist *A2D-CFG* parsedCfg)
                ok        T)
          (a2d:apply-paper (a2d:cfg 'paper-id))
        )
      )
      (setq *A2D-SETTINGS-DATA*     prevData
            *A2D-SETTINGS-PROFILES* prevProfs)
      ok
    )
    nil
  )
)

(defun a2d:open-config-file (fileName / fullPath)
  (setq fullPath (a2d:config-path fileName))
  (if (and fullPath (findfile fullPath))
    (progn
      (startapp "explorer" fullPath)
      T
    )
    nil
  )
)

;; Recursive unified alphabetical loader for Auto2DProjector modules
(defun a2d:load-dir-recursive (dirPath / files subDirs entries item kind itemName res subRes ok err)
  (setq ok 0 err 0)
  (if (and dirPath (vl-file-directory-p dirPath))
    (progn
      (setq files (vl-directory-files dirPath "*.lsp" 1))
      (setq subDirs (vl-remove-if
                      (function (lambda (d)
                        (or (member d '("." ".."))
                            (= (substr d 1 1) ".")
                            (member (strcase d) '("CONFIG" "SCHEMAS" "LOGS" "UI" "_ARCHIVE" "TESTS")))))
                      (vl-directory-files dirPath nil -1)))
      (setq entries nil)
      (foreach f files (setq entries (cons (cons "FILE" f) entries)))
      (foreach d subDirs (setq entries (cons (cons "DIR" d) entries)))
      (setq entries (vl-sort entries
                      (function (lambda (a b) (< (strcase (cdr a)) (strcase (cdr b)))))))
      (foreach item entries
        (setq kind     (car item)
              itemName (cdr item))
        (if (= kind "FILE")
          (progn
            (setq res (vl-catch-all-apply 'load (list (strcat dirPath "\\" itemName))))
            (if (vl-catch-all-error-p res)
              (progn
                (setq err (1+ err))
                (princ (strcat "\n[A2D ERR] " itemName ": " (vl-catch-all-error-message res)))
              )
              (setq ok (1+ ok))
            )
          )
          (progn
            (setq subRes (a2d:load-dir-recursive (strcat dirPath "\\" itemName)))
            (setq ok  (+ ok (car subRes))
                  err (+ err (cadr subRes)))
          )
        )
      )
    )
  )
  (list ok err)
)

;; Standalone hot-reload command for Auto2DProjector modules + LISP configs
(defun c:A2D-RELOAD ( / *error* root res ok err )
  (defun *error* (msg)
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[A2D-RELOAD ERR] " msg))
    )
    (princ)
  )
  (setq root (a2d:root-dir))
  (if (null root)
    (princ "\n[Auto2DProjector ERR]: Could not locate 10_Auto2DProjector directory.")
    (progn
      (setq res (a2d:load-dir-recursive root)
            ok  (car res)
            err (cadr res))
      (a2d:load-all-configs)
      (princ (strcat "\n[Auto2DProjector] Reloaded " (itoa ok) " module(s) & LISP configs"
                     (if (> err 0) (strcat " (" (itoa err) " error(s))") " [OK]") "."))
    )
  )
  (princ)
)

(a2d:load-all-configs)
(princ)
