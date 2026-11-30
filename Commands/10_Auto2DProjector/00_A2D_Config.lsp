;;; ============================================================================
;;; 00_A2D_Config.lsp - Configuration, CSV Engine, Profiles & Package Reloader
;;; Suite  : Auto2DProjector Modular Drafting Software
;;; Role   : Level 0 - Config & CSV Seam
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; SECTION 1: DEFAULT RUNTIME CONFIGURATION & FALLBACK TABLES
;;; ----------------------------------------------------------------------------
(setq *A2D-CFG*
  (list
    ;; Sheet & Scale geometry in millimeters (synced with A2D_PaperSizes.csv)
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
    (cons 'show-hidden        1)
    (cons 'enable-elev-fill   1)
    (cons 'elev-fill-mode     "OCCLUDED")
    (cons 'elev-fill-transparency 50)
    (cons 'color-mode         "SOLID_COLOR")
    (cons 'enable-2d-sheets   1)
    (cons 'enable-3d-sheet    1)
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
    (cons 'dim-density        60)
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
    (cons 'enable-leaders     1)
    (cons 'leader-mode        "MATERIAL_THK")
    (cons 'leader-scopes      "PRIMARY|SECTION")
    (cons 'leader-dedup       1)
    (cons 'leader-max-per-view 8)
    (cons 'leader-bom-table   0)

    ;; Entropy, Simulated Annealing Packing & Whitespace Relaxation
    (cons 'voxel-res          5)
    (cons 'pack-gap-mm        16.0)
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
    ("STAGE"   "A2D-STAGE"   6   "200;80;200"  "Continuous" 25 0 1 "Interactive 3D Staging Gizmos (Non-Plotting)"))
)

(setq *A2D-SETTINGS-SCHEMA* nil)
(setq *A2D-PROFILES* '("Current" "Profile_Auto_A1" "Profile_Shop_A3" "Profile_Joinery_Dense"))
(setq *A2D-ACTIVE-PROFILE* "Current")

;; Dedicated runtime configuration & CSV schema for A2D-AUTO (Config/a2d-auto_settings.csv)
(setq *A2D-AUTO-CFG* nil)
(setq *A2D-AUTO-SCHEMA* nil)
(setq *A2D-AUTO-PROFILES* '("Current" "Profile_Auto_Balanced" "Profile_Shop_Dense" "Profile_Research_Lab"))
(setq *A2D-AUTO-ACTIVE-PROFILE* "Current")
(setq *A2D-CFG-STACK* nil)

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

(defun a2d:auto-cfg (key / pair)
  (setq pair (assoc key *A2D-AUTO-CFG*))
  (if pair (cdr pair) (a2d:cfg key))
)

(defun a2d:set-auto-cfg (key val / pair)
  (if (setq pair (assoc key *A2D-AUTO-CFG*))
    (setq *A2D-AUTO-CFG* (subst (cons key val) pair *A2D-AUTO-CFG*))
    (setq *A2D-AUTO-CFG* (cons (cons key val) *A2D-AUTO-CFG*))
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
;;; SECTION 3: RFC-4180 CSV PARSER / WRITER & PROFILE MANAGEMENT
;;; ----------------------------------------------------------------------------

(defun a2d:csv-split-line (line / i len ch nxt inQ field fields)
  (setq i 1 len (strlen line) inQ nil field "" fields nil)
  (while (<= i len)
    (setq ch (substr line i 1))
    (cond
      (inQ
        (if (= ch "\"")
          (if (and (< i len) (= (substr line (1+ i) 1) "\""))
            (setq field (strcat field "\"") i (1+ i))
            (setq inQ nil)
          )
          (setq field (strcat field ch))
        )
      )
      ((= ch "\"") (setq inQ T))
      ((= ch ",")  (setq fields (cons field fields) field ""))
      (T           (setq field (strcat field ch)))
    )
    (setq i (1+ i))
  )
  (reverse (cons field fields))
)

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

(defun a2d:csv-read (path / fp line rows)
  (if (and path (findfile path) (setq fp (open path "r")))
    (progn
      (setq rows nil)
      (while (setq line (read-line fp))
        (setq line (vl-string-right-trim "\r\n" line))
        (if (/= (vl-string-trim " \t" line) "")
          (setq rows (cons (a2d:csv-split-line line) rows))
        )
      )
      (close fp)
      (reverse rows)
    )
    nil
  )
)

(defun a2d:csv-write (path rows / fp row line first)
  (if (and path (setq fp (open path "w")))
    (progn
      (foreach row rows
        (setq line "" first T)
        (foreach cell row
          (setq line (strcat line (if first "" ",") (a2d:csv-escape cell))
                first nil)
        )
        (write-line line fp)
      )
      (close fp)
      T
    )
    nil
  )
)

(defun a2d:parse-typed-val (rawVal typStr)
  (cond
    ((or (= typStr "INT") (= typStr "BOOL")) (atoi rawVal))
    ((= typStr "REAL") (atof rawVal))
    (T rawVal)
  )
)

(defun a2d:format-typed-val (val typStr)
  (cond
    ((or (= typStr "INT") (= typStr "BOOL")) (itoa (fix val)))
    ((= typStr "REAL") (rtos (float val) 2 4))
    (T (if val (vl-princ-to-string val) ""))
  )
)

(defun a2d:load-papers-csv ( / p rows rec)
  (setq p (a2d:config-path "A2D_PaperSizes.csv"))
  (if (setq rows (a2d:csv-read p))
    (progn
      (setq *A2D-PAPERS* nil)
      (foreach rec (cdr rows)
        (if (>= (length rec) 11)
          (setq *A2D-PAPERS*
            (cons
              (list (strcase (nth 0 rec))
                    (nth 1 rec)
                    (atof (nth 2 rec))
                    (atof (nth 3 rec))
                    (nth 4 rec)
                    (atof (nth 5 rec))
                    (atof (nth 6 rec))
                    (atof (nth 7 rec))
                    (atof (nth 8 rec))
                    (nth 9 rec)
                    (nth 10 rec))
              *A2D-PAPERS*))
        )
      )
      (setq *A2D-PAPERS* (reverse *A2D-PAPERS*))
    )
  )
)

(defun a2d:load-layers-csv ( / p rows rec)
  (setq p (a2d:config-path "A2D_Layers.csv"))
  (if (setq rows (a2d:csv-read p))
    (progn
      (setq *A2D-LAYERS* nil)
      (foreach rec (cdr rows)
        (if (>= (length rec) 9)
          (setq *A2D-LAYERS*
            (cons
              (list (strcase (nth 0 rec))
                    (nth 1 rec)
                    (atoi (nth 2 rec))
                    (nth 3 rec)
                    (nth 4 rec)
                    (atoi (nth 5 rec))
                    (atoi (nth 6 rec))
                    (atoi (nth 7 rec))
                    (nth 8 rec))
              *A2D-LAYERS*))
        )
      )
      (setq *A2D-LAYERS* (reverse *A2D-LAYERS*))
    )
  )
)

(defun a2d:read-settings-table (path colName / rows hdr colIdx profs c idx rec keyStr typStr val outCfg)
  (if (setq rows (a2d:csv-read path))
    (progn
      (setq hdr    (car rows)
            colIdx nil
            profs  nil
            idx    0)
      (foreach c hdr
        (if (or (= (strcase c) "CURRENT") (wcmatch (strcase c) "PROFILE_*"))
          (setq profs (cons (cons c idx) profs))
        )
        (if (and colName (= (strcase c) (strcase colName))) (setq colIdx idx))
        (setq idx (1+ idx))
      )
      (if (null colIdx)
        (progn
          (setq idx 0)
          (foreach c hdr
            (if (= (strcase c) "CURRENT") (setq colIdx idx))
            (setq idx (1+ idx))
          )
        )
      )
      (if (null colIdx) (setq colIdx 4))
      (setq outCfg nil)
      (foreach rec (cdr rows)
        (if (> (length rec) colIdx)
          (progn
            (setq keyStr (nth 1 rec)
                  typStr (strcase (nth 3 rec))
                  val    (nth colIdx rec))
            (if (and keyStr (/= keyStr ""))
              (setq outCfg (cons (cons (read keyStr) (a2d:parse-typed-val val typStr)) outCfg))
            )
          )
        )
      )
      (list rows (mapcar 'car (reverse profs)) (reverse outCfg))
    )
    nil
  )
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

(defun a2d:write-settings-table (targetPath sourcePath cfgAlist schemaFallback /
                                 rows hdr curIdx idx newRows rec keySym pair val rowCopy c i)
  (setq rows (if sourcePath (a2d:csv-read sourcePath) nil))
  (if (null rows) (setq rows schemaFallback))
  (if rows
    (progn
      (setq hdr (car rows) curIdx 4 idx 0)
      (foreach c hdr
        (if (= (strcase c) "CURRENT") (setq curIdx idx))
        (setq idx (1+ idx))
      )
      (setq newRows (list hdr))
      (foreach rec (cdr rows)
        (setq keySym (read (nth 1 rec))
              pair   (assoc keySym cfgAlist)
              val    (if pair (cdr pair) nil))
        (if (and (not (null val)) (> (length rec) curIdx))
          (progn
            (setq rowCopy nil i 0)
            (foreach cell rec
              (setq rowCopy (cons (if (= i curIdx) (a2d:format-typed-val val (strcase (nth 3 rec))) cell) rowCopy))
              (setq i (1+ i))
            )
            (setq newRows (cons (reverse rowCopy) newRows))
          )
          (setq newRows (cons rec newRows))
        )
      )
      (setq newRows (reverse newRows))
      (if (a2d:csv-write targetPath newRows) newRows nil)
    )
    nil
  )
)

(defun a2d:load-settings-csv ( / p parsed)
  (setq p (a2d:config-path "A2D_Settings.csv"))
  (if (setq parsed (a2d:read-settings-table p "Current"))
    (progn
      (setq *A2D-SETTINGS-SCHEMA* (nth 0 parsed)
            *A2D-PROFILES*        (nth 1 parsed)
            *A2D-CFG*             (a2d:merge-cfg-alist *A2D-CFG* (nth 2 parsed)))
      (a2d:apply-paper (a2d:cfg 'paper-id))
      T
    )
    nil
  )
)

(defun a2d:load-auto-settings-csv ( / p prof parsed)
  (setq p    (a2d:config-path "a2d-auto_settings.csv")
        prof (if *A2D-AUTO-ACTIVE-PROFILE* *A2D-AUTO-ACTIVE-PROFILE* "Current"))
  (if (setq parsed (a2d:read-settings-table p prof))
    (progn
      (setq *A2D-AUTO-SCHEMA*   (nth 0 parsed)
            *A2D-AUTO-PROFILES* (nth 1 parsed)
            *A2D-AUTO-CFG*      (a2d:merge-cfg-alist *A2D-CFG* (nth 2 parsed)))
      T
    )
    (progn
      (if (null *A2D-AUTO-CFG*) (setq *A2D-AUTO-CFG* *A2D-CFG*))
      nil
    )
  )
)

(defun a2d:load-all-csvs ()
  (a2d:load-papers-csv)
  (a2d:load-layers-csv)
  (a2d:load-settings-csv)
  (a2d:load-auto-settings-csv)
)

(defun a2d:load-profile (profName / p rows parsed)
  (setq p (a2d:config-path "A2D_Settings.csv"))
  (if (setq parsed (a2d:read-settings-table p profName))
    (progn
      (setq *A2D-ACTIVE-PROFILE*  profName
            *A2D-SETTINGS-SCHEMA* (nth 0 parsed)
            *A2D-PROFILES*        (nth 1 parsed)
            *A2D-CFG*             (a2d:merge-cfg-alist *A2D-CFG* (nth 2 parsed)))
      (a2d:apply-paper (a2d:cfg 'paper-id))
      T
    )
    nil
  )
)

(defun a2d:load-auto-profile (profName / p parsed)
  (setq p (a2d:config-path "a2d-auto_settings.csv"))
  (if (setq parsed (a2d:read-settings-table p profName))
    (progn
      (setq *A2D-AUTO-ACTIVE-PROFILE* profName
            *A2D-AUTO-SCHEMA*         (nth 0 parsed)
            *A2D-AUTO-PROFILES*       (nth 1 parsed)
            *A2D-AUTO-CFG*            (a2d:merge-cfg-alist *A2D-CFG* (nth 2 parsed)))
      T
    )
    nil
  )
)

;; Scoped Config Isolation for A2D-AUTO:
;; Loads Config/a2d-auto_settings.csv fresh, saves previous *A2D-CFG* onto *A2D-CFG-STACK*,
;; and binds *A2D-CFG* to *A2D-AUTO-CFG* for the duration of A2D-AUTO.
(defun a2d:begin-auto-cfg ()
  (a2d:load-papers-csv)
  (a2d:load-layers-csv)
  (a2d:load-auto-settings-csv)
  (setq *A2D-CFG-STACK* (cons *A2D-CFG* *A2D-CFG-STACK*))
  (setq *A2D-CFG* (a2d:merge-cfg-alist *A2D-CFG* *A2D-AUTO-CFG*))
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

(defun a2d:save-settings-csv (targetPathOrNil / p src written)
  (setq src (a2d:config-path "A2D_Settings.csv")
        p   (if targetPathOrNil targetPathOrNil src))
  (setq written (a2d:write-settings-table p src *A2D-CFG* *A2D-SETTINGS-SCHEMA*))
  (if written
    (progn
      (if (null targetPathOrNil) (setq *A2D-SETTINGS-SCHEMA* written))
      T
    )
    nil
  )
)

(defun a2d:save-auto-settings-csv (targetPathOrNil / p src written)
  (setq src (a2d:config-path "a2d-auto_settings.csv")
        p   (if targetPathOrNil targetPathOrNil src))
  (setq written (a2d:write-settings-table p src *A2D-AUTO-CFG* *A2D-AUTO-SCHEMA*))
  (if written
    (progn
      (if (null targetPathOrNil) (setq *A2D-AUTO-SCHEMA* written))
      T
    )
    nil
  )
)

(defun a2d:import-settings-csv (path / parsed)
  (if (and path (setq parsed (a2d:read-settings-table path "Current")))
    (progn
      (setq *A2D-CFG* (a2d:merge-cfg-alist *A2D-CFG* (nth 2 parsed)))
      (a2d:apply-paper (a2d:cfg 'paper-id))
      T
    )
    nil
  )
)

(defun a2d:open-csv-in-excel (fileName / fullPath)
  (setq fullPath (a2d:config-path fileName))
  (if (and fullPath (findfile fullPath))
    (progn
      (startapp "explorer" fullPath)
      T
    )
    nil
  )
)

;; Dedicated A2D-AUTO Settings & Profile Utility Command
(defun c:A2D-AUTO-CFG ( / kw profList idx p)
  (a2d:load-auto-settings-csv)
  (initget "OpenExcel Profile Reload Status")
  (setq kw (getkword (strcat "\n[A2D-AUTO Config] Active Profile="
                             (if *A2D-AUTO-ACTIVE-PROFILE* *A2D-AUTO-ACTIVE-PROFILE* "Current")
                             " [OpenExcel/Profile/Reload/Status] <OpenExcel>: ")))
  (if (or (null kw) (= kw "")) (setq kw "OpenExcel"))
  (cond
    ((= kw "OpenExcel")
      (if (a2d:open-csv-in-excel "a2d-auto_settings.csv")
        (princ "\n[A2D-AUTO] Opened Config/a2d-auto_settings.csv. Edits are loaded automatically on next A2D-AUTO run.")
        (princ "\n[A2D-AUTO ERR] Config/a2d-auto_settings.csv not found.")
      )
    )
    ((= kw "Reload")
      (if (a2d:load-auto-settings-csv)
        (princ (strcat "\n[A2D-AUTO] Reloaded a2d-auto_settings.csv (Profile: " *A2D-AUTO-ACTIVE-PROFILE* ") [OK]."))
        (princ "\n[A2D-AUTO ERR] Failed to reload a2d-auto_settings.csv.")
      )
    )
    ((= kw "Profile")
      (setq profList *A2D-AUTO-PROFILES* idx 1)
      (princ "\nAvailable A2D-AUTO profiles:")
      (foreach p profList
        (princ (strcat "\n  " (itoa idx) ". " p))
        (setq idx (1+ idx))
      )
      (setq idx (getint "\nEnter profile number: "))
      (if (and idx (>= idx 1) (<= idx (length profList)))
        (progn
          (setq p (nth (1- idx) profList))
          (a2d:load-auto-profile p)
          (princ (strcat "\n[A2D-AUTO] Active profile set to [" p "]."))
        )
        (princ "\n[A2D-AUTO] Profile unchanged.")
      )
    )
    ((= kw "Status")
      (princ (strcat "\n[A2D-AUTO] CSV: " (vl-princ-to-string (a2d:config-path "a2d-auto_settings.csv"))
                     " | Profile: " (vl-princ-to-string *A2D-AUTO-ACTIVE-PROFILE*)
                     " | Keys: " (itoa (length *A2D-AUTO-CFG*))))
    )
  )
  (princ)
)

;; Standalone hot-reload command for Auto2DProjector modules + CSV configs
(defun c:A2D-RELOAD ( / root files f res ok err )
  (setq root (a2d:root-dir) ok 0 err 0)
  (if (null root)
    (princ "\n[Auto2DProjector ERR]: Could not locate 10_Auto2DProjector directory.")
    (progn
      (setq files (vl-sort (vl-directory-files root "*.lsp" 1)
                           (function (lambda (a b) (< (strcase a) (strcase b))))))
      (foreach f files
        (setq res (vl-catch-all-apply 'load (list (strcat root "\\" f))))
        (if (vl-catch-all-error-p res)
          (progn
            (setq err (1+ err))
            (princ (strcat "\n[A2D ERR] " f ": " (vl-catch-all-error-message res)))
          )
          (setq ok (1+ ok))
        )
      )
      (a2d:load-all-csvs)
      (princ (strcat "\n[Auto2DProjector] Reloaded " (itoa ok) " module(s) & CSV configs"
                     (if (> err 0) (strcat " (" (itoa err) " error(s))") " [OK]") "."))
    )
  )
  (princ)
)

(a2d:load-all-csvs)
(princ)
