<#
.SYNOPSIS
    Headless AutoCAD (accoreconsole.exe) smoke and integration test runner for Cad-Setup-v4.

.DESCRIPTION
    Launches AutoCAD's headless Core Console on a blank in-memory drawing, loads
    Autorun.lsp (skipping GUI-only .NET assemblies that require full acad.exe),
    and executes real AutoLISP tests verifying:
      1. Zero LISP load errors across Core, Helpers, Database, Commands, UI
      2. Shared Helpers (Help_Strings, Help_Geometry)
      3. APPLY-SYSVARS runs cleanly
      4. LOAD-LAYERS populates standard production layers from Database\Db_Layers.lsp
      5. ANY2PL converts a CIRCLE entity into a closed LWPOLYLINE cleanly
      6. A2D-RELOAD reloads Auto2DProjector modules & CSV configs with 0 errors

.PARAMETER AcadDir
    Optional explicit AutoCAD installation folder containing accoreconsole.exe.

.EXAMPLE
    powershell -ExecutionPolicy Bypass -File .\tests\Run-AcCoreTests.ps1
#>
[CmdletBinding()]
param(
    [string]$AcadDir
)

$ErrorActionPreference = 'Stop'
$repoRoot = Split-Path -Parent $PSScriptRoot

function Resolve-AcCoreConsole([string]$explicitDir) {
    $candidates = @()
    if (-not [string]::IsNullOrWhiteSpace($explicitDir)) { $candidates += $explicitDir }
    if (-not [string]::IsNullOrWhiteSpace($env:CADSETUP_ACAD_DIR)) { $candidates += $env:CADSETUP_ACAD_DIR }
    $autodeskRoot = Join-Path $env:ProgramFiles 'Autodesk'
    if (Test-Path $autodeskRoot) {
        Get-ChildItem $autodeskRoot -Directory -Filter 'AutoCAD 20*' -ErrorAction SilentlyContinue |
            Sort-Object Name -Descending |
            ForEach-Object { $candidates += $_.FullName }
    }
    foreach ($dir in $candidates) {
        $exe = Join-Path $dir 'accoreconsole.exe'
        if (Test-Path $exe) { return $exe }
    }
    return $null
}

$acCore = Resolve-AcCoreConsole $AcadDir
if (-not $acCore) {
    Write-Host "[SKIP] accoreconsole.exe not found on this machine." -ForegroundColor Yellow
    exit 0
}

Write-Host "=== Cad-Setup-v4 Headless AutoCAD Tests (accoreconsole) ===" -ForegroundColor Cyan
Write-Host "Console : $acCore"

$tmpDir  = Join-Path $env:TEMP ("CadSetupAcCore_" + [guid]::NewGuid().ToString('N').Substring(0, 8))
New-Item -ItemType Directory -Path $tmpDir -Force | Out-Null
$scrPath = Join-Path $tmpDir 'run_tests.scr'
$lspPath = Join-Path $tmpDir 'test_harness.lsp'

$repoForward = $repoRoot.Replace('\', '/')
$lspForward  = $lspPath.Replace('\', '/')

# Write headless LISP test harness
$harnessCode = @"
(setq *CadSetup-Test-Fails* 0)

(defun test:assert (label condVal)
  (if condVal
    (princ (strcat "\n[TEST PASS] " label))
    (progn
      (setq *CadSetup-Test-Fails* (1+ *CadSetup-Test-Fails*))
      (princ (strcat "\n[TEST FAIL] " label))
    )
  )
)

;; Trust repo paths inside headless session and skip GUI-only .NET assemblies
(setvar "SECURELOAD" 0)
(setvar "CMDECHO" 0)
(setq *CadSetup-Skip-DotNet* T)

;; 1. Load Autorun.lsp and re-run LOAD-COMMAND-SUITES to inspect counts directly
(load "$repoForward/Autorun.lsp")
(setq loadRes (LOAD-COMMAND-SUITES))
(test:assert "LOAD-COMMAND-SUITES returned valid counts (>50 files)" (and (listp loadRes) (> (car loadRes) 50)))
(test:assert "LOAD-COMMAND-SUITES had 0 LISP errors" (= (cadr loadRes) 0))

;; 2. Shared Helpers sanity
(test:assert "Help_Strings CadSetup:JoinStrings works"
  (= (CadSetup:JoinStrings "," '("A" "B" "C")) "A,B,C"))
(test:assert "Help_Geometry CadSetup:VecCross works"
  (equal (CadSetup:VecCross '(1.0 0.0 0.0) '(0.0 1.0 0.0)) '(0.0 0.0 1.0)))

;; 3. APPLY-SYSVARS test
(setq svRes (vl-catch-all-apply 'c:APPLY-SYSVARS nil))
(test:assert "APPLY-SYSVARS completed without error" (not (vl-catch-all-error-p svRes)))

;; 4. Layer database & default current layers test (non-interactive core of LOAD-LAYERS + LOAD-DEFAULT-CURRENT-LAYERS)
(setq llCount (vl-catch-all-apply 'CadSetup:LoadAllLayers nil))
(test:assert "CadSetup:LoadAllLayers created/synced >= 46 production layers"
  (and (not (vl-catch-all-error-p llCount)) (numberp llCount) (>= llCount 46)))
(setq dclRes (vl-catch-all-apply 'c:LOAD-DEFAULT-CURRENT-LAYERS nil))
(test:assert "LOAD-DEFAULT-CURRENT-LAYERS completed without error" (not (vl-catch-all-error-p dclRes)))
(test:assert "Standard layer R-ANNO-VISB created" (not (null (tblsearch "LAYER" "R-ANNO-VISB"))))
(test:assert "Standard layer R-MAT-WALL created" (not (null (tblsearch "LAYER" "R-MAT-WALL"))))
(test:assert "Standard layer 01-HELP-LINE created" (not (null (tblsearch "LAYER" "01-HELP-LINE"))))

;; 5. ANY2PL test: create a CIRCLE via entmake, convert via _A2P-ConvertCircle -> LWPOLYLINE
(entmake '((0 . "CIRCLE") (8 . "0") (10 100.0 100.0 0.0) (40 . 25.0)))
(setq cirEnt (entlast))
(setq convRes (vl-catch-all-apply '_A2P-ConvertCircle (list cirEnt nil "SOURCE")))
(test:assert "ANY2PL _A2P-ConvertCircle succeeded"
  (and (not (vl-catch-all-error-p convRes)) (not (null convRes))))
(test:assert "Converted entity is LWPOLYLINE"
  (= (cdr (assoc 0 (entget convRes))) "LWPOLYLINE"))

;; 6. A2D-RELOAD test (recursive Auto2DProjector reload including 12_Stage & 13_RGBToLayer + CSVs)
(setq a2dRes (vl-catch-all-apply 'a2d:load-dir-recursive (list (a2d:root-dir))))
(test:assert "Auto2DProjector recursive load returned 0 errors"
  (and (not (vl-catch-all-error-p a2dRes)) (> (car a2dRes) 20) (= (cadr a2dRes) 0)))
(test:assert "Auto2DProjector CSV config loaded paper-id"
  (and (fboundp 'a2d:cfg) (stringp (a2d:cfg 'paper-id))))

;; 7. 14_SolidCraftA2DProjectorLink M2 Math & Algorithmic Engine unit tests
;; 7a. Cyclic Jacobi 3x3 eigenvalues on symmetric matrix ((5 2 0) (2 2 0) (0 0 9)) -> expected {9.0, 6.0, 1.0}
(setq jacRes (scmath:jacobi-3x3 '((5.0 2.0 0.0) (2.0 2.0 0.0) (0.0 0.0 9.0))))
(test:assert "SCA2D Jacobi 3x3 eigenvalues match (9, 6, 1)"
  (and (= (length jacRes) 3)
       (< (abs (- (car (nth 0 jacRes)) 9.0)) 1e-5)
       (< (abs (- (car (nth 1 jacRes)) 6.0)) 1e-5)
       (< (abs (- (car (nth 2 jacRes)) 1.0)) 1e-5)))

;; 7b. Material-transition weighted 1D KDE selects peak near x=50 where 3 distinct materials overlap
(setq kdeFeats
  '(((center . (50.0 0.0 0.0)) (min . (40.0 0.0 0.0)) (max . (60.0 0.0 0.0)) (vol . 100.0) (mat . "Mirror"))
    ((center . (50.0 0.0 0.0)) (min . (42.0 0.0 0.0)) (max . (58.0 0.0 0.0)) (vol . 100.0) (mat . "MDF"))
    ((center . (50.0 0.0 0.0)) (min . (45.0 0.0 0.0)) (max . (55.0 0.0 0.0)) (vol . 100.0) (mat . "Gypsum"))
    ((center . (10.0 0.0 0.0)) (min . (5.0  0.0 0.0)) (max . (15.0 0.0 0.0)) (vol . 20.0)  (mat . "Trim"))))
(setq kdePeaks (scalgo:detect-sections-weighted kdeFeats 0 0.0 100.0 40 2))
(test:assert "SCA2D Material-Weighted KDE locates primary peak near x=50"
  (and kdePeaks (< (abs (- (cdr (assoc 'pos (car kdePeaks))) 50.0)) 6.0)
       (= (cdr (assoc 'mats (car kdePeaks))) 3)))

;; 7c. 2D Hashed DBSCAN finds 2 distinct clusters and excludes noise point
(setq dbPts '((1 0.0 0.0) (2 1.0 0.5) (3 0.5 1.0) (4 50.0 50.0) (5 51.0 50.5) (6 50.5 51.0) (7 200.0 200.0)))
(setq dbClusters (scmath:dbscan-2d-hashed dbPts 3.0 3))
(test:assert "SCA2D Hashed 2D DBSCAN finds exactly 2 clusters of 3 pts"
  (and (= (length dbClusters) 2)
       (= (length (nth 0 dbClusters)) 3)
       (= (length (nth 1 dbClusters)) 3)))

;; 7d. Parent-Child View DAG topological sort (D01 depends on S01 depends on V03) + dirty propagation
(setq dagRows
  '(((code . "D01") (parent . "S01"))
    ((code . "S01") (parent . "V03"))
    ((code . "V03") (parent . "-"))
    ((code . "V01") (parent . "-"))))
(setq dagSorted (scmath:dag-toposort dagRows))
(setq dagCodes (mapcar '(lambda (r) (cdr (assoc 'code r))) dagSorted))
(test:assert "SCA2D View DAG toposort orders V03 before S01 before D01"
  (and (< (vl-position "V03" dagCodes) (vl-position "S01" dagCodes))
       (< (vl-position "S01" dagCodes) (vl-position "D01" dagCodes))))
(setq dagDirty (scmath:dag-dirty-propagate dagRows '("V03")))
(test:assert "SCA2D View DAG dirty propagation marks V03, S01, D01 (not V01)"
  (and (member "V03" dagDirty) (member "S01" dagDirty) (member "D01" dagDirty) (not (member "V01" dagDirty))))

;; 7e. Q15 Exact drawing.scene -> 1:1 Model Space inverse-scale transform
;; Sheet pt (145, 180) relative to view center (135, 170) at 1:60 -> (+600, +600) from MS center (1000, 2000)
(setq msPt (scmath:scene-pt-to-ms '(145.0 180.0) '(135.0 170.0) "1:60" '(1000.0 2000.0)))
(test:assert "SCA2D drawing.scene inverse-scale maps (145,180)@1:60 -> (1600,2600)"
  (and (< (abs (- (car msPt) 1600.0)) 1e-4)
       (< (abs (- (cadr msPt) 2600.0)) 1e-4)))

;; 7f. 2D Anti-Collision Solver resolves 3 overlapping boxes to 0 overlaps
(setq colBoxes
  '(((id . "B1") (cx . 0.0) (cy . 0.0) (hw . 10.0) (hh . 5.0))
    ((id . "B2") (cx . 2.0) (cy . 1.0) (hw . 10.0) (hh . 5.0))
    ((id . "B3") (cx . -1.0) (cy . -1.0) (hw . 10.0) (hh . 5.0))))
(setq colRes (scmath:resolve-2d-collisions colBoxes 2.0 40))
(test:assert "SCA2D 2D Anti-Collision converges to 0 overlaps"
  (= (nth 1 colRes) 0))

;; 8. 14_SolidCraftA2DProjectorLink M3 Projection, Raw-Material Layers & Section Resolver tests
(scproj:ensure-role-layers nil)
(test:assert "SCA2D role layer SCA2D-STAGE created" (not (null (tblsearch "LAYER" "SCA2D-STAGE"))))
(test:assert "SCA2D role layer SCA2D-REF created" (not (null (tblsearch "LAYER" "SCA2D-REF"))))
(setq matSyncCnt
  (scproj:sync-card3-layers nil
    '(((layer . "6mm Antique Mirror") (aci . 42) (rgb . "145,128,106") (action . "SYNC"))
      ((layer . "4.75mm MR MDF")      (aci . 32) (rgb . "165,120,80")  (action . "SYNC")))
    T))
(test:assert "SCA2D Card 3 sync creates raw SolidCraft material layers"
  (and (= matSyncCnt 2)
       (not (null (tblsearch "LAYER" "6mm Antique Mirror")))
       (not (null (tblsearch "LAYER" "4.75mm MR MDF")))))
(setq secPl (scproj:resolve-section-plane '((axis . X) (coord . 250.0) (flip . nil)) '(0.0 0.0 0.0)))
(test:assert "SCA2D planar section resolver returns +X normal at X=250"
  (and (equal (car secPl) '(1.0 0.0 0.0)) (equal (cadr secPl) '(250.0 0.0 0.0))))

;; 9. 14_SolidCraftA2DProjectorLink M4 BOM Filter, Dual Canonical Grids & DAG Fingerprint tests
(setq m4BomRaw '(("1" "Mirror_Panel" "Mirror" "" 12) ("2" "Context_Slab" "Concrete" "" 1)))
(setq m4TreeEff
  (sca2d:tree-resolve-effective
    '(((path . "0")   (node-tree . "Root")         (vis . "ON")  (mode . "NORMAL")  (opac . 100) (views-hide . "-")   (mat-ovr . "-"))
      ((path . "0.1") (node-tree . "|- Mirror_Panel") (vis . "ON") (mode . "NORMAL") (opac . 100) (views-hide . "V02") (mat-ovr . "-"))
      ((path . "0.2") (node-tree . "`- Context_Slab") (vis . "OFF") (mode . "DISABLE") (opac . 0) (views-hide . "ALL") (mat-ovr . "-")))))
(setq m4BomFilt (scanno:filter-bom-by-tree m4BomRaw m4TreeEff))
(test:assert "SCA2D Card 5 BOM filter excludes DISABLE/OFF context node"
  (and (= (length m4BomFilt) 1) (= (nth 1 (car m4BomFilt)) "Mirror_Panel")))

(setq m4OrthoPos
  (sclayout:compute-ortho-elev-grid '(0.0 0.0 0.0) 1000.0 800.0 600.0
    '(((code . "V01") (kind . "BASE") (active . 1) (label . "FRONT ELEVATION"))
      ((code . "V02") (kind . "BASE") (active . 1) (label . "TOP PLAN"))
      ((code . "V03") (kind . "BASE") (active . 1) (label . "RIGHT ELEVATION")))
    1.35))
(test:assert "SCA2D ORTHO_ALIGNED grid locks TOP X=FRONT X and RIGHT Y=FRONT Y"
  (and (< (abs (- (car (cdr (assoc "V02" m4OrthoPos))) (car (cdr (assoc "V01" m4OrthoPos))))) 1e-4)
       (< (abs (- (cadr (cdr (assoc "V03" m4OrthoPos))) (cadr (cdr (assoc "V01" m4OrthoPos))))) 1e-4)))

(setq m4SheetPos
  (sclayout:compute-sheet-row-grid '(0.0 0.0 0.0) 1000.0 800.0 600.0
    '(((sheet-id . "SHT_01")) ((sheet-id . "SHT_02")))
    '(((code . "V01") (sheet . "SHT_01") (active . 1))
      ((code . "V02") (sheet . "SHT_02") (active . 1)))
    1.35))
(test:assert "SCA2D SHEET_ROW grid separates SHT_01 & SHT_02 bands with schedule docks"
  (and (> (cadr (cdr (assoc "V01" m4SheetPos))) (cadr (cdr (assoc "V02" m4SheetPos))))
       (not (null (assoc "DOCK_SHT_01" m4SheetPos)))
       (not (null (assoc "DOCK_SHT_02" m4SheetPos)))))

(setq fpV1a (scbuild:view-fingerprint "H1" "C1" '((code . "V01") (scale . "1:60")) "G1" "C3" "C4" m4TreeEff))
(setq fpV2a (scbuild:view-fingerprint "H1" "C1" '((code . "V02") (scale . "1:60")) "G1" "C3" "C4" m4TreeEff))
(setq fpV1b (scbuild:view-fingerprint "H1" "C1" '((code . "V01") (scale . "1:60")) "G2_MOVED" "C3" "C4" m4TreeEff))
(test:assert "SCA2D per-view fingerprint produces distinct hashes for V01 vs V02 and detects gizmo move"
  (and (/= fpV1a fpV2a) (/= fpV1a fpV1b)))

;; 10. 14_SolidCraftA2DProjectorLink Overhaul Regression Suite (Hardening & Parity)
;; 10a. SC2D-RELOAD completes cleanly and creates SCA2D-ZONE layer
(setq scRelRes (vl-catch-all-apply 'c:SC2D-RELOAD nil))
(test:assert "SC2D-RELOAD runs cleanly without error" (not (vl-catch-all-error-p scRelRes)))
(test:assert "SCA2D role layer SCA2D-ZONE created" (not (null (tblsearch "LAYER" "SCA2D-ZONE"))))

;; 10b. Card 4 red-text wcmatch fix: normal strings stay light blue, REMOVED_IN_SC turns red!
(setq fvNormal  (sca2d:format-val-color 'STR "FRONT ELEVATION"))
(setq fvRemoved (sca2d:format-val-color 'STR "OLD_VIEW [REMOVED_IN_SC]"))
(test:assert "SCA2D normal STR cell is NOT red and REMOVED_IN_SC cell IS red"
  (and (/= (nth 1 fvNormal) (sca2d:mt-rgb 255 85 85))
       (=  (nth 1 fvRemoved) (sca2d:mt-rgb 255 85 85))))

;; 10c. Scoped KV schema filtering eliminates Card 1 / Card 3 clobbering
(setq k1Filt (sca2d:filter-cfg-by-schema '((source-mode . "AUTOKDE") (grid-mode . "ORTHO_ALIGNED")) *SCA2D-CARD1-KV-SCHEMA*))
(setq k3Filt (sca2d:filter-cfg-by-schema '((layer-naming . "R2L_STUDIO")) *SCA2D-CARD3-KV-SCHEMA*))
(setq k4Filt (sca2d:filter-cfg-by-schema '((show-hidden . 1)) *SCA2D-CARD4-KV-SCHEMA*))
(setq kMerged (sca2d:merge-cfg *SCA2D-CFG* (append k1Filt k3Filt k4Filt)))
(test:assert "SCA2D scoped KV merge preserves Card 1, Card 3 & Card 4 independently"
  (and (= (cdr (assoc 'source-mode kMerged)) "AUTOKDE")
       (= (cdr (assoc 'grid-mode kMerged)) "ORTHO_ALIGNED")
       (= (cdr (assoc 'layer-naming kMerged)) "R2L_STUDIO")
       (= (cdr (assoc 'show-hidden kMerged)) 1)))

;; 10d. Card 5 indent preservation & positional empty TAB cell parsing
(setq fmt5 (sca2d:card-format "CARD5" "TestAsm" nil nil nil "TREE" *SCA2D-CARD5-TABLE-SCHEMA*
             '(((path . "0.2.1") (node-tree . "   |- Child_Part [x12]") (vis . "ON") (mode . "NORMAL") (opac . 100) (views-hide . "-") (mat-ovr . "-")))))
(entmake (list '(0 . "MTEXT") '(100 . "AcDbEntity") '(8 . "SCA2D-STAGE") '(100 . "AcDbMText")
               '(10 0.0 0.0 0.0) '(40 . 10.0) '(41 . 500.0) (cons 1 (nth 0 fmt5))))
(setq mt5Ent (entlast))
(setq p5Res (sca2d:card-parse mt5Ent nil *SCA2D-CARD5-TABLE-SCHEMA*))
(test:assert "SCA2D Card 5 round-trip preserves leading indentation & [x12] count"
  (and (= (nth 2 p5Res) 0)
       (= (length (nth 1 p5Res)) 1)
       (= (cdr (assoc 'node-tree (car (nth 1 p5Res)))) "   |- Child_Part [x12]")
       (= (sca2d:tree-parse-count (cdr (assoc 'node-tree (car (nth 1 p5Res))))) 12)))

;; 10e. Key-safe 3-way merge preserves user edits and flags removed rows without corrupting key!
(setq baseR '(((sc-mat . "Oak") (layer . "Oak") (aci . 32))
              ((sc-mat . "OldMat") (layer . "OldMat") (aci . 8))))
(setq baseH (sca2d:unpack-row-hashes (sca2d:pack-row-hashes 'sc-mat baseR)))
(setq userR '(((sc-mat . "Oak") (layer . "Custom_Oak") (aci . 32))
              ((sc-mat . "OldMat") (layer . "OldMat") (aci . 8))))
(setq newR  '(((sc-mat . "Oak") (layer . "Oak_V2") (aci . 40))))
(setq m3Res (sca2d:card-merge-3way-rows 'sc-mat baseH userR newR 'layer))
(setq m3Oak (car (nth 0 m3Res)) m3Old (cadr (nth 0 m3Res)))
(test:assert "SCA2D 3-way merge lets user edit win & flags removed row without corrupting sc-mat key"
  (and (= (cdr (assoc 'layer m3Oak)) "Custom_Oak")
       (= (cdr (assoc 'sc-mat m3Old)) "OldMat")
       (not (null (vl-string-search "REMOVED_IN_SC" (cdr (assoc 'layer m3Old)))))))

;; 10f. Iterative vl-sort handles 300 items without stack overflow
(setq bigList nil bigI 300)
(while (> bigI 0) (setq bigList (cons (cons bigI bigI) bigList) bigI (1- bigI)))
(setq bigSorted (scmath:sort-by bigList 'car T))
(test:assert "SCA2D scmath:sort-by sorts 300 items iteratively (no recursion overflow)"
  (and (= (length bigSorted) 300) (= (car (car bigSorted)) 300) (= (car (last bigSorted)) 1)))

;; 10g. Fixed obstacle in 2D Anti-Collision stays immovable while movable box resolves cleanly
(setq fixBoxes
  '(((id . "SC_FIXED") (cx . 0.0) (cy . 0.0) (hw . 10.0) (hh . 5.0) (fixed . T))
    ((id . "AUTO_MOV") (cx . 1.0) (cy . 1.0) (hw . 10.0) (hh . 5.0))))
(setq fixRes (scmath:resolve-2d-collisions fixBoxes 2.0 30))
(setq fixB0 (nth 0 (nth 0 fixRes)))
(test:assert "SCA2D Anti-Collision keeps (fixed . T) obstacle pinned & achieves 0 overlaps"
  (and (= (nth 1 fixRes) 0)
       (< (abs (cdr (assoc 'cx fixB0))) 1e-6)
       (< (abs (cdr (assoc 'cy fixB0))) 1e-6)))

;; 10h. ORTHO_ALIGNED honors FIRST vs THIRD projection & separates BOTTOM vs TOP and BACK vs S01
(sca2d:cfg-push '((projection . "THIRD")))
(setq gThird (sclayout:compute-ortho-elev-grid '(0.0 0.0 0.0) 1000.0 800.0 600.0
               '(((code . "V01") (kind . "BASE") (active . 1) (label . "FRONT"))
                 ((code . "V02") (kind . "BASE") (active . 1) (label . "TOP PLAN"))
                 ((code . "V03") (kind . "BASE") (active . 1) (label . "BOTTOM PLAN"))
                 ((code . "V04") (kind . "BASE") (active . 1) (label . "BACK"))
                 ((code . "S01") (kind . "SEC_PLANAR") (active . 1) (label . "SECTION A-A")))
               1.35))
(sca2d:cfg-pop)
(test:assert "SCA2D THIRD-angle grid places TOP above FRONT, BOTTOM below FRONT & S01 clear of BACK"
  (and (> (cadr (cdr (assoc "V02" gThird))) (cadr (cdr (assoc "V01" gThird))))
       (< (cadr (cdr (assoc "V03" gThird))) (cadr (cdr (assoc "V01" gThird))))
       (> (car  (cdr (assoc "S01" gThird))) (+ (car (cdr (assoc "V04" gThird))) 500.0))))

;; 10i. MaxRects+SA sheet packer packs 4 boxes cleanly around titleblock obstacle
(setq saRes (sclayout:sa-pack-sheet
              '(("V01" 110.0 90.0 nil) ("V02" 110.0 90.0 nil) ("S01" 90.0 80.0 nil) ("D01" 70.0 70.0 nil))
              '(21.0 14.0 406.0 283.0) '(226.0 8.0 192.0 68.0) 12.0 T))
(test:assert "SCA2D MaxRects+SA packs all 4 views onto A3 around titleblock"
  (and (= (length (nth 0 saRes)) 4) (null (nth 1 saRes))))

;; 10j. Dual-mode LAYER_NAMING retargeting & Client Cleaner name stripping
(setq retargRows (sca2d:retarget-card3-layer-naming
                   '(((sc-mat . "Dark Walnut") (layer . "Dark Walnut") (rgb . "95,62,40") (action . "SYNC")))
                   "R2L_STUDIO"))
(test:assert "SCA2D Dual-mode LAYER_NAMING retargets to Db_RealisticLayers & Client Cleaner strips SCA2D"
  (and (= (length retargRows) 1)
       (/= (cdr (assoc 'layer (car retargRows))) "Dark Walnut")
       (= (sccln:strip-sca2d-name "Kitchen_V01_FRONT_SCA2D-VISIBLE") "Kitchen_V01_FRONT_VISIBLE")))

;; 10k. A2B_CANONICAL 2-row + Z-datum lock & DOCK_RIGHT strictly right of all views
(setq gA2b (sclayout:compute-canonical-grid "A2B_CANONICAL" '(0.0 -5000.0 0.0) 1000.0 800.0 600.0 nil
             '(((code . "V01") (kind . "BASE") (active . 1) (label . "TOP PLAN"))
               ((code . "V02") (kind . "ISO")  (active . 1) (label . "3D ISO"))
               ((code . "V03") (kind . "BASE") (active . 1) (label . "FRONT ELEVATION"))
               ((code . "S01") (kind . "SEC_PLANAR") (active . 1) (label . "SECTION A-A")))
             1.35 0.02
             '(("V01" 1000.0 800.0) ("V02" 1200.0 900.0) ("V03" 1000.0 600.0) ("S01" 800.0 600.0))))
(test:assert "SCA2D A2B_CANONICAL locks Top Row (V01/V02) & Elev Row (V03/S01) with DOCK_RIGHT clear"
  (and (< (abs (- (cadr (cdr (assoc "V01" gA2b))) (cadr (cdr (assoc "V02" gA2b))))) 1e-4)
       (< (abs (- (cadr (cdr (assoc "V03" gA2b))) (cadr (cdr (assoc "S01" gA2b))))) 1e-4)
       (> (cadr (cdr (assoc "V01" gA2b))) (cadr (cdr (assoc "V03" gA2b))))
       (> (car  (cdr (assoc "DOCK_RIGHT" gA2b))) (car (cdr (assoc "V02" gA2b))))))

;; 10l. COMPACT_PACK places all 4 views + DOCK_RIGHT cleanly below originY
(setq gComp (sclayout:compute-canonical-grid "COMPACT_PACK" '(0.0 -5000.0 0.0) 1000.0 800.0 600.0 nil
              '(((code . "V01") (kind . "BASE") (active . 1) (label . "TOP PLAN"))
                ((code . "V02") (kind . "ISO")  (active . 1) (label . "3D ISO"))
                ((code . "S01") (kind . "SEC_PLANAR") (active . 1) (label . "SECTION A-A"))
                ((code . "D01") (kind . "DET_CIR") (active . 1) (label . "DETAIL B")))
              1.35 0.02
              '(("V01" 1000.0 800.0) ("V02" 1200.0 900.0) ("S01" 800.0 300.0) ("D01" 300.0 300.0))))
(test:assert "SCA2D COMPACT_PACK places all 4 views strictly below originY with DOCK_RIGHT"
  (and (not (null (assoc "V01" gComp)))
       (not (null (assoc "D01" gComp)))
       (< (cadr (cdr (assoc "V01" gComp))) -5000.0)
       (not (null (assoc "DOCK_RIGHT" gComp)))))

;; 10m. Exact SolidCraft detail crop resolver maps D01 (-3200,8280) vs D02 (-3210,400) to distinct spots!
(setq pInfoSec (list '(5000.0 -8000.0 0.0) '(6570.0 5790.0 3500.0) (scmath:view-basis '(1.0 0.0 0.0)) 0.0 0.0 11580.0 780.0))
(setq d1Crop (scproj:resolve-detail-crop "D01" "radius=140;center=-3200,8280" nil nil pInfoSec 0))
(setq d2Crop (scproj:resolve-detail-crop "D02" "radius=150;center=-3210,400"  nil nil pInfoSec 1))
(test:assert "SCA2D Detail crop resolver maps SolidCraft D01 & D02 to distinct exact corners & radii"
  (and (> (abs (- (car (nth 0 d1Crop)) (car (nth 0 d2Crop)))) 7000.0)
       (< (abs (- (nth 1 d1Crop) 140.0)) 1e-3)
       (< (abs (- (nth 1 d2Crop) 150.0)) 1e-3)))

;; 10n. S2Z (SC2D-ZONE-TOGGLE) toggles SCA2D-ZONE layer cleanly from default HIDDEN -> VISIBLE -> HIDDEN
(setq *SCA2D-ZONE-VISIBLE* nil)
(sca2d:zones-apply-layer-vis nil)
(c:SC2D-ZONE-TOGGLE)
(setq s2zAfter *SCA2D-ZONE-VISIBLE*)
(c:SC2D-ZONE-TOGGLE)
(test:assert "SCA2D S2Z toggles SCA2D-ZONE visibility cleanly and restores default"
  (and (eq s2zAfter T) (null *SCA2D-ZONE-VISIBLE*)))

(princ (strcat "\n[TEST SUMMARY] FAILURES=" (itoa *CadSetup-Test-Fails*) "\n"))
(princ)
"@

# accoreconsole exits automatically after the script completes (no _QUIT prompt needed)
$scrCode = "(load `"$lspForward`")`r`n"

$utf8NoBom = New-Object System.Text.UTF8Encoding($false)
[System.IO.File]::WriteAllText($lspPath, $harnessCode, $utf8NoBom)
[System.IO.File]::WriteAllText($scrPath, $scrCode, $utf8NoBom)

Push-Location $repoRoot
try {
    $psi = New-Object System.Diagnostics.ProcessStartInfo
    $psi.FileName = $acCore
    $psi.Arguments = "/s `"$scrPath`" /l en-US"
    $psi.WorkingDirectory = $repoRoot
    $psi.UseShellExecute = $false
    $psi.RedirectStandardOutput = $true
    $psi.RedirectStandardError = $true
    $psi.CreateNoWindow = $true

    $proc = New-Object System.Diagnostics.Process
    $proc.StartInfo = $psi
    $null = $proc.Start()

    $stdoutTask = $proc.StandardOutput.ReadToEndAsync()
    $stderrTask = $proc.StandardError.ReadToEndAsync()

    $finished = $proc.WaitForExit(60000)
    if (-not $finished) {
        try { $proc.Kill() } catch {}
    }

    $cleanOut = ($stdoutTask.Result -replace "`0", "")
    $cleanErr = ($stderrTask.Result -replace "`0", "")
    $lines = $cleanOut -split "`r?`n"

    if (-not $finished) {
        Write-Host "[FAIL] accoreconsole.exe timed out after 60s. Last output:" -ForegroundColor Red
        $lines | Where-Object { $_.Trim() -ne '' } | Select-Object -Last 40 | ForEach-Object { Write-Host "  $_" }
        exit 1
    }

    $passCount = 0
    $failCount = 0
    foreach ($ln in $lines) {
        if ($ln -match '\[TEST PASS\]') {
            $passCount++
            Write-Host "  $($ln.Trim())" -ForegroundColor Green
        } elseif ($ln -match '\[TEST FAIL\]|\[CadSetup ERR\]|\[A2D ERR\]|\[SCA2D ERR\]|\[SC2D-RELOAD ERR\]') {
            $failCount++
            Write-Host "  $($ln.Trim())" -ForegroundColor Red
        }
    }

    $sawSummary = ($cleanOut -match '\[TEST SUMMARY\] FAILURES=0')
    if (-not $sawSummary -or $failCount -gt 0 -or $passCount -eq 0) {
        Write-Host "`n[FAIL] Headless AutoCAD test suite failed (Pass=$passCount, Fail=$failCount, SummaryOK=$sawSummary)." -ForegroundColor Red
        Write-Host "Last accoreconsole output:" -ForegroundColor Yellow
        $lines | Where-Object { $_.Trim() -ne '' } | Select-Object -Last 60 | ForEach-Object { Write-Host "  $_" }
        exit 1
    }

    Write-Host "`n[PASS] All $passCount headless AutoCAD integration test(s) passed." -ForegroundColor Green
    exit 0
} finally {
    Pop-Location
    if (Test-Path $tmpDir) { Remove-Item $tmpDir -Recurse -Force -ErrorAction SilentlyContinue }
}
