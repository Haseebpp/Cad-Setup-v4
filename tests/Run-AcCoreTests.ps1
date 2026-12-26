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

# Compile DotNet_ScA2dEngine.cs & DotNet_A2dEngine.cs into temp dir so headless tests exercise real ObjectARX!
$engDllForward = ''
$a2dEngDllForward = ''
$dotnetCmd = Get-Command dotnet -ErrorAction SilentlyContinue
$engCs = Join-Path $repoRoot 'DotNet\DotNet_ScA2dEngine.cs'
$a2dEngCs = Join-Path $repoRoot 'DotNet\DotNet_A2dEngine.cs'
if ($dotnetCmd) {
    Push-Location (Join-Path $repoRoot 'DotNet')
    try {
        if (Test-Path $engCs) {
            $engOutDir = Join-Path $tmpDir 'eng_bin'
            & dotnet build $engCs --nologo -c Release -o $engOutDir `
                -p:AssemblyName='DotNet_ScA2dEngine_accore' -p:TargetFramework=net10.0-windows `
                -p:OutputType=Library -p:PublishAot=false -p:UseAppHost=false *> $null
            if ($LASTEXITCODE -eq 0) {
                $candDll = Join-Path $engOutDir 'DotNet_ScA2dEngine_accore.dll'
                if (Test-Path $candDll) { $engDllForward = $candDll.Replace('\', '/') }
            }
        }
        if (Test-Path $a2dEngCs) {
            $a2dOutDir = Join-Path $tmpDir 'a2d_eng_bin'
            & dotnet build $a2dEngCs --nologo -c Release -o $a2dOutDir `
                -p:AssemblyName='DotNet_A2dEngine_accore' -p:TargetFramework=net10.0-windows `
                -p:OutputType=Library -p:PublishAot=false -p:UseAppHost=false *> $null
            if ($LASTEXITCODE -eq 0) {
                $candDll2 = Join-Path $a2dOutDir 'DotNet_A2dEngine_accore.dll'
                if (Test-Path $candDll2) { $a2dEngDllForward = $candDll2.Replace('\', '/') }
            }
        }
    } finally {
        Pop-Location
    }
}
$tmpForward = $tmpDir.Replace('\', '/')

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

;; 10o. Multi-RGB comma/semicolon/pipe parsing, canonical formatting & dedup merge
(setq rgbP1 (sca2d:parse-rgb-list "88,54,32, 124,74,40, 88,54,32"))
(setq rgbP2 (sca2d:parse-rgb-list "88,54,32; 124,74,40 | 154,94,46"))
(setq rgbMerged (sca2d:merge-rgb-strings "88,54,32, 124,74,40" "124,74,40; 154,94,46"))
(test:assert "SCA2D Multi-RGB parser handles comma/semicolon/pipe, deduplicates & formats canonically"
  (and (= (length rgbP1) 2)
       (= (length rgbP2) 3)
       (= (sca2d:format-rgb-list rgbP1) "88,54,32, 124,74,40")
       (= rgbMerged "88,54,32, 124,74,40, 154,94,46")))

;; 10p. Compact 8-col Card 3 round-trip (with multi-RGB) & legacy 9-col Card 3 backward compatibility
(defun test:make-long-mtext (str / lst)
  (setq lst (list '(0 . "MTEXT") '(100 . "AcDbEntity") '(8 . "SCA2D-STAGE") '(100 . "AcDbMText")
                  '(10 0.0 0.0 0.0) '(40 . 10.0) '(41 . 800.0)))
  (while (> (strlen str) 250)
    (setq lst (append lst (list (cons 3 (substr str 1 250))))
          str (substr str 251))
  )
  (entmake (append lst (list (cons 1 str))))
  (entlast)
)
(setq fmt3 (sca2d:card-format "CARD3" "TestAsm" nil
             *SCA2D-CARD3-KV-SCHEMA*
             '((layer-naming . "SC_RAW") (layer-color-mode . "ACI") (hatch-scale-mult . 0.2)
               (hatch-transp . "50") (hatch-color . "8") (rgb-tolerance . 15))
             "MATERIALS" *SCA2D-CARD3-TABLE-SCHEMA*
             '(((layer . "Dark Walnut") (aci . 30) (rgb . "88,54,32, 124,74,40")
                (hatch-pat . "ANSI38") (h-scale . 6.0) (h-angle . 0.0) (l-transp . 0) (action . "SYNC"))
               ((layer . "Clear Glass") (aci . 140) (rgb . "180,218,230")
                (hatch-pat . "NONE") (h-scale . 1.0) (h-angle . 0.0) (l-transp . 20) (action . "LOCKED")))))
(setq mt3Ent (test:make-long-mtext (nth 0 fmt3)))
(setq p3Res (sca2d:card-parse mt3Ent *SCA2D-CARD3-KV-SCHEMA* *SCA2D-CARD3-TABLE-SCHEMA*))
(setq p3Kv (nth 0 p3Res) p3R0 (nth 0 (nth 1 p3Res)) p3R1 (nth 1 (nth 1 p3Res)))
(test:assert "SCA2D Compact 8-col Card 3 round-trips multi-RGB, NONE hatch & legacy A2S KV defaults"
  (and (= (nth 2 p3Res) 0)
       (= (length (nth 1 p3Res)) 2)
       (= (cdr (assoc 'layer-color-mode p3Kv)) "ACI")
       (< (abs (- (cdr (assoc 'hatch-scale-mult p3Kv)) 0.2)) 1e-4)
       (= (cdr (assoc 'rgb-tolerance p3Kv)) 15)
       (= (cdr (assoc 'rgb p3R0)) "88,54,32, 124,74,40")
       (= (cdr (assoc 'hatch-pat p3R1)) "NONE")
       (= (cdr (assoc 'l-transp p3R1)) 20)))

;; 10q. Hybrid CIE Lab + Keyword matcher preserves NONE on Glass & picks R-MAT-WOOD-SOLID for Walnut
(setq mWalnut (scmat:match-material "88,54,32" '("Dark American Walnut") nil nil nil nil))
(setq mGlass  (scmat:match-material "180,218,230" '("Clear Tempered Glass") nil nil nil nil))
(setq rGlass  (scmat:make-card3-row "Clear Tempered Glass" "180,218,230" "SC_RAW" mGlass))
(test:assert "SCA2D CIE Lab + Keyword matcher matches Walnut->ANSI38 & preserves Glass->NONE hatch"
  (and (= (nth 0 (nth 0 mWalnut)) "R-MAT-WOOD-SOLID")
       (= (nth 1 (nth 0 mWalnut)) 30)
       (= (nth 6 (nth 0 mWalnut)) "ANSI38")
       (= (nth 0 (nth 0 mGlass))  "R-MAT-GLASS")
       (= (cdr (assoc 'layer rGlass)) "Clear Tempered Glass")
       (= (cdr (assoc 'hatch-pat rGlass)) "NONE")))

;; 10r. Lossless CIE Lab tolerance clustering merges close Walnut shades & leaves LOCKED untouched
(setq clRows
  '(((layer . "Walnut_A") (aci . 30) (rgb . "88,54,32")  (hatch-pat . "ANSI38") (h-scale . 6.0) (h-angle . 0.0) (l-transp . 0) (action . "SYNC")   (preset . "R-MAT-WOOD-SOLID"))
    ((layer . "Walnut_B") (aci . 30) (rgb . "96,60,36")  (hatch-pat . "ANSI38") (h-scale . 6.0) (h-angle . 0.0) (l-transp . 0) (action . "SYNC")   (preset . "R-MAT-WOOD-SOLID"))
    ((layer . "Walnut_L") (aci . 30) (rgb . "92,57,34")  (hatch-pat . "ANSI38") (h-scale . 6.0) (h-angle . 0.0) (l-transp . 0) (action . "LOCKED") (preset . "R-MAT-WOOD-SOLID"))))
(setq clRes15 (scmat:cluster-rows-by-tolerance clRows 15 "SC_RAW"))
(setq clRes0  (scmat:cluster-rows-by-tolerance clRows 0  "SC_RAW"))
(test:assert "SCA2D CIE Lab tolerance clustering merges close SYNC shades into comma-sep RGBs & protects LOCKED"
  (and (= (length (nth 0 clRes15)) 2)
       (= (nth 1 clRes15) 1)
       (= (cdr (assoc 'rgb (car (nth 0 clRes15)))) "88,54,32, 96,60,36")
       (= (length (nth 0 clRes0)) 3)))

;; 10s. LAYER_COLOR_MODE=ACI creates clean ACI layer (no DXF 420 clobber) vs RGB sets DXF 420
(sca2d:ensure-mat-layer-ex nil "TST_MAT_ACI" 30 "88,54,32" "CONTINUOUS" 25 T 0 "" T "ACI")
(sca2d:ensure-mat-layer-ex nil "TST_MAT_RGB" 30 "88,54,32" "CONTINUOUS" 25 T 0 "" T "RGB")
(setq edLayAci (entget (tblobjname "LAYER" "TST_MAT_ACI")))
(setq edLayRgb (entget (tblobjname "LAYER" "TST_MAT_RGB")))
(test:assert "SCA2D LAYER_COLOR_MODE=ACI keeps CTB ACI 30 (no 420) while RGB mode applies TrueColor 420"
  (and (= (abs (cdr (assoc 62 edLayAci))) 30)
       (null (assoc 420 edLayAci))
       (not (null (assoc 420 edLayRgb)))))

;; 10t. Decoupled view fingerprint: changing Card 3 hash MUST NOT trigger SOLPROF geometry rebuild
(setq fpA (scbuild:view-fingerprint "DES1" "C1A" '((code . "V01") (kind . "BASE")) "GIZ1" "CARD3_HASH_OLD" "C4A" nil))
(setq fpB (scbuild:view-fingerprint "DES1" "C1A" '((code . "V01") (kind . "BASE")) "GIZ1" "CARD3_HASH_NEW" "C4A" nil))
(test:assert "SCA2D view-fingerprint decouples Card 3 so S2M/Card3 edits never re-run SOLPROF"
  (= fpA fpB))

;; 10u. Universal Clipboard/Notepad parser accepts 12-col legacy LISP AND 8-col multi-RGB TAB rows
(setq pTxtRows (scmat:parse-text-to-rows
                 (strcat "(\"R-MAT-WOOD-SOLID\" 30 \"88,54,32, 124,74,40\" \"CONTINUOUS\" 25 T \"ANSI38\" 6.0 0.0 0 nil \"Walnut\")\n"
                         "Custom_Oak" (chr 9) "40" (chr 9) "186,144,96, 172,130,82" (chr 9) "TRANS" (chr 9) "5.0" (chr 9) "0" (chr 9) "0" (chr 9) "SYNC")))
(test:assert "SCA2D Clipboard/Notepad parser handles legacy 12-col LISP + compact 8-col multi-RGB TAB rows"
  (and (= (length pTxtRows) 2)
       (= (cdr (assoc 'layer (nth 0 pTxtRows))) "R-MAT-WOOD-SOLID")
       (= (cdr (assoc 'rgb   (nth 0 pTxtRows))) "88,54,32, 124,74,40")
       (= (cdr (assoc 'layer (nth 1 pTxtRows))) "Custom_Oak")
       (= (cdr (assoc 'rgb   (nth 1 pTxtRows))) "186,144,96, 172,130,82")))

;; 10v. S2M / SC2D-MAT, S2H2L / SC2D-H2L commands & .PAT resolver (SOLID/ANSI31/MARBLE2/ENDGRAIN) ready
(test:assert "SCA2D S2M/S2H2L commands loaded and standard + custom Database\\patterns .PAT files resolve"
  (and (fboundp 'c:SC2D-MAT) (fboundp 'c:S2M) (fboundp 'c:SC2D-H2L) (fboundp 'c:S2H2L)
       (fboundp 'sca2d:mat-open-mapper)
       (= (scmat:resolve-pattern-type "SOLID") 1)
       (= (scmat:resolve-pattern-type "ANSI31") 1)
       (= (scmat:resolve-pattern-type "MARBLE2") 2)
       (= (scmat:resolve-pattern-type "ENDGRAIN") 2)))

;; 10w. Legacy 9-col Card 3 backward-compatible MText parsing (for previously staged DWGs)
(setq fmt3Old (sca2d:card-format "CARD3" "LegacyAsm" nil
                *SCA2D-CARD3-KV-SCHEMA* '((layer-naming . "SC_RAW"))
                "MATERIALS" *SCA2D-CARD3-LEGACY9-SCHEMA*
                '(((sc-mat . "Oak") (layer . "Oak") (aci . 30) (rgb . "154,94,46")
                   (hatch-pat . "ANSI38") (h-scale . 6.0) (h-angle . 0.0) (h-transp . "50") (action . "SYNC")))))
(setq mt3Old (test:make-long-mtext (nth 0 fmt3Old)))
(setq p3Old  (sca2d:card-parse mt3Old *SCA2D-CARD3-KV-SCHEMA* *SCA2D-CARD3-TABLE-SCHEMA*))
(test:assert "SCA2D Card 3 parser stays backward-compatible with legacy 9-col Card 3 DWGs"
  (and (= (nth 2 p3Old) 0)
       (= (length (nth 1 p3Old)) 1)
       (= (cdr (assoc 'layer (car (nth 1 p3Old)))) "Oak")
       (= (cdr (assoc 'rgb   (car (nth 1 p3Old)))) "154,94,46")
       (numberp (cdr (assoc 'l-transp (car (nth 1 p3Old)))))))

;; 10x & 10y. Real ObjectARX DotNet_ScA2dEngine SectionSlice + Patterned HatchFromRegion (ANSI38, ANSI31, MARBLE2 + inside named block!)
(if (/= "$engDllForward" "")
  (progn
    (command "_.NETLOAD" "$engDllForward")
    (scmat:ensure-patterns-support-path)
    (command "_.BOX" '(0 0 0) '(1000 500 300))
    (setq bxOut (entlast))
    (command "_.BOX" '(100 100 50) '(900 400 250))
    (setq bxIn (entlast))
    (command "_.SUBTRACT" bxOut "" bxIn "")
    (setq bxH (cdr (assoc 5 (entget bxOut))))
    (setq slRes (CadSetup:ScA2dSectionSlice (list bxH) '(500.0 250.0 150.0) '(0.0 1.0 0.0) '(0.0 0.0 1.0) '(1.0 0.0 0.0) '(500.0 250.0 150.0) 0 "SCA2D-SECTION"))
    (setq cutRegH (car (car slRes)))
    (setq hr38 (CadSetup:ScA2dHatchFromRegion cutRegH 1 "ANSI38" 1.2 0.0))
    (setq ed38 (if (and (listp hr38) (listp (car hr38)) (car (car hr38))) (entget (handent (car (car hr38)))) nil))
    (setq hr31 (CadSetup:ScA2dHatchFromRegion cutRegH 1 "ANSI31" 1.0 (* 45.0 (/ pi 180.0))))
    (setq ed31 (if (and (listp hr31) (listp (car hr31)) (car (car hr31))) (entget (handent (car (car hr31)))) nil))
    (setq hrMb (CadSetup:ScA2dHatchFromRegion cutRegH (scmat:resolve-pattern-type "MARBLE2") "MARBLE2" 0.2 0.0))
    (setq edMb (if (and (listp hrMb) (listp (car hrMb)) (car (car hrMb))) (entget (handent (car (car hrMb)))) nil))
    (test:assert "SCA2D ObjectARX ScA2dHatchFromRegion creates real patterned ANSI38/ANSI31/MARBLE2 hatches on multi-loop section region (no eInvalidInput->SOLID)"
      (and (= (nth 1 hr38) "CREATED") (= (cdr (assoc 2 ed38)) "ANSI38") (= (cdr (assoc 70 ed38)) 0) (= (cdr (assoc 91 ed38)) 2) (>= (cdr (assoc 78 ed38)) 1)
           (= (nth 1 hr31) "CREATED") (= (cdr (assoc 2 ed31)) "ANSI31") (= (cdr (assoc 70 ed31)) 0) (> (cdr (assoc 52 ed31)) 0.7)
           (= (nth 1 hrMb) "CREATED") (= (cdr (assoc 2 edMb)) "MARBLE2") (= (cdr (assoc 70 edMb)) 0) (> (cdr (assoc 78 edMb)) 10)))

    ;; 10y. Hatch an AcDbRegion packaged INSIDE a named SCA2D-SECTION block definition
    (command "_.-BLOCK" "TST_S01_SEC_SCA2D-SECTION" '(0 0 0) (handent cutRegH) "")
    (command "_.-INSERT" "TST_S01_SEC_SCA2D-SECTION" '(3000 0 0) 1 1 0)
    (setq blkRegSub (entnext (tblobjname "BLOCK" "TST_S01_SEC_SCA2D-SECTION")) blkRegH nil)
    (while blkRegSub
      (if (= (cdr (assoc 0 (entget blkRegSub))) "REGION") (setq blkRegH (cdr (assoc 5 (entget blkRegSub)))))
      (setq blkRegSub (entnext blkRegSub))
    )
    (setq hrBlk (CadSetup:ScA2dHatchFromRegion blkRegH 1 "ANSI38" 1.2 0.0))
    (setq edBlk (if (and (listp hrBlk) (listp (car hrBlk)) (car (car hrBlk))) (entget (handent (car (car hrBlk)))) nil))
    (test:assert "SCA2D ObjectARX ScA2dHatchFromRegion creates real patterned ANSI38 hatch inside named section block"
      (and (= (nth 1 hrBlk) "CREATED") (= (cdr (assoc 2 edBlk)) "ANSI38") (= (cdr (assoc 70 edBlk)) 0) (>= (cdr (assoc 78 edBlk)) 1)))
  )
)

;; 11. 10_Auto2DProjector Dismantle & Master Drawing Cache Schema Integration Suite
;; 11a. Master Cache NOD persistence (A2D_MASTER_SCHEMA), DIMZIN-safe serializer & JSON export
(setq serIn '((owner-handle . "ABCD") (origin-pt . (0.5 -0.25 100.0)) (flag . T) (empty . nil) (label . "Desk \"A\" \\ 1")))
(setq serOut (cache:deserialize (cache:serialize serIn)))
(test:assert "A2D Master Cache serializer round-trips floats, strings, booleans & alists cleanly"
  (and (= (cdr (assoc 'owner-handle serOut)) "ABCD")
       (< (abs (- (car (cdr (assoc 'origin-pt serOut))) 0.5)) 1e-5)
       (< (abs (- (cadr (cdr (assoc 'origin-pt serOut))) -0.25)) 1e-5)
       (eq (cdr (assoc 'flag serOut)) T)
       (= (cdr (assoc 'label serOut)) "Desk \"A\" \\ 1")))

;; 11b. Build REAL 3D nested block hierarchy (4x LEG + 1x rotated DRAWER_UNIT -> DRAWER_BOX + 1x root tabletop solid)
(if (/= "$a2dEngDllForward" "")
  (command "_.NETLOAD" "$a2dEngDllForward")
)
(command "_.BOX" '(0 0 0) '(50 50 700))
(command "_.-BLOCK" "TST_A2D_LEG" '(0 0 0) (entlast) "")
(command "_.BOX" '(0 0 0) '(400 450 150))
(command "_.-BLOCK" "TST_A2D_DRAWER_BOX" '(0 0 0) (entlast) "")
(command "_.-INSERT" "TST_A2D_DRAWER_BOX" '(25 25 10) 1 1 0)
(setq drwSub1 (entlast))
(command "_.BOX" '(0 0 0) '(450 20 180))
(setq drwSub2 (entlast))
(command "_.-BLOCK" "TST_A2D_DRAWER_UNIT" '(0 0 0) drwSub1 drwSub2 "")

(command "_.-INSERT" "TST_A2D_LEG" '(0 0 0) 1 1 0)                (setq mE1 (entlast))
(command "_.-INSERT" "TST_A2D_LEG" '(1550 0 0) 1 1 0)             (setq mE2 (entlast))
(command "_.-INSERT" "TST_A2D_LEG" '(0 750 0) 1 1 0)              (setq mE3 (entlast))
(command "_.-INSERT" "TST_A2D_LEG" '(1550 750 0) 1 1 0)           (setq mE4 (entlast))
(command "_.-INSERT" "TST_A2D_DRAWER_UNIT" '(500 200 450) 1 1 45) (setq mE5 (entlast))
(command "_.BOX" '(0 0 700) '(1600 800 730))                      (setq mE6 (entlast))
(command "_.-BLOCK" "TST_A2D_MASTER_DESK" '(0 0 0) mE1 mE2 mE3 mE4 mE5 mE6 "")
(command "_.-INSERT" "TST_A2D_MASTER_DESK" '(10000 10000 0) 1 1 0)
(setq mDeskEnt (entlast)
      mDeskH   (cdr (assoc 5 (entget mDeskEnt))))

;; 11c. Real ObjectARX DotNet_A2dEngine A2dInspectBlockChildren (Level-1 + EXPAND) & A2dHashBlockDef
(if (/= "$a2dEngDllForward" "")
  (progn
    (setq netInsp1 (CadSetup:A2dInspectBlockChildren mDeskH nil)
          netInsp2 (CadSetup:A2dInspectBlockChildren mDeskH '("TST_A2D_DRAWER_UNIT"))
          hLegA    (CadSetup:A2dHashBlockDef "TST_A2D_LEG")
          hLegB    (CadSetup:A2dHashBlockDef "TST_A2D_LEG")
          hDrw     (CadSetup:A2dHashBlockDef "TST_A2D_DRAWER_UNIT"))
    (test:assert "DotNet_A2dEngine A2dInspectBlockChildren (Level-1 & EXPAND) + A2dHashBlockDef return exact counts & deterministic hashes"
      (and (listp netInsp1)
           (= (nth 0 netInsp1) 1)
           (= (length (nth 1 netInsp1)) 5)
           (= (length (nth 1 netInsp2)) 6)
           (= (strlen hLegA) 16)
           (= hLegA hLegB)
           (/= hLegA hDrw)))

    ;; 11d. Deduplication (4x LEG -> 1 prototype + 4 assembled transforms) + EXPAND hierarchical ID (C0x.1) + Master Cache NOD
    (setq dSet   (dism:default-settings)
          dMerge1 (dism:deduplicate-and-merge mDeskH (nth 1 netInsp1) nil nil dSet)
          cLeg1   (car (vl-remove-if-not '(lambda (x) (= (strcase (cache:alist-get x 'block-name "")) "TST_A2D_LEG")) dMerge1))
          cDrw1   (car (vl-remove-if-not '(lambda (x) (= (strcase (cache:alist-get x 'block-name "")) "TST_A2D_DRAWER_UNIT")) dMerge1))
          drwCid  (cache:alist-get cDrw1 'comp-id ""))
    ;; Persist Master + Level-1 Components into DWG Named Object Dictionary (A2D_MASTER_SCHEMA)
    (cache:write-assembly mDeskH
      (list (cons 'raw-name "TST_A2D_MASTER_DESK")
            (cons 'dismantle-mode "LEVEL1")
            (cons 'origin-pt '(10000.0 10000.0 0.0))
            (cons 'bbox-min '(10000.0 10000.0 0.0))
            (cons 'bbox-max '(11600.0 10800.0 730.0))))
    (setq cLeg1 (cache:alist-set cLeg1 'comp-owner "FA01"))
    (setq cDrw1 (cache:alist-set cDrw1 'comp-owner "FA02"))
    (cache:write-component mDeskH (cache:alist-get cLeg1 'comp-id "") cLeg1)
    (cache:write-component mDeskH drwCid cDrw1)
    (setq savedComps (cache:list-components mDeskH)
          revHit     (cache:find-component-by-owner "FA01"))
    (test:assert "A2D Dismantle deduplicates 4x LEG + 1x DRAWER_UNIT into 2 components & persists in A2D_MASTER_SCHEMA NOD"
      (and (= (length savedComps) 2)
           (= (cache:alist-get cLeg1 'qty 0) 4)
           (= (length (cache:alist-get cLeg1 'assembled-instances nil)) 4)
           (eq (cache:alist-get cDrw1 'has-children nil) T)
           (not (null revHit))
           (= (strcase (nth 0 revHit)) (strcase mDeskH))))

    ;; Expand DRAWER_UNIT -> verify hierarchical C0x.1 child while preserving sibling C01 ID & handle!
    (setq dMerge2 (dism:deduplicate-and-merge mDeskH (nth 1 netInsp2)
                    (list cLeg1 (cache:alist-set cDrw1 'expanded T)) nil dSet)
          cLeg2   (car (vl-remove-if-not '(lambda (x) (= (strcase (cache:alist-get x 'block-name "")) "TST_A2D_LEG")) dMerge2))
          cBox2   (car (vl-remove-if-not '(lambda (x) (= (strcase (cache:alist-get x 'block-name "")) "TST_A2D_DRAWER_BOX")) dMerge2)))
    (test:assert "A2D Dismantle EXPAND=T assigns hierarchical child ID (C0x.1) & preserves sibling C01 ID & handle"
      (and (= (length dMerge2) 3)
           (not (null cBox2))
           (= (cache:alist-get cBox2 'depth 0) 2)
           (= (cache:alist-get cBox2 'comp-id "") (strcat drwCid ".1"))
           (= (cache:alist-get cLeg2 'comp-id "") (cache:alist-get cLeg1 'comp-id ""))
           (= (cache:alist-get cLeg2 'comp-owner "") "FA01")))

    ;; 11e. Editable COMPONENTS MText card round-trip (format -> entmake -> parse) + JSON manifest export
    (setq compCardBody (dism:format-comp-card-mtext dSet dMerge2 "TST_A2D_MASTER_DESK")
          compCardEnt  (test:make-long-mtext compCardBody)
          compCardRes  (dism:read-comp-card compCardEnt)
          jsonOutPath  (cache:export-json "$tmpForward/a2d_master_cache_test.json")
          cardNormV    (dism:build-card-norm-views "FA01" "FRONT|TOP|RIGHT|ISO"))
    (test:assert "A2D COMPONENTS MText card round-trips 3 rows with 0 errors, builds 4 card views & exports JSON"
      (and (= (nth 2 compCardRes) 0)
           (= (length (nth 1 compCardRes)) 3)
           (= (length cardNormV) 4)
           (= (cdr (assoc 'gizmo-handle (car cardNormV))) "CARD_FA01_FRONT")
           (not (null jsonOutPath))
           (not (null (findfile jsonOutPath)))))
  )
)

;; 11f. Clean NOD removal via cache:clear-all leaves zero A2D_MASTER_SCHEMA residue
(cache:clear-all)
(test:assert "A2D Master Cache clear-all removes A2D_MASTER_SCHEMA cleanly from Named Object Dictionary"
  (null (dictsearch (namedobjdict) "A2D_MASTER_SCHEMA")))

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
