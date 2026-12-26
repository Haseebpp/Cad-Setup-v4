# 14_SolidCraftA2DProjectorLink Design System

> UI, MText Card Grammar, 3D Spatial Gizmo Styling & Layer Visual Tokens.

## 1. Core UI Rules
1. **Thin 2-Way DCL (`UI/SolidCraftA2D.dcl`):** The DCL only renders plain state from the IR or parsed MText cards and emits user actions (`STAGE`, `APPLY_TO_CARDS`, `PICK_SC`, `PICK_CAD`, `AUTO_MATCH_HATCH`). Zero projection or file-parsing logic lives in DCL callbacks.
2. **MText Cards Are First-Class Editable UI:** Every card uses fixed-width tab-aligned columns, semantic AutoCAD MText color formatting (`\C<aci>;`), strict schema validation on parse, and automatic in-place re-formatting on `S2B` (mirroring `10_Auto2DProjector/14_A2D_Stage_Settings_MText.lsp`).
3. **Raw Material Layers vs Role Layers:** Material/geometry layers use **sanitized raw SolidCraft material names** (e.g., `6mm Antique Mirror`); all staging, gizmos, grid frames, hidden lines, dimensions, and leaders use dedicated `SCA2D-*` role layers.

---

## 2. Semantic MText Card Color Tokens (True-Color `\c<BGR>;` HUD Palette)

`[Fact]` Verified from `10_Auto2DProjector/13b_R2L_Parser_Formatter.lsp` and implemented in `04_SCA2D_Stage_Cards.lsp`:
- AutoCAD MText inline True-Color `\c<N>;` uses **BGR order** (`R + G*256 + B*65536`), not DXF 420 RGB order.
- Every card uses **Consolas** (`\fConsolas|b0|i0|c0|p49;` / `b1`) over a dark slate HUD background mask (`DXF 90=1, 63=250, 421=1580068 [RGB(24,28,36)], 45=1.55, 441=0`).
- Bold Consolas tab-stop calibration on AutoCAD 2027: `0.88 * ActiveStyleWidthFactor` for `\pxt...;` tab rulers and `0.86 * ActiveStyleWidthFactor * (chars + 1.5) * txtH` for non-zero MText `Width` (required so AutoCAD honors `\pxt` stops).

### Per-Card Accent Themes
| Card | Accent Title RGB | Divider Rule RGB | Section Heading RGB | Key RGB |
|---|---|---|---|---|
| **CARD 1** (`DRAWING`) | `255,205,75` (Warm Gold) | `165,125,55` | `95,235,195` | `140,210,255` |
| **CARD 2** (`VIEWS`) | `80,225,255` (Electric Cyan) | `50,135,165` | `120,245,205` | `165,225,255` |
| **CARD 3** (`MATERIALS`) | `95,235,175` (Emerald Mint) | `55,145,105` | `150,245,195` | `140,225,205` |
| **CARD 4** (`ENGINE`) | `205,155,255` (Violet Lavender) | `125,85,165` | `145,225,255` | `185,190,255` |
| **CARD 5** (`TREE`) | `255,165,95` (Coral Amber) | `175,105,55` | `255,215,130` | `255,200,155` |

### Semantic Value Tokens
| Token | RGB | Usage in Cards 1–5 |
|---|---|---|
| `val_true` | `90,230,140` (Green) | `T`, `ON`, `NORMAL`, `SYNC`, `ACTIVE`, `SC_DRAWING`, `MAT_COMP`, `OCCLUDED` |
| `val_false` | `255,105,110` / `145,150,160` | `nil` (Coral Red) / `OFF`, `DISABLE`, `SKIP` (Muted Slate) |
| `val_ref` | `235,120,255` (Magenta) | `REF`, `LOCKED`, `HYBRID`, `AUTOKDE` |
| `val_scale` | `255,215,95` (Gold) | `PAPER`, `SCALE` (`1:60`, `ISO_A3_L`) |
| `val_num` | `85,235,235` / `175,210,245` | `INT` (Cyan) / `REAL` (Soft Sky) |
| `warn` | `255,85,85` (Red) | `[REMOVED_IN_SC]` sync flags & invalid edit warnings |
| `hint` | `155,170,190` (Silver) | Inline trailing hints & subtitles |

---

## 3. Five-Card Spatial Grid & Formatting Contract (`SCA2D-STAGE`)

Placed cleanly to the right of each staged 3D assembly (scaled proportionally to assembly bounding box height so cards are always legible at `ZOOM E`):
- **Column 1 (Stacked):** Card 1 (`DRAWING & SHEETS`) → Card 2 (`VIEWS, SECTIONS & DETAILS`) → Card 3 (`MATERIAL -> LAYER & HATCH`) → Card 4 (`ENGINE, MATH & ANNOTATION`).
- **Column 2 (Tall Browser Panel):** Card 5 (`COMPONENT BROWSER / OUTLINER`) with ASCII tree connectors (`├─`, `└─`, `│ `) and `[xN]` instance count badges.
- **Line Grammar:** Pipe-delimited (`|`) or tab-separated key-value / tabular rows; parser strips MText formatting codes (`\C...;`, `\f...;`, `{}`) cleanly before strict schema validation.

---

## 4. 3D Spatial Gizmo & ISO 128 Lineweight Tokens

- **Elevation Arrows (`V01`..):** Directional 3D arrow polyline + code label on `SCA2D-STAGE` (Cyan `4` when active, Grey `8` when disabled).
- **Section Planes (`S01`..):** Translucent/wireframe cutting plane rectangle + viewing direction arrows + cut code label (`A-A`, `B-B`) on `SCA2D-STAGE` (Orange `30`).
- **Detail Callouts (`D01`..):** Rectangular (`BOX`) or Circular (`CIRCLE`) boundary + magnification tag (`1:5`) on `SCA2D-STAGE` (Magenta `6`).
- **ISO 128 `line_group` Multipliers:** Derived directly from SolidCraft's `line_group` (`0.25`, `0.35`, `0.5`, `0.7`, `1.0`, `1.4`, `2.0` mm):
  - Wide line (visible/section cut outlines): $1.0 \times \text{line\_group}$
  - Medium line (hidden/text): $0.5 \times \text{line\_group}$
  - Thin line (hatch/dims/leaders/reference geometry): $0.35 \times \text{line\_group}$
