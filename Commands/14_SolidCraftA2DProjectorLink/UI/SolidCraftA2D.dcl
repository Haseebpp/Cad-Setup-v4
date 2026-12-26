// ============================================================================
// SolidCraftA2D.dcl - 2-Way Initial Setup & Live Card Sync Dashboard (S2S / S2D)
// Suite : Commands\14_SolidCraftA2DProjectorLink (100% Self-Contained)
// ============================================================================

sca2d_setup : dialog {
  label = "SolidCraft <-> AutoCAD 2D Projector Link (SC2D)";

  : row {
    : text {
      key = "lbl_source";
      label = "Source: <None selected>";
      width = 70;
    }
    : button {
      key = "btn_pick_sc";
      label = "Pick .sc / .step...";
      width = 18;
    }
    : button {
      key = "btn_pick_cad";
      label = "Select 3D CAD...";
      width = 16;
    }
  }

  : row {
    // Left Column: Source Mode, Drawing Selector & Output Toggles
    : column {
      width = 40;

      : boxed_column {
        label = "1. Drawing & Workflow Mode";
        : popup_list {
          key = "pop_drawing";
          label = "Drawing:";
          edit_width = 26;
        }
        : radio_column {
          key = "rad_mode";
          : radio_button { key = "mode_sc";   label = "SolidCraft Drawing (SC_DRAWING)"; }
          : radio_button { key = "mode_base"; label = "Baseline Projection (BASELINE)"; }
          : radio_button { key = "mode_auto"; label = "AutoKDE Algorithmic (AUTOKDE)"; }
          : radio_button { key = "mode_hyb";  label = "Hybrid (SC + AutoMath)"; }
        }
      }

      : boxed_column {
        label = "2. Grid, Layer Naming & Output Toggles";
        : row {
          : popup_list {
            key = "pop_proj";
            label = "Proj:";
            edit_width = 8;
          }
          : popup_list {
            key = "pop_grid";
            label = "Grid:";
            edit_width = 14;
          }
        }
        : popup_list {
          key = "pop_laymode";
          label = "Card 3 Layers:";
          edit_width = 20;
        }
        : toggle { key = "tog_hidden";     label = "Show Hidden Lines (SCA2D-HIDDEN)"; }
        : toggle { key = "tog_elevfill";   label = "Generate Elevation Solid Fills"; }
        : toggle { key = "tog_bom";        label = "Native AcDbTable BOM Schedule"; }
        : toggle { key = "tog_rev";        label = "Native AcDbTable Revision Table"; }
        : toggle { key = "tog_anticoll";   label = "Enable 2D Anti-Collision Solver"; }
        : toggle { key = "tog_ps2d";       label = "Opt-In: Create Paper Space 2D Sheets"; }
        : toggle { key = "tog_ps3d";       label = "Opt-In: Create 3D Presentation Sheet"; }
      }
    }

    // Right Column: Tabbed Live Preview of Sheets/Views, Materials/Hatch, and Grouped Tree
    : boxed_column {
      label = "3. Live Preview (Converted to 5 Editable MText Cards on SCA2D-STAGE)";
      width = 70;

      : radio_row {
        key = "rad_tab";
        : radio_button { key = "tab_views"; label = "Sheets & Views"; }
        : radio_button { key = "tab_mats";  label = "Materials & Hatch"; }
        : radio_button { key = "tab_tree";  label = "Component Tree [xN]"; }
      }

      : text {
        key = "lbl_preview_hdr";
        fixed_width_font = true;
        value = "CODE  | KIND       | SHEET  | SCALE | LABEL";
      }

      : list_box {
        key = "lst_preview";
        fixed_width_font = true;
        width = 68;
        height = 18;
        allow_accept = false;
      }

      : row {
        : text {
          key = "lbl_summary";
          label = "Ready. Pick a .sc file or 3D CAD assembly to stage.";
          width = 42;
        }
        : button {
          key = "btn_mat_mapper";
          label = "Material & Hatch Mapper (S2M)...";
          width = 28;
        }
      }
    }
  }

  : row {
    : button {
      key = "accept";
      label = "Stage to CAD (5 Cards + Gizmos)";
      is_default = true;
      width = 34;
    }
    : button {
      key = "btn_sync";
      label = "3-Way Sync from .sc";
      width = 22;
    }
    : button {
      key = "cancel";
      label = "Cancel";
      is_cancel = true;
      width = 14;
    }
  }
}
