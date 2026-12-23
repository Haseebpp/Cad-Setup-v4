// =============================================================================
// Auto2DProjector.dcl - Master 4-Zone Command Center & Dynamic Preview UI
// Suite: Auto2DProjector Modular Drafting Software
// =============================================================================

a2d_main_dialog : dialog {
  label = "Auto2DProjector V4 - Master Drafting Command Center";
  fixed_width = true;
  alignment = centered;

  // ZONE 1: Top LISP Config & Profile Sync Bar
  : boxed_row {
    label = "LISP Configuration & Profiles (Live Two-Way Sync)";
    : popup_list {
      key = "pop_profile";
      label = "Profile:";
      width = 28;
      fixed_width = true;
    }
    : button { key = "btn_save_cfg";   label = "Save Config";      width = 14; fixed_width = true; }
    : button { key = "btn_reload_cfg"; label = "Reload Config";    width = 15; fixed_width = true; }
    : button { key = "btn_open_cfg";   label = "Open Config";      width = 14; fixed_width = true; }
    : button { key = "btn_import_cfg"; label = "Import Config..."; width = 16; fixed_width = true; }
    : button { key = "btn_export_cfg"; label = "Export Config..."; width = 16; fixed_width = true; }
  }

  // Main 3-Column Workspace
  : row {
    // ZONE 2 (Left): Sheet, Scale, Views & Visual Style
    : column {
      width = 40;
      : boxed_column {
        label = "Sheet, Scale & Plot";
        : popup_list { key = "pop_paper";       label = "Paper:";      edit_width = 22; }
        : row {
          : edit_box { key = "eb_cust_w"; label = "Cust W:"; edit_width = 7; }
          : edit_box { key = "eb_cust_h"; label = "H:";      edit_width = 7; }
        }
        : popup_list { key = "pop_scale_mode";  label = "Scale Mode:"; edit_width = 22; }
        : popup_list { key = "pop_fixed_scale"; label = "Fixed:";      edit_width = 22; }
        : popup_list { key = "pop_proj_angle";  label = "Projection:"; edit_width = 22; }
        : popup_list { key = "pop_tb_mode";     label = "Titleblock:"; edit_width = 22; }
        : edit_box   { key = "eb_tb_block";     label = "TB Block:";   edit_width = 20; }
        : toggle     { key = "tog_pdf";         label = "Auto DWG-to-PDF Page Setup"; }
      }

      : boxed_column {
        label = "Views & Colors";
        : row {
          : toggle { key = "tog_v_front"; label = "Front"; }
          : toggle { key = "tog_v_top";   label = "Top"; }
          : toggle { key = "tog_v_right"; label = "Right"; }
          : toggle { key = "tog_v_iso";   label = "Iso"; }
        }
        : row {
          : toggle { key = "tog_v_left";   label = "Left"; }
          : toggle { key = "tog_v_back";   label = "Back"; }
          : toggle { key = "tog_v_bottom"; label = "Bottom"; }
        }
        : row {
          : toggle   { key = "tog_hidden";   label = "Show Hidden Lines"; }
          : edit_box { key = "eb_hidden_tr"; label = "Tr(%):"; edit_width = 4; }
        }
        : toggle     { key = "tog_elev_fill";  label = "Elevation Solid Color Fill (A2D-ELEVATION)"; }
        : row {
          : popup_list { key = "pop_elev_mode"; label = "Fill:";   edit_width = 12; }
          : edit_box   { key = "eb_elev_tr";    label = "Tr(%):";  edit_width = 4; }
        }
        : popup_list { key = "pop_color_mode"; label = "Colors:"; edit_width = 22; }
      }

      : boxed_column {
        label = "Outputs & 3D Sheet";
        : toggle     { key = "tog_out_2d"; label = "Generate 2D Viewport Sheets"; }
        : toggle     { key = "tog_out_3d"; label = "Generate 3D Presentation Sheet"; }
        : popup_list { key = "pop_vs_3d";  label = "3D Style:"; edit_width = 22; }
      }
    }

    // ZONE 3 (Center): Dual Dynamic Vector Previews
    : column {
      width = 58;
      : boxed_column {
        label = "Interactive Assembly Preview (Sections & Detail Boxes)";
        : row {
          : button { key = "btn_prv_front"; label = "Front XZ"; width = 10; fixed_width = true; }
          : button { key = "btn_prv_top";   label = "Top XY";   width = 10; fixed_width = true; }
          : button { key = "btn_prv_right"; label = "Right YZ"; width = 10; fixed_width = true; }
          : popup_list { key = "pop_click_mode"; edit_width = 20; }
        }
        : image_button {
          key = "img_asm_preview";
          width = 56;
          height = 9;
          fixed_width = true;
          fixed_height = true;
          color = 250;
        }
        : row {
          : column {
            width = 28;
            : toggle { key = "tog_auto_sec"; label = "Auto Sections"; }
            : list_box { key = "lst_sections"; height = 3; width = 27; }
            : row {
              : button { key = "btn_sec_toggle"; label = "On/Off"; width = 8; fixed_width = true; }
              : button { key = "btn_sec_flip";   label = "Flip";   width = 7; fixed_width = true; }
              : button { key = "btn_sec_del";    label = "Del";    width = 6; fixed_width = true; }
            }
            : slider { key = "sld_sec_pos"; min_value = 5; max_value = 95; small_increment = 2; big_increment = 10; }
            : button { key = "btn_pick_sec_cad"; label = "Pick Cut in CAD >"; }
          }
          : column {
            width = 28;
            : toggle { key = "tog_auto_det"; label = "Auto Details"; }
            : list_box { key = "lst_details"; height = 3; width = 27; }
            : row {
              : popup_list { key = "pop_det_shape"; edit_width = 8; }
              : popup_list { key = "pop_det_mag";   edit_width = 7; }
              : button     { key = "btn_det_del";   label = "Del"; width = 6; fixed_width = true; }
            }
            : button { key = "btn_pick_det_cad"; label = "Draw Box in CAD >"; }
          }
        }
      }

      : boxed_column {
        label = "Live Sheet Packing, Scale & Density Preview";
        : image {
          key = "img_sheet_preview";
          width = 56;
          height = 9;
          fixed_width = true;
          fixed_height = true;
          color = 250;
        }
        : row {
          : button { key = "btn_prev_sht"; label = "< Prev"; width = 9; fixed_width = true; }
          : text   { key = "txt_sht_info"; label = "Sheet 1/1 | Scale 1:10 | Fill 75%"; width = 36; alignment = centered; }
          : button { key = "btn_next_sht"; label = "Next >"; width = 9; fixed_width = true; }
        }
      }
    }

    // ZONE 4 (Right): Dimension Density, Automated Leaders & Standalone Toolsets
    : column {
      width = 42;
      : boxed_column {
        label = "Dimension Density & Style";
        : popup_list { key = "pop_dim_preset"; label = "Preset:"; edit_width = 22; }
        : row {
          : text     { label = "Density %:"; width = 11; }
          : edit_box { key = "eb_dim_dens";  edit_width = 4; fixed_width = true; }
          : slider   { key = "sld_dim_dens"; min_value = 0; max_value = 100; small_increment = 5; big_increment = 15; width = 20; fixed_width = true; }
        }
        : popup_list { key = "pop_dim_style"; label = "Style:"; edit_width = 22; }
        : row {
          : toggle { key = "tog_dim_prim"; label = "Primary"; }
          : toggle { key = "tog_dim_sec";  label = "Sections"; }
        }
        : row {
          : toggle { key = "tog_dim_det";  label = "Details"; }
          : toggle { key = "tog_dim_hole"; label = "Holes/Dia"; }
        }
      }

      : boxed_column {
        label = "Automated Leader Engine (A2D-LEAD)";
        : toggle     { key = "tog_lead_on";   label = "Enable Automated MLeaders"; }
        : popup_list { key = "pop_lead_mode"; label = "Mode:"; edit_width = 22; }
        : row {
          : toggle { key = "tog_lead_prim";  label = "Primary"; }
          : toggle { key = "tog_lead_sec";   label = "Sections"; }
        }
        : row {
          : toggle { key = "tog_lead_dedup"; label = "Deduplicate"; }
          : toggle { key = "tog_lead_bom";   label = "BOM Table"; }
        }
      }

      : boxed_column {
        label = "Spacing & Drafting Tuning";
        : row {
          : edit_box { key = "eb_ms_gap";    label = "3D-2D Gap:"; edit_width = 5; }
          : edit_box { key = "eb_pack_gap";  label = "Sheet Gap:"; edit_width = 5; }
        }
        : row {
          : edit_box { key = "eb_clust_gap"; label = "Clust Gap:"; edit_width = 5; }
          : edit_box { key = "eb_hatch_sc";  label = "Hatch Sc:";  edit_width = 5; }
        }
        : row {
          : edit_box { key = "eb_dim_txth";  label = "Dim Txt H:"; edit_width = 5; }
          : edit_box { key = "eb_dim_gap";   label = "Dim Gap:";   edit_width = 5; }
        }
      }

      : boxed_column {
        label = "Standalone Toolset Launchers";
        : row {
          : button { key = "btn_tool_proj";  label = "Project 2D";  width = 18; }
          : button { key = "btn_tool_sect";  label = "Cut Section"; width = 18; }
        }
        : row {
          : button { key = "btn_tool_det";   label = "Popup Detail"; width = 18; }
          : button { key = "btn_tool_dim";   label = "Re-Dim View";  width = 18; }
        }
        : row {
          : button { key = "btn_tool_lead";  label = "Auto-Leader";  width = 18; }
          : button { key = "btn_tool_sheet"; label = "Pack Sheets";  width = 18; }
        }
      }
    }
  }

  // Bottom Status & Execution Bar
  : row {
    : text   { key = "txt_status"; label = "Ready. Adjust options or preview CSV settings."; width = 82; }
    : button { key = "btn_run_auto"; label = "RUN FULL PIPELINE"; is_default = true; width = 20; fixed_width = true; }
    : button { key = "btn_run_step"; label = "STEP-BY-STEP"; width = 15; fixed_width = true; }
    : cancel_button { label = "Cancel"; width = 10; fixed_width = true; }
  }
}
