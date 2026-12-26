// ============================================================================
// SCA2D_MaterialMapper.dcl - Interactive Material, Layer & Hatch Mapper (S2M)
// Suite : Commands\14_SolidCraftA2DProjectorLink (100% Self-Contained)
// ============================================================================

sca2d_mat_mapper : dialog {
  label = "SolidCraft A2D - Material, Layer & Hatch Mapper (S2M)";

  : text {
    key = "lbl_status";
    label = "Ready. Edit layers/hatches, combine multiple RGBs per layer, or pick objects from drawing.";
    width = 106;
  }

  : text {
    key = "lbl_hdr";
    fixed_width_font = true;
    value = "LAYER NAME                | ACI | RGB(S) [COMMA-SEPARATED]         | HATCH    |  SC  | ANG | TR | ACT";
  }

  : list_box {
    key = "lst_rows";
    fixed_width_font = true;
    width = 106;
    height = 10;
    allow_accept = false;
  }

  : row {
    : button { key = "btn_pick_ent"; label = "Pick 3D/2D Obj..."; width = 18; }
    : button { key = "btn_merge";    label = "Merge Into...";     width = 15; }
    : button { key = "btn_split";    label = "Split RGBs";        width = 13; }
    : button { key = "btn_add";      label = "+ Add Row";         width = 13; }
    : button { key = "btn_del";      label = "Delete Row";        width = 13; }
    : button { key = "btn_autofill"; label = "Auto-Fill 3D+2D";   width = 18; }
  }

  : boxed_column {
    label = "Selected Material Row — Keep Name or Map to Preset / Drawing Layer & Multi-RGB";

    : row {
      : edit_box {
        key = "edt_layer";
        label = "Layer:";
        edit_width = 24;
      }
      : toggle {
        key = "chk_keep_name";
        label = "Keep Name";
      }
      : popup_list {
        key = "pop_preset";
        label = "Preset / Layer:";
        edit_width = 24;
      }
      : button {
        key = "btn_apply_preset";
        label = "Apply";
        width = 8;
      }
      : button {
        key = "btn_pick_lay";
        label = "Pick Lay...";
        width = 12;
      }
    }

    : row {
      : edit_box {
        key = "edt_rgbs";
        label = "RGB(s) comma-sep:";
        edit_width = 56;
      }
      : button {
        key = "btn_pick_add_rgb";
        label = "+ Pick Obj RGB(s)";
        width = 18;
      }
      : button {
        key = "btn_save_lib";
        label = "Save to Library";
        width = 16;
      }
    }

    : row {
      : edit_box {
        key = "edt_aci";
        label = "ACI:";
        edit_width = 4;
      }
      : button {
        key = "btn_pick_aci";
        label = "...";
        width = 4;
        fixed_width = true;
      }
      : popup_list {
        key = "pop_hatch";
        label = "Hatch:";
        edit_width = 11;
      }
      : edit_box {
        key = "edt_hatch";
        edit_width = 10;
      }
      : edit_box {
        key = "edt_hscale";
        label = "Sc:";
        edit_width = 5;
      }
      : edit_box {
        key = "edt_hangle";
        label = "Ang:";
        edit_width = 5;
      }
      : edit_box {
        key = "edt_ltransp";
        label = "Tr:";
        edit_width = 3;
      }
      : popup_list {
        key = "pop_action";
        label = "Act:";
        edit_width = 7;
      }
      : button {
        key = "btn_update_row";
        label = "Update Row";
        width = 13;
      }
    }
  }

  : boxed_column {
    label = "Auto-Match, Live CIE Lab Tolerance Slider & Global Hatch Controls (Card 3 KV)";

    : row {
      : popup_list {
        key = "pop_laymode";
        label = "Naming:";
        edit_width = 18;
      }
      : popup_list {
        key = "pop_colmode";
        label = "Layer Color:";
        edit_width = 14;
      }
      : button {
        key = "btn_automatch";
        label = "Auto-Match All";
        width = 16;
      }
      : button {
        key = "btn_paste";
        label = "Paste Clipboard";
        width = 16;
      }
      : button {
        key = "btn_notepad";
        label = "Edit Text...";
        width = 13;
      }
    }

    : row {
      : edit_box {
        key = "edt_rtol";
        label = "RGB Tolerance (0-60):";
        edit_width = 4;
      }
      : slider {
        key = "sld_rtol";
        min_value = 0;
        max_value = 60;
        small_increment = 1;
        big_increment = 5;
        layout = horizontal;
        width = 38;
      }
      : text {
        key = "lbl_rtol_info";
        label = "Exact (0)";
        width = 34;
      }
    }

    : row {
      : toggle { key = "chk_hatches";   label = "Create Hatches"; }
      : toggle { key = "chk_ansi31";    label = "Auto-Align ANSI31"; }
      : toggle { key = "chk_overwrite"; label = "Overwrite Layers"; }
      : toggle { key = "chk_autofill";  label = "Auto-Fill Missing"; }
      : popup_list {
        key = "pop_eprops";
        label = "Props:";
        edit_width = 9;
      }
    }

    : row {
      : edit_box {
        key = "edt_g_hscale";
        label = "Hatch Scale Mult:";
        edit_width = 6;
      }
      : edit_box {
        key = "edt_g_htransp";
        label = "Hatch Transp:";
        edit_width = 8;
      }
      : edit_box {
        key = "edt_g_hcolor";
        label = "Hatch Color:";
        edit_width = 8;
      }
      : button {
        key = "btn_g_hcolor";
        label = "Color...";
        width = 9;
      }
      : text {
        key = "lbl_hatch_info";
        label = "Legacy A2S/A2B Defaults: Mult 0.2, Transp 50, ACI 8";
        width = 42;
      }
    }
  }

  : row {
    : button {
      key = "btn_apply_now";
      label = "Apply to Card 3 & Update 2D Now";
      is_default = true;
      width = 34;
    }
    : button {
      key = "accept";
      label = "Save to Card 3 Only";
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

// Secondary 2-Click Merge Target Dialog
sca2d_merge_pick : dialog {
  label = "Merge RGBs Into Target Layer";

  : text {
    key = "lbl_merge_src";
    label = "Select the target layer row to receive the source row's RGB(s):";
    width = 64;
  }

  : list_box {
    key = "lst_merge_targets";
    fixed_width_font = true;
    width = 64;
    height = 10;
    allow_accept = true;
  }

  ok_cancel;
}
