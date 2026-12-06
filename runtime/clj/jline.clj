;; JLine as bb exposes it, written in Clojure: dumb terminals over streams,
;; a line reader that reads plain lines, attributed strings and styles,
;; JLine's colors, key maps and enums. Interactive line editing (vi and
;; emacs keymaps, widgets, history) is stage 5's, for interactive shells.
(ns snabb.jline
  (:require [snabb.host :refer [defhost defenum new*]]))

(defn- iface [cname & supers] (snabb.impl/host-class* cname nil (vec supers) [] {}))

(def ^:private Terminal (iface "org.jline.terminal.Terminal" java.io.Closeable))
(def ^:private SignalHandler (iface "org.jline.terminal.Terminal$SignalHandler"))
(def ^:private LineReader (iface "org.jline.reader.LineReader"))
(def ^:private ParsedLine (iface "org.jline.reader.ParsedLine"))
(def ^:private CompletingParsedLine (iface "org.jline.reader.CompletingParsedLine" ParsedLine))
(def ^:private Completer (iface "org.jline.reader.Completer"))
(def ^:private Highlighter (iface "org.jline.reader.Highlighter"))
(def ^:private Parser (iface "org.jline.reader.Parser"))
(def ^:private Widget (iface "org.jline.reader.Widget"))
(def ^:private Buffer (iface "org.jline.reader.Buffer"))

;; ---------------------------------------------------------------- enums


(defenum Signal "org.jline.terminal.Terminal$Signal"
  ["INT" "QUIT" "TSTP" "CONT" "INFO" "WINCH"])

(defenum LocalFlag "org.jline.terminal.Attributes$LocalFlag"
  ["ECHOKE" "ECHOE" "ECHOK" "ECHO" "ECHONL" "ECHOPRT" "ECHOCTL" "ISIG" "ICANON" "XCASE" "ALTWERASE" "IEXTEN" "EXTPROC" "TOSTOP" "FLUSHO" "NOKERNINFO" "PENDIN" "NOFLSH"])

(defenum InputFlag "org.jline.terminal.Attributes$InputFlag"
  ["IGNBRK" "BRKINT" "IGNPAR" "PARMRK" "INPCK" "ISTRIP" "INLCR" "IGNCR" "ICRNL" "IXON" "IXOFF" "IXANY" "IMAXBEL" "IUTF8" "IUCLC" "INORMEOL"])

(defenum Option "org.jline.reader.LineReader$Option"
  ["COMPLETE_IN_WORD" "COMPLETE_MATCHER_CAMELCASE" "COMPLETE_MATCHER_TYPO" "DISABLE_EVENT_EXPANSION" "HISTORY_VERIFY" "HISTORY_IGNORE_SPACE" "HISTORY_IGNORE_DUPS" "HISTORY_REDUCE_BLANKS" "HISTORY_BEEP" "HISTORY_INCREMENTAL" "HISTORY_TIMESTAMPED" "AUTO_GROUP" "AUTO_MENU" "AUTO_LIST" "AUTO_MENU_LIST" "RECOGNIZE_EXACT" "GROUP" "GROUP_PERSIST" "CASE_INSENSITIVE" "LIST_AMBIGUOUS" "LIST_PACKED" "LIST_ROWS_FIRST" "GLOB_COMPLETE" "MENU_COMPLETE" "AUTO_FRESH_LINE" "DELAY_LINE_WRAP" "AUTO_PARAM_SLASH" "AUTO_REMOVE_SLASH" "USE_FORWARD_SLASH" "INSERT_TAB" "MOUSE" "DISABLE_HIGHLIGHTER" "BRACKETED_PASTE" "ERASE_LINE_ON_FINISH" "CASE_INSENSITIVE_SEARCH" "INSERT_BRACKET" "EMPTY_WORD_OPTIONS" "DISABLE_UNDO" "KITTY_KEYBOARD"])

(defenum Capability "org.jline.utils.InfoCmp$Capability"
  ["auto_left_margin" "auto_right_margin" "back_color_erase" "can_change" "ceol_standout_glitch" "col_addr_glitch" "cpi_changes_res" "cr_cancels_micro_mode" "dest_tabs_magic_smso" "eat_newline_glitch" "erase_overstrike" "generic_type" "hard_copy" "hard_cursor" "has_meta_key" "has_print_wheel" "has_status_line" "hue_lightness_saturation" "insert_null_glitch" "lpi_changes_res" "memory_above" "memory_below" "move_insert_mode" "move_standout_mode" "needs_xon_xoff" "no_esc_ctlc" "no_pad_char" "non_dest_scroll_region" "non_rev_rmcup" "over_strike" "prtr_silent" "row_addr_glitch" "semi_auto_right_margin" "status_line_esc_ok" "tilde_glitch" "transparent_underline" "xon_xoff" "columns" "init_tabs" "label_height" "label_width" "lines" "lines_of_memory" "magic_cookie_glitch" "max_attributes" "max_colors" "max_pairs" "maximum_windows" "no_color_video" "num_labels" "padding_baud_rate" "virtual_terminal" "width_status_line" "bit_image_entwining" "bit_image_type" "buffer_capacity" "buttons" "dot_horz_spacing" "dot_vert_spacing" "max_micro_address" "max_micro_jump" "micro_col_size" "micro_line_size" "number_of_pins" "output_res_char" "output_res_horz_inch" "output_res_line" "output_res_vert_inch" "print_rate" "wide_char_size" "acs_chars" "back_tab" "bell" "carriage_return" "change_char_pitch" "change_line_pitch" "change_res_horz" "change_res_vert" "change_scroll_region" "char_padding" "clear_all_tabs" "clear_margins" "clear_screen" "clr_bol" "clr_eol" "clr_eos" "column_address" "command_character" "create_window" "cursor_address" "cursor_down" "cursor_home" "cursor_invisible" "cursor_left" "cursor_mem_address" "cursor_normal" "cursor_right" "cursor_to_ll" "cursor_up" "cursor_visible" "define_char" "delete_character" "delete_line" "dial_phone" "dis_status_line" "display_clock" "down_half_line" "ena_acs" "enter_alt_charset_mode" "enter_am_mode" "enter_blink_mode" "enter_bold_mode" "enter_ca_mode" "enter_delete_mode" "enter_dim_mode" "enter_doublewide_mode" "enter_draft_quality" "enter_insert_mode" "enter_italics_mode" "enter_leftward_mode" "enter_micro_mode" "enter_near_letter_quality" "enter_normal_quality" "enter_protected_mode" "enter_reverse_mode" "enter_secure_mode" "enter_shadow_mode" "enter_standout_mode" "enter_subscript_mode" "enter_superscript_mode" "enter_underline_mode" "enter_upward_mode" "enter_xon_mode" "erase_chars" "exit_alt_charset_mode" "exit_am_mode" "exit_attribute_mode" "exit_ca_mode" "exit_delete_mode" "exit_doublewide_mode" "exit_insert_mode" "exit_italics_mode" "exit_leftward_mode" "exit_micro_mode" "exit_shadow_mode" "exit_standout_mode" "exit_subscript_mode" "exit_superscript_mode" "exit_underline_mode" "exit_upward_mode" "exit_xon_mode" "fixed_pause" "flash_hook" "flash_screen" "form_feed" "from_status_line" "goto_window" "hangup" "init_1string" "init_2string" "init_3string" "init_file" "init_prog" "initialize_color" "initialize_pair" "insert_character" "insert_line" "insert_padding" "key_a1" "key_a3" "key_b2" "key_backspace" "key_beg" "key_btab" "key_c1" "key_c3" "key_cancel" "key_catab" "key_clear" "key_close" "key_command" "key_copy" "key_create" "key_ctab" "key_dc" "key_dl" "key_down" "key_eic" "key_end" "key_enter" "key_eol" "key_eos" "key_exit" "key_f0" "key_f1" "key_f10" "key_f11" "key_f12" "key_f13" "key_f14" "key_f15" "key_f16" "key_f17" "key_f18" "key_f19" "key_f2" "key_f20" "key_f21" "key_f22" "key_f23" "key_f24" "key_f25" "key_f26" "key_f27" "key_f28" "key_f29" "key_f3" "key_f30" "key_f31" "key_f32" "key_f33" "key_f34" "key_f35" "key_f36" "key_f37" "key_f38" "key_f39" "key_f4" "key_f40" "key_f41" "key_f42" "key_f43" "key_f44" "key_f45" "key_f46" "key_f47" "key_f48" "key_f49" "key_f5" "key_f50" "key_f51" "key_f52" "key_f53" "key_f54" "key_f55" "key_f56" "key_f57" "key_f58" "key_f59" "key_f6" "key_f60" "key_f61" "key_f62" "key_f63" "key_f7" "key_f8" "key_f9" "key_find" "key_help" "key_home" "key_ic" "key_il" "key_left" "key_ll" "key_mark" "key_message" "key_move" "key_next" "key_npage" "key_open" "key_options" "key_ppage" "key_previous" "key_print" "key_redo" "key_reference" "key_refresh" "key_replace" "key_restart" "key_resume" "key_right" "key_save" "key_sbeg" "key_scancel" "key_scommand" "key_scopy" "key_screate" "key_sdc" "key_sdl" "key_select" "key_send" "key_seol" "key_sexit" "key_sf" "key_sfind" "key_shelp" "key_shome" "key_sic" "key_sleft" "key_smessage" "key_smove" "key_snext" "key_soptions" "key_sprevious" "key_sprint" "key_sr" "key_sredo" "key_sreplace" "key_sright" "key_srsume" "key_ssave" "key_ssuspend" "key_stab" "key_sundo" "key_suspend" "key_undo" "key_up" "keypad_local" "keypad_xmit" "lab_f0" "lab_f1" "lab_f10" "lab_f2" "lab_f3" "lab_f4" "lab_f5" "lab_f6" "lab_f7" "lab_f8" "lab_f9" "label_format" "label_off" "label_on" "meta_off" "meta_on" "micro_column_address" "micro_down" "micro_left" "micro_right" "micro_row_address" "micro_up" "newline" "order_of_pins" "orig_colors" "orig_pair" "pad_char" "parm_dch" "parm_delete_line" "parm_down_cursor" "parm_down_micro" "parm_ich" "parm_index" "parm_insert_line" "parm_left_cursor" "parm_left_micro" "parm_right_cursor" "parm_right_micro" "parm_rindex" "parm_up_cursor" "parm_up_micro" "pkey_key" "pkey_local" "pkey_xmit" "plab_norm" "print_screen" "prtr_non" "prtr_off" "prtr_on" "pulse" "quick_dial" "remove_clock" "repeat_char" "req_for_input" "reset_1string" "reset_2string" "reset_3string" "reset_file" "restore_cursor" "row_address" "save_cursor" "scroll_forward" "scroll_reverse" "select_char_set" "set_attributes" "set_background" "set_bottom_margin" "set_bottom_margin_parm" "set_clock" "set_color_pair" "set_foreground" "set_left_margin" "set_left_margin_parm" "set_right_margin" "set_right_margin_parm" "set_tab" "set_top_margin" "set_top_margin_parm" "set_window" "start_bit_image" "start_char_set_def" "stop_bit_image" "stop_char_set_def" "subscript_characters" "superscript_characters" "tab" "these_cause_cr" "to_status_line" "tone" "underline_char" "up_half_line" "user0" "user1" "user2" "user3" "user4" "user5" "user6" "user7" "user8" "user9" "wait_tone" "xoff_character" "xon_character" "zero_motion" "alt_scancode_esc" "bit_image_carriage_return" "bit_image_newline" "bit_image_repeat" "char_set_names" "code_set_init" "color_names" "define_bit_image_region" "device_type" "display_pc_char" "end_bit_image_region" "enter_pc_charset_mode" "enter_scancode_mode" "exit_pc_charset_mode" "exit_scancode_mode" "get_mouse" "key_mouse" "mouse_info" "pc_term_options" "pkey_plab" "req_mouse_pos" "scancode_escape" "set0_des_seq" "set1_des_seq" "set2_des_seq" "set3_des_seq" "set_a_background" "set_a_foreground" "set_color_band" "set_lr_margin" "set_page_length" "set_tb_margin" "enter_horizontal_hl_mode" "enter_left_hl_mode" "enter_low_hl_mode" "enter_right_hl_mode" "enter_top_hl_mode" "enter_vertical_hl_mode" "set_a_attributes" "set_pglen_inch" "xm" "XM"])

;; ---------------------------------------------------------------- Colors
;; JLine's palettes and xterm color names (org/jline/utils/colors.txt), and
;; its nearest-color search under the cie76 distance.

(def ^:private colors-256 [0 8388608 32768 8421376 128 8388736 32896 12632256 8421504 16711680 65280 16776960 255 16711935 65535 16777215 0 95 135 175 215 255 24320 24415 24455 24495 24535 24575 34560 34655 34695 34735 34775 34815 44800 44895 44935 44975 45015 45055 55040 55135 55175 55215 55255 55295 65280 65375 65415 65455 65495 65535 6225920 6226015 6226055 6226095 6226135 6226175 6250240 6250335 6250375 6250415 6250455 6250495 6260480 6260575 6260615 6260655 6260695 6260735 6270720 6270815 6270855 6270895 6270935 6270975 6280960 6281055 6281095 6281135 6281175 6281215 6291200 6291295 6291335 6291375 6291415 6291455 8847360 8847455 8847495 8847535 8847575 8847615 8871680 8871775 8871815 8871855 8871895 8871935 8881920 8882015 8882055 8882095 8882135 8882175 8892160 8892255 8892295 8892335 8892375 8892415 8902400 8902495 8902535 8902575 8902615 8902655 8912640 8912735 8912775 8912815 8912855 8912895 11468800 11468895 11468935 11468975 11469015 11469055 11493120 11493215 11493255 11493295 11493335 11493375 11503360 11503455 11503495 11503535 11503575 11503615 11513600 11513695 11513735 11513775 11513815 11513855 11523840 11523935 11523975 11524015 11524055 11524095 11534080 11534175 11534215 11534255 11534295 11534335 14090240 14090335 14090375 14090415 14090455 14090495 14114560 14114655 14114695 14114735 14114775 14114815 14124800 14124895 14124935 14124975 14125015 14125055 14135040 14135135 14135175 14135215 14135255 14135295 14145280 14145375 14145415 14145455 14145495 14145535 14155520 14155615 14155655 14155695 14155735 14155775 16711680 16711775 16711815 16711855 16711895 16711935 16736000 16736095 16736135 16736175 16736215 16736255 16746240 16746335 16746375 16746415 16746455 16746495 16756480 16756575 16756615 16756655 16756695 16756735 16766720 16766815 16766855 16766895 16766935 16766975 16776960 16777055 16777095 16777135 16777175 16777215 526344 1184274 1842204 2500134 3158064 3815994 4473924 5131854 5789784 6447714 7105644 7763574 8421504 9079434 9737364 10395294 11053224 11711154 12369084 13027014 13684944 14342874 15000804 15658734])

(def ^:private colors-88 [0 8388608 32768 8421376 128 8388736 32896 12632256 8421504 16711680 65280 16776960 255 16711935 65535 16777215 0 139 205 255 35584 35723 35789 35839 52480 52619 52685 52735 65280 65419 65485 65535 9109504 9109643 9109709 9109759 9145088 9145227 9145293 9145343 9161984 9162123 9162189 9162239 9174784 9174923 9174989 9175039 13434880 13435019 13435085 13435135 13470464 13470603 13470669 13470719 13487360 13487499 13487565 13487615 13500160 13500299 13500365 13500415 16711680 16711819 16711885 16711935 16747264 16747403 16747469 16747519 16764160 16764299 16764365 16764415 16776960 16777099 16777165 16777215 3026478 6052956 7566195 9145227 10658466 12171705 13684944 15198183])

(def ^:private color-names ["black" "maroon" "green" "olive" "navy" "purple" "teal" "silver" "grey" "red" "lime" "yellow" "blue" "fuchsia" "aqua" "white" "grey0" "navyblue" "darkblue" "blue3" "blue3a" "blue1" "darkgreen" "deepskyblue4" "deepskyblue4a" "deepskyblue4b" "dodgerblue3" "dodgerblue2" "green4" "springgreen4" "turquoise4" "deepskyblue3" "deepskyblue3a" "dodgerblue1" "green3" "springgreen3" "darkcyan" "lightseagreen" "deepskyblue2" "deepskyblue1" "green3a" "springgreen3a" "springgreen2" "cyan3" "darkturquoise" "turquoise2" "green1" "springgreen2a" "springgreen1" "mediumspringgreen" "cyan2" "cyan1" "darkred" "deeppink4" "purple4" "purple4a" "purple3" "blueviolet" "orange4" "grey37" "mediumpurple4" "slateblue3" "slateblue3a" "royalblue1" "chartreuse4" "darkseagreen4" "paleturquoise4" "steelblue" "steelblue3" "cornflowerblue" "chartreuse3" "darkseagreen4a" "cadetblue" "cadetbluea" "skyblue3" "steelblue1" "chartreuse3a" "palegreen3" "seagreen3" "aquamarine3" "mediumturquoise" "steelblue1a" "chartreuse2" "seagreen2" "seagreen1" "seagreen1a" "aquamarine1" "darkslategray2" "darkreda" "deeppink4a" "darkmagenta" "darkmagentaa" "darkviolet" "purplea" "orange4a" "lightpink4" "plum4" "mediumpurple3" "mediumpurple3a" "slateblue1" "yellow4" "wheat4" "grey53" "lightslategrey" "mediumpurple" "lightslateblue" "yellow4a" "darkolivegreen3" "darkseagreen" "lightskyblue3" "lightskyblue3a" "skyblue2" "chartreuse2a" "darkolivegreen3a" "palegreen3a" "darkseagreen3" "darkslategray3" "skyblue1" "chartreuse1" "lightgreen" "lightgreena" "palegreen1" "aquamarine1a" "darkslategray1" "red3" "deeppink4b" "mediumvioletred" "magenta3" "darkvioleta" "purpleb" "darkorange3" "indianred" "hotpink3" "mediumorchid3" "mediumorchid" "mediumpurple2" "darkgoldenrod" "lightsalmon3" "rosybrown" "grey63" "mediumpurple2a" "mediumpurple1" "gold3" "darkkhaki" "navajowhite3" "grey69" "lightsteelblue3" "lightsteelblue" "yellow3" "darkolivegreen3b" "darkseagreen3a" "darkseagreen2" "lightcyan3" "lightskyblue1" "greenyellow" "darkolivegreen2" "palegreen1a" "darkseagreen2a" "darkseagreen1" "paleturquoise1" "red3a" "deeppink3" "deeppink3a" "magenta3a" "magenta3b" "magenta2" "darkorange3a" "indianreda" "hotpink3a" "hotpink2" "orchid" "mediumorchid1" "orange3" "lightsalmon3a" "lightpink3" "pink3" "plum3" "violet" "gold3a" "lightgoldenrod3" "tan" "mistyrose3" "thistle3" "plum2" "yellow3a" "khaki3" "lightgoldenrod2" "lightyellow3" "grey84" "lightsteelblue1" "yellow2" "darkolivegreen1" "darkolivegreen1a" "darkseagreen1a" "honeydew2" "lightcyan1" "red1" "deeppink2" "deeppink1" "deeppink1a" "magenta2a" "magenta1" "orangered1" "indianred1" "indianred1a" "hotpink" "hotpinka" "mediumorchid1a" "darkorange" "salmon1" "lightcoral" "palevioletred1" "orchid2" "orchid1" "orange1" "sandybrown" "lightsalmon1" "lightpink1" "pink1" "plum1" "gold1" "lightgoldenrod2a" "lightgoldenrod2b" "navajowhite1" "mistyrose1" "thistle1" "yellow1" "lightgoldenrod1" "khaki1" "wheat1" "cornsilk1" "grey100" "grey3" "grey7" "grey11" "grey15" "grey19" "grey23" "grey27" "grey30" "grey35" "grey39" "grey42" "grey46" "grey50" "grey54" "grey58" "grey62" "grey66" "grey70" "grey74" "grey78" "grey82" "grey85" "grey89" "grey93"])

(defn- pivot-rgb [n] (if (> n 0.04045) (Math/pow (/ (+ n 0.055) 1.055) 2.4) (/ n 12.92)))

(defn- pivot-xyz [n] (if (> n (/ 216.0 24389.0)) (Math/cbrt n) (/ (+ (* (/ 24389.0 27.0) n) 16) 116)))

(defn- rgb->lab [c]
  (let [r (pivot-rgb (/ (bit-and (bit-shift-right c 16) 0xff) 255.0))
        g (pivot-rgb (/ (bit-and (bit-shift-right c 8) 0xff) 255.0))
        b (pivot-rgb (/ (bit-and c 0xff) 255.0))
        x (+ (* r 0.4124) (* g 0.3576) (* b 0.1805))
        y (+ (* r 0.2126) (* g 0.7152) (* b 0.0722))
        z (+ (* r 0.0193) (* g 0.1192) (* b 0.9505))
        ;; As JLine: XYZ in 0..1 and no white point.
        fx (pivot-xyz x)
        fy (pivot-xyz y)
        fz (pivot-xyz z)]
    [(- (* 116.0 fy) 16.0) (* 500.0 (- fx fy)) (* 200.0 (- fy fz))]))

(def ^:private palette-labs (delay (mapv rgb->lab colors-256)))

(defn- cie76 [lab1 i]
  (let [[l1 a1 b1] lab1 [l2 a2 b2] (nth @palette-labs i)]
    (+ (* (- l1 l2) (- l1 l2)) (* (- a1 a2) (- a1 a2)) (* (- b1 b2) (- b1 b2)))))

(defn- round-rgb [c max]
  (loop [i 0 best -1 bd Double/MAX_VALUE lab (rgb->lab c)]
    (if (< i max)
      (let [d (cie76 lab i)]
        (if (<= d bd) (recur (inc i) i d lab) (recur (inc i) best bd lab)))
      best)))

(defhost Colors "org.jline.utils.Colors" []
  {:statics {"DEFAULT_COLORS_256" (int-array colors-256)
             "DEFAULT_COLORS_88" (int-array colors-88)
             "rgbColor" (fn [x] (if (string? x)
                                   (let [i (.indexOf ^java.util.List color-names (clojure.string/lower-case x))] (when-not (neg? i) i))
                                   (nth colors-256 x)))
             "roundRgbColor" (fn [r g b max] (round-rgb (+ (bit-shift-left r 16) (bit-shift-left g 8) b) max))
             "roundColor" (fn ([col max] (if (< col max) col (round-rgb (nth colors-256 col) max)))
                              ([col max _dist] (if (< col max) col (round-rgb (nth colors-256 col) max))))}})

;; ---------------------------------------------------------------- styles

(def ^:private sgr-attrs [[:bold 1] [:faint 2] [:italic 3] [:underline 4] [:blink 5] [:inverse 7] [:conceal 8] [:crossed-out 9]])

(defn- color-codes [base c]
  (cond (nil? c) nil
        (vector? c) [(+ base 8) 2 (c 0) (c 1) (c 2)]
        (< c 8) [(+ base c)]
        (< c 16) [(+ base 60 (- c 8))]
        :else [(+ base 8) 5 c]))

(defn- sgr [st]
  (concat (keep (fn [[k code]] (when (get st k) code)) sgr-attrs)
          (color-codes 30 (:fg st))
          (color-codes 40 (:bg st))))

(declare style*)

(defhost AttributedStyle "org.jline.utils.AttributedStyle" [st]
  {}
  (bold [_] (style* (assoc st :bold true)))
  (boldOff [_] (style* (dissoc st :bold)))
  (boldDefault [_] (style* (dissoc st :bold)))
  (faint [_] (style* (assoc st :faint true)))
  (faintOff [_] (style* (dissoc st :faint)))
  (italic [_] (style* (assoc st :italic true)))
  (italicOff [_] (style* (dissoc st :italic)))
  (underline [_] (style* (assoc st :underline true)))
  (underlineOff [_] (style* (dissoc st :underline)))
  (blink [_] (style* (assoc st :blink true)))
  (blinkOff [_] (style* (dissoc st :blink)))
  (inverse [_] (style* (assoc st :inverse true)))
  (inverseOff [_] (style* (dissoc st :inverse)))
  (inverseNeg [_] (style* (update st :inverse not)))
  (conceal [_] (style* (assoc st :conceal true)))
  (concealOff [_] (style* (dissoc st :conceal)))
  (crossedOut [_] (style* (assoc st :crossed-out true)))
  (crossedOutOff [_] (style* (dissoc st :crossed-out)))
  (foreground [_ c] (style* (assoc st :fg c)))
  (foreground [_ r g b] (style* (assoc st :fg [r g b])))
  (foregroundRgb [_ c] (style* (assoc st :fg [(bit-and (bit-shift-right c 16) 0xff) (bit-and (bit-shift-right c 8) 0xff) (bit-and c 0xff)])))
  (foregroundOff [_] (style* (dissoc st :fg)))
  (foregroundDefault [_] (style* (dissoc st :fg)))
  (background [_ c] (style* (assoc st :bg c)))
  (background [_ r g b] (style* (assoc st :bg [r g b])))
  (backgroundRgb [_ c] (style* (assoc st :bg [(bit-and (bit-shift-right c 16) 0xff) (bit-and (bit-shift-right c 8) 0xff) (bit-and c 0xff)])))
  (backgroundOff [_] (style* (dissoc st :bg)))
  (backgroundDefault [_] (style* (dissoc st :bg)))
  (toAnsi [_] (let [c (sgr st)] (if (seq c) (str "\u001b[" (clojure.string/join ";" c) "m") "")))
  (equals [_ o] (and (instance? AttributedStyle o) (= st (snabb.impl/field* o 0))))
  (hashCode [_] (hash st))
  (toString [_] (str "AttributedStyle{" (pr-str st) "}")))

(defn- style* [st] (new* AttributedStyle st))

(def ^:private default-style (style* {}))

(snabb.impl/host-statics!*
 AttributedStyle
 {"BLACK" 0 "RED" 1 "GREEN" 2 "YELLOW" 3 "BLUE" 4 "MAGENTA" 5 "CYAN" 6 "WHITE" 7 "BRIGHT" 8
         "DEFAULT" default-style
         "BOLD" (style* {:bold true})
         "BOLD_OFF" default-style
         "INVERSE" (style* {:inverse true})
         "INVERSE_OFF" default-style
         "HIDDEN" (style* {:conceal true})
  "HIDDEN_OFF" default-style})

(defn- style-map [s] (if s (snabb.impl/field* s 0) {}))

;; ---------------------------------------------------------------- AttributedString

(defn wcwidth*
  "Terminal columns of code point c: 0 for combining marks, 2 for wide
  East Asian characters and emoji, else 1."
  [c]
  (cond (zero? c) 0
        (or (< c 32) (<= 0x7f c 0x9f)) 0
        (or (<= 0x300 c 0x36f) (<= 0x200b c 0x200f) (<= 0xfe00 c 0xfe0f)) 0
        (or (<= 0x1100 c 0x115f) (<= 0x2e80 c 0x303e) (<= 0x3041 c 0x33ff) (<= 0x3400 c 0x4dbf)
            (<= 0x4e00 c 0x9fff) (<= 0xa000 c 0xa4cf) (<= 0xac00 c 0xd7a3) (<= 0xf900 c 0xfaff)
            (<= 0xfe30 c 0xfe4f) (<= 0xff00 c 0xff60) (<= 0xffe0 c 0xffe6) (<= 0x1f300 c 0x1f64f)
            (<= 0x1f900 c 0x1f9ff) (<= 0x20000 c 0x3fffd)) 2
        :else 1))

(defn- columns [^String s]
  (reduce + 0 (map #(wcwidth* (int %)) s)))

(defn- style-change
  "The SGR codes from style a to style b in JLine's order: the toggles,
  the colors, then bold and faint."
  [a b]
  (let [changed? #(not= (get a %) (get b %))
        toggle (fn [k on off] (when (changed? k) [(if (get b k) on off)]))]
    (if (empty? b)
      [0]
      (concat (toggle :italic 3 23) (toggle :underline 4 24) (toggle :blink 5 25)
              (toggle :inverse 7 27) (toggle :conceal 8 28) (toggle :crossed-out 9 29)
              (when (changed? :fg) (or (seq (color-codes 30 (:fg b))) [39]))
              (when (changed? :bg) (or (seq (color-codes 40 (:bg b))) [49]))
              (when (or (changed? :bold) (changed? :faint))
                (if (or (and (:bold a) (not (:bold b))) (and (:faint a) (not (:faint b))))
                  (concat [22] (when (:bold b) [1]) (when (:faint b) [2]))
                  (concat (when (and (:bold b) (not (:bold a))) [1]) (when (and (:faint b) (not (:faint a))) [2]))))))))

(defn- ansi
  "text with an SGR sequence wherever its style changes, styles one per char."
  [text styles]
  (let [sb (StringBuilder.)
        cur (reduce (fn [cur [ch st]]
                      (when (not= cur st)
                        (.append sb (str "\u001b[" (clojure.string/join ";" (style-change cur st)) "m")))
                      (.append sb ch)
                      st)
                    {} (map vector text styles))]
    (when (seq cur) (.append sb "\u001b[0m"))
    (str sb)))

(declare astr*)

(defhost AttributedString "org.jline.utils.AttributedString" [text styles]
  {:ifaces [CharSequence Comparable]
   :new (fn ([s] (if (instance? AttributedString s) s (astr* (str s) (vec (repeat (count (str s)) {})))))
          ([s style] (astr* (str s) (vec (repeat (count (str s)) (style-map style))))))}
  (length [_] (count text))
  (columnLength [_] (columns text))
  (charAt [_ i] (.charAt ^String text i))
  (subSequence [_ start end] (astr* (subs text start end) (subvec styles start end)))
  (substring [_ start end] (astr* (subs text start end) (subvec styles start end)))
  (columnSubSequence [_ start stop]
    (let [idx (loop [i 0 col 0 from nil to nil]
                (cond (>= i (count text)) [(or from i) (or to i)]
                      :else (let [w (wcwidth* (int (nth text i)))
                                  from (if (and (nil? from) (>= col start)) i from)
                                  to (if (and (nil? to) (> (+ col w) stop)) i to)]
                              (recur (inc i) (+ col w) from to))))]
      (astr* (subs text (idx 0) (idx 1)) (subvec styles (idx 0) (idx 1)))))
  (styleAt [_ i] (style* (nth styles i)))
  (toAnsi [_] (ansi text styles))
  (toAnsi [_ _terminal] (ansi text styles))
  (toAnsi [_ _colors _force] (ansi text styles))
  (toString [_] text)
  (compareTo [_ o] (compare text (str o)))
  (equals [_ o] (and (instance? AttributedString o) (= text (str o)) (= styles (snabb.impl/field* o 1))))
  (hashCode [_] (hash [text styles])))

(defn- astr* [text styles] (new* AttributedString text styles))

(defn- strip-ansi [s] (clojure.string/replace s #"\u001b\[[0-9;]*m" ""))

(snabb.impl/host-statics!*
 AttributedString
 {"EMPTY" (astr* "" [])
         "NEWLINE" (astr* "\n" [{}])
         "fromAnsi" (fn [s] (let [t (strip-ansi (str s))] (astr* t (vec (repeat (count t) {})))))
         "stripAnsi" (fn [s] (strip-ansi (str s)))
         "join" (fn [delim parts]
                  (let [parts (interpose delim parts)]
                    (astr* (apply str (map str parts))
                           (vec (mapcat #(if (instance? AttributedString %) (snabb.impl/field* % 1) (repeat (count (str %)) {})) parts)))))})

(defhost AttributedStringBuilder "org.jline.utils.AttributedStringBuilder" [text styles cur]
  {:ifaces [CharSequence]
   :new (fn ([] (new* AttributedStringBuilder (volatile! "") (volatile! []) (volatile! {})))
          ([_n] (new* AttributedStringBuilder (volatile! "") (volatile! []) (volatile! {}))))}
  (append [this x]
    (if (instance? AttributedString x)
      (do (vswap! text str x) (vswap! styles into (snabb.impl/field* x 1)))
      (let [s (str x)] (vswap! text str s) (vswap! styles into (repeat (count s) @cur))))
    this)
  (append [this x style]
    (let [s (str x)] (vswap! text str s) (vswap! styles into (repeat (count s) (style-map style))))
    this)
  (append [this x start end] (.append this (subs (str x) start end)))
  (styled [this style x]
    (let [saved @cur]
      (vreset! cur (style-map style))
      (.append this x)
      (vreset! cur saved)
      this))
  (style [_] (style* @cur))
  (style [this st] (vreset! cur (if (fn? st) (style-map (st (style* @cur))) (style-map st))) this)
  (ansiAppend [this s] (.append this (strip-ansi s)))
  (length [_] (count @text))
  (columnLength [_] (columns @text))
  (charAt [_ i] (.charAt ^String @text i))
  (setLength [_ n] (vswap! text subs 0 n) (vswap! styles subvec 0 n) nil)
  (toAttributedString [_] (astr* @text @styles))
  (toAnsi [_] (ansi @text @styles))
  (toAnsi [_ _terminal] (ansi @text @styles))
  (toString [_] @text))

;; ---------------------------------------------------------------- terminals

(declare Size Attributes)

(defn- size* [c r] (new* Size (volatile! c) (volatile! r)))

(defn- copy-attrs [a] (new* Attributes (volatile! @(snabb.impl/field* a 0)) (volatile! @(snabb.impl/field* a 1))))

(defhost Size "org.jline.terminal.Size" [cols rows]
  {:new (fn ([] (new* Size (volatile! 0) (volatile! 0)))
          ([c r] (new* Size (volatile! c) (volatile! r))))}
  (getColumns [_] @cols)
  (getRows [_] @rows)
  (setColumns [_ c] (vreset! cols c) nil)
  (setRows [_ r] (vreset! rows r) nil)
  (copy [_ o] (vreset! cols (.getColumns o)) (vreset! rows (.getRows o)) nil)
  (cursorPos [_ row col] (+ (* row @cols) col))
  (equals [_ o] (and (instance? Size o) (= [@cols @rows] [(.getColumns o) (.getRows o)])))
  (hashCode [_] (hash [@cols @rows]))
  (toString [_] (str "Size[cols=" @cols ", rows=" @rows "]")))

(def ^:private default-lflags #{"ECHOKE" "ECHOE" "ECHO" "ECHOCTL" "ISIG" "ICANON" "IEXTEN" "PENDIN"})
(def ^:private default-iflags #{"BRKINT" "ICRNL" "IXON" "IXANY" "IMAXBEL" "IUTF8"})

(defhost Attributes "org.jline.terminal.Attributes" [lflags iflags]
  {:new (fn ([] (new* Attributes (volatile! #{}) (volatile! #{})))
          ([o] (new* Attributes (volatile! @(snabb.impl/field* o 0)) (volatile! @(snabb.impl/field* o 1)))))}
  (getLocalFlag [_ f] (contains? @lflags (str f)))
  (setLocalFlag [_ f on] (vswap! lflags (if on conj disj) (str f)) nil)
  (getLocalFlags [_] (set (map #(org.jline.terminal.Attributes$LocalFlag/valueOf %) @lflags)))
  (setLocalFlags [_ fs on] (doseq [f fs] (vswap! lflags (if on conj disj) (str f))) nil)
  (getInputFlag [_ f] (contains? @iflags (str f)))
  (setInputFlag [_ f on] (vswap! iflags (if on conj disj) (str f)) nil)
  (getInputFlags [_] (set (map #(org.jline.terminal.Attributes$InputFlag/valueOf %) @iflags)))
  (setInputFlags [_ fs on] (doseq [f fs] (vswap! iflags (if on conj disj) (str f))) nil)
  (copy [_ o] (vreset! lflags @(snabb.impl/field* o 0)) (vreset! iflags @(snabb.impl/field* o 1)) nil)
  (toString [_]
    (let [in-order (fn [values flags] (->> values (map str) (filter flags) (map clojure.string/lower-case) (clojure.string/join " ")))]
      (str "Attributes[lflags: " (in-order (org.jline.terminal.Attributes$LocalFlag/values) @lflags)
           ", iflags: " (in-order (org.jline.terminal.Attributes$InputFlag/values) @iflags)
           ", oflags: opost onlcr, cflags: , cchars: eof=^D eol=<undef> eol2=<undef> erase=\\u00b1 werase=^W kill=^U reprint=^R intr=^C quit=^\\ susp=^Z dsusp=^Y start=^Q stop=^S lnext=^V discard=^O min=1 time=0 status=^T swtc=<undef> erase2=<undef>]"))))

(defn- utf8-read
  "The next code point from InputStream in, or -1 at its end."
  [in]
  (let [b (.read in)]
    (cond (neg? b) -1
          (< b 0x80) b
          :else (let [n (cond (>= b 0xf0) 3 (>= b 0xe0) 2 :else 1)
                      init (bit-and b (case n 3 0x07 2 0x0f 0x1f))]
                  (reduce (fn [cp _] (let [c (.read in)] (if (neg? c) cp (bit-or (bit-shift-left cp 6) (bit-and c 0x3f)))))
                          init (range n))))))

(defhost NonBlockingReader "org.jline.utils.NonBlockingReader" [in peeked]
  {:ifaces [java.io.Closeable]}
  (read [_] (if-some [c @peeked] (do (vreset! peeked nil) c) (if in (utf8-read in) -1)))
  (read [this _timeout] (.read this))
  (peek [_ _timeout] (if-some [c @peeked] c (vreset! peeked (if in (utf8-read in) -1))))
  (ready [_] (boolean (or (some? @peeked) (and in (pos? (.available in))))))
  (close [_] nil))

(defn- out-write [out ^String s]
  (cond (nil? out) (do (print s) (flush))
        (instance? java.io.OutputStream out) (.write out (.getBytes s))
        :else (.write out s)))

(defhost TerminalWriter "java.io.PrintWriter" [out]
  {:ifaces [java.io.Closeable]}
  (print [_ x] (out-write out (str x)) nil)
  (println [_] (out-write out "\n") nil)
  (println [_ x] (out-write out (str x "\n")) nil)
  (write [_ x] (out-write out (if (integer? x) (str (char x)) (str x))) nil)
  (write [_ x off len] (out-write out (subs (str x) off (+ off len))) nil)
  (append [this x] (out-write out (str x)) this)
  (format [this fmt args] (out-write out (apply format fmt args)) this)
  (printf [this fmt args] (out-write out (apply format fmt args)) this)
  (flush [_] nil)
  (close [_] nil))

(def ^:private sig-dfl (reify))
(def ^:private sig-ign (reify))

(snabb.impl/host-statics!* SignalHandler {"SIG_DFL" sig-dfl "SIG_IGN" sig-ign})

(defhost DumbTerminal "org.jline.terminal.impl.DumbTerminal" [st reader writer attrs size handlers]
  {:ifaces [Terminal java.io.Closeable]}
  (getName [_] (:name st))
  (getType [_] (:type st))
  (reader [_] reader)
  (writer [_] writer)
  (input [_] (:in st))
  (output [_] (:out st))
  (encoding [_] "UTF-8")
  (getSize [_] (size* (.getColumns size) (.getRows size)))
  (setSize [_ s] (.copy size s) nil)
  (getWidth [_] (.getColumns size))
  (getHeight [_] (.getRows size))
  (getBufferSize [_] (size* (.getColumns size) (.getRows size)))
  (getAttributes [_] (copy-attrs attrs))
  (setAttributes [_ a] (.copy attrs a) nil)
  (enterRawMode [this] (let [prev (copy-attrs attrs)]
                         (.setLocalFlags attrs ["ICANON" "ECHO" "IEXTEN"] false)
                         prev))
  (echo [_] (.getLocalFlag attrs "ECHO"))
  (echo [_ on] (let [prev (.getLocalFlag attrs "ECHO")] (.setLocalFlag attrs "ECHO" on) prev))
  (handle [_ sig h] (let [prev (get @handlers (str sig) sig-dfl)] (vswap! handlers assoc (str sig) h) prev))
  (raise [this sig]
    (let [h (get @handlers (str sig))]
      (when (and h (not (identical? h sig-dfl)) (not (identical? h sig-ign)))
        (.handle h sig)))
    nil)
  (puts [_ _cap & _args] false)
  (getBooleanCapability [_ _cap] false)
  (getNumericCapability [_ _cap] nil)
  (getStringCapability [_ _cap] nil)
  (flush [_] nil)
  (pause [_] nil)
  (resume [_] nil)
  (paused [_] false)
  (canPauseResume [_] false)
  (trackMouse [_ _mode] false)
  (hasMouseSupport [_] false)
  (getCursorPosition [_ _discard] nil)
  (close [_] nil))

(defhost TerminalBuilder "org.jline.terminal.TerminalBuilder" [opts]
  {:statics {"builder" (fn [] (new* TerminalBuilder (volatile! {})))
             "terminal" (fn [] (.build (new* TerminalBuilder (volatile! {}))))}}
  (dumb [this b] (vswap! opts assoc :dumb b) this)
  (system [this b] (vswap! opts assoc :system b) this)
  (type [this t] (vswap! opts assoc :type t) this)
  (name [this n] (vswap! opts assoc :name n) this)
  (streams [this in out] (vswap! opts assoc :in in :out out) this)
  (encoding [this _e] this)
  (jansi [this _b] this)
  (jna [this _b] this)
  (jni [this _b] this)
  (exec [this _b] this)
  (ffm [this _b] this)
  (provider [this _p] this)
  (signalHandler [this _h] this)
  (nativeSignals [this _b] this)
  (paused [this _b] this)
  (size [this s] (vswap! opts assoc :size s) this)
  (attributes [this a] (vswap! opts assoc :attributes a) this)
  (build [_]
    (let [{:keys [in out size attributes] :as o} @opts
          attrs (new* Attributes (volatile! #{}) (volatile! #{}))]
      (if attributes
        (.copy attrs attributes)
        (do (.setLocalFlags attrs default-lflags true) (.setInputFlags attrs default-iflags true)))
      (new* DumbTerminal
            {:name (or (:name o) "JLine terminal") :type (or (:type o) "dumb") :in in :out out}
            (new* NonBlockingReader in (volatile! nil))
            (new* TerminalWriter out)
            attrs
            (if size (size* (.getColumns size) (.getRows size)) (size* 160 50))
            (volatile! {})))))

;; ---------------------------------------------------------------- line reader

(defhost Candidate "org.jline.reader.Candidate" [value displ group descr suffix key complete sort]
  {:ifaces [Comparable]
   :new (fn ([v] (new* Candidate v v nil nil nil nil true 0))
          ([v displ group descr suffix key complete] (new* Candidate v displ group descr suffix key complete 0))
          ([v displ group descr suffix key complete sort] (new* Candidate v displ group descr suffix key complete sort)))}
  (value [_] value)
  (displ [_] displ)
  (group [_] group)
  (descr [_] descr)
  (suffix [_] suffix)
  (key [_] key)
  (complete [_] complete)
  (sort [_] sort)
  (compareTo [_ o] (compare value (.value o)))
  (equals [_ o] (and (instance? Candidate o) (= value (.value o))))
  (hashCode [_] (hash value))
  (toString [_] (str "Candidate{" value "}")))

(defhost Reference "org.jline.reader.Reference" [name]
  {}
  (name [_] name)
  (toString [_] name))

(def ^:private line-reader-constants
  (into {} (map (fn [k] [k (-> k clojure.string/lower-case (clojure.string/replace "_" "-"))]))
        ["MAIN" "EMACS" "VIINS" "VICMD" "VIOPP" "VISUAL" "SAFE" "MENU"
         "ACCEPT_LINE" "BACKWARD_CHAR" "BACKWARD_DELETE_CHAR" "BACKWARD_KILL_WORD" "BACKWARD_WORD"
         "BEGINNING_OF_LINE" "CLEAR_SCREEN" "COMPLETE_WORD" "DELETE_CHAR" "DOWN_HISTORY" "DOWN_LINE_OR_HISTORY"
         "END_OF_LINE" "EXPAND_OR_COMPLETE" "FORWARD_CHAR" "FORWARD_WORD" "KILL_LINE" "KILL_WHOLE_LINE"
         "MENU_COMPLETE" "REDISPLAY" "REDRAW_LINE" "SELF_INSERT" "UP_HISTORY" "UP_LINE_OR_HISTORY"
         "YANK" "UNDO" "BEEP" "CALLBACK_INIT" "CALLBACK_FINISH" "CALLBACK_KEYMAP"
         "HISTORY_FILE" "HISTORY_SIZE" "HISTORY_FILE_SIZE" "HISTORY_IGNORE" "SECONDARY_PROMPT_PATTERN"
         "BELL_STYLE" "LIST_MAX" "COMPLETION_STYLE_STARTING" "ERRORS" "WORDCHARS" "BLINK_MATCHING_PAREN"]))

(snabb.impl/host-statics!* LineReader line-reader-constants)

(declare KeyMap)

(defhost LineReaderImpl "org.jline.reader.impl.LineReaderImpl" [terminal vars opts keymaps widgets]
  {:ifaces [LineReader]}
  (getTerminal [_] terminal)
  (readLine [this] (.readLine this nil nil nil nil))
  (readLine [this prompt] (.readLine this prompt nil nil nil))
  (readLine [this prompt mask] (.readLine this prompt nil mask nil))
  (readLine [_ prompt _rprompt _mask _buffer]
    (when prompt (.print (.writer terminal) (str prompt)) (.flush (.writer terminal)))
    (let [r (.reader terminal)
          sb (StringBuilder.)]
      (loop [n 0]
        (let [c (.read r)]
          (cond (neg? c) (if (pos? n) (str sb) (throw (org.jline.reader.EndOfFileException.)))
                (or (= c 10) (= c 13)) (str sb)
                :else (do (.append sb (char c)) (recur (inc n))))))))
  (getVariable [_ k] (get @vars (str k)))
  (setVariable [_ k v] (vswap! vars assoc (str k) v) nil)
  (getVariables [_] @vars)
  (option [this o b] (vswap! opts assoc (str o) b) this)
  (setOpt [_ o] (vswap! opts assoc (str o) true) nil)
  (unsetOpt [_ o] (vswap! opts assoc (str o) false) nil)
  (isSet [_ o] (boolean (get @opts (str o))))
  (getKeyMaps [_] keymaps)
  (getWidgets [_] widgets)
  (callWidget [_ _name] true)
  (getKeyMap [_] "main")
  (setKeyMap [_ _name] true)
  (printAbove [_ s] (.println (.writer terminal) (str s)) nil)
  (isReading [_] false))

(defhost LineReaderBuilder "org.jline.reader.LineReaderBuilder" [opts]
  {:statics {"builder" (fn [] (new* LineReaderBuilder (volatile! {:vars {} :opts {}})))}}
  (terminal [this t] (vswap! opts assoc :terminal t) this)
  (appName [this n] (vswap! opts assoc :app-name n) this)
  (completer [this c] (vswap! opts assoc :completer c) this)
  (highlighter [this h] (vswap! opts assoc :highlighter h) this)
  (parser [this p] (vswap! opts assoc :parser p) this)
  (history [this h] (vswap! opts assoc :history h) this)
  (expander [this e] this)
  (variable [this k v] (vswap! opts assoc-in [:vars (str k)] v) this)
  (variables [this m] (vswap! opts update :vars merge (into {} (map (fn [[k v]] [(str k) v])) m)) this)
  (option [this o b] (vswap! opts assoc-in [:opts (str o)] b) this)
  (build [_]
    (let [o @opts
          maps (java.util.HashMap.)]
      (doseq [k ["main" "emacs" "viins" "vicmd" "viopp" "visual" "menu" "safe"]] (.put maps k (new* KeyMap (volatile! {}) (volatile! {}))))
      (new* LineReaderImpl
            (or (:terminal o) (.build (new* TerminalBuilder (volatile! {}))))
            (volatile! (:vars o))
            (volatile! (:opts o))
            maps
            (java.util.HashMap.)))))

;; ---------------------------------------------------------------- key maps

(defn- key-str [k] (if (string? k) k (str k)))

(defhost KeyMap "org.jline.keymap.KeyMap" [bindings extra]
  {:new (fn [] (new* KeyMap (volatile! {}) (volatile! {})))
   :statics {"ctrl" (fn [c] (str (char (bit-and (int c) 0x1f))))
             "alt" (fn [c] (str "\u001b" c))
             "esc" (fn [] "\u001b")
             "del" (fn [] "\u007f")
             "translate" (fn [s] (str s))
             "display" (fn [s] (str s))
             "key" (fn [_terminal _cap] nil)
             "range" (fn [s] [s])}}
  (bind [_ f k & more]
    (doseq [k (if (and (not (string? k)) (seqable? k)) k (cons k more))]
      (vswap! bindings assoc (key-str k) f))
    nil)
  (unbind [_ k] (vswap! bindings dissoc (key-str k)) nil)
  (bindIfNotBound [_ f k] (vswap! bindings #(if (contains? % (key-str k)) % (assoc % (key-str k) f))) nil)
  (getBound [_ k] (get @bindings (key-str k)))
  (getBoundKeys [_] @bindings)
  (getNomatch [_] (:nomatch @extra))
  (setNomatch [_ f] (vswap! extra assoc :nomatch f) nil)
  (getUnicode [_] (:unicode @extra))
  (setUnicode [_ f] (vswap! extra assoc :unicode f) nil)
  (getAnotherKey [_] (:another @extra))
  (getAmbiguousTimeout [_] 1000)
  (setAmbiguousTimeout [_ _ms] nil))

(defhost BindingReader "org.jline.keymap.BindingReader" [reader last]
  {:new (fn [r] (new* BindingReader r (volatile! "")))}
  (readCharacter [_] (.read reader))
  (peekCharacter [_ timeout] (.peek reader timeout))
  (getLastBinding [_] @last)
  (getCurrentBuffer [_] @last)
  (runMacro [_ _s] nil)
  (readBinding [this km] (.readBinding this km nil true))
  (readBinding [this km local] (.readBinding this km local true))
  (readBinding [_ km _local _block]
    (let [bound (.getBoundKeys km)]
      (loop [buf ""]
        (let [c (.read reader)]
          (if (neg? c)
            nil
            (let [buf (str buf (char c))
                  longer? (some #(and (not= % buf) (clojure.string/starts-with? % buf)) (keys bound))]
              (cond (and (contains? bound buf) (not longer?)) (do (vreset! last buf) (get bound buf))
                    (or longer? (contains? bound buf)) (recur buf)
                    :else (do (vreset! last buf)
                              (or (when (and (= 1 (count buf)) (>= c 32)) (.getUnicode km))
                                  (.getNomatch km)))))))))))

;; ---------------------------------------------------------------- display

(defhost Display "org.jline.utils.Display" [terminal fullscreen size lines]
  {:new (fn [t full] (new* Display t full (volatile! [0 0]) (volatile! [])))}
  (resize [_ rows cols] (vreset! size [rows cols]) nil)
  (clear [_] (vreset! lines []) nil)
  (reset [_] (vreset! lines []) nil)
  (update [_ new-lines _cursor] (vreset! lines (vec new-lines)) nil)
  (update [_ new-lines _cursor _flush] (vreset! lines (vec new-lines)) nil)
  (updateAnsi [_ new-lines _cursor] (vreset! lines (vec new-lines)) nil)
  (delayLineWrap [_] true)
  (setDelayLineWrap [_ _b] nil))

(defhost Status "org.jline.utils.Status" [terminal lines]
  {:new (fn [t] (new* Status t (volatile! [])))}
  (update [_ ls] (vreset! lines (vec ls)) nil)
  (update [_ ls _flush] (vreset! lines (vec ls)) nil)
  (size [_] (count @lines))
  (hide [_] nil)
  (redraw [_] nil)
  (reset [_] nil)
  (resize [_] nil)
  (resize [_ _size] nil)
  (close [_] (vreset! lines []) nil))

(let [statuses (volatile! [])
      get-status (fn [t create]
                   (or (some (fn [[k s]] (when (identical? k t) s)) @statuses)
                       (when create (let [s (new* Status t (volatile! []))] (vswap! statuses conj [t s]) s))))]
  (snabb.impl/host-statics!* Status {"getStatus" (fn ([t] (get-status t true)) ([t create] (get-status t create)))}))
