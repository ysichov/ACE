class ZCL_ACE_RTTI_TREE definition
  public
  final
  create public .

public section.

  types:
    tt_table TYPE STANDARD TABLE OF ZCL_ACE=>ts_tree
            WITH NON-UNIQUE DEFAULT KEY .

  data MAIN_NODE_KEY type SALV_DE_NODE_KEY .
  data MO_VIEWER type ref to ZCL_ACE .
  data MO_TREE type ref to CL_SALV_TREE .
  data MT_LAZY_NODES type STANDARD TABLE OF SALV_DE_NODE_KEY WITH DEFAULT KEY.

  methods CONSTRUCTOR
    importing
      !I_HEADER type CLIKE default 'View'
      !I_TYPE type BOOLEAN optional
      !I_CONT type ref to CL_GUI_CONTAINER optional
      !I_DEBUGGER type ref to ZCL_ACE optional .
  methods CLEAR .
  methods ADD_BUTTONS
    importing
      !I_TYPE type BOOLEAN .
  methods ADD_NODE
    importing
      !I_NAME type STRING
      !I_REL type SALV_DE_NODE_KEY optional
      !I_ICON type SALV_DE_TREE_IMAGE optional
      !I_TREE type ZCL_ACE=>TS_TREE optional
    returning
      value(RV_NODE) type SALV_DE_NODE_KEY .
  methods DISPLAY
    importing
      !IO_DEBUGGER type ref to ZCL_ACE optional .
protected section.
PRIVATE SECTION.

  CONSTANTS:
    BEGIN OF c_kind,
      struct LIKE cl_abap_typedescr=>kind_struct VALUE cl_abap_typedescr=>kind_struct,
      table  LIKE cl_abap_typedescr=>kind_table  VALUE cl_abap_typedescr=>kind_table,
      elem   LIKE cl_abap_typedescr=>kind_elem   VALUE cl_abap_typedescr=>kind_elem,
      class  LIKE cl_abap_typedescr=>kind_class  VALUE cl_abap_typedescr=>kind_class,
      intf   LIKE cl_abap_typedescr=>kind_intf   VALUE cl_abap_typedescr=>kind_intf,
      ref    LIKE cl_abap_typedescr=>kind_ref    VALUE cl_abap_typedescr=>kind_ref,
    END OF c_kind .
  DATA tree_table TYPE tt_table .

  METHODS hndl_double_click
    FOR EVENT double_click OF cl_salv_events_tree
    IMPORTING !node_key .
  METHODS hndl_expand_empty
    FOR EVENT expand_empty_folder OF cl_salv_events_tree
    IMPORTING !node_key .
  METHODS hndl_user_command
    FOR EVENT added_function OF cl_salv_events
    IMPORTING !e_salv_function .

  " --- hndl_double_click sub-handlers ---
  METHODS dblclk_event
    IMPORTING !i_program TYPE any
              !i_include TYPE any
              !i_value   TYPE any
              !i_ev_name TYPE any .
  METHODS dblclk_vars_lazy
    IMPORTING !i_param   TYPE string
              !i_program TYPE any
              !i_include TYPE any
              !i_ev_type TYPE any
              !i_ev_name TYPE any
              !i_kind    TYPE any
              !io_node   TYPE REF TO cl_salv_node .
  METHODS dblclk_module
    IMPORTING !i_include TYPE any
              !i_value   TYPE any .
  METHODS dblclk_form_plain
    IMPORTING !i_include TYPE any
              !i_value   TYPE any .
  METHODS dblclk_method_plain
    IMPORTING !i_include  TYPE any
              !i_ev_name  TYPE any
              !i_value    TYPE any .
  METHODS dblclk_form_enh
    IMPORTING !i_param  TYPE any
              !i_enh_id TYPE any .
  METHODS dblclk_method_enh
    IMPORTING !i_param   TYPE any
              !i_ev_name TYPE any
              !i_value   TYPE any
              !i_ev_type TYPE any .
  METHODS dblclk_var_leaf
    IMPORTING !i_include   TYPE any
              !i_value     TYPE any
              !i_var_name  TYPE any
              !i_class     TYPE string OPTIONAL
              !i_ev_type   TYPE string OPTIONAL
              !i_ev_name   TYPE string OPTIONAL
              !io_node     TYPE REF TO cl_salv_node .

  " --- hndl_expand_empty sub-handlers: one per param prefix ---
  METHODS load_package_object
    IMPORTING !i_node_key TYPE salv_de_node_key
              !i_prog     TYPE progname .
  METHODS expand_add_lazy
    IMPORTING !i_node_key TYPE salv_de_node_key .
  METHODS expand_vars_method
    IMPORTING !i_node_key TYPE salv_de_node_key
              !i_class    TYPE string
              !i_method   TYPE string
              !i_program  TYPE string .
  METHODS expand_intf_vars
    IMPORTING !i_node_key  TYPE salv_de_node_key
              !i_intf_name TYPE string .
  METHODS expand_lvars_form
    IMPORTING !i_node_key TYPE salv_de_node_key
              !i_form     TYPE string
              !i_program  TYPE string .
  METHODS expand_attr
    IMPORTING !i_node_key TYPE salv_de_node_key
              !i_class    TYPE string .
  METHODS expand_incls
    IMPORTING !i_node_key  TYPE salv_de_node_key
              !i_main_prog TYPE program .
  METHODS expand_gvars
    IMPORTING !i_node_key TYPE salv_de_node_key
              !i_program  TYPE string .
  METHODS expand_forms
    IMPORTING !i_node_key TYPE salv_de_node_key
              !i_prog     TYPE string .
  METHODS expand_mods
    IMPORTING !i_node_key TYPE salv_de_node_key
              !i_prog     TYPE string .
  METHODS expand_lclasses
    IMPORTING !i_node_key TYPE salv_de_node_key
              !i_prog     TYPE string .
  METHODS expand_lintfs
    IMPORTING !i_node_key TYPE salv_de_node_key
              !i_prog     TYPE string .
  METHODS expand_sect
    IMPORTING !i_node_key TYPE salv_de_node_key
              !i_class    TYPE string
              !i_section  TYPE string .
  METHODS expand_intf
    IMPORTING !i_node_key TYPE salv_de_node_key
              !i_intf     TYPE string .
  METHODS expand_class
    IMPORTING !i_node_key TYPE salv_de_node_key
              !i_class    TYPE string .
ENDCLASS.



CLASS ZCL_ACE_RTTI_TREE IMPLEMENTATION.


  method ADD_BUTTONS.

      DATA(o_functions) = mo_tree->get_functions( ).
      o_functions->set_all( ).

      o_functions->set_group_layout( abap_false ).
      o_functions->set_group_aggregation( abap_false ).
      o_functions->set_group_print( abap_false ).

      CHECK mo_viewer IS NOT INITIAL AND i_type = 'L'.

      o_functions->add_function(
        name     = 'NAV_BACK'
        icon     = CONV #( icon_arrow_left )
        text     = ''
        tooltip  = 'Navigate Back'
        position = if_salv_c_function_position=>left_of_salv_functions ).

      o_functions->add_function(
        name     = 'NAV_FORWARD'
        icon     = CONV #( icon_arrow_right )
        text     = ''
        tooltip  = 'Navigate Forward'
        position = if_salv_c_function_position=>left_of_salv_functions ).

      o_functions->add_function(
        name     = 'REFRESH'
        icon     = CONV #( icon_refresh )
        text     = ''
        tooltip  = 'Refresh'
        position = if_salv_c_function_position=>left_of_salv_functions ).

  endmethod.


  method ADD_NODE.

      DATA(style) = COND salv_de_constant(
        WHEN i_tree-param IS NOT INITIAL THEN if_salv_c_tree_style=>intensified
        ELSE                                  if_salv_c_tree_style=>default ).

      rv_node =
            mo_tree->get_nodes( )->add_node(
              related_node   = i_rel
              collapsed_icon = i_icon
              expanded_icon  = i_icon
              relationship   = if_salv_c_node_relation=>last_child
              data_row       = i_tree
              row_style      = style
              text           = CONV #( i_name )
              folder         = abap_true
            )->get_key( ).

  endmethod.


  method CLEAR.

        mo_tree->get_nodes( )->delete_all( ).
      CLEAR mt_lazy_nodes.

  endmethod.


  method CONSTRUCTOR.

      super->constructor( ).
      mo_viewer = i_debugger.

      cl_salv_tree=>factory(
        EXPORTING
          r_container = i_cont
        IMPORTING
          r_salv_tree = mo_tree
        CHANGING
          t_table     = tree_table ).

      DATA(o_setting) =  mo_tree->get_tree_settings( ).
      o_setting->set_hierarchy_header( i_header ).
      o_setting->set_hierarchy_size( 30 ).
      o_setting->set_hierarchy_icon( CONV #( icon_tree ) ).

      DATA(o_columns) = mo_tree->get_columns( ).
      o_columns->set_optimize( abap_true ).

      o_columns->get_column( 'VALUE' )->set_visible( abap_false ).
      o_columns->get_column( 'PARAM' )->set_visible( abap_false ).
      o_columns->get_column( 'INCLUDE' )->set_visible( abap_false ).
      o_columns->get_column( 'VAR_NAME' )->set_visible( abap_false ).

      add_buttons( i_type ).

      DATA(o_event) = mo_tree->get_event( ) .
      SET HANDLER hndl_double_click
                  hndl_expand_empty
                  hndl_user_command FOR o_event.

      mo_tree->display( ).

  endmethod.


  method DISPLAY.

      DATA(o_columns) = mo_tree->get_columns( ).
      o_columns->get_column( 'KIND'    )->set_visible( abap_false ).
      o_columns->get_column( 'PROGRAM' )->set_visible( abap_false ).
      o_columns->get_column( 'EV_TYPE' )->set_visible( abap_false ).
      o_columns->get_column( 'EV_NAME' )->set_visible( abap_false ).
      o_columns->get_column( 'ENH_ID'  )->set_visible( abap_false ).

      LOOP AT mt_lazy_nodes INTO DATA(lv_lazy_key).
        TRY.
            mo_tree->get_nodes( )->get_node( lv_lazy_key )->set_expander( abap_true ).
          CATCH cx_root.
        ENDTRY.
      ENDLOOP.

      TRY.
          mo_tree->get_nodes( )->get_node( main_node_key )->expand( ).
        CATCH cx_root.
      ENDTRY.

      TRY.
          DATA(o_nodes_obj) = mo_tree->get_nodes( ).
          DATA(lv_child_key) = o_nodes_obj->get_node( main_node_key )->get_first_child( )->get_key( ).
          DO.
            TRY.
                DATA(o_child) = o_nodes_obj->get_node( lv_child_key ).
                READ TABLE mt_lazy_nodes WITH KEY table_line = lv_child_key TRANSPORTING NO FIELDS.
                IF sy-subrc <> 0.
                  o_child->expand( ).
                ENDIF.
                lv_child_key = o_child->get_next_sibling( )->get_key( ).
              CATCH cx_root.
                EXIT.
            ENDTRY.
          ENDDO.
        CATCH cx_root.
      ENDTRY.

      mo_tree->display( ).
      IF main_node_key IS NOT INITIAL.
        TRY.
            mo_tree->get_nodes( )->set_top_node( main_node_key ).
          CATCH cx_root.
        ENDTRY.
      ENDIF.

  endmethod.


  method HNDL_DOUBLE_CLICK.
    " Dispatcher: routes double-click to a private handler based on node kind/type.
    " Refactored 2026-03: each branch extracted into its own private method.

    DATA(o_nodes) = mo_tree->get_nodes( ).
    DATA(o_node)  = o_nodes->get_node( node_key ).
    DATA r_row TYPE REF TO data.

    r_row = o_node->get_data_row( ).
    ASSIGN r_row->* TO FIELD-SYMBOL(<row>).
    ASSIGN COMPONENT 'KIND'     OF STRUCTURE <row> TO FIELD-SYMBOL(<kind>).
    ASSIGN COMPONENT 'VALUE'    OF STRUCTURE <row> TO FIELD-SYMBOL(<value>).
    ASSIGN COMPONENT 'PARAM'    OF STRUCTURE <row> TO FIELD-SYMBOL(<param>).
    ASSIGN COMPONENT 'PROGRAM'  OF STRUCTURE <row> TO FIELD-SYMBOL(<program>).
    ASSIGN COMPONENT 'INCLUDE'  OF STRUCTURE <row> TO FIELD-SYMBOL(<include>).
    ASSIGN COMPONENT 'CLASS'    OF STRUCTURE <row> TO FIELD-SYMBOL(<class>).
    ASSIGN COMPONENT 'EV_TYPE'  OF STRUCTURE <row> TO FIELD-SYMBOL(<ev_type>).
    ASSIGN COMPONENT 'EV_NAME'  OF STRUCTURE <row> TO FIELD-SYMBOL(<ev_name>).
    ASSIGN COMPONENT 'ENH_ID'   OF STRUCTURE <row> TO FIELD-SYMBOL(<enh_id>).
    ASSIGN COMPONENT 'VAR_NAME' OF STRUCTURE <row> TO FIELD-SYMBOL(<var_name>).

    " kind='C' = global class node — no navigation, no highlight
    CHECK <kind> <> 'C'.

    DATA(lv_param) = CONV string( <param> ).

    " --- Package root: reset Class Map focus back to the whole package ---
    IF mo_viewer->mv_package IS NOT INITIAL AND node_key = main_node_key.
      CLEAR mo_viewer->mv_cmap_focus.
      IF mo_viewer->mo_window->mo_mermaid IS NOT INITIAL
         AND mo_viewer->mo_window->mo_mermaid->mo_box IS NOT INITIAL.
        mo_viewer->mo_window->mo_mermaid->mv_type = 'CMAP'.
        mo_viewer->mo_window->mo_mermaid->refresh( ).
      ENDIF.
      RETURN.
    ENDIF.

    " --- Package object node (PKGOBJ:) — parse it, build subtree, focus Class Map on it ---
    IF lv_param IS NOT INITIAL AND strlen( lv_param ) > 7 AND lv_param+0(7) = 'PKGOBJ:'.
      DATA(lv_pkg_prog) = CONV progname( lv_param+7 ).
      load_package_object( i_node_key = node_key i_prog = lv_pkg_prog ).
      mo_viewer->mv_cmap_focus = lv_pkg_prog.
      READ TABLE mo_viewer->mt_pkg_objects INTO DATA(ls_pkg_focus_obj) WITH KEY prog = lv_pkg_prog.
      IF sy-subrc = 0 AND ls_pkg_focus_obj-obj_type = 'PROG'.
        CLEAR: mo_viewer->mo_window->mt_steps, mo_viewer->mo_window->m_step, mo_viewer->mo_window->mt_calls.
        mo_viewer->mo_window->apply_depth( ).
      ENDIF.
      " If a diagram window is already open, live-rebuild the Class Map for this class
      IF mo_viewer->mo_window->mo_mermaid IS NOT INITIAL
         AND mo_viewer->mo_window->mo_mermaid->mo_box IS NOT INITIAL.
        mo_viewer->mo_window->mo_mermaid->mv_type = 'CMAP'.
        mo_viewer->mo_window->mo_mermaid->refresh( ).
      ENDIF.
      RETURN.
    ENDIF.

    " --- EVENT node (kind='E', ev_type='EVENT') ---
    IF <kind> = 'E' AND <ev_type> = 'EVENT' AND <ev_name> IS NOT INITIAL.
      dblclk_event(
        i_program = <program>
        i_include = <include>
        i_value   = <value>
        i_ev_name = <ev_name> ).
      RETURN.
    ENDIF.

    " --- VARS: lazy-load folder ---
    IF lv_param IS NOT INITIAL AND lv_param+0(5) = 'VARS:'.
      dblclk_vars_lazy(
        i_param   = lv_param
        i_program = <program>
        i_include = <include>
        i_ev_type = <ev_type>
        i_ev_name = <ev_name>
        i_kind    = <kind>
        io_node   = o_node ).
      RETURN.
    ENDIF.

    " --- ATTR: folder — no action (expansion handled by HNDL_EXPAND_EMPTY) ---
    IF lv_param IS NOT INITIAL AND lv_param+0(5) = 'ATTR:'.
      RETURN.
    ENDIF.

    " --- Structural markers (CLASS:/LCLASSES:): navigate without highlight ---
    IF lv_param IS NOT INITIAL AND ( lv_param+0(6) = 'CLASS:' OR lv_param+0(9) = 'LCLASSES:' ).
      IF <include> IS NOT INITIAL.
        mo_viewer->mo_window->set_program( CONV #( <include> ) ).
      ENDIF.
      mo_viewer->mo_window->set_program_line( CONV #( <value> ) ).
      RETURN.
    ENDIF.

    " --- Other lazy-load markers (GVARS/FORMS/MODS): no action ---
    IF lv_param IS NOT INITIAL AND (
        lv_param+0(6) = 'GVARS:' OR lv_param+0(6) = 'FORMS:' OR lv_param+0(5) = 'MODS:' ).
      RETURN.
    ENDIF.

    " --- Navigation nodes: resolve context ---
    READ TABLE mo_viewer->mo_window->ms_sources-tt_calls_line
      WITH KEY program = <program> include = <include> eventname = <ev_name> eventtype = <ev_type>
      INTO mo_viewer->mo_window->ms_sel_call.

    IF <var_name> IS INITIAL AND ( <ev_type> = 'METHOD' OR <ev_type> = 'FORM' OR <ev_type> = 'MODULE' ).
      mo_viewer->mo_window->ms_code_context = VALUE #(
        evtype = <ev_type>
        evname = <ev_name>
        class  = mo_viewer->mo_window->ms_sel_call-class ).
    ENDIF.

    " --- MODULE (plain, no param) ---
    IF <kind> = 'M' AND <param> IS INITIAL AND <ev_type> = 'MODULE' AND <include> IS NOT INITIAL.
      dblclk_module( i_include = <include> i_value = <value> ).
      RETURN.
    ENDIF.

    " --- FORM plain (no param) ---
    IF <kind> = 'M' AND <param> IS INITIAL AND <ev_type> = 'FORM' AND <include> IS NOT INITIAL.
      dblclk_form_plain( i_include = <include> i_value = <value> ).
      RETURN.
    ENDIF.

    " --- METHOD plain (no param) ---
    IF <kind> = 'M' AND <param> IS INITIAL AND <ev_type> = 'METHOD' AND <include> IS NOT INITIAL.
      dblclk_method_plain(
        i_include = <include>
        i_ev_name = <ev_name>
        i_value   = <value> ).
      RETURN.
    ENDIF.

    " --- FORM enhancement (param IS NOT INITIAL) ---
    IF <kind> = 'M' AND <param> IS NOT INITIAL AND <ev_type> = 'FORM'.
      dblclk_form_enh(
        i_param  = <param>
        i_enh_id = <enh_id> ).
      RETURN.
    ENDIF.

    " --- METHOD enhancement (param IS NOT INITIAL) ---
    IF <kind> = 'M' AND <param> IS NOT INITIAL AND <ev_type> = 'METHOD'.
      dblclk_method_enh(
        i_param   = <param>
        i_ev_name = <ev_name>
        i_value   = <value>
        i_ev_type = <ev_type> ).
      RETURN.
    ENDIF.

    " --- Fallback: navigate + highlight var/param leaf ---
    dblclk_var_leaf(
      i_include  = <include>
      i_value    = <value>
      i_var_name = <var_name>
      i_class    = <class> "mo_viewer->mo_window->ms_sel_call-class
      i_ev_type  = <ev_type>
      i_ev_name  = <ev_name>
      io_node    = o_node ).

  endmethod.


  method DBLCLK_EVENT.
    DATA(lv_ev_program) = CONV program( i_program ).
    DATA(lv_ev_name)    = CONV string( i_ev_name ).
    mo_viewer->mo_window->ms_code_context = VALUE #(
      evtype = 'EVENT'
      evname = lv_ev_name ).
    CLEAR mo_viewer->mo_window->ms_sel_call.
    CLEAR: mo_viewer->mo_window->mt_steps, mo_viewer->mo_window->m_step, mo_viewer->mo_window->mt_calls.
    zcl_ace_source_parser=>code_execution_scanner(
      i_program   = lv_ev_program
      i_include   = lv_ev_program
      i_evtype    = 'EVENT'
      i_evname    = lv_ev_name
      io_walk = mo_viewer->mo_window ).
    mo_viewer->mo_window->show_coverage( ).
    mo_viewer->mo_window->show_stack( ).
    IF mo_viewer->mo_window->mo_mermaid IS NOT INITIAL
       AND mo_viewer->mo_window->mo_mermaid->mo_box IS NOT INITIAL.
      mo_viewer->mo_window->mo_mermaid->refresh( ).
    ENDIF.
    IF i_include IS NOT INITIAL.
      mo_viewer->mo_window->set_program( CONV #( i_include ) ).
    ENDIF.
    mo_viewer->mo_window->set_program_line( CONV #( i_value ) ).
  endmethod.


  method DBLCLK_VARS_LAZY.
    DATA ls_clear_row TYPE ZCL_ACE=>ts_tree.
    SPLIT i_param AT ':' INTO DATA(lv_pfx) DATA(lv_lazy_class) DATA(lv_lazy_meth).
    DATA(lv_lazy_prog) = CONV program( i_program ).
    ls_clear_row-kind    = i_kind.
    ls_clear_row-program = i_program.
    ls_clear_row-include = i_include.
    ls_clear_row-ev_type = i_ev_type.
    ls_clear_row-ev_name = i_ev_name.
    io_node->set_data_row( REF #( ls_clear_row ) ).
    DATA(lv_added) = 0.
    LOOP AT mo_viewer->mo_window->ms_sources-t_vars INTO DATA(lv_ev)
      WHERE program = lv_lazy_prog AND class = lv_lazy_class AND eventtype = 'METHOD' AND eventname = lv_lazy_meth.
      add_node( i_name = lv_ev-name i_icon = lv_ev-icon i_rel = io_node->get_key( )
                i_tree = VALUE ZCL_ACE=>ts_tree( value = lv_ev-line include = lv_ev-include ) ).
      lv_added = lv_added + 1.
    ENDLOOP.
    IF lv_added > 0.
      TRY. io_node->expand( ). CATCH cx_root. ENDTRY.
    ENDIF.
  endmethod.


  method DBLCLK_MODULE.
    DATA(lv_mod_include) = CONV program( i_include ).
    READ TABLE mo_viewer->mo_window->ms_sources-tt_progs
      WITH KEY include = lv_mod_include TRANSPORTING NO FIELDS.
    IF sy-subrc <> 0.
      ZCL_ACE_PARSER=>parse(
        EXPORTING i_program = lv_mod_include i_include = lv_mod_include
        CHANGING cs_source = mo_viewer->mo_window->ms_sources ).
    ENDIF.
    READ TABLE mo_viewer->mo_window->ms_sources-tt_progs
      WITH KEY include = lv_mod_include ASSIGNING FIELD-SYMBOL(<mod_prog>).
    IF sy-subrc = 0.
      LOOP AT mo_viewer->mo_window->ms_sources-tt_progs ASSIGNING FIELD-SYMBOL(<mp>). CLEAR <mp>-selected. ENDLOOP.
      <mod_prog>-selected = abap_true.
      mo_viewer->mo_window->m_prg-include = lv_mod_include.
      IF <mod_prog>-v_source IS NOT INITIAL.
        mo_viewer->mo_window->mo_code_viewer->set_text( table = <mod_prog>-v_source ).
        DATA(lv_mod_orig_line) = CONV i( i_value ).
        DATA(lv_mod_vline)     = lv_mod_orig_line.
        READ TABLE <mod_prog>-v_keywords
          WITH KEY include = lv_mod_include line = lv_mod_orig_line INTO DATA(ls_mod_vkw).
        IF sy-subrc = 0. lv_mod_vline = ls_mod_vkw-v_line. ENDIF.
        mo_viewer->mo_window->set_program_line( lv_mod_vline ).
      ELSE.
        mo_viewer->mo_window->mo_code_viewer->set_text( table = <mod_prog>-source_tab ).
        mo_viewer->mo_window->set_program_line( CONV #( i_value ) ).
      ENDIF.
    ENDIF.
  endmethod.


  method DBLCLK_FORM_PLAIN.
    DATA(lv_form_include) = CONV program( i_include ).
    READ TABLE mo_viewer->mo_window->ms_sources-tt_progs
      WITH KEY include = lv_form_include TRANSPORTING NO FIELDS.
    IF sy-subrc <> 0.
      ZCL_ACE_PARSER=>parse(
        EXPORTING i_program = lv_form_include i_include = lv_form_include
        CHANGING cs_source = mo_viewer->mo_window->ms_sources ).
    ENDIF.
    READ TABLE mo_viewer->mo_window->ms_sources-tt_progs
      WITH KEY include = lv_form_include ASSIGNING FIELD-SYMBOL(<form_prog>).
    IF sy-subrc = 0.
      LOOP AT mo_viewer->mo_window->ms_sources-tt_progs ASSIGNING FIELD-SYMBOL(<fp>). CLEAR <fp>-selected. ENDLOOP.
      <form_prog>-selected = abap_true.
      mo_viewer->mo_window->m_prg-include = lv_form_include.
      IF <form_prog>-v_source IS NOT INITIAL.
        mo_viewer->mo_window->mo_code_viewer->set_text( table = <form_prog>-v_source ).
        DATA(lv_form_orig_line) = CONV i( i_value ).
        DATA(lv_form_vline)     = lv_form_orig_line.
        READ TABLE <form_prog>-v_keywords
          WITH KEY include = lv_form_include line = lv_form_orig_line INTO DATA(ls_form_vkw).
        IF sy-subrc = 0. lv_form_vline = ls_form_vkw-v_line. ENDIF.
        mo_viewer->mo_window->set_program_line( lv_form_vline ).
      ELSE.
        mo_viewer->mo_window->mo_code_viewer->set_text( table = <form_prog>-source_tab ).
        mo_viewer->mo_window->set_program_line( CONV #( i_value ) ).
      ENDIF.
    ENDIF.
  endmethod.


  method DBLCLK_METHOD_PLAIN.
    DATA(lv_cm_include) = CONV program( i_include ).
    DATA(lv_cm_method)  = CONV string( i_ev_name ).
    DATA(lv_cm_value)   = CONV i( i_value ).
    READ TABLE mo_viewer->mo_window->ms_sources-tt_progs
      WITH KEY include = lv_cm_include TRANSPORTING NO FIELDS.
    IF sy-subrc <> 0.
      ZCL_ACE_PARSER=>parse(
        EXPORTING i_program = lv_cm_include i_include = lv_cm_include
        CHANGING cs_source = mo_viewer->mo_window->ms_sources ).
    ENDIF.
    READ TABLE mo_viewer->mo_window->ms_sources-tt_progs
      WITH KEY include = lv_cm_include INTO DATA(ls_cm_check).
    IF sy-subrc = 0 AND ls_cm_check-tt_enh_blocks IS INITIAL.
      ZCL_ACE_SOURCE_PARSER=>collect_enhancements( i_program = lv_cm_include io_walk = mo_viewer->mo_window ).
    ELSEIF sy-subrc <> 0.
      ZCL_ACE_SOURCE_PARSER=>collect_enhancements( i_program = lv_cm_include io_walk = mo_viewer->mo_window ).
    ENDIF.
    READ TABLE mo_viewer->mo_window->ms_sources-tt_progs
      WITH KEY include = lv_cm_include INTO DATA(ls_cm_prog2).
    IF sy-subrc = 0.
      READ TABLE ls_cm_prog2-tt_enh_blocks TRANSPORTING NO FIELDS
        WITH KEY ev_type = 'METHOD' ev_name = lv_cm_method.
      IF sy-subrc <> 0.
        mo_viewer->mo_window->set_program( lv_cm_include ).
        mo_viewer->mo_window->m_prg-include = lv_cm_include.
        mo_viewer->mo_window->set_program_line( lv_cm_value ).
        RETURN.
      ENDIF.
      DATA(lv_cm_meth_line) = 0.
      DATA(lv_cm_endm_line) = 0.
      LOOP AT ls_cm_prog2-t_keywords INTO DATA(ls_cm_kw) WHERE name = 'METHOD'.
        DATA(ls_cm_stmt) = ls_cm_prog2-scan->statements[ ls_cm_kw-index ].
        DATA(ls_cm_tok)  = ls_cm_prog2-scan->tokens[ ls_cm_stmt-from + 1 ].
        IF ls_cm_tok-str = lv_cm_method AND ls_cm_kw-line = lv_cm_value.
          lv_cm_meth_line = ls_cm_kw-line. EXIT.
        ENDIF.
      ENDLOOP.
      IF lv_cm_meth_line = 0.
        LOOP AT ls_cm_prog2-t_keywords INTO ls_cm_kw WHERE name = 'METHOD'.
          ls_cm_stmt = ls_cm_prog2-scan->statements[ ls_cm_kw-index ].
          ls_cm_tok  = ls_cm_prog2-scan->tokens[ ls_cm_stmt-from + 1 ].
          IF ls_cm_tok-str = lv_cm_method. lv_cm_meth_line = ls_cm_kw-line. EXIT. ENDIF.
        ENDLOOP.
      ENDIF.
      IF lv_cm_meth_line > 0.
        LOOP AT ls_cm_prog2-t_keywords INTO DATA(ls_cm_kw2)
          WHERE name = 'ENDMETHOD' AND line > lv_cm_meth_line.
          lv_cm_endm_line = ls_cm_kw2-line. EXIT.
        ENDLOOP.
      ENDIF.
      IF lv_cm_meth_line > 0 AND lv_cm_endm_line > 0.
        DATA lt_cm_src  TYPE sci_include.
        DATA lt_virt_kw TYPE ZCL_ACE=>tt_kword.
        LOOP AT ls_cm_prog2-source_tab INTO DATA(lv_cm_line)
          FROM lv_cm_meth_line TO lv_cm_endm_line.
          APPEND lv_cm_line TO lt_cm_src.
          DATA(lv_virt_row)     = lines( lt_cm_src ).
          DATA(lv_cm_real_line) = lv_cm_meth_line + lv_virt_row - 1.
          LOOP AT ls_cm_prog2-t_keywords INTO DATA(ls_vkw_src) WHERE line = lv_cm_real_line.
            DATA(ls_vkw)   = ls_vkw_src.
            ls_vkw-include = lv_cm_include.
            ls_vkw-v_line  = lv_virt_row.
            APPEND ls_vkw TO lt_virt_kw.
          ENDLOOP.
        ENDLOOP.
        DATA: lt_cm_pre     TYPE sci_include,
              lt_cm_post    TYPE sci_include,
              lt_cm_pre_kw  TYPE ZCL_ACE=>tt_kword,
              lt_cm_post_kw TYPE ZCL_ACE=>tt_kword.
        LOOP AT ls_cm_prog2-tt_enh_blocks INTO DATA(ls_cm_eb)
          WHERE ev_type = 'METHOD' AND ev_name = lv_cm_method
            AND ( position = 'BEGIN' OR position = 'END' OR position = 'OVERWRITE' ).
          IF ls_cm_eb-position = 'OVERWRITE'.
            DATA(lv_enh_eimp_ow) = ls_cm_eb-enh_include.
            READ TABLE mo_viewer->mo_window->ms_sources-tt_progs
              WITH KEY include = lv_enh_eimp_ow TRANSPORTING NO FIELDS.
            IF sy-subrc <> 0.
              ZCL_ACE_PARSER=>parse(
                EXPORTING i_program = CONV #( lv_enh_eimp_ow ) i_include = CONV #( lv_enh_eimp_ow )
                CHANGING cs_source = mo_viewer->mo_window->ms_sources ).
            ENDIF.
            READ TABLE mo_viewer->mo_window->ms_sources-tt_progs
              WITH KEY include = lv_enh_eimp_ow INTO DATA(ls_enh_eimp_ow).
            IF sy-subrc = 0.
              DATA(lv_iow_name) = |IOW_| && ls_cm_eb-enh_name && '~' && lv_cm_method.
              DATA lv_in_iow    TYPE boolean.
              DATA lv_iow_first TYPE i.
              DATA lv_iow_last  TYPE i.
              CLEAR: lv_in_iow, lv_iow_first, lv_iow_last.
              LOOP AT ls_enh_eimp_ow-t_keywords INTO DATA(ls_ow_kw).
                IF ls_ow_kw-name = 'METHOD'.
                  DATA(ls_ow_stmt) = ls_enh_eimp_ow-scan->statements[ ls_ow_kw-index ].
                  DATA(ls_ow_tok)  = ls_enh_eimp_ow-scan->tokens[ ls_ow_stmt-from + 1 ].
                  IF ls_ow_tok-str = lv_iow_name OR ls_ow_tok-str CP |IOW_*~{ lv_cm_method }|.
                    lv_in_iow = abap_true. lv_iow_first = ls_ow_kw-line.
                    INSERT |* OVERWRITTEN BY ENHANCEMENT: | && ls_cm_eb-enh_name INTO lt_cm_src INDEX 1.
                    INSERT |* | && ls_enh_eimp_ow-source_tab[ ls_ow_kw-line ] INTO lt_cm_src INDEX 2.
                    LOOP AT lt_virt_kw ASSIGNING FIELD-SYMBOL(<vkw_ow>).
                      <vkw_ow>-v_line = <vkw_ow>-v_line + 2.
                    ENDLOOP.
                  ELSE.
                    lv_in_iow = abap_false.
                  ENDIF.
                ELSEIF ls_ow_kw-name = 'ENDMETHOD' AND lv_in_iow = abap_true.
                  lv_iow_last = ls_ow_kw-line. EXIT.
                ENDIF.
              ENDLOOP.
              IF lv_iow_first > 0 AND lv_iow_last > lv_iow_first.
                DATA lv_iow_idx TYPE i.
                lv_iow_idx = lv_iow_first.
                WHILE lv_iow_idx <= lv_iow_last.
                  DATA(lv_iow_src_line) = ls_enh_eimp_ow-source_tab[ lv_iow_idx ].
                  IF lv_iow_idx = lv_iow_first OR lv_iow_idx = lv_iow_last.
                    APPEND |* | && lv_iow_src_line TO lt_cm_src.
                  ELSE.
                    APPEND lv_iow_src_line TO lt_cm_src.
                  ENDIF.
                  LOOP AT ls_enh_eimp_ow-t_keywords INTO DATA(ls_iow_kw2) WHERE line = lv_iow_idx.
                    DATA(ls_iow_vkw)   = ls_iow_kw2.
                    ls_iow_vkw-include = lv_enh_eimp_ow.
                    ls_iow_vkw-v_line  = lines( lt_cm_src ).
                    APPEND ls_iow_vkw TO lt_virt_kw.
                  ENDLOOP.
                  lv_iow_idx = lv_iow_idx + 1.
                ENDWHILE.
              ENDIF.
            ENDIF.
            CONTINUE.
          ENDIF.
          DATA(lv_enh_eimp2) = ls_cm_eb-enh_include.
          READ TABLE mo_viewer->mo_window->ms_sources-tt_progs
            WITH KEY include = lv_enh_eimp2 TRANSPORTING NO FIELDS.
          IF sy-subrc <> 0.
            ZCL_ACE_PARSER=>parse(
              EXPORTING i_program = CONV #( lv_enh_eimp2 ) i_include = CONV #( lv_enh_eimp2 )
              CHANGING cs_source = mo_viewer->mo_window->ms_sources ).
          ENDIF.
          READ TABLE mo_viewer->mo_window->ms_sources-tt_progs
            WITH KEY include = lv_enh_eimp2 INTO DATA(ls_enh_eimp2).
          CHECK sy-subrc = 0.
          DATA(lv_impl_pfx2) = COND string(
            WHEN ls_cm_eb-position = 'BEGIN' THEN 'IPR_' ELSE 'IPO_' ).
          DATA(lv_impl_nm2) = lv_impl_pfx2 && ls_cm_eb-enh_name && '~' && lv_cm_method.
          DATA: lv_in_eb2 TYPE boolean, lt_eb2_lines TYPE sci_include,
                lt_eb2_kw TYPE ZCL_ACE=>tt_kword.
          DATA lv_eb2_first TYPE i.
          DATA lv_eb2_last  TYPE i.
          CLEAR: lv_in_eb2, lt_eb2_lines, lt_eb2_kw, lv_eb2_first, lv_eb2_last.
          LOOP AT ls_enh_eimp2-t_keywords INTO DATA(ls_ek2).
            IF ls_ek2-name = 'METHOD'.
              DATA(ls_ek2_stmt) = ls_enh_eimp2-scan->statements[ ls_ek2-index ].
              DATA(ls_ek2_tok)  = ls_enh_eimp2-scan->tokens[ ls_ek2_stmt-from + 1 ].
              IF ls_ek2_tok-str = lv_impl_nm2.
                lv_in_eb2 = abap_true. lv_eb2_first = ls_ek2-line.
              ELSE.
                lv_in_eb2 = abap_false.
              ENDIF.
              CONTINUE.
            ENDIF.
            IF ls_ek2-name = 'ENDMETHOD' AND lv_in_eb2 = abap_true.
              lv_eb2_last = ls_ek2-line. CLEAR lv_in_eb2.
            ENDIF.
          ENDLOOP.
          IF lv_eb2_first > 0 AND lv_eb2_last > lv_eb2_first.
            DATA lv_eb2_idx TYPE i.
            lv_eb2_idx = lv_eb2_first.
            WHILE lv_eb2_idx <= lv_eb2_last.
              DATA(lv_eb2_src) = ls_enh_eimp2-source_tab[ lv_eb2_idx ].
              IF lv_eb2_idx = lv_eb2_first OR lv_eb2_idx = lv_eb2_last.
                APPEND |* | && lv_eb2_src TO lt_eb2_lines.
              ELSE.
                APPEND lv_eb2_src TO lt_eb2_lines.
              ENDIF.
              LOOP AT ls_enh_eimp2-t_keywords INTO DATA(ls_ek2_kw) WHERE line = lv_eb2_idx.
                DATA(ls_eb2_vkw)   = ls_ek2_kw.
                ls_eb2_vkw-include = lv_enh_eimp2.
                ls_eb2_vkw-v_line  = lv_eb2_idx - lv_eb2_first + 1.
                APPEND ls_eb2_vkw TO lt_eb2_kw.
              ENDLOOP.
              lv_eb2_idx = lv_eb2_idx + 1.
            ENDWHILE.
          ENDIF.
          IF lt_eb2_lines IS NOT INITIAL.
            IF ls_cm_eb-position = 'BEGIN'.
              APPEND LINES OF lt_eb2_lines TO lt_cm_pre.
              APPEND LINES OF lt_eb2_kw    TO lt_cm_pre_kw.
            ELSE.
              APPEND LINES OF lt_eb2_lines TO lt_cm_post.
              APPEND LINES OF lt_eb2_kw    TO lt_cm_post_kw.
            ENDIF.
          ENDIF.
        ENDLOOP.
        IF lt_cm_pre IS NOT INITIAL.
          DATA(lv_cm_ins) = 2.
          DATA(lv_pre_seq) = 0.
          LOOP AT lt_cm_pre INTO DATA(lv_p).
            INSERT lv_p INTO lt_cm_src INDEX lv_cm_ins.
            LOOP AT lt_virt_kw ASSIGNING FIELD-SYMBOL(<vkw_s>) WHERE v_line >= lv_cm_ins.
              <vkw_s>-v_line = <vkw_s>-v_line + 1.
            ENDLOOP.
            lv_pre_seq = lv_pre_seq + 1.
            LOOP AT lt_cm_pre_kw ASSIGNING FIELD-SYMBOL(<pkw>) WHERE v_line = lv_pre_seq.
              DATA(ls_pkw_ins)  = <pkw>.
              ls_pkw_ins-v_line = lv_cm_ins.
              APPEND ls_pkw_ins TO lt_virt_kw.
            ENDLOOP.
            lv_cm_ins = lv_cm_ins + 1.
          ENDLOOP.
        ENDIF.
        IF lt_cm_post IS NOT INITIAL.
          DATA(lv_cm_post_idx) = lines( lt_cm_src ).
          DATA(lv_post_seq) = 0.
          LOOP AT lt_cm_post INTO DATA(lv_pp).
            INSERT lv_pp INTO lt_cm_src INDEX lv_cm_post_idx.
            LOOP AT lt_virt_kw ASSIGNING FIELD-SYMBOL(<vkw_p>) WHERE v_line >= lv_cm_post_idx.
              <vkw_p>-v_line = <vkw_p>-v_line + 1.
            ENDLOOP.
            lv_post_seq = lv_post_seq + 1.
            LOOP AT lt_cm_post_kw ASSIGNING FIELD-SYMBOL(<pokw>) WHERE v_line = lv_post_seq.
              DATA(ls_pokw_ins)  = <pokw>.
              ls_pokw_ins-v_line = lv_cm_post_idx.
              APPEND ls_pokw_ins TO lt_virt_kw.
            ENDLOOP.
            lv_cm_post_idx = lv_cm_post_idx + 1.
          ENDLOOP.
        ENDIF.
        DELETE mo_viewer->mo_window->ms_sources-tt_progs WHERE include = 'VIRTUAL'.
        APPEND INITIAL LINE TO mo_viewer->mo_window->ms_sources-tt_progs
          ASSIGNING FIELD-SYMBOL(<virt_prog>).
        <virt_prog>-program    = mo_viewer->mo_window->m_prg-program.
        <virt_prog>-include    = 'VIRTUAL'.
        <virt_prog>-source_tab = lt_cm_src.
        <virt_prog>-t_keywords = lt_virt_kw.
        <virt_prog>-selected   = abap_true.
        LOOP AT mo_viewer->mo_window->ms_sources-tt_progs ASSIGNING FIELD-SYMBOL(<prog_cm>).
          IF <prog_cm>-include <> 'VIRTUAL'. CLEAR <prog_cm>-selected. ENDIF.
        ENDLOOP.
        mo_viewer->mo_window->m_prg-include = 'VIRTUAL'.
        mo_viewer->mo_window->set_program( 'VIRTUAL' ).
        mo_viewer->mo_window->set_program_line( 1 ).
        READ TABLE mo_viewer->mo_window->ms_sources-tt_calls_line
          WITH KEY include = lv_cm_include eventname = lv_cm_method eventtype = 'METHOD'
          INTO DATA(ls_cm_cl).
        mo_viewer->mo_window->ms_code_context = VALUE #(
          evtype = 'METHOD'
          evname = lv_cm_method
          class  = ls_cm_cl-class ).
        RETURN.
      ENDIF.
    ENDIF.
    READ TABLE mo_viewer->mo_window->ms_sources-tt_calls_line
      WITH KEY include = lv_cm_include eventname = lv_cm_method eventtype = 'METHOD'
      INTO DATA(ls_sel_cl).
    mo_viewer->mo_window->ms_code_context = VALUE #(
      evtype = 'METHOD'
      evname = lv_cm_method
      class  = ls_sel_cl-class ).
    mo_viewer->mo_window->set_program( lv_cm_include ).
    mo_viewer->mo_window->set_program_line( lv_cm_value ).
  endmethod.


  method DBLCLK_FORM_ENH.
    DATA(lv_enh_include_f) = CONV program( i_param ).
    DATA(lv_form_enh_id)   = CONV i( i_enh_id ).
    READ TABLE mo_viewer->mo_window->ms_sources-tt_progs
      WITH KEY include = lv_enh_include_f TRANSPORTING NO FIELDS.
    IF sy-subrc <> 0.
      ZCL_ACE_PARSER=>parse(
        EXPORTING i_program = CONV #( lv_enh_include_f ) i_include = CONV #( lv_enh_include_f )
        CHANGING cs_source = mo_viewer->mo_window->ms_sources ).
    ENDIF.
    READ TABLE mo_viewer->mo_window->ms_sources-tt_progs
      WITH KEY include = lv_enh_include_f INTO DATA(ls_form_enh_prog).
    IF sy-subrc = 0.
      DATA lt_form_virt_src  TYPE sci_include.
      DATA lt_form_virt_kw   TYPE ZCL_ACE=>tt_kword.
      DATA lv_in_enh_block   TYPE boolean.
      DATA lv_enh_start_line TYPE i.
      DATA lv_enh_end_line   TYPE i.
      CLEAR: lv_in_enh_block, lv_enh_start_line, lv_enh_end_line.
      LOOP AT ls_form_enh_prog-t_keywords INTO DATA(ls_fe_kw).
        IF ls_fe_kw-name = 'ENHANCEMENT'.
          READ TABLE ls_form_enh_prog-scan->statements INDEX ls_fe_kw-index INTO DATA(ls_fe_stmt).
          READ TABLE ls_form_enh_prog-scan->tokens INDEX ls_fe_stmt-from + 1 INTO DATA(ls_fe_tok).
          IF CONV i( ls_fe_tok-str ) = lv_form_enh_id.
            lv_in_enh_block = abap_true. lv_enh_start_line = ls_fe_kw-line.
          ELSE.
            lv_in_enh_block = abap_false.
          ENDIF.
          CONTINUE.
        ENDIF.
        IF ls_fe_kw-name = 'ENDENHANCEMENT' AND lv_in_enh_block = abap_true.
          lv_enh_end_line = ls_fe_kw-line. CLEAR lv_in_enh_block. CONTINUE.
        ENDIF.
      ENDLOOP.
      IF lv_enh_start_line > 0 AND lv_enh_end_line > 0.
        LOOP AT ls_form_enh_prog-source_tab INTO DATA(lv_fe_src_line)
          FROM lv_enh_start_line TO lv_enh_end_line.
          APPEND lv_fe_src_line TO lt_form_virt_src.
          DATA(lv_fe_vrow) = lines( lt_form_virt_src ).
          DATA(lv_fe_real) = lv_enh_start_line + lv_fe_vrow - 1.
          LOOP AT ls_form_enh_prog-t_keywords INTO DATA(ls_fe_vkw) WHERE line = lv_fe_real.
            DATA(ls_fe_out_kw)   = ls_fe_vkw.
            ls_fe_out_kw-include = lv_enh_include_f.
            ls_fe_out_kw-v_line  = lv_fe_vrow.
            APPEND ls_fe_out_kw TO lt_form_virt_kw.
          ENDLOOP.
        ENDLOOP.
      ENDIF.
      DELETE mo_viewer->mo_window->ms_sources-tt_progs WHERE include = 'VIRTUAL'.
      APPEND INITIAL LINE TO mo_viewer->mo_window->ms_sources-tt_progs ASSIGNING FIELD-SYMBOL(<virt_f>).
      <virt_f>-program    = mo_viewer->mo_window->m_prg-program.
      <virt_f>-include    = 'VIRTUAL'.
      <virt_f>-source_tab = lt_form_virt_src.
      <virt_f>-t_keywords = lt_form_virt_kw.
      <virt_f>-selected   = abap_true.
      LOOP AT mo_viewer->mo_window->ms_sources-tt_progs ASSIGNING FIELD-SYMBOL(<prog_f>).
        IF <prog_f>-include <> 'VIRTUAL'. CLEAR <prog_f>-selected. ENDIF.
      ENDLOOP.
      mo_viewer->mo_window->m_prg-include = 'VIRTUAL'.
      mo_viewer->mo_window->set_program( 'VIRTUAL' ).
      mo_viewer->mo_window->set_program_line( 1 ).
    ENDIF.
  endmethod.


  method DBLCLK_METHOD_ENH.
    DATA(lv_eimp_include) = CONV program( i_param ).
    DATA(lv_eimp_method)  = CONV string( i_ev_name ).
    READ TABLE mo_viewer->mo_window->ms_sources-tt_progs
      WITH KEY include = lv_eimp_include TRANSPORTING NO FIELDS.
    IF sy-subrc <> 0.
      ZCL_ACE_PARSER=>parse(
        EXPORTING i_program = CONV #( lv_eimp_include ) i_include = CONV #( lv_eimp_include )
        CHANGING cs_source = mo_viewer->mo_window->ms_sources ).
    ENDIF.
    READ TABLE mo_viewer->mo_window->ms_sources-tt_progs
      WITH KEY include = lv_eimp_include INTO DATA(ls_eimp_prog).
    IF sy-subrc = 0.
      DATA(lv_enh_pos)     = CONV string( i_value ).
      DATA(lv_impl_prefix) = COND string(
        WHEN lv_enh_pos = 'BEGIN'     AND i_ev_type = 'METHOD' THEN 'IPR_'
        WHEN lv_enh_pos = 'END'       AND i_ev_type = 'METHOD' THEN 'IPO_'
        WHEN lv_enh_pos = 'OVERWRITE' AND i_ev_type = 'METHOD' THEN 'IOW_'
        WHEN lv_enh_pos = 'BEGIN'     AND i_ev_type = 'FORM'   THEN 'IPF_'
        WHEN lv_enh_pos = 'END'       AND i_ev_type = 'FORM'   THEN 'IPF_'
        ELSE '' ).
      DATA(lv_cp_pattern) = COND string(
        WHEN lv_impl_prefix IS NOT INITIAL THEN lv_impl_prefix && |*~{ lv_eimp_method }|
        ELSE |*~| && lv_eimp_method ).
      DATA(lv_meth_line) = 0.
      DATA(lv_endm_line) = 0.
      LOOP AT ls_eimp_prog-t_keywords INTO DATA(ls_eimp_kw) WHERE name = 'METHOD'.
        DATA(ls_eimp_stmt) = ls_eimp_prog-scan->statements[ ls_eimp_kw-index ].
        DATA(ls_eimp_tok)  = ls_eimp_prog-scan->tokens[ ls_eimp_stmt-from + 1 ].
        IF ls_eimp_tok-str CP lv_cp_pattern. lv_meth_line = ls_eimp_kw-line. EXIT. ENDIF.
      ENDLOOP.
      IF lv_meth_line > 0.
        LOOP AT ls_eimp_prog-t_keywords INTO DATA(ls_eimp_kw2)
          WHERE name = 'ENDMETHOD' AND line > lv_meth_line.
          lv_endm_line = ls_eimp_kw2-line. EXIT.
        ENDLOOP.
        IF lv_endm_line > 0.
          DATA lt_meth_src TYPE sci_include.
          DATA lt_meth_kw  TYPE ZCL_ACE=>tt_kword.
          LOOP AT ls_eimp_prog-source_tab INTO DATA(lv_src_line)
            FROM lv_meth_line TO lv_endm_line.
            APPEND lv_src_line TO lt_meth_src.
            DATA(lv_meth_vrow) = lines( lt_meth_src ).
            DATA(lv_meth_real) = lv_meth_line + lv_meth_vrow - 1.
            LOOP AT ls_eimp_prog-t_keywords INTO DATA(ls_meth_kw) WHERE line = lv_meth_real.
              DATA(ls_meth_vkw)   = ls_meth_kw.
              ls_meth_vkw-include = lv_eimp_include.
              ls_meth_vkw-v_line  = lv_meth_vrow.
              APPEND ls_meth_vkw TO lt_meth_kw.
            ENDLOOP.
          ENDLOOP.
          DELETE mo_viewer->mo_window->ms_sources-tt_progs WHERE include = 'VIRTUAL'.
          APPEND INITIAL LINE TO mo_viewer->mo_window->ms_sources-tt_progs ASSIGNING FIELD-SYMBOL(<virt_e>).
          <virt_e>-program    = mo_viewer->mo_window->m_prg-program.
          <virt_e>-include    = 'VIRTUAL'.
          <virt_e>-source_tab = lt_meth_src.
          <virt_e>-t_keywords = lt_meth_kw.
          <virt_e>-selected   = abap_true.
          LOOP AT mo_viewer->mo_window->ms_sources-tt_progs ASSIGNING FIELD-SYMBOL(<prog_e>).
            IF <prog_e>-include <> 'VIRTUAL'. CLEAR <prog_e>-selected. ENDIF.
          ENDLOOP.
          mo_viewer->mo_window->m_prg-include = 'VIRTUAL'.
          mo_viewer->mo_window->set_program( 'VIRTUAL' ).
          mo_viewer->mo_window->set_program_line( 1 ).
          RETURN.
        ENDIF.
      ENDIF.
      mo_viewer->mo_window->set_program( CONV #( lv_eimp_include ) ).
      mo_viewer->mo_window->set_program_line( '1' ).
    ENDIF.
  endmethod.


  method DBLCLK_VAR_LEAF.
    IF i_include IS NOT INITIAL.
      mo_viewer->mo_window->set_program( CONV #( i_include ) ).
    ENDIF.
    mo_viewer->mo_window->set_program_line( CONV #( i_value ) ).
    DATA(lv_var_name) = CONV string( i_var_name ).
    IF lv_var_name IS NOT INITIAL.
      READ TABLE mo_viewer->mt_selected_var WITH KEY name = lv_var_name
        class = i_class eventtype = i_ev_type eventname = i_ev_name
        TRANSPORTING NO FIELDS.
      IF sy-subrc = 0.
        DELETE mo_viewer->mt_selected_var WHERE name = lv_var_name
          AND class = i_class AND eventtype = i_ev_type AND eventname = i_ev_name.
        io_node->set_row_style( if_salv_c_tree_style=>default ).
      ELSE.
        io_node->set_row_style( if_salv_c_tree_style=>emphasized_b ).
        APPEND INITIAL LINE TO mo_viewer->mt_selected_var ASSIGNING FIELD-SYMBOL(<sel>).
        <sel>-name      = lv_var_name.
        <sel>-class     = i_class.
        <sel>-eventtype = i_ev_type.
        <sel>-eventname = i_ev_name.
        <sel>-i_sel     = abap_true.
      ENDIF.
      mo_viewer->mo_window->update_calc_filter( ).
    ENDIF.
  endmethod.


METHOD hndl_expand_empty.
    DATA(o_node) = mo_tree->get_nodes( )->get_node( node_key ).
    DATA r_row TYPE REF TO data.
    r_row = o_node->get_data_row( ).
    ASSIGN r_row->* TO FIELD-SYMBOL(<row>).
    ASSIGN COMPONENT 'PARAM'   OF STRUCTURE <row> TO FIELD-SYMBOL(<param>).
    ASSIGN COMPONENT 'PROGRAM' OF STRUCTURE <row> TO FIELD-SYMBOL(<program>).
    ASSIGN COMPONENT 'KIND'    OF STRUCTURE <row> TO FIELD-SYMBOL(<kind>).
    ASSIGN COMPONENT 'EV_TYPE' OF STRUCTURE <row> TO FIELD-SYMBOL(<ev_type>).
    ASSIGN COMPONENT 'EV_NAME' OF STRUCTURE <row> TO FIELD-SYMBOL(<ev_name>).
    ASSIGN COMPONENT 'INCLUDE' OF STRUCTURE <row> TO FIELD-SYMBOL(<include>).

    " kind='M', ev_type='METHOD', no param — lazy-load local vars for a method node
    IF <kind> = 'M' AND <ev_type> = 'METHOD' AND <param> IS INITIAL AND <ev_name> IS NOT INITIAL.
      DATA(lv_inc) = CONV program( <include> ).
      DATA(lv_mth) = CONV string( <ev_name> ).
      READ TABLE mo_viewer->mo_window->ms_sources-tt_calls_line
        WITH KEY include = lv_inc eventtype = 'METHOD' eventname = lv_mth INTO DATA(ls_cl).
      CHECK sy-subrc = 0.
      zcl_ace_source_parser=>parse_call(
        i_index = ls_cl-index i_e_name = lv_mth i_e_type = 'METHOD'
        i_class = ls_cl-class i_program = ls_cl-program i_include = lv_inc
        i_stack = 0 i_no_steps = abap_true io_walk = mo_viewer->mo_window ).
      DATA lv_vcnt TYPE i.
      LOOP AT mo_viewer->mo_window->ms_sources-t_vars TRANSPORTING NO FIELDS
        WHERE program = ls_cl-program AND class = ls_cl-class
          AND eventtype = 'METHOD' AND eventname = lv_mth.
        lv_vcnt += 1.
      ENDLOOP.
      CHECK lv_vcnt > 0.
      DATA(lv_vnode) = add_node(
        i_name = |Local vars ({ lv_vcnt })| i_icon = CONV #( icon_folder ) i_rel = node_key
        i_tree = VALUE #( program = ls_cl-program include = lv_inc ev_type = 'VARS'
                          ev_name = lv_mth param = |VARS:{ ls_cl-class }:{ lv_mth }| ) ).
      expand_add_lazy( lv_vnode ).
      TRY. mo_tree->get_nodes( )->get_node( node_key )->expand( ). CATCH cx_root. ENDTRY.
      RETURN.
    ENDIF.

    CHECK <param> IS NOT INITIAL.
    DATA(lv_param) = CONV string( <param> ).
    DATA(lv_prog)  = CONV string( <program> ).
    DATA(lv_len)   = strlen( lv_param ).

    " Lazy-load a package object: parse it and build its subtree under this node
    IF lv_len > 7 AND substring( val = lv_param len = 7 ) = 'PKGOBJ:'.
      load_package_object( i_node_key = node_key
                           i_prog     = CONV #( substring( val = lv_param off = 7 ) ) ).
      RETURN.
    ENDIF.

    IF lv_len >= 5 AND substring( val = lv_param len = 5 ) = 'VARS:'.
      SPLIT lv_param AT ':' INTO DATA(lv_pfx) DATA(lv_class) DATA(lv_meth).
      expand_vars_method( i_node_key = node_key i_class = lv_class i_method = lv_meth i_program = lv_prog ).
      RETURN.
    ENDIF.

    IF lv_len > 10 AND substring( val = lv_param len = 10 ) = 'INTF_VARS:'.
      expand_intf_vars( i_node_key = node_key i_intf_name = substring( val = lv_param off = 10 ) ).
      RETURN.
    ENDIF.

    IF lv_len > 10 AND substring( val = lv_param len = 10 ) = 'LVARS:FORM'.
      SPLIT lv_param AT ':' INTO DATA(lv_lv_pfx) DATA(lv_lv_type) DATA(lv_lv_form).
      expand_lvars_form( i_node_key = node_key i_form = lv_lv_form i_program = lv_prog ).
      RETURN.
    ENDIF.

    IF lv_len >= 5 AND substring( val = lv_param len = 5 ) = 'ATTR:'.
      expand_attr( i_node_key = node_key i_class = substring( val = lv_param off = 5 ) ).
      RETURN.
    ENDIF.

    IF lv_len > 6 AND substring( val = lv_param len = 6 ) = 'INCLS:'.
      expand_incls( i_node_key = node_key i_main_prog = CONV #( substring( val = lv_param off = 6 ) ) ).
      RETURN.
    ENDIF.

    IF lv_param = 'GVARS:'.
      expand_gvars( i_node_key = node_key i_program = lv_prog ).
      RETURN.
    ENDIF.

    IF lv_len > 6 AND substring( val = lv_param len = 6 ) = 'FORMS:'.
      expand_forms( i_node_key = node_key i_prog = substring( val = lv_param off = 6 ) ).
      RETURN.
    ENDIF.

    IF lv_len > 5 AND substring( val = lv_param len = 5 ) = 'MODS:'.
      expand_mods( i_node_key = node_key i_prog = substring( val = lv_param off = 5 ) ).
      RETURN.
    ENDIF.

    IF lv_len > 9 AND substring( val = lv_param len = 9 ) = 'LCLASSES:'.
      expand_lclasses( i_node_key = node_key i_prog = substring( val = lv_param off = 9 ) ).
      RETURN.
    ENDIF.

    IF lv_len > 7 AND substring( val = lv_param len = 7 ) = 'LINTFS:'.
      expand_lintfs( i_node_key = node_key i_prog = substring( val = lv_param off = 7 ) ).
      RETURN.
    ENDIF.

    IF lv_len > 5 AND substring( val = lv_param len = 5 ) = 'SECT:'.
      DATA(lv_sect_rest) = substring( val = lv_param off = 5 ).
      SPLIT lv_sect_rest AT ':' INTO DATA(lv_sect_class) DATA(lv_sect_key).
      expand_sect( i_node_key = node_key i_class = lv_sect_class i_section = lv_sect_key ).
      RETURN.
    ENDIF.

    IF lv_len > 5 AND substring( val = lv_param len = 5 ) = 'INTF:'.
      expand_intf( i_node_key = node_key i_intf = substring( val = lv_param off = 5 ) ).
      RETURN.
    ENDIF.

    IF lv_len > 6 AND substring( val = lv_param len = 6 ) = 'CLASS:'.
      expand_class( i_node_key = node_key i_class = substring( val = lv_param off = 6 ) ).
      RETURN.
    ENDIF.
  ENDMETHOD.


  method HNDL_USER_COMMAND.

      CONSTANTS: c_mask TYPE x VALUE '01'.

      cl_gui_cfw=>set_new_ok_code( 'DUMMY' ).

      CASE e_salv_function.

        WHEN 'NAV_BACK'.
          CHECK mo_viewer->mo_window->mv_nav_idx > 1.
          mo_viewer->mo_window->mv_nav_idx = mo_viewer->mo_window->mv_nav_idx - 1.
          DATA(ls_back) = mo_viewer->mo_window->mt_nav_history[ mo_viewer->mo_window->mv_nav_idx ].
          IF ls_back-include <> mo_viewer->mo_window->m_prg-include.
            mo_viewer->mo_window->m_prg-include = ls_back-include.
            mo_viewer->mo_window->mv_nav_silent = abap_true.
            mo_viewer->mo_window->set_program( ls_back-include ).
          ENDIF.
          mo_viewer->mo_window->mv_nav_silent = abap_true.
          mo_viewer->mo_window->set_program_line( ls_back-line ).
          mo_viewer->mo_window->set_nav_caption( ls_back-include ).

        WHEN 'NAV_FORWARD'.
          CHECK mo_viewer->mo_window->mv_nav_idx < lines( mo_viewer->mo_window->mt_nav_history ).
          mo_viewer->mo_window->mv_nav_idx = mo_viewer->mo_window->mv_nav_idx + 1.
          DATA(ls_fwd) = mo_viewer->mo_window->mt_nav_history[ mo_viewer->mo_window->mv_nav_idx ].
          IF ls_fwd-include <> mo_viewer->mo_window->m_prg-include.
            mo_viewer->mo_window->m_prg-include = ls_fwd-include.
            mo_viewer->mo_window->mv_nav_silent = abap_true.
            mo_viewer->mo_window->set_program( ls_fwd-include ).
          ENDIF.
          mo_viewer->mo_window->mv_nav_silent = abap_true.
          mo_viewer->mo_window->set_program_line( ls_fwd-line ).
          mo_viewer->mo_window->set_nav_caption( ls_fwd-include ).

        WHEN 'REFRESH'.
          mo_viewer->mo_tree_local->display( ).
          RETURN.

      ENDCASE.

  endmethod.


METHOD expand_add_lazy.
    APPEND i_node_key TO mt_lazy_nodes.
    TRY.
        mo_tree->get_nodes( )->get_node( i_node_key )->set_expander( abap_true ).
      CATCH cx_root.
    ENDTRY.
  ENDMETHOD.


METHOD load_package_object.
    " Parse a package object and build its subtree under the given node (once).
    mo_viewer->mo_window->m_prg-program = i_prog.
    mo_viewer->mo_window->m_prg-include = i_prog.
    mo_viewer->mo_window->set_program( CONV #( i_prog ) ).

    " Class pool main include is just a skeleton of includes — show the
    " public section instead when it is known after parsing
    DATA(lv_prog_str) = CONV string( i_prog ).
    IF strlen( lv_prog_str ) >= 32 AND substring( val = lv_prog_str off = 30 len = 2 ) = 'CP'.
      DATA(lv_pubsec) = CONV program( substring( val = lv_prog_str len = 30 ) && 'CU' ).
      READ TABLE mo_viewer->mo_window->ms_sources-tt_sections
        WITH KEY include = lv_pubsec TRANSPORTING NO FIELDS.
      IF sy-subrc = 0.
        mo_viewer->mo_window->set_program( lv_pubsec ).
      ENDIF.
    ENDIF.

    DATA(o_node) = mo_tree->get_nodes( )->get_node( i_node_key ).

    " Already loaded? just show the source, do not rebuild the subtree
    DATA lv_has_child TYPE abap_bool.
    TRY.
        IF o_node->get_first_child( ) IS BOUND. lv_has_child = abap_true. ENDIF.
      CATCH cx_root.
    ENDTRY.
    IF lv_has_child = abap_true. RETURN. ENDIF.

    NEW zcl_ace_tree_builder(
      io_window = mo_viewer->mo_window
      io_tree   = me )->build_object_subtree(
        i_root_key = i_node_key
        i_program  = i_prog ).

    LOOP AT mt_lazy_nodes INTO DATA(lv_lz).
      TRY.
          mo_tree->get_nodes( )->get_node( lv_lz )->set_expander( abap_true ).
        CATCH cx_root.
      ENDTRY.
    ENDLOOP.
    TRY.
        o_node->expand( ).
      CATCH cx_root.
    ENDTRY.
  ENDMETHOD.


METHOD expand_attr.
    READ TABLE mo_viewer->mo_window->ms_sources-tt_calls_line
      WITH KEY class = i_class eventtype = 'METHOD' INTO DATA(ls_cl).
    CHECK sy-subrc = 0.
    LOOP AT mo_viewer->mo_window->ms_sources-t_vars INTO DATA(lv_v)
      WHERE program = ls_cl-program AND class = i_class AND eventname IS INITIAL.
      add_node( i_name = lv_v-name i_icon = lv_v-icon i_rel = i_node_key
                i_tree = VALUE #( value = lv_v-line include = lv_v-include var_name = lv_v-name ) ).
    ENDLOOP.
  ENDMETHOD.


METHOD expand_class.
    READ TABLE mo_viewer->mo_window->ms_sources-tt_class_defs WITH KEY class = i_class INTO DATA(ls_cd).
    DATA(lv_is_intf) = COND abap_bool( WHEN sy-subrc = 0 AND ls_cd-is_intf = abap_true THEN abap_true ).

    IF lv_is_intf = abap_true.
      DATA lv_cnt TYPE i.
      LOOP AT mo_viewer->mo_window->ms_sources-t_vars TRANSPORTING NO FIELDS
        WHERE class = i_class AND eventname IS INITIAL.
        lv_cnt += 1.
      ENDLOOP.
      IF lv_cnt > 0.
        DATA(lv_memb) = add_node(
          i_name = |Members ({ lv_cnt })| i_icon = CONV #( icon_header ) i_rel = i_node_key
          i_tree = VALUE #( param = |INTF_VARS:{ i_class }| ) ).
        expand_add_lazy( lv_memb ).
      ENDIF.
    ELSE.
      " PUBLIC / PROTECTED / PRIVATE sections
      DATA(lv_sec_labels) = VALUE string_table(
        ( `Public Section` ) ( `Protected Section` ) ( `Private Section` ) ).
      DATA(lv_sec_keys) = VALUE string_table(
        ( `PUBLIC` ) ( `PROTECTED` ) ( `PRIVATE` ) ).
      DATA(lv_si) = 0.
      LOOP AT lv_sec_keys INTO DATA(lv_sec_key).
        lv_si += 1.
        READ TABLE mo_viewer->mo_window->ms_sources-tt_sections
          WITH KEY class = i_class section = lv_sec_key INTO DATA(ls_sec).
        IF sy-subrc = 0.
          add_node(
            i_name = lv_sec_labels[ lv_si ] i_icon = CONV #( icon_open_folder ) i_rel = i_node_key
            i_tree = VALUE #( kind = 'M' include = ls_sec-include value = ls_sec-line ) ).
        ENDIF.
      ENDLOOP.
    ENDIF.

    " Methods
    LOOP AT mo_viewer->mo_window->ms_sources-tt_calls_line INTO DATA(lv_m)
      WHERE class = i_class AND eventtype = 'METHOD'.
      READ TABLE mo_viewer->mo_window->ms_sources-tt_progs WITH KEY include = lv_m-include INTO DATA(lv_prog).
      READ TABLE lv_prog-t_keywords WITH KEY index = lv_m-index INTO DATA(lv_kw).
      DATA(lv_micon) = COND salv_de_tree_image(
        WHEN lv_is_intf = abap_true OR lv_m-is_intf = abap_true THEN CONV #( icon_oo_inst_method )
        WHEN lv_m-redefined = abap_false THEN
          COND #( WHEN lv_m-meth_type = 0 OR lv_m-meth_type = 1 THEN CONV #( icon_led_green )
                  WHEN lv_m-meth_type = 2                         THEN CONV #( icon_led_yellow )
                  WHEN lv_m-meth_type = 3                         THEN CONV #( icon_led_red )
                  WHEN lv_m-eventname = 'CONSTRUCTOR'             THEN CONV #( icon_tools )
                  ELSE                                                 CONV #( icon_led_green ) )
        ELSE CONV #( icon_oo_overwrite ) ).
      DATA(lv_mnode) = add_node(
        i_name = lv_m-eventname i_icon = lv_micon i_rel = i_node_key
        i_tree = VALUE #( kind = 'M' value = lv_kw-v_line include = lv_m-include
                          program = lv_m-program ev_type = lv_m-eventtype ev_name = lv_m-eventname ) ).
      LOOP AT mo_viewer->mo_window->ms_sources-t_params INTO DATA(lv_p)
        WHERE class = i_class AND event = 'METHOD' AND name = lv_m-eventname AND param IS NOT INITIAL.
        DATA(lv_picon) = COND salv_de_tree_image(
          WHEN lv_p-type = 'I' THEN CONV #( icon_parameter_import )
          ELSE                      CONV #( icon_parameter_export ) ).
        add_node( i_name = lv_p-param i_icon = lv_picon i_rel = lv_mnode
                  i_tree = VALUE #( value = lv_p-line include = lv_p-include var_name = lv_p-param
                                    program = lv_m-program class = i_class ev_type = 'METHOD' ev_name = lv_m-eventname ) ).
      ENDLOOP.
      IF lv_m-include IS NOT INITIAL.
        READ TABLE mo_viewer->mo_window->mt_calls
          WITH KEY include = lv_m-include ev_name = lv_m-eventname class = lv_m-class
          TRANSPORTING NO FIELDS.
        IF sy-subrc <> 0.
          zcl_ace_source_parser=>parse_call(
            i_index = lv_m-index i_e_name = lv_m-eventname i_e_type = 'METHOD'
            i_class = lv_m-class i_program = lv_m-program i_include = lv_m-include
            i_stack = 0 i_no_steps = abap_true io_walk = mo_viewer->mo_window ).
        ENDIF.
      ENDIF.
      DATA lv_vcnt TYPE i.
      CLEAR lv_vcnt.
      LOOP AT mo_viewer->mo_window->ms_sources-t_vars TRANSPORTING NO FIELDS
        WHERE program = lv_m-program AND class = i_class
          AND eventtype = 'METHOD' AND eventname = lv_m-eventname.
        lv_vcnt += 1.
      ENDLOOP.
      IF lv_vcnt > 0.
        DATA(lv_vnode) = add_node(
          i_name = |Local vars ({ lv_vcnt })| i_icon = CONV #( icon_folder ) i_rel = lv_mnode
          i_tree = VALUE #( program = lv_m-program include = lv_m-include ev_type = 'VARS'
                            ev_name = lv_m-eventname param = |VARS:{ i_class }:{ lv_m-eventname }| ) ).
        expand_add_lazy( lv_vnode ).
      ENDIF.
    ENDLOOP.
  ENDMETHOD.


METHOD expand_forms.
    LOOP AT mo_viewer->mo_window->ms_sources-tt_calls_line INTO DATA(lv_fs)
      WHERE eventtype = 'FORM' AND program = i_prog.
      READ TABLE mo_viewer->mo_window->ms_sources-tt_progs WITH KEY include = lv_fs-include INTO DATA(lv_fp).
      READ TABLE lv_fp-t_keywords WITH KEY index = lv_fs-index INTO DATA(lv_fkw).
      DATA(lv_fn) = add_node(
        i_name = lv_fs-eventname i_icon = CONV #( icon_biw_info_source_ina ) i_rel = i_node_key
        i_tree = VALUE #( kind = 'M' value = lv_fkw-v_line include = lv_fs-include
                          program = lv_fs-program ev_type = lv_fs-eventtype ev_name = lv_fs-eventname ) ).
      LOOP AT mo_viewer->mo_window->ms_sources-t_params INTO DATA(lv_fprm)
        WHERE event = 'FORM' AND name = lv_fs-eventname AND param IS NOT INITIAL.
        DATA(lv_ficon) = COND salv_de_tree_image(
          WHEN lv_fprm-type = 'I' THEN CONV #( icon_parameter_import )
          WHEN lv_fprm-type = 'E' THEN CONV #( icon_parameter_export )
          ELSE                         CONV #( icon_parameter_changing ) ).
        add_node( i_name = lv_fprm-param i_icon = lv_ficon i_rel = lv_fn
                  i_tree = VALUE #( param = lv_fprm-param ) ).
      ENDLOOP.
      DATA lv_fvar_cnt TYPE i.
      CLEAR lv_fvar_cnt.
      LOOP AT mo_viewer->mo_window->ms_sources-t_vars TRANSPORTING NO FIELDS
        WHERE program = lv_fs-program AND eventtype = 'FORM' AND eventname = lv_fs-eventname.
        lv_fvar_cnt += 1.
      ENDLOOP.
      IF lv_fvar_cnt > 0.
        DATA(lv_fvn) = add_node(
          i_name = |Local vars ({ lv_fvar_cnt })| i_icon = CONV #( icon_header ) i_rel = lv_fn
          i_tree = VALUE #( param = |LVARS:FORM:{ lv_fs-eventname }| program = lv_fs-program ) ).
        expand_add_lazy( lv_fvn ).
      ENDIF.
    ENDLOOP.
  ENDMETHOD.


METHOD expand_gvars.
    LOOP AT mo_viewer->mo_window->ms_sources-t_vars INTO DATA(lv_v)
      WHERE program = i_program AND eventtype IS INITIAL AND class IS INITIAL.
      add_node( i_name = lv_v-name i_icon = lv_v-icon i_rel = i_node_key
                i_tree = VALUE #( value = lv_v-line include = lv_v-include var_name = lv_v-name ) ).
    ENDLOOP.
  ENDMETHOD.


METHOD expand_incls.
    LOOP AT mo_viewer->mo_window->ms_sources-tt_progs INTO DATA(ls_p)
      WHERE program = i_main_prog AND include <> 'VIRTUAL' AND include <> i_main_prog.
      add_node( i_name = CONV #( ls_p-include ) i_icon = CONV #( icon_document )
                i_rel  = i_node_key
                i_tree = VALUE #( kind = 'M' include = ls_p-include program = ls_p-program value = 1 ) ).
    ENDLOOP.
  ENDMETHOD.


METHOD expand_intf.
    " Members node (vars)
    DATA lv_cnt TYPE i.
    LOOP AT mo_viewer->mo_window->ms_sources-t_vars TRANSPORTING NO FIELDS
      WHERE class = i_intf AND eventname IS INITIAL.
      lv_cnt += 1.
    ENDLOOP.
    IF lv_cnt > 0.
      DATA(lv_memb) = add_node(
        i_name = |Members ({ lv_cnt })| i_icon = CONV #( icon_header ) i_rel = i_node_key
        i_tree = VALUE #( param = |INTF_VARS:{ i_intf }| ) ).
      expand_add_lazy( lv_memb ).
    ENDIF.
    " Methods
    LOOP AT mo_viewer->mo_window->ms_sources-tt_calls_line INTO DATA(lv_m)
      WHERE class = i_intf AND eventtype = 'METHOD'.
      READ TABLE mo_viewer->mo_window->ms_sources-tt_progs WITH KEY include = lv_m-include INTO DATA(lv_prog).
      READ TABLE lv_prog-t_keywords WITH KEY index = lv_m-index INTO DATA(lv_kw).
      DATA(lv_mnode) = add_node(
        i_name = lv_m-eventname i_icon = CONV #( icon_oo_inst_method ) i_rel = i_node_key
        i_tree = VALUE #( kind = 'M' value = lv_kw-v_line include = lv_m-include
                          program = lv_m-program ev_type = lv_m-eventtype ev_name = lv_m-eventname ) ).
      LOOP AT mo_viewer->mo_window->ms_sources-t_params INTO DATA(lv_p)
        WHERE class = i_intf AND event = 'METHOD' AND name = lv_m-eventname AND param IS NOT INITIAL.
        DATA(lv_picon) = COND salv_de_tree_image(
          WHEN lv_p-type = 'I' THEN CONV #( icon_parameter_import )
          ELSE                      CONV #( icon_parameter_export ) ).
        add_node( i_name = lv_p-param i_icon = lv_picon i_rel = lv_mnode
                  i_tree = VALUE #( value = lv_p-line include = lv_p-include var_name = lv_p-param
                                    ev_type = lv_m-eventtype ev_name = lv_m-eventname ) ).
      ENDLOOP.
    ENDLOOP.
  ENDMETHOD.


METHOD expand_intf_vars.
    LOOP AT mo_viewer->mo_window->ms_sources-t_vars INTO DATA(lv_v)
      WHERE class = i_intf_name AND eventname IS INITIAL.
      add_node( i_name = lv_v-name i_icon = lv_v-icon i_rel = i_node_key
                i_tree = VALUE #( value = lv_v-line include = lv_v-include var_name = lv_v-name ) ).
    ENDLOOP.
  ENDMETHOD.


METHOD expand_lclasses.
    DATA lv_splits TYPE TABLE OF string.
    SPLIT i_prog AT '=' INTO TABLE lv_splits.
    DATA(lv_main) = lv_splits[ 1 ].
    LOOP AT mo_viewer->mo_window->ms_sources-tt_class_defs INTO DATA(lv_cd)
      WHERE is_intf = abap_false AND program = i_prog AND class <> lv_main.
      DATA(lv_inc)  = COND program( WHEN lv_cd-def_include IS NOT INITIAL THEN lv_cd-def_include ELSE lv_cd-include ).
      DATA(lv_node) = add_node(
        i_name = CONV #( lv_cd-class ) i_icon = CONV #( icon_folder ) i_rel = i_node_key
        i_tree = VALUE #( kind = 'M' value = lv_cd-def_line include = lv_inc
                          program = lv_cd-program param = |CLASS:{ lv_cd-class }| ) ).
      expand_add_lazy( lv_node ).
    ENDLOOP.
  ENDMETHOD.


METHOD expand_lintfs.
    DATA lv_splits TYPE TABLE OF string.
    SPLIT i_prog AT '=' INTO TABLE lv_splits.
    DATA(lv_main) = lv_splits[ 1 ].
    LOOP AT mo_viewer->mo_window->ms_sources-tt_class_defs INTO DATA(lv_cd)
      WHERE is_intf = abap_true AND program = i_prog AND class <> lv_main.
      DATA(lv_inc)  = COND program( WHEN lv_cd-def_include IS NOT INITIAL THEN lv_cd-def_include ELSE lv_cd-include ).
      DATA(lv_node) = add_node(
        i_name = CONV #( lv_cd-class ) i_icon = CONV #( icon_oo_connection ) i_rel = i_node_key
        i_tree = VALUE #( kind = 'M' value = lv_cd-def_line include = lv_inc
                          program = lv_cd-program param = |INTF:{ lv_cd-class }| ) ).
      expand_add_lazy( lv_node ).
    ENDLOOP.
  ENDMETHOD.


METHOD expand_lvars_form.
    LOOP AT mo_viewer->mo_window->ms_sources-t_vars INTO DATA(lv_v)
      WHERE program = i_program AND eventtype = 'FORM' AND eventname = i_form.
      add_node( i_name = lv_v-name i_icon = lv_v-icon i_rel = i_node_key
                i_tree = VALUE #( value = lv_v-line include = lv_v-include var_name = lv_v-name
                                  program = i_program class = lv_v-class ev_type = 'FORM' ev_name = i_form ) ).
    ENDLOOP.
  ENDMETHOD.


METHOD expand_mods.
    LOOP AT mo_viewer->mo_window->ms_sources-tt_calls_line INTO DATA(lv_ms)
      WHERE eventtype = 'MODULE' AND program = i_prog.
      READ TABLE mo_viewer->mo_window->ms_sources-tt_progs WITH KEY include = lv_ms-include INTO DATA(lv_mp).
      READ TABLE lv_mp-t_keywords WITH KEY index = lv_ms-index INTO DATA(lv_mkw).
      add_node(
        i_name = lv_ms-eventname i_icon = CONV #( icon_biw_info_source_ina ) i_rel = i_node_key
        i_tree = VALUE #( kind = 'M' value = lv_mkw-v_line include = lv_ms-include
                          program = lv_ms-program ev_type = lv_ms-eventtype ev_name = lv_ms-eventname ) ).
    ENDLOOP.
  ENDMETHOD.


METHOD expand_sect.
    LOOP AT mo_viewer->mo_window->ms_sources-t_vars INTO DATA(lv_v)
      WHERE class = i_class AND section = i_section AND eventname IS INITIAL.
      add_node( i_name = lv_v-name i_icon = lv_v-icon i_rel = i_node_key
                i_tree = VALUE #( value = lv_v-line include = lv_v-include var_name = lv_v-name ) ).
    ENDLOOP.
  ENDMETHOD.


METHOD expand_vars_method.
    READ TABLE mo_viewer->mo_window->ms_sources-tt_calls_line
      WITH KEY class = i_class eventtype = 'METHOD' eventname = i_method
      INTO DATA(ls_cl).
    IF sy-subrc = 0.
      zcl_ace_source_parser=>parse_call(
        i_index = ls_cl-index i_e_name = i_method i_e_type = 'METHOD'
        i_class = i_class i_program = ls_cl-program i_include = ls_cl-include
        i_stack = 0 i_no_steps = abap_true io_walk = mo_viewer->mo_window ).
    ENDIF.
    LOOP AT mo_viewer->mo_window->ms_sources-t_vars INTO DATA(lv_v)
      WHERE program = i_program AND class = i_class
        AND eventtype = 'METHOD' AND eventname = i_method.
      add_node( i_name = lv_v-name i_icon = lv_v-icon i_rel = i_node_key
                i_tree = VALUE #( value = lv_v-line include = lv_v-include var_name = lv_v-name
                                  class = i_class ev_type = 'METHOD' ev_name = i_method ) ).
    ENDLOOP.
  ENDMETHOD.
ENDCLASS.
