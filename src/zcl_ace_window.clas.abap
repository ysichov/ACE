class ZCL_ACE_WINDOW definition
  public
  inheriting from ZCL_ACE_POPUP
  create public .

public section.

  " The six fields the code-flow walk works on. They are the interface's now,
  " so ZCL_ACE_SOURCE_PARSER can be handed this window or a bare
  " ZCL_ACE_WALK; the aliases keep every MO_WINDOW->MS_SOURCES in ACE
  " spelled the way it always was. MT_STEPS and M_STEP came here from
  " ZCL_ACE, which is where they used to live.
  INTERFACES zif_ace_walk .

  ALIASES ms_sources   FOR zif_ace_walk~ms_sources .
  ALIASES m_zcode      FOR zif_ace_walk~m_zcode .
  ALIASES m_hist_depth FOR zif_ace_walk~m_hist_depth .
  ALIASES mt_calls     FOR zif_ace_walk~mt_calls .
  ALIASES mt_steps     FOR zif_ace_walk~mt_steps .
  ALIASES m_step       FOR zif_ace_walk~m_step .

  " --- aliases for types moved to ZIF_ACE_PARSE_DATA ---
  TYPES ts_event       TYPE zif_ace_parse_data=>ts_event.
  TYPES tt_events      TYPE zif_ace_parse_data=>tt_events.
  TYPES ts_var         TYPE zif_ace_parse_data=>ts_var.
  TYPES tt_calculated  TYPE zif_ace_parse_data=>tt_calculated.
  TYPES tt_composed    TYPE zif_ace_parse_data=>tt_composed.
  TYPES ts_refvar      TYPE zif_ace_parse_data=>ts_refvar.
  TYPES tt_refvar      TYPE zif_ace_parse_data=>tt_refvar.
  TYPES tt_kword       TYPE zif_ace_parse_data=>tt_kword.
  TYPES tt_vars        TYPE zif_ace_parse_data=>tt_vars.
  TYPES tt_params      TYPE zif_ace_parse_data=>tt_params.
  TYPES ts_int_tabs    TYPE zif_ace_parse_data=>ts_int_tabs.
  TYPES tt_tabs        TYPE zif_ace_parse_data=>tt_tabs.
  TYPES ts_meta        TYPE zif_ace_parse_data=>ts_meta.
  TYPES tt_classes     TYPE zif_ace_parse_data=>tt_classes.
  TYPES ts_enh_block   TYPE zif_ace_parse_data=>ts_enh_block.
  TYPES tt_enh_blocks  TYPE zif_ace_parse_data=>tt_enh_blocks.
  TYPES ts_prog        TYPE zif_ace_parse_data=>ts_prog.
  TYPES tt_progs       TYPE zif_ace_parse_data=>tt_progs.
  TYPES ts_class_def   TYPE zif_ace_parse_data=>ts_class_def.
  TYPES tt_class_defs  TYPE zif_ace_parse_data=>tt_class_defs.
  TYPES ts_handler_map TYPE zif_ace_parse_data=>ts_handler_map.
  TYPES tt_handler_map TYPE zif_ace_parse_data=>tt_handler_map.

  " ts_source is now an alias for the canonical type in ZIF_ACE_PARSE_DATA
  TYPES ts_source TYPE zif_ace_parse_data=>ts_parse_data .
  types:
    BEGIN OF ts_watch,
               program TYPE string,
               line    TYPE i,
             END OF ts_watch .
  types:
    tt_watch TYPE STANDARD  TABLE OF ts_watch WITH EMPTY KEY .
  types:
    BEGIN OF ts_bpoint,
      program TYPE string,
      include TYPE string,
      line    TYPE i,
      type    TYPE char1,
      del     TYPE char1,
    END OF ts_bpoint,
    tt_bpoints TYPE STANDARD TABLE OF ts_bpoint WITH EMPTY KEY .

  data M_HISTORY type X .
  data M_VARHIST type X .
  data M_PRG type TPDA_SCR_PRG_INFO .
  data M_DEBUG_BUTTON like SY-UCOMM .

  types:
    BEGIN OF ts_nav_entry,
      include TYPE program,
      line    TYPE i,
    END OF ts_nav_entry.
  types tt_nav_history TYPE STANDARD TABLE OF ts_nav_entry WITH EMPTY KEY.

  data MT_NAV_HISTORY type TT_NAV_HISTORY.
  data MT_BPOINTS type TT_BPOINTS.
  data MV_NAV_IDX     type I value 0.
  data MV_NAV_SILENT  type BOOLEAN.
  data MO_VIEWER type ref to ZCL_ACE .
  " Fixed-height row for the main toolbar (absolute mode, like the view toolbar)
  data MO_TB_SPLITTER type ref to CL_GUI_SPLITTER_CONTAINER .
  data MO_SPLITTER_CODE type ref to CL_GUI_SPLITTER_CONTAINER .
  data MO_TOOLBAR_CONTAINER type ref to CL_GUI_CONTAINER .
  data mo_history_popup type ref to zcl_ace_popup.
  data mo_history_html type ref to cl_gui_html_viewer.
  methods open_history.
  data MO_LOCALS_CONTAINER type ref to CL_GUI_CONTAINER .
  data MO_CODE_CONTAINER type ref to CL_GUI_CONTAINER .
  data MO_EDITOR_CONTAINER type ref to CL_GUI_CONTAINER .
  data MO_CODE_VIEWER type ref to CL_GUI_ABAPEDIT .
  " --- second toolbar: Classic / HTML view of the source ---
  data MO_VIEW_SPLITTER type ref to CL_GUI_SPLITTER_CONTAINER .
  data MO_VIEW_TB_CONTAINER type ref to CL_GUI_CONTAINER .
  data MO_SRC_CONTAINER type ref to CL_GUI_CONTAINER .
  data MO_VIEW_TOOLBAR type ref to CL_GUI_TOOLBAR .
  data MO_HTML_VIEW type ref to CL_GUI_HTML_VIEWER .
  data MV_HTML_MODE type ABAP_BOOL .
  data MV_HTML_FOLDED type ABAP_BOOL .
  " Latest branch-scheme popup — the one that follows navigation
  data MO_SCHEME type ref to ZCL_ACE_MERMAID .
  " Anchor lines whose "N operations" node is currently expanded
  data MT_SCHEME_EXP type ZCL_ACE_CODE_HTML=>TT_LINES .
  " Every stretch expanded at once, from the scheme toolbar
  data MV_SCHEME_ALL type ABAP_BOOL .
  data:
    mt_stack               TYPE TABLE OF ZCL_ACE=>T_STACK .
  data MO_TOOLBAR type ref to CL_GUI_TOOLBAR .
  data MO_SALV_STACK type ref to CL_SALV_TABLE .
  data MT_WATCH type TT_WATCH .
  data MT_COVERAGE type TT_WATCH .
  data MV_CALC_ONLY type BOOLEAN .
  methods calc_caption returning value(rv_text) type string.
  methods update_calc_filter.
  data MS_SEL_CALL type ZCL_ACE=>TS_CALLS_LINE .
  types:
    BEGIN OF ts_code_context,
               evtype TYPE string,
               evname TYPE string,
               class  TYPE string,
             END OF ts_code_context .
  data MS_CODE_CONTEXT type TS_CODE_CONTEXT .
  data MV_NEW_PARSER type ABAP_BOOL .
  data MV_SHOW_PARSE_TIME type ABAP_BOOL .

  methods CONSTRUCTOR
    importing
      !I_DEBUGGER        type ref to ZCL_ACE
      !I_ADDITIONAL_NAME type STRING optional
      !I_HEADLESS        type ABAP_BOOL default ABAP_FALSE .
  " The data half of SET_PROGRAM: parse the include, and walk its calls if
  " nothing has walked them yet. It touches no control, so it runs where
  " there is no SAP GUI at all - which is what an ADT resource needs.
  methods PARSE_PROGRAM
    importing
      !I_INCLUDE type PROGRAM .
  methods ADD_TOOLBAR_BUTTONS .
  methods HND_TOOLBAR
    for event FUNCTION_SELECTED of CL_GUI_TOOLBAR
    importing
      !FCODE .
  methods SHOW_PARSE_TIME
    importing
      !I_TS1 type TIMESTAMPL .
  methods SET_PROGRAM
    importing
      !I_INCLUDE type PROGRAM .
  methods SET_PROGRAM_LINE
    importing
      !I_LINE like SY-INDEX optional .
  methods PUSH_NAV_ENTRY
    importing
      !I_INCLUDE type PROGRAM
      !I_LINE    type I.
    " Window caption: CLASS->METHOD / FM: name / program - include
  methods SET_NAV_CAPTION
    importing
      !I_INCLUDE type PROGRAM
      !I_CLASS   type STRING optional
      !I_EVTYPE  type STRING optional
      !I_EVNAME  type STRING optional .
    " Open an object in the SAP editor when it is not part of the parsed set
  methods NAVIGATE_EXTERNAL
    importing
      !I_CALL type ZIF_ACE_PARSE_DATA=>TS_CALLS .
  methods SET_MIXPROG_LINE
    importing
      !I_LINE like SY-INDEX optional .
  methods CREATE_CODE_VIEWER .
    " Second toolbar above the source: Classic <-> HTML view toggle
  methods ADD_VIEW_TOOLBAR_BUTTONS .
  data mv_pick_formula type abap_bool.
  methods formula_at importing i_word type string i_line type i.
  methods HND_VIEW_TOOLBAR
    for event FUNCTION_SELECTED of CL_GUI_TOOLBAR
    importing
      !FCODE .
    " Rebuilds the branch scheme popup for the unit currently shown
  methods REFRESH_SCHEME .
    " Mermaid source of the control-structure scheme of the current unit
  methods BUILD_SCHEME_STRING
    returning
      value(R_MM) type STRING .
    " Parses TT_CALLS for the whole unit on display, up front
  methods ENSURE_CALLS_PARSED .
    " Brings a stretch of code into view and selects it — used when a node
    " of the branch scheme is clicked.
  methods FOCUS_CODE_RANGE
    importing
      !I_FROM type I
      !I_TO   type I optional .
    " Click on an "N operations" node: expand it into single statements,
    " or fold it back if it is already expanded.
  methods TOGGLE_SCHEME_EXPAND
    importing
      !I_LINE type I .
    " Expand / collapse every stretch of the scheme at once
  methods TOGGLE_SCHEME_EXPAND_ALL .
    " Qualified name of the unit on display: CLASS=>METHOD / FORM x / FM x
  methods UNIT_TITLE
    returning
      value(R_TITLE) type STRING .
    " Re-renders the currently shown source into the HTML control.
    " i_focus keeps the viewport on that line after the reload.
  methods REFRESH_HTML_VIEW
    importing
      !I_FOCUS type I default 0 .
    " Hyperlink click in the HTML view -> same navigation as a double-click
  methods ON_HTML_SAPEVENT
    for event SAPEVENT of CL_GUI_HTML_VIEWER
    importing
      !ACTION
      !QUERY_TABLE .
    " Shared navigation: resolves the target of the clicked line/word.
    " Called both by the editor double-click and by the HTML hyperlinks.
  methods NAVIGATE_TO_SOURCE
    importing
      !I_LINE type I
      !I_WORD type STRING optional .
    " Shared breakpoint toggle: editor border click and HTML gutter click.
    " i_external = Ctrl was held -> external instead of session breakpoint.
  methods TOGGLE_BREAKPOINT
    importing
      !I_LINE     type I
      !I_EXTERNAL type ABAP_BOOL default ABAP_FALSE .
  methods APPLY_DEPTH .
    " Opens the currently displayed object in Eclipse (ADT) via adt:// URL
  methods OPEN_IN_ADT .
  methods SHOW_STACK .
  methods SHOW_COVERAGE .
  methods ON_STACK_DOUBLE_CLICK
    for event DOUBLE_CLICK of CL_SALV_EVENTS_TABLE
    importing
      !COLUMN
      !ROW .
  methods ON_EDITOR_DOUBLE_CLICK
    for event DBLCLICK of CL_GUI_ABAPEDIT
    importing
      !SENDER .
  methods ON_EDITOR_BORDER_CLICK
    for event BORDER_CLICK of CL_GUI_ABAPEDIT
    importing
      !CNTRL_PRESSED_SET
      !LINE
      !SHIFT_PRESSED_SET .
protected section.
private section.
ENDCLASS.



CLASS ZCL_ACE_WINDOW IMPLEMENTATION.


  method ADD_TOOLBAR_BUTTONS.
      DATA: button TYPE ttb_button,
            events TYPE cntl_simple_events,
            event  LIKE LINE OF events.
      button  = VALUE #(
       ( function = 'RUN' icon = CONV #( icon_execute_object ) quickinfo = 'Run report' )
       ( function = 'ACE_HISTORY' icon = CONV #( icon_history ) quickinfo = 'Replay a saved Smart Debugger session' text = 'History' )

       ( COND #( WHEN ZCL_ACE=>I_MERMAID_ACTIVE = abap_true
        THEN VALUE #( function = 'CMAP' icon = CONV #( icon_structure ) quickinfo = 'Classes, methods and execution flow' text = 'Map' ) ) )
       ( function = 'CODEMIX'     icon = CONV #( icon_wizard )              quickinfo = 'Full code flow sequence'          text = 'Code Flow' )
       ( function = 'TOGGLE_CALC' icon = CONV #( icon_biw_formula )        quickinfo = 'Filter Code Flow and Calls Flow. Double-click variables in the tree to select or clear.' text = 'All Steps' )
       ( function = 'HANDLERS'  icon = CONV #( icon_oo_event )            quickinfo = 'Event Handlers flow'              text = 'Handlers' )
       ( function = 'CODE'      icon = CONV #( icon_customer_warehouse )  quickinfo = 'Only Z'                           text = 'Only Z' )
       ( function = 'DEPTH_M'   icon = CONV #( icon_arrow_left )          quickinfo = 'Decrease depth'                   text = '' )
       ( function = 'DEPTH'     icon = CONV #( icon_next_hierarchy_level ) quickinfo = 'History depth level' text = |Depth { m_hist_depth }| )
       ( function = 'DEPTH_P'   icon = CONV #( icon_arrow_right )         quickinfo = 'Increase depth'                   text = '' )
       ( butn_type = 3  )
       "( function = 'METRICS'   icon = CONV #( icon_report )              quickinfo = 'Code Metrics (McCabe CC + Halstead)' text = 'Metrics' )
       "( function = 'MDEBUG'    icon = CONV #( icon_tools )               quickinfo = 'Metrics Debug: operators/operands per block' text = 'Mdebug' )
       ( function = 'MHTML'     icon = CONV #( icon_htm )                quickinfo = 'Code Metrics (McCabe CC + Halstead)'  text = 'Metrics' )
       ( butn_type = 3  )
       ( function = 'STEPS'       icon = CONV #( icon_next_step )    quickinfo = 'Steps table'                   text = 'Steps' )
       ( butn_type = 3  )
       ( function = 'WHOLE_CLASS' icon = CONV #( icon_select_all )   quickinfo = 'Get local class from Global'   text = 'Get whole Class' )
       ( function = 'ADT'         icon = CONV #( icon_abap )         quickinfo = 'Open in Eclipse (ADT)'         text = 'ADT' )
       ( function = 'INFO'        icon = CONV #( icon_bw_gis )       quickinfo = 'Documentation'                 text = '' )
                      ).
      mo_toolbar->add_button_group( button ).
      event-eventid = cl_gui_toolbar=>m_id_function_selected.
      event-appl_event = space.
      APPEND event TO events.
      mo_toolbar->set_registered_events( events = events ).
      SET HANDLER me->hnd_toolbar FOR mo_toolbar.
  endmethod.


  method CONSTRUCTOR.
      DATA:  text TYPE char100.
      text = i_debugger->mv_prog.
      super->constructor( ).
      mo_viewer = i_debugger.
      m_history = m_varhist = m_zcode = '01'.
      m_hist_depth = 19.
      " Everything above is state the parsers read and write; everything below
      " is a control. Without a GUI session there is nothing to build them on,
      " and the analysis has never needed them.
      IF i_headless = abap_true.
        RETURN.
      ENDIF.
      mo_box = create( i_name = text i_width = 1300 i_hight = 350 ).
      SET HANDLER on_box_close FOR mo_box.
      " Outer splitter: fixed 28px toolbar row on top (absolute mode),
      " the rest of the window below - same technique as the view toolbar
      CREATE OBJECT mo_tb_splitter
        EXPORTING parent = mo_box rows = 2 columns = 1 EXCEPTIONS OTHERS = 1.
      mo_tb_splitter->get_container( EXPORTING row = 1 column = 1 RECEIVING container = mo_toolbar_container ).
      mo_tb_splitter->set_row_mode( mode = cl_gui_splitter_container=>mode_absolute ).
      mo_tb_splitter->set_row_height( id = 1 height = 28 ).
      mo_tb_splitter->set_row_sash( id = 1 type = 0 value = 0 ).
      DATA lo_main TYPE REF TO cl_gui_container.
      mo_tb_splitter->get_container( EXPORTING row = 2 column = 1 RECEIVING container = lo_main ).
      CREATE OBJECT mo_splitter
        EXPORTING parent = lo_main rows = 2 columns = 1 EXCEPTIONS OTHERS = 1.
      mo_splitter->get_container( EXPORTING row = 1 column = 1 RECEIVING container = mo_code_container ).
      mo_splitter->get_container( EXPORTING row = 2 column = 1 RECEIVING container = mo_tables_container ).
      mo_splitter->set_row_height( id = 1 height = '73' ).
      CREATE OBJECT mo_splitter_code
        EXPORTING parent = mo_code_container rows = 1 columns = 2 EXCEPTIONS OTHERS = 1.
      mo_splitter_code->get_container( EXPORTING row = 1 column = 2 RECEIVING container = mo_editor_container ).
      " The editor area is split again: a thin toolbar row on top of the source
      CREATE OBJECT mo_view_splitter
        EXPORTING parent = mo_editor_container rows = 2 columns = 1 EXCEPTIONS OTHERS = 1.
      mo_view_splitter->get_container( EXPORTING row = 1 column = 1 RECEIVING container = mo_view_tb_container ).
      mo_view_splitter->get_container( EXPORTING row = 2 column = 1 RECEIVING container = mo_src_container ).
      " Absolute mode: a percentage of the editor area leaves the toolbar
      " clipped, a fixed pixel height always fits the buttons
      mo_view_splitter->set_row_mode( mode = cl_gui_splitter_container=>mode_absolute ).
      mo_view_splitter->set_row_height( id = 1 height = 28 ).
      mo_view_splitter->set_row_sash( id = 1 type = 0 value = 0 ).
      CREATE OBJECT mo_view_toolbar EXPORTING parent = mo_view_tb_container.
      add_view_toolbar_buttons( ).
      mo_view_toolbar->set_visible( 'X' ).
      mo_splitter_code->get_container( EXPORTING row = 1 column = 1 RECEIVING container = mo_locals_container ).
      mo_splitter_code->set_column_width( EXPORTING id = 1 width = '35' ).
      SET HANDLER on_box_close FOR mo_box.
      CREATE OBJECT mo_toolbar EXPORTING parent = mo_toolbar_container.
      add_toolbar_buttons( ).
      mo_toolbar->set_button_info( EXPORTING fcode = 'DEPTH' text = |Depth { m_hist_depth }| ).
      mo_toolbar->set_visible( 'X' ).
      create_code_viewer( ).
  endmethod.


  method CREATE_CODE_VIEWER.
      DATA: events TYPE cntl_simple_events,
            event  TYPE cntl_simple_event.
      CHECK mo_code_viewer IS INITIAL.
      CREATE OBJECT mo_code_viewer
        EXPORTING parent = mo_src_container max_number_chars = 100.
      mo_code_viewer->init_completer( ).
      mo_code_viewer->upload_properties(
        EXCEPTIONS dp_error_create = 1 dp_error_general = 2 dp_error_send = 3 OTHERS = 4 ).
      event-eventid = cl_gui_textedit=>event_double_click.
      APPEND event TO events.
      mo_code_viewer->set_registered_events( events ).
      mo_code_viewer->register_event_border_click( ).
      mo_code_viewer->register_event_break_changed( ).
      SET HANDLER on_editor_double_click FOR mo_code_viewer.
      SET HANDLER on_editor_border_click FOR mo_code_viewer.
      mo_code_viewer->set_statusbar_mode( statusbar_mode = cl_gui_abapedit=>true ).
      mo_code_viewer->create_document( ).
      mo_code_viewer->set_readonly_mode( 1 ).
  endmethod.


  METHOD add_view_toolbar_buttons.
    DATA: button TYPE ttb_button,
          events TYPE cntl_simple_events,
          event  LIKE LINE OF events.
    button = VALUE #(
      ( function = 'VIEWMODE' icon = CONV #( icon_htm )
        quickinfo = 'Toggle source rendering: Classic editor / HTML with links and branch folding'
        text = 'Classic view' )
      ( butn_type = 3 )
      ( function = 'FOLDALL' icon = CONV #( icon_collapse )
        quickinfo = 'Collapse / expand all control structures (HTML view only)'
        text = 'Collapse all' )
      ( butn_type = 3 )
      ( function = 'SCHEME' icon = CONV #( icon_structure )
        quickinfo = 'Mermaid scheme of the control structure of this source'
        text = 'Scheme' )
      ( function = 'PICK_FORMULA' icon = CONV #( icon_biw_formula )
        quickinfo = 'Classic: select a variable first. HTML: click a variable after pressing Formula.'
        text = 'Formula' )
      ( function = 'SKELETON' icon = CONV #( icon_text_act )
        quickinfo = 'Text skeleton of this unit: structure, calls and DB access with line numbers'
        text = 'Skeleton' ) ).
    mo_view_toolbar->add_button_group( button ).
    event-eventid = cl_gui_toolbar=>m_id_function_selected.
    event-appl_event = space.
    APPEND event TO events.
    mo_view_toolbar->set_registered_events( events = events ).
    SET HANDLER me->hnd_view_toolbar FOR mo_view_toolbar.
  ENDMETHOD.


  METHOD formula_at.
    DATA(lv_name) = to_upper( i_word ).
    CONDENSE lv_name.
    REPLACE FIRST OCCURRENCE OF REGEX '^(DATA|FINAL)\(([^)]+)\)$' IN lv_name WITH '$2'.
    FIND REGEX '^([A-Z_][A-Z0-9_]*|<[A-Z0-9_]+>)(-[A-Z0-9_]+)*$' IN lv_name.
    IF sy-subrc <> 0.
      MESSAGE 'Select one variable or structure component' TYPE 'S' DISPLAY LIKE 'I'.
      RETURN.
    ENDIF.
    READ TABLE ms_sources-tt_progs ASSIGNING FIELD-SYMBOL(<src>) WITH KEY include = m_prg-include.
    CHECK sy-subrc = 0.
    DATA(lr_keys) = REF #( <src>-t_keywords ).
    IF <src>-v_keywords IS NOT INITIAL. lr_keys = REF #( <src>-v_keywords ). ENDIF.
    DATA lv_start TYPE i.
    DATA lv_stop TYPE i.
    LOOP AT lr_keys->* INTO DATA(ls_kw).
      DATA(lv_row) = COND i( WHEN ls_kw-v_line > 0 THEN ls_kw-v_line ELSE ls_kw-line ).
      IF lv_row > i_line. EXIT. ENDIF.
      CASE ls_kw-name.
        WHEN 'METHOD' OR 'FORM'. lv_start = ls_kw-index.
        WHEN 'ENDMETHOD' OR 'ENDFORM'. CLEAR lv_start.
      ENDCASE.
      lv_stop = ls_kw-index.
    ENDLOOP.
    READ TABLE ms_sources-tt_calls_line INTO DATA(ls_owner) WITH KEY include = m_prg-include index = lv_start.
    IF sy-subrc <> 0 OR lv_start = 0.
      CLEAR ls_owner.
      LOOP AT ms_sources-t_events INTO DATA(ls_event)
        WHERE include = m_prg-include AND stmnt_from <= lv_stop AND stmnt_to >= lv_stop.
        ls_owner-program = ls_event-program.
        ls_owner-eventtype = 'EVENT'.
        ls_owner-eventname = ls_event-name.
        EXIT.
      ENDLOOP.
      IF ls_owner-eventname IS INITIAL.
        MESSAGE 'Pick a variable inside a report event, method or FORM' TYPE 'S' DISPLAY LIKE 'I'.
        RETURN.
      ENDIF.
      " Populate the called implementations without changing the current flow.
      DATA(lt_saved_steps) = mt_steps.
      DATA(lt_saved_calls) = mt_calls.
      DATA(lt_saved_stack) = mt_stack.
      DATA(lv_saved_step) = m_step.
      CLEAR: mt_steps, mt_calls, mt_stack, m_step.
      zcl_ace_source_parser=>code_execution_scanner(
        i_program = ls_owner-program i_include = m_prg-include
        i_evtype = 'EVENT' i_evname = ls_owner-eventname io_walk = me ).
      mt_steps = lt_saved_steps.
      mt_calls = lt_saved_calls.
      mt_stack = lt_saved_stack.
      m_step = lv_saved_step.
    ENDIF.
    IF mo_mermaid IS INITIAL OR mo_mermaid->mo_box IS INITIAL.
      mo_mermaid = NEW zcl_ace_mermaid( io_debugger = mo_viewer i_type = 'FORMULA' ).
    ENDIF.
    CHECK mo_mermaid->mo_box IS BOUND.
    mo_mermaid->ms_formula_pick = VALUE #( name = lv_name include = m_prg-include class = ls_owner-class
      eventtype = ls_owner-eventtype eventname = ls_owner-eventname line = lv_stop ).
    mo_mermaid->mv_type = 'FORMULA'.
    mo_mermaid->refresh( ).
    mo_mermaid->mo_box->set_focus( mo_mermaid->mo_box ).
  ENDMETHOD.

  METHOD hnd_view_toolbar.
    IF fcode = 'PICK_FORMULA'.
      IF mv_html_mode = abap_true.
        mv_pick_formula = xsdbool( mv_pick_formula = abap_false ).
        mo_view_toolbar->set_button_info( fcode = 'PICK_FORMULA'
          text = COND #( WHEN mv_pick_formula = abap_true THEN 'Pick variable' ELSE 'Formula' ) ).
      ELSE.
        DATA lv_selected TYPE string.
        DATA lv_from TYPE i.
        mo_code_viewer->get_selection_pos( IMPORTING from_line = lv_from EXCEPTIONS OTHERS = 1 ).
        mo_code_viewer->get_selected_text_as_stream( IMPORTING selected_text = lv_selected EXCEPTIONS OTHERS = 1 ).
        cl_gui_cfw=>flush( ).
        formula_at( i_word = lv_selected i_line = lv_from ).
      ENDIF.
      RETURN.
    ENDIF.
    IF mv_pick_formula = abap_true.
      CLEAR mv_pick_formula.
      mo_view_toolbar->set_button_info( fcode = 'PICK_FORMULA' text = 'Formula' ).
    ENDIF.
    IF fcode = 'SKELETON'.
      " The compressed form of the unit, for reading or handing to an LLM
      ensure_calls_parsed( ).
      READ TABLE ms_sources-tt_progs WITH KEY include = m_prg-include INTO DATA(ls_sk_prog).
      DATA lt_sk_src TYPE sci_include.
      IF ls_sk_prog-v_source IS NOT INITIAL.
        lt_sk_src = ls_sk_prog-v_source.
      ELSE.
        lt_sk_src = ls_sk_prog-source_tab.
      ENDIF.
      IF lt_sk_src IS INITIAL.
        mo_code_viewer->get_text( IMPORTING table = lt_sk_src ).
      ENDIF.
      DATA(lt_sk_kw) = ls_sk_prog-t_keywords.
      IF ls_sk_prog-v_keywords IS NOT INITIAL.
        lt_sk_kw = ls_sk_prog-v_keywords.
        LOOP AT lt_sk_kw ASSIGNING FIELD-SYMBOL(<ls_skkw>) WHERE tt_calls IS INITIAL.
          READ TABLE ls_sk_prog-t_keywords INTO DATA(ls_sktkw) WITH KEY index = <ls_skkw>-index.
          CHECK sy-subrc = 0.
          <ls_skkw>-tt_calls = ls_sktkw-tt_calls.
        ENDLOOP.
      ENDIF.

      DATA lv_skeleton TYPE string.
      lv_skeleton = zcl_ace_code_html=>build_skeleton(
        it_source = lt_sk_src
        it_kw     = lt_sk_kw
        io_scan   = ls_sk_prog-scan
        i_title   = unit_title( ) ).
      DATA lr_skeleton TYPE REF TO data.
      GET REFERENCE OF lv_skeleton INTO lr_skeleton.
      NEW zcl_ace_text_viewer( lr_skeleton ).
      RETURN.
    ENDIF.

    IF fcode = 'SCHEME'.
      " Always a fresh popup, so several branches can be compared side by
      " side. Only the latest one follows the navigation; the older ones stay
      " on the branch they were opened for.
      " A new popup starts fully collapsed
      CLEAR mt_scheme_exp.
      mo_scheme = NEW zcl_ace_mermaid( io_debugger = mo_viewer i_type = 'SCHEME' ).
      refresh_scheme( ).
      IF mo_scheme->mo_box IS NOT INITIAL.
        mo_scheme->mo_box->set_focus( mo_scheme->mo_box ).
      ENDIF.
      RETURN.
    ENDIF.
    IF fcode = 'FOLDALL'.
      IF mv_html_mode IS INITIAL.
        MESSAGE 'Folding is available in HTML view only' TYPE 'S'.
        RETURN.
      ENDIF.
      mv_html_folded = xsdbool( mv_html_folded IS INITIAL ).
      mo_view_toolbar->set_button_info(
        EXPORTING fcode = 'FOLDALL'
                  text  = COND #( WHEN mv_html_folded = abap_true
                                  THEN 'Expand all' ELSE 'Collapse all' ) ).
      refresh_html_view( ).
      RETURN.
    ENDIF.
    CHECK fcode = 'VIEWMODE'.
    IF mv_html_mode = abap_true.
      mv_html_mode = abap_false.
      IF mo_html_view IS NOT INITIAL. mo_html_view->set_visible( space ). ENDIF.
      mo_code_viewer->set_visible( 'X' ).
      mo_view_toolbar->set_button_info( EXPORTING fcode = 'VIEWMODE' text = 'Classic view' ).
    ELSE.
      mv_html_mode = abap_true.
      mo_code_viewer->set_visible( space ).
      refresh_html_view( ).
      mo_view_toolbar->set_button_info( EXPORTING fcode = 'VIEWMODE' text = 'HTML view' ).
    ENDIF.
    cl_gui_cfw=>flush( ).
  ENDMETHOD.


  METHOD focus_code_range.
    " Clicking a node in the scheme brings the matching stretch of code into
    " view: selected in the classic editor, scrolled to in the HTML view.
    CHECK i_from > 0.
    DATA(lv_to) = COND i( WHEN i_to >= i_from THEN i_to ELSE i_from ).

    IF mv_html_mode = abap_true.
      refresh_html_view( i_focus = i_from ).
      RETURN.
    ENDIF.

    mo_code_viewer->select_lines( EXPORTING from_line = i_from to_line = lv_to
                                  EXCEPTIONS OTHERS = 1 ).
    " Put the block near the top rather than at the very edge of the viewport
    DATA(lv_first) = COND i( WHEN i_from > 3 THEN i_from - 3 ELSE 1 ).
    mo_code_viewer->set_first_visible_line( EXPORTING line = lv_first
                                            EXCEPTIONS OTHERS = 1 ).
    cl_gui_cfw=>flush( ).
  ENDMETHOD.


  METHOD toggle_scheme_expand_all.
    " Every stretch open, or every stretch closed — the per-node state is
    " dropped so the two ways of expanding cannot contradict each other.
    mv_scheme_all = xsdbool( mv_scheme_all IS INITIAL ).
    CLEAR mt_scheme_exp.
    refresh_scheme( ).
  ENDMETHOD.


  METHOD toggle_scheme_expand.
    READ TABLE mt_scheme_exp TRANSPORTING NO FIELDS WITH KEY table_line = i_line.
    IF sy-subrc = 0.
      DELETE mt_scheme_exp WHERE table_line = i_line.
    ELSE.
      APPEND i_line TO mt_scheme_exp.
    ENDIF.
    refresh_scheme( ).
  ENDMETHOD.


  METHOD refresh_scheme.
    " Rebuilds the branch scheme for the unit currently on display. Called
    " when the scheme is opened and after every navigation, so the diagram
    " follows the code the user is looking at.
    CHECK mo_scheme IS BOUND AND mo_scheme->mo_box IS NOT INITIAL.
    mo_scheme->mv_scheme = build_scheme_string( ).
    mo_scheme->refresh( ).
    mo_scheme->mo_box->set_caption( |Branch scheme: { unit_title( ) }| ).
  ENDMETHOD.


  METHOD ensure_calls_parsed.
    " TT_CALLS is filled one statement at a time, on demand — the editor does
    " it when a line is double-clicked. Both the HTML view and the scheme need
    " it for the whole unit up front: without it a call is indistinguishable
    " from ordinary code, so it is neither coloured nor kept out of the
    " "N operations" nodes.
    zcl_ace_parser=>parse_calls( EXPORTING i_program = m_prg-program
                                           i_include = m_prg-include
                                 CHANGING  cs_source = ms_sources ).
  ENDMETHOD.


  METHOD build_scheme_string.
    " Single source of the control-structure picture — used by the Scheme
    " popup of the source window and by Flow Scheme in the mermaid window.

    ensure_calls_parsed( ).

    READ TABLE ms_sources-tt_progs WITH KEY include = m_prg-include INTO DATA(ls_prog).
    DATA lt_src TYPE sci_include.
    IF ls_prog-v_source IS NOT INITIAL.
      lt_src = ls_prog-v_source.
    ELSE.
      lt_src = ls_prog-source_tab.
    ENDIF.
    IF lt_src IS INITIAL.
      mo_code_viewer->get_text( IMPORTING table = lt_src ).
    ENDIF.
    " V_KEYWORDS carries the virtual line numbers the source is shown with,
    " but PARSE_TOKENS fills TT_CALLS in T_KEYWORDS — take the lines from one
    " and the calls from the other, or every call looks like ordinary code.
    DATA(lt_kw) = ls_prog-t_keywords.
    IF ls_prog-v_keywords IS NOT INITIAL.
      lt_kw = ls_prog-v_keywords.
      LOOP AT lt_kw ASSIGNING FIELD-SYMBOL(<ls_vkw>) WHERE tt_calls IS INITIAL.
        READ TABLE ls_prog-t_keywords INTO DATA(ls_tkw) WITH KEY index = <ls_vkw>-index.
        CHECK sy-subrc = 0.
        <ls_vkw>-tt_calls = ls_tkw-tt_calls.
      ENDLOOP.
    ENDIF.

    r_mm = zcl_ace_code_html=>build_scheme(
      it_source   = lt_src
      it_kw       = lt_kw
      io_scan     = ls_prog-scan
      i_title      = unit_title( )
      it_expanded  = mt_scheme_exp
      i_expand_all = mv_scheme_all ).
  ENDMETHOD.


  METHOD unit_title.
    " Qualified name of the unit currently shown, rather than the technical
    " include: CLASS=>METHOD, FORM name, FM name — whatever the parse knows.
    READ TABLE ms_sources-tt_calls_line WITH KEY include = m_prg-include
      INTO DATA(ls_cl).
    r_title = COND string(
      WHEN sy-subrc <> 0 OR ls_cl-eventname IS INITIAL
        THEN CONV string( m_prg-program )
      WHEN ls_cl-class IS NOT INITIAL
        THEN |{ ls_cl-class }=>{ ls_cl-eventname }|
      WHEN ls_cl-eventtype = 'FORM'
        THEN |FORM { ls_cl-eventname }|
      WHEN ls_cl-eventtype = 'FUNCTION'
        THEN |FM { ls_cl-eventname }|
      ELSE |{ ls_cl-eventname }| ).
  ENDMETHOD.


  METHOD refresh_html_view.

    CHECK mv_html_mode = abap_true.

    IF mo_html_view IS INITIAL.
      CREATE OBJECT mo_html_view
        EXPORTING parent = mo_src_container
        EXCEPTIONS OTHERS = 1.
      IF sy-subrc <> 0.
        mv_html_mode = abap_false.
        mo_code_viewer->set_visible( 'X' ).
        MESSAGE 'HTML view is not available in this GUI' TYPE 'I'.
        RETURN.
      ENDIF.
      " The renderer emits sapevent:nav?l=<line>&w=<word> links
      DATA: lt_events TYPE cntl_simple_events,
            ls_event  TYPE cntl_simple_event.
      ls_event-eventid    = cl_gui_html_viewer=>m_id_sapevent.
      ls_event-appl_event = abap_true.
      APPEND ls_event TO lt_events.
      mo_html_view->set_registered_events( events = lt_events ).
      SET HANDLER on_html_sapevent FOR mo_html_view.
    ENDIF.

    " Calls have to be known before rendering: the renderer colours them
    ensure_calls_parsed( ).

    " Take exactly the lines the classic editor shows, so viewer line
    " numbers stay identical in both modes and navigation keeps working.
    DATA lt_src TYPE sci_include.
    READ TABLE ms_sources-tt_progs WITH KEY include = m_prg-include INTO DATA(ls_prog).
    IF sy-subrc = 0.
      IF ls_prog-v_source IS NOT INITIAL.
        lt_src = ls_prog-v_source.
      ELSE.
        lt_src = ls_prog-source_tab.
      ENDIF.
    ENDIF.
    IF lt_src IS INITIAL.
      mo_code_viewer->get_text( IMPORTING table = lt_src ).
    ENDIF.

    " MT_BPOINTS holds real source lines; the gutter needs viewer lines,
    " so map them through the keyword table just like SET_PROGRAM_LINE does.
    DATA lt_bp_s TYPE zcl_ace_code_html=>tt_lines.
    DATA lt_bp_e TYPE zcl_ace_code_html=>tt_lines.
    DATA(lr_bpkw) = REF #( ls_prog-t_keywords ).
    IF ls_prog-v_keywords IS NOT INITIAL. lr_bpkw = REF #( ls_prog-v_keywords ). ENDIF.
    LOOP AT mt_bpoints INTO DATA(ls_bp).
      LOOP AT lr_bpkw->* INTO DATA(ls_bpkw)
        WHERE include = ls_bp-include AND line = ls_bp-line. EXIT. ENDLOOP.
      CHECK sy-subrc = 0.
      DATA(lv_vline) = COND i( WHEN ls_bpkw-v_line > 0 THEN ls_bpkw-v_line ELSE ls_bpkw-line ).
      IF ls_bp-type = 'E'. APPEND lv_vline TO lt_bp_e. ELSE. APPEND lv_vline TO lt_bp_s. ENDIF.
    ENDLOOP.

    " Structure detection uses the parser's scan, not the raw text
    DATA(lt_html) = zcl_ace_code_html=>build(
      it_source = lt_src
      it_kw     = lr_bpkw->*
      io_scan   = ls_prog-scan
      i_title   = unit_title( )
      it_bp_s   = lt_bp_s
      it_bp_e   = lt_bp_e
      i_focus   = i_focus
      i_folded  = mv_html_folded ).

    DATA lv_url TYPE w3url.
    mo_html_view->load_data(
      IMPORTING assigned_url = lv_url
      CHANGING  data_table   = lt_html
      EXCEPTIONS OTHERS      = 1 ).
    CHECK sy-subrc = 0.
    mo_html_view->show_url( url = lv_url ).
    mo_html_view->set_visible( 'X' ).
    cl_gui_cfw=>flush( ).

  ENDMETHOD.


  METHOD on_html_sapevent.
    DATA lv_line TYPE i.
    DATA lv_word TYPE string.
    DATA lv_ctrl TYPE abap_bool.
    DATA(lv_action) = to_upper( action ).
    CHECK lv_action = 'NAV' OR lv_action = 'BP'.
    LOOP AT query_table INTO DATA(ls_q).
      CASE to_lower( ls_q-name ).
        WHEN 'l'. lv_line = ls_q-value.
        WHEN 'w'. lv_word = ls_q-value.
        WHEN 'c'. lv_ctrl = xsdbool( ls_q-value = '1' ).
      ENDCASE.
    ENDLOOP.
    CHECK lv_line > 0.
    IF lv_action = 'NAV' AND mv_pick_formula = abap_true.
      CLEAR mv_pick_formula.
      mo_view_toolbar->set_button_info( fcode = 'PICK_FORMULA' text = 'Formula' ).
      formula_at( i_word = lv_word i_line = lv_line ).
      RETURN.
    ENDIF.
    IF lv_action = 'BP'.
      toggle_breakpoint( i_line = lv_line i_external = lv_ctrl ).
    ELSE.
      navigate_to_source( i_line = lv_line i_word = lv_word ).
    ENDIF.
  ENDMETHOD.


  METHOD calc_caption.
    rv_text = COND #( WHEN mv_calc_only = abap_true THEN 'Only Calculated' ELSE 'All Steps' ).
    CASE lines( mo_viewer->mt_selected_var ).
      WHEN 0. RETURN.
      WHEN 1. rv_text = |{ rv_text } ({ mo_viewer->mt_selected_var[ 1 ]-name })|.
      WHEN OTHERS. rv_text = |{ rv_text } ({ lines( mo_viewer->mt_selected_var ) } vars)|.
    ENDCASE.
  ENDMETHOD.

  METHOD update_calc_filter.
    IF mo_toolbar IS BOUND.
      mo_toolbar->set_button_info( fcode = 'TOGGLE_CALC' text = CONV #( calc_caption( ) ) ).
    ENDIF.
    IF mo_mermaid IS BOUND AND mo_mermaid->mo_box IS BOUND
       AND ( mo_mermaid->mv_type = 'CALLS' OR ( mo_mermaid->mv_type = 'FORMULA' AND mo_mermaid->ms_formula_pick-name IS INITIAL ) ).
      mo_mermaid->refresh( ).
    ENDIF.
    IF m_prg-include = 'Code_Flow_Mix'.
      CLEAR: mt_steps, m_step, mt_calls.
      apply_depth( ).
      mo_viewer->get_code_mix( i_calc_path = mv_calc_only ).
      show_stack( ).
    ENDIF.
  ENDMETHOD.

  METHOD open_history.
    " Reuse the recording and the selected position while the viewer is open.
    IF mo_history_popup IS BOUND AND mo_history_popup->mo_box IS BOUND.
      mo_history_popup->mo_box->set_focus( mo_history_popup->mo_box ).
      RETURN.
    ENDIF.
    DATA lt_page TYPE string_table.
    " BEGIN ACE HISTORY HTML
    APPEND `<!doctype html><html><head><meta charset="utf-8"><meta http-equiv="X-UA-Compatible" content="IE=edge">` TO lt_page.
    APPEND `<style>` TO lt_page.
    APPEND `*{box-sizing:border-box}body{margin:0;color:#183654;background:#eff4f8;font:14px Segoe UI,Arial}` TO lt_page.
    APPEND `header,nav{display:flex;gap:12px;align-items:center;padding:10px 14px;background:#fff;border-bottom:1px solid #d4dfe9}` TO lt_page.
    APPEND `button,label.open,input{font:inherit;color:inherit}button,label.open{background:white;cursor:pointer;border:1px solid #a6bed2;border-radius:4px;padding:5px 9px}` TO lt_page.
    APPEND `button:hover{background:#e2effb}button.active,label.open{background:#145488;color:white}button:disabled{opacity:.4}` TO lt_page.
    APPEND `input[type=search]{padding:5px;border:1px solid #a6bed2;flex:1;min-width:65px}` TO lt_page.
    APPEND `small,#caption{color:#516b84}#slider{flex:1}#position{min-width:70px}` TO lt_page.
    APPEND `main{display:grid;grid-template-columns:34% minmax(0,1fr);height:calc(100vh - 104px);gap:8px;padding:8px}` TO lt_page.
    APPEND `section,aside{display:flex;flex-direction:column;min-width:0;min-height:0;background:white;padding:10px}` TO lt_page.
    APPEND `h3{font-size:14px;margin:6px 0}#timeline,#stack,#detail,.values,pre{overflow:auto}` TO lt_page.
    APPEND `#timeline{position:relative;flex:1}#stack{max-height:30%}#detail{max-height:32%}` TO lt_page.
    APPEND `aside button,#detail button{display:block;width:100%;text-align:left;border:0;white-space:nowrap;overflow:hidden;text-overflow:ellipsis}` TO lt_page.
    APPEND `pre{margin:6px 0;background:#eef5ff;padding:10px;white-space:pre-wrap;overflow-wrap:anywhere;max-height:150px}` TO lt_page.
    APPEND `.values{flex:1}table{width:100%;border-collapse:collapse;text-align:left;font:13px Consolas,monospace}` TO lt_page.
    APPEND `td,th{padding:6px;border-bottom:1px solid #dce5ed;overflow-wrap:anywhere}th{position:sticky;top:0;background:#edf4fc}` TO lt_page.
    APPEND `.changed{background:#e3f6e9}tbody tr{cursor:pointer}tbody tr:hover{background:#fff0cd}#message{padding:14px}` TO lt_page.
    APPEND `[hidden]{display:none!important}` TO lt_page.
    APPEND `</style></head><body>` TO lt_page.
    APPEND `<header><strong>ACE / History</strong><label class="open">Open session<input hidden id="file" type="file" accept=".json"></label><span id="caption"></span></header>` TO lt_page.
    APPEND `<div id="message">Open a Smart Debugger Save ACE file or a SAP-GUI-MCP run (.json). The recording stays on this computer.</div>` TO lt_page.
    APPEND `<div id="viewer" hidden>` TO lt_page.
    APPEND `<nav><button id="prev" title="Previous step">&#9664;</button><input id="slider" type="range" min="0" value="0"><button id="next" title="Next step">&#9654;</button>` TO lt_page.
    APPEND `<strong id="position"></strong><small>Values at stop, before execution</small></nav>` TO lt_page.
    APPEND `<main><aside><h3>Call stack</h3><div id="stack"></div><h3>Recorded steps</h3><div id="timeline"></div></aside>` TO lt_page.
    APPEND `<section><strong id="location"></strong><pre id="code"></pre>` TO lt_page.
    APPEND `<nav><input id="filter" type="search" placeholder="Find variable or field"><label><input id="changed" type="checkbox"> Changes only</label></nav>` TO lt_page.
    APPEND `<div class="values"><table><thead><tr><th>Scope</th><th>Variable</th><th>Previous</th><th>Value</th></tr></thead><tbody id="vars"></tbody></table>` TO lt_page.
    APPEND `<p id="empty">No matching values recorded at this stop.</p></div><small>Click a variable to see its history within this call.</small><div id="detail"></div></section></main>` TO lt_page.
    APPEND `</div>` TO lt_page.
    APPEND `<script>` TO lt_page.
    APPEND `// Smart Debugger's recorded stops, replayed without a live TPDA session.` TO lt_page.
    APPEND `function recording(raw) {` TO lt_page.
    APPEND `  const ace = raw && raw.SESSION;` TO lt_page.
    APPEND `  if (!raw || !(ace ? ace.FORMAT === 'ace-session/1' : raw.format === 'sap-gui-run/1'))` TO lt_page.
    APPEND `    throw Error('Choose an ACE session or SAP-GUI-MCP run JSON file.');` TO lt_page.
    APPEND `  const input = ace ? ace.STEPS : raw.steps;` TO lt_page.
    APPEND `  if (!Array.isArray(input) || !input.length) throw Error('No recorded stops.');` TO lt_page.
    APPEND `  const changes = new Map(), globals = new Map(), stack = [], steps = [];` TO lt_page.
    APPEND `  if (ace) for (const item of ace.CHANGES || []) {` TO lt_page.
    APPEND `    if (!changes.has(item.STEP)) changes.set(item.STEP, []);` TO lt_page.
    APPEND `    changes.get(item.STEP).push({name:item.NAME, scope:item.SCOPE, instance:item.INSTANCE,` TO lt_page.
    APPEND `      value:item.VALUE, preview:item.PREVIEW, removed:item.REMOVED === 'X'});` TO lt_page.
    APPEND `  }` TO lt_page.
    APPEND `  function scope(program) {` TO lt_page.
    APPEND `    if (!globals.has(program)) globals.set(program,new Map());` TO lt_page.
    APPEND `    return globals.get(program);` TO lt_page.
    APPEND `  }` TO lt_page.
    APPEND `  for (const row of input) {` TO lt_page.
    APPEND `    const s = ace ? {step:row.STEP,level:row.STACKLEVEL,program:row.PROGRAM,include:row.INCLUDE,line:row.LINE,` TO lt_page.
    APPEND `      call:row.ACTIVATION,event:row.EVENTNAME,event_type:row.EVENTTYPE,code:row.CODE,changes:changes.get(row.STEP)||[]} : row;` TO lt_page.
    APPEND `    if (!Number.isInteger(s.step) || !Number.isInteger(s.level) || !Number.isInteger(s.line) ||` TO lt_page.
    APPEND `        typeof s.program!=='string' || !Array.isArray(s.changes) || (steps.length && s.step<=steps[steps.length-1].step))` TO lt_page.
    APPEND `      throw Error('Invalid stop or step order.');` TO lt_page.
    APPEND `    const i=steps.length;` TO lt_page.
    APPEND `    const source=raw.sources && raw.sources[s.include];` TO lt_page.
    APPEND `    if (Array.isArray(source)) s.code=source[s.line-1];` TO lt_page.
    APPEND `    s.title=s.program.split('=')[0]+' / '+(s.event||s.event_type||'')+'  L'+s.line;` TO lt_page.
    APPEND `    while (stack.length && stack[stack.length-1].level>s.level) stack.pop();` TO lt_page.
    APPEND `    let prev=stack[stack.length-1];` TO lt_page.
    APPEND `    if (prev && prev.level===s.level) stack.pop();` TO lt_page.
    APPEND `    else prev=null;` TO lt_page.
    APPEND `    const same=prev && prev.program===s.program && prev.event===s.event && prev.event_type===s.event_type &&` TO lt_page.
    APPEND `      (ace && !s.call ? row.FIRST!=='X' && !prev.last : s.call===prev.call);` TO lt_page.
    APPEND `    s.frame=same ? prev.frame : new Map();` TO lt_page.
    APPEND `    s.last=ace && row.LAST==='X';` TO lt_page.
    APPEND `    s.parent=stack[stack.length-1]||null;` TO lt_page.
    APPEND `    s.index=i;` TO lt_page.
    APPEND `    stack.push(s);` TO lt_page.
    APPEND `    for (const c of s.changes) {` TO lt_page.
    APPEND `      if (!c || typeof c.name!=='string') throw Error('Invalid recorded variable.');` TO lt_page.
    APPEND `      const bag=['GLOBAL','CLASS'].includes(c.scope)?scope(s.program):s.frame;` TO lt_page.
    APPEND `      const key=JSON.stringify([c.scope||'',c.name,c.instance||'']);` TO lt_page.
    APPEND `      if(!bag.has(key))bag.set(key,[]);` TO lt_page.
    APPEND `      const list=bag.get(key);` TO lt_page.
    APPEND `      const old=list[list.length-1];` TO lt_page.
    APPEND `      const point={index:i,name:c.name,scope:c.scope||'',instance:c.instance||'',removed:c.removed,` TO lt_page.
    APPEND `        value:c.value,old:c.old!==undefined?c.old:old&&!old.removed?old.value:undefined,` TO lt_page.
    APPEND `        by:c.by_line?c.by_include+':'+c.by_line:same?prev.include+':'+prev.line:''};` TO lt_page.
    APPEND `      if(ace && c.preview){` TO lt_page.
    APPEND `        point.rows=JSON.parse(c.preview).ROWS;` TO lt_page.
    APPEND `        if(!Array.isArray(point.rows))throw Error('Invalid table preview.');` TO lt_page.
    APPEND `      }` TO lt_page.
    APPEND `      if(Array.isArray(c.rows)){` TO lt_page.
    APPEND `        const rows=old&&old.rows||[];` TO lt_page.
    APPEND `        const start=c.from-1;` TO lt_page.
    APPEND `        if(!Number.isInteger(start)||!Number.isInteger(c.deleted)||start<0||c.deleted<0||start+c.deleted>rows.length)` TO lt_page.
    APPEND `          throw Error('Missing table snapshot for '+c.name);` TO lt_page.
    APPEND `        point.rows=rows.slice(0,start).concat(c.rows,rows.slice(start+c.deleted));` TO lt_page.
    APPEND `        if(point.rows.length!==c.count)throw Error('Incomplete table history for '+c.name);` TO lt_page.
    APPEND `        point.value=point.rows.length+' rows';` TO lt_page.
    APPEND `      }` TO lt_page.
    APPEND `      list.push(point);` TO lt_page.
    APPEND `    }` TO lt_page.
    APPEND `    steps.push(s);` TO lt_page.
    APPEND `  }` TO lt_page.
    APPEND `  function at(i){` TO lt_page.
    APPEND `    const step=steps[i], frames=[],values=[];` TO lt_page.
    APPEND `    for(let f=step;f;f=f.parent)frames.unshift(f);` TO lt_page.
    APPEND `    for(const bag of [step.frame,scope(step.program)])for(const list of bag.values()){` TO lt_page.
    APPEND `      let lo=0,hi=list.length;` TO lt_page.
    APPEND `      while(lo<hi){const mid=(lo+hi)>>1;if(list[mid].index<=i)lo=mid+1;else hi=mid;}` TO lt_page.
    APPEND `      if(lo&&!list[lo-1].removed)values.push({point:list[lo-1],history:list});` TO lt_page.
    APPEND `    }` TO lt_page.
    APPEND `    return {step,frames,values};` TO lt_page.
    APPEND `  }` TO lt_page.
    APPEND `  return {steps,at,caption:ace?[ace.SYSTEM,ace.CLIENT,ace.CREATED].join(' '):` TO lt_page.
    APPEND `    [raw.system,raw.client,raw.created,raw.complete===false?'Incomplete':'',raw.values_truncated?'Values truncated':''].join(' ')};` TO lt_page.
    APPEND `}` TO lt_page.
    APPEND `` TO lt_page.
    APPEND `function showRecording(raw){` TO lt_page.
    APPEND `  const run=recording(raw),steps=run.steps;` TO lt_page.
    APPEND `  const el=id=>document.getElementById(id);` TO lt_page.
    APPEND `  function put(parent,tag,text,cls){` TO lt_page.
    APPEND `    const node=document.createElement(tag);node.textContent=text;` TO lt_page.
    APPEND `    if(cls)node.className=cls;` TO lt_page.
    APPEND `    parent.appendChild(node);return node;` TO lt_page.
    APPEND `  }` TO lt_page.
    APPEND `  function jump(parent,label,index,cls){` TO lt_page.
    APPEND `    const b=put(parent,'button',label,cls);b.onclick=()=>go(index);return b;` TO lt_page.
    APPEND `  }` TO lt_page.
    APPEND `  const slider=el('slider'), filter=el('filter'), detail=el('detail');` TO lt_page.
    APPEND `  slider.max=steps.length-1;` TO lt_page.
    APPEND `  let current=0,picked='';` TO lt_page.
    APPEND `  el('caption').textContent=run.caption;` TO lt_page.
    APPEND `  function inspect(entry){` TO lt_page.
    APPEND `    detail.textContent='';` TO lt_page.
    APPEND `    put(detail,'h3',entry.point.name+' / recorded changes');` TO lt_page.
    APPEND `    entry.history.forEach(p=>{` TO lt_page.
    APPEND `      const b=jump(detail,'#'+steps[p.index].step+'   '+(p.old===undefined?'':p.old+' → ')+(p.removed?'removed':p.value),p.index,p.index===entry.point.index?'active':'');` TO lt_page.
    APPEND `      b.title=p.by?'Changed at '+p.by:'First observation';` TO lt_page.
    APPEND `    });` TO lt_page.
    APPEND `    if(entry.point.rows)put(detail,'pre',JSON.stringify(entry.point.rows,null,2));` TO lt_page.
    APPEND `  }` TO lt_page.
    APPEND `  function go(index){` TO lt_page.
    APPEND `    current=Math.max(0,Math.min(index,steps.length-1));` TO lt_page.
    APPEND `    const {step,frames,values}=run.at(current);` TO lt_page.
    APPEND `    slider.value=current;` TO lt_page.
    APPEND `    el('prev').disabled=current===0;el('next').disabled=current===steps.length-1;` TO lt_page.
    APPEND `    el('position').textContent=(current+1)+' / '+steps.length;` TO lt_page.
    APPEND `    el('location').textContent=step.include+' : '+step.line;` TO lt_page.
    APPEND `    el('code').textContent=step.code||'Source line not recorded';` TO lt_page.
    APPEND `    const stack=el('stack'), timeline=el('timeline'), vars=el('vars');` TO lt_page.
    APPEND `    stack.textContent='';timeline.textContent='';vars.textContent='';detail.textContent='';` TO lt_page.
    APPEND `    frames.forEach(f=>jump(stack,f.title,f.index,f===step?'active':''));` TO lt_page.
    APPEND `    for(let i=Math.max(0,current-15);i<=Math.min(current+15,steps.length-1);i++){` TO lt_page.
    APPEND `      const s=steps[i],b=jump(timeline,'#'+s.step+'  '+s.title,i,current===i?'active':'');` TO lt_page.
    APPEND `      b.title=s.code||s.include;` TO lt_page.
    APPEND `      if(i===current)timeline.scrollTop=b.offsetTop-timeline.clientHeight/2;` TO lt_page.
    APPEND `    }` TO lt_page.
    APPEND `    const q=filter.value.toUpperCase();` TO lt_page.
    APPEND `    values.sort((a,b)=>Number(b.point.index===current)-Number(a.point.index===current)||a.point.name.localeCompare(b.point.name));` TO lt_page.
    APPEND `    let visible=0;` TO lt_page.
    APPEND `    for(const entry of values){` TO lt_page.
    APPEND `      const p=entry.point;` TO lt_page.
    APPEND `      if(!p.name.toUpperCase().includes(q)||el('changed').checked&&p.index!==current)continue;` TO lt_page.
    APPEND `      const tr=put(vars,'tr','',p.index===current?'changed':'');` TO lt_page.
    APPEND `      put(tr,'td',p.scope);put(tr,'td',p.name+(p.instance?' ['+p.instance+']':''));` TO lt_page.
    APPEND `      put(tr,'td',p.index===current&&p.old!==undefined?p.old:'');put(tr,'td',p.value);` TO lt_page.
    APPEND `      tr.onclick=()=>{picked=entry.history;inspect(entry);};` TO lt_page.
    APPEND `      if(picked===entry.history)inspect(entry);` TO lt_page.
    APPEND `      visible++;` TO lt_page.
    APPEND `    }` TO lt_page.
    APPEND `    el('empty').hidden=visible>0;` TO lt_page.
    APPEND `  }` TO lt_page.
    APPEND `  el('prev').onclick=()=>go(current-1);el('next').onclick=()=>go(current+1);` TO lt_page.
    APPEND `  slider.oninput=()=>go(Number(slider.value));` TO lt_page.
    APPEND `  filter.oninput=el('changed').onchange=()=>go(current);` TO lt_page.
    APPEND `  go(0);` TO lt_page.
    APPEND `}` TO lt_page.
    APPEND `` TO lt_page.
    APPEND `const input=document.getElementById('file'),message=document.getElementById('message'),viewer=document.getElementById('viewer');` TO lt_page.
    APPEND `input.onchange=function(){` TO lt_page.
    APPEND `  const file=input.files[0];if(!file)return;` TO lt_page.
    APPEND `  input.value='';viewer.hidden=true;message.hidden=false;message.textContent='Reading recording...';` TO lt_page.
    APPEND `  const reader=new FileReader();` TO lt_page.
    APPEND `  reader.onerror=()=>{message.textContent='Could not read this file.';};` TO lt_page.
    APPEND `  reader.onload=()=>{` TO lt_page.
    APPEND `    try{` TO lt_page.
    APPEND `      document.getElementById('filter').value='';` TO lt_page.
    APPEND `      document.getElementById('changed').checked=false;` TO lt_page.
    APPEND `      viewer.hidden=false;message.hidden=true;` TO lt_page.
    APPEND `      showRecording(JSON.parse(reader.result.replace(/^\uFEFF/,'')));` TO lt_page.
    APPEND `    }catch(e){viewer.hidden=true;message.hidden=false;message.textContent='Cannot open recording. '+e.message;}` TO lt_page.
    APPEND `  };` TO lt_page.
    APPEND `  reader.readAsText(file,'UTF-8');` TO lt_page.
    APPEND `};` TO lt_page.
    APPEND `</script></body></html>` TO lt_page.
    " END ACE HISTORY HTML
    DATA(lv_page) = concat_lines_of( table = lt_page sep = cl_abap_char_utilities=>newline ).
    DATA(lv_bytes) = cl_abap_codepage=>convert_to( source = lv_page ).
    DATA lt_bin TYPE solix_tab.
    CALL FUNCTION 'SCMS_XSTRING_TO_BINARY'
      EXPORTING buffer = lv_bytes
      TABLES binary_tab = lt_bin.
    mo_history_popup = NEW zcl_ace_popup( ).
    mo_history_popup->mo_box = mo_history_popup->create( i_name = 'ACE - History' i_width = 1100 i_hight = 650 ).
    DATA(lo_box) = mo_history_popup->mo_box.
    CHECK lo_box IS BOUND.
    SET HANDLER mo_history_popup->on_box_close FOR lo_box.
    APPEND VALUE #( parent = mo_box child = lo_box ) TO zcl_ace=>mt_popups.
    CREATE OBJECT mo_history_html EXPORTING parent = lo_box EXCEPTIONS OTHERS = 1.
    DATA lv_url TYPE w3url.
    IF sy-subrc = 0.
      mo_history_html->load_data( EXPORTING size = xstrlen( lv_bytes )
        IMPORTING assigned_url = lv_url CHANGING data_table = lt_bin EXCEPTIONS OTHERS = 1 ).
    ENDIF.
    IF lv_url IS INITIAL.
      lo_box->free( ).
      DELETE zcl_ace=>mt_popups WHERE child = lo_box.
      CLEAR: mo_history_popup, mo_history_html.
      MESSAGE 'Cannot open the history viewer' TYPE 'S' DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.
    mo_history_html->show_url( url = lv_url ).
    lo_box->set_focus( lo_box ).
  ENDMETHOD.

  METHOD hnd_toolbar.
    CONSTANTS: c_mask TYPE x VALUE '01'.
    FIELD-SYMBOLS: <any> TYPE any.
    IF fcode = 'ACE_HISTORY'.
      open_history( ).
      RETURN.
    ENDIF.
    m_debug_button = fcode.
    READ TABLE mt_stack INDEX 1 INTO DATA(stack).
    CASE fcode.
      WHEN 'RUN'.
        DATA: lt_source TYPE STANDARD TABLE OF text255,
              lv_prog   TYPE progname VALUE 'Z_SMART_DEBUGGER_SCRIPT'.
        READ REPORT lv_prog INTO lt_source.
        IF sy-subrc <> 0 OR lines( lt_source ) < 2.
          MESSAGE 'Install the generated Z_SMART_DEBUGGER_SCRIPT for ACE' TYPE 'S' DISPLAY LIKE 'E'.
          RETURN.
        ENDIF.
        DELETE lt_source INDEX 2.
        IF sy-subrc = 0.
          CALL FUNCTION 'CLPB_EXPORT'
            TABLES
              data_tab   = lt_source
            EXCEPTIONS
              clpb_error = 1
              OTHERS     = 2.
        ENDIF.
        lv_prog = mo_viewer->mv_prog.
        DATA(lv_count) = 0.
        SELECT COUNT(*) FROM reposrc WHERE progname = @lv_prog AND subc = '1' INTO @lv_count.
        IF lv_count = 1. SUBMIT (lv_prog) VIA SELECTION-SCREEN AND RETURN. ENDIF.

      WHEN 'DEPTH_M'.
        IF m_hist_depth > 0. m_hist_depth -= 1. ENDIF.
        apply_depth( ).

      WHEN 'DEPTH_P'.
        IF m_hist_depth < 99. m_hist_depth += 1. ENDIF.
        apply_depth( ).

      WHEN 'DEPTH'.
        DATA: lv_answer TYPE c LENGTH 1, lv_value1 TYPE spop-varvalue1.
        CALL FUNCTION 'POPUP_TO_GET_ONE_VALUE'
          EXPORTING
            textline1   = |Current depth: { m_hist_depth }. Enter new value (0-99):|
            titel       = 'Set History Depth'
            valuelength = '2'
          IMPORTING
            answer      = lv_answer
            value1      = lv_value1
          EXCEPTIONS
            OTHERS      = 1.
        IF sy-subrc <> 0 OR lv_answer <> 'J' OR lv_value1 IS INITIAL. RETURN. ENDIF.
        DATA(lv_new_depth) = CONV i( lv_value1 ).
        IF lv_new_depth < 0.
          lv_new_depth = 0.
        ELSEIF lv_new_depth > 99.
          lv_new_depth = 99.
        ENDIF.
        m_hist_depth = lv_new_depth.
        apply_depth( ).

      WHEN 'CALLS'.
        CLEAR: mt_steps, m_step, mo_viewer->mo_window->mt_calls.
        apply_depth( ).
        IF mo_mermaid IS INITIAL OR mo_mermaid->mo_box IS INITIAL.
          mo_mermaid = NEW zcl_ace_mermaid( io_debugger = mo_viewer i_type = 'CALLS' ).
        ELSE.
          mo_mermaid->mv_type = 'CALLS'.
          mo_mermaid->refresh( ).
          mo_mermaid->mo_box->set_focus( mo_mermaid->mo_box ).
        ENDIF.

      WHEN 'CMAP'.
        CLEAR: mt_steps, m_step, mo_viewer->mo_window->mt_calls.
        apply_depth( ).
        IF mo_mermaid IS INITIAL OR mo_mermaid->mo_box IS INITIAL.
          mo_mermaid = NEW zcl_ace_mermaid( io_debugger = mo_viewer i_type = 'CMAP' ).
        ELSE.
          mo_mermaid->mv_type = 'CMAP'.
          mo_mermaid->refresh( ).
          mo_mermaid->mo_box->set_focus( mo_mermaid->mo_box ).
        ENDIF.

      WHEN 'CODEMIX'.
        CLEAR: mt_steps, m_step, mo_viewer->mo_window->mt_calls.
        apply_depth( ).
        mo_viewer->get_code_mix( i_calc_path = mv_calc_only ).
        mo_viewer->mo_window->show_stack( ).

      WHEN 'TOGGLE_CALC'.
        mv_calc_only = xsdbool( mv_calc_only = abap_false ).
        update_calc_filter( ).

      WHEN 'HANDLERS'.
        CLEAR: mt_steps, m_step, mo_viewer->mo_window->mt_calls.

        LOOP AT mo_viewer->mo_window->ms_sources-tt_handler_map INTO DATA(ls_hm).
          CHECK ls_hm-hdl_method IS NOT INITIAL.
          DATA(lv_hdl_class) = ls_hm-hdl_class.
          IF lv_hdl_class IS INITIAL.
            LOOP AT mo_viewer->mo_window->ms_sources-tt_calls_line INTO DATA(ls_cl_hdl)
              WHERE eventname = ls_hm-hdl_method AND eventtype = 'METHOD'.
              lv_hdl_class = ls_cl_hdl-class. EXIT.
            ENDLOOP.
          ENDIF.
          READ TABLE mo_viewer->mo_window->ms_sources-tt_calls_line
            INTO DATA(ls_call_hdl)
            WITH KEY class = lv_hdl_class eventtype = 'METHOD' eventname = ls_hm-hdl_method.
          CHECK sy-subrc = 0.
          ADD 1 TO m_step.
          APPEND VALUE zcl_ace=>t_step_counter(
            step       = m_step
            stacklevel = 1
            eventtype  = 'EVENT'
            eventname  = |EVENT:{ ls_hm-event_name }|
            program    = ls_call_hdl-program
            include    = ls_call_hdl-include
          ) TO mt_steps.
          zcl_ace_source_parser=>parse_call(
            EXPORTING
              i_index     = ls_call_hdl-index
              i_e_name    = ls_call_hdl-eventname
              i_e_type    = ls_call_hdl-eventtype
              i_class     = ls_call_hdl-class
              i_program   = CONV #( ls_call_hdl-program )
              i_include   = CONV #( ls_call_hdl-include )
              i_stack     = 1
              io_walk = me ).
        ENDLOOP.

        IF mt_steps IS INITIAL.
          MESSAGE 'No event handlers found. Run CodeMix first to parse the source.' TYPE 'I'.
          RETURN.
        ENDIF.
        mo_viewer->get_code_mix( ).
        mo_viewer->mo_window->show_stack( ).
        mo_viewer->mo_window->mo_box->set_caption(
          |Handlers: { lines( mo_viewer->mo_window->ms_sources-tt_handler_map ) } registered| ).

      WHEN 'CODE'.
        m_zcode = m_zcode BIT-XOR c_mask.
        CLEAR: mt_steps, m_step, mo_viewer->mo_window->mt_calls.
        DATA(ls_ctx_code) = mo_viewer->mo_window->ms_code_context.
        zcl_ace_source_parser=>code_execution_scanner(
          i_program = mo_viewer->mo_window->m_prg-program
          i_include = mo_viewer->mo_window->m_prg-program io_walk = me
          i_evname = ls_ctx_code-evname i_evtype = ls_ctx_code-evtype i_class = ls_ctx_code-class ).
        IF m_zcode IS INITIAL.
          mo_toolbar->set_button_info( EXPORTING fcode = 'CODE' text = 'Z & Standard' ).
        ELSE.
          mo_toolbar->set_button_info( EXPORTING fcode = 'CODE' text = 'Only Z code' ).
        ENDIF.
        mo_viewer->mo_window->show_stack( ).
        IF mo_mermaid IS NOT INITIAL AND mo_mermaid->mo_box IS NOT INITIAL.
          mo_mermaid->refresh( ).
        ENDIF.
        IF mo_viewer->mo_window->m_prg-include = 'Code_Flow_Mix'.
          mo_viewer->get_code_mix( ).
          mo_viewer->mo_window->show_stack( ).
        ENDIF.

      WHEN 'ADT'.
        open_in_adt( ).

      WHEN 'METRICS'.
        zcl_ace_metrics_window=>show(
          is_parse_data = mo_viewer->mo_window->ms_sources
          i_program     = mo_viewer->mo_window->m_prg-program ).

      WHEN 'MDEBUG'.
        zcl_ace_metrics_window=>show_debug(
          is_parse_data = mo_viewer->mo_window->ms_sources
          i_program     = mo_viewer->mo_window->m_prg-program ).

      WHEN 'MHTML'.
        DATA(lv_mhtml_prg) = mo_viewer->mo_window->m_prg-program.
        DATA lt_html       TYPE w3htmltab.
        DATA lv_mhtml_ttl  TYPE string.
        " Package mode with no object in focus (package root selected): one
        " report per package object, each calculated on its own.
        IF mo_viewer->mv_package IS NOT INITIAL AND mo_viewer->mv_cmap_focus IS INITIAL.
          mo_viewer->ensure_package_parsed( ).
          lt_html = zcl_ace_metrics_window=>build_html_package(
            is_parse_data = mo_viewer->mo_window->ms_sources
            it_objects    = mo_viewer->mt_pkg_objects
            i_package     = mo_viewer->mv_package ).
          lv_mhtml_ttl = |Metrics: package { mo_viewer->mv_package }|.
        ELSE.
          lt_html = zcl_ace_metrics_window=>build_html(
            is_parse_data = mo_viewer->mo_window->ms_sources
            i_program     = lv_mhtml_prg ).
          lv_mhtml_ttl = |Metrics: { lv_mhtml_prg }|.
        ENDIF.
        DATA(lo_html_popup) = NEW zcl_ace_html_viewer(
          it_html  = lt_html
          i_title  = CONV #( lv_mhtml_ttl )
          i_width  = 1200
          i_height = 600 ).
        IF lo_html_popup->mo_box IS NOT INITIAL.
          APPEND INITIAL LINE TO zcl_ace=>mt_popups
            ASSIGNING FIELD-SYMBOL(<mhtml_popup>).
          <mhtml_popup>-parent = mo_viewer->mo_window->mo_box.
          <mhtml_popup>-child  = lo_html_popup->mo_box.
           lo_html_popup->mo_box->set_focus( lo_html_popup->mo_box ).

        ENDIF.

      WHEN 'INFO'.
        DATA(l_url) = 'https://github.com/ysichov/ACE'.
        CALL FUNCTION 'CALL_BROWSER' EXPORTING url = l_url.

      WHEN 'STEPS'.
        zcl_ace_table_viewer=>open_int_table( i_name = 'Steps' it_tab = mt_steps io_window = mo_viewer->mo_window ).

      WHEN 'WHOLE_CLASS'.
        DATA: lt_whole_class  TYPE sci_include,
              lv_class_name   TYPE string,
              lv_in_methods   TYPE boolean VALUE abap_false,
              lv_section_done TYPE boolean VALUE abap_false,
              lv_cu_first     TYPE boolean VALUE abap_true.
        READ TABLE mo_viewer->mo_window->ms_sources-tt_progs INDEX 1 INTO DATA(ls_wc_prog).
        LOOP AT mo_viewer->mo_window->ms_sources-tt_progs INTO DATA(ls_mac) WHERE program = ls_wc_prog-program.
          CHECK to_upper( CONV string( ls_mac-include ) ) CP '*CCMAC'.
          CHECK ls_mac-source_tab IS NOT INITIAL.
          APPEND LINES OF ls_mac-source_tab TO lt_whole_class.
          APPEND INITIAL LINE TO lt_whole_class.
        ENDLOOP.
        LOOP AT mo_viewer->mo_window->ms_sources-tt_progs INTO DATA(ls_prog_wc) WHERE program = ls_wc_prog-program.
          DATA(lv_include_raw) = ls_prog_wc-include.
          DATA(lv_include)     = to_upper( CONV string( lv_include_raw ) ).
          DATA(lv_is_cp)     = xsdbool( lv_include CP '*CP' ).
          DATA(lv_is_cu)     = xsdbool( lv_include CP '*CU' ).
          DATA(lv_is_method) = xsdbool( lv_include CP '*CM*' ).
          IF lv_is_cp = abap_true OR lv_include CP '*====E' OR lv_include CS 'EIMP'
            OR lv_include CP '*CCMAC' OR lv_include CP '*CCIMP' OR lv_include CP '*CCAU'. CONTINUE.
          ENDIF.
          CHECK ls_prog_wc-source_tab IS NOT INITIAL.
          IF lv_is_method = abap_true AND lv_in_methods = abap_false.
            lv_in_methods = abap_true.
            APPEND INITIAL LINE TO lt_whole_class.
            APPEND |ENDCLASS.| TO lt_whole_class.
            APPEND INITIAL LINE TO lt_whole_class.
            APPEND |CLASS { lv_class_name } IMPLEMENTATION.| TO lt_whole_class.
            APPEND INITIAL LINE TO lt_whole_class.
            lv_section_done = abap_false.
          ENDIF.
          IF lv_section_done = abap_true. APPEND INITIAL LINE TO lt_whole_class. ENDIF.
          lv_section_done = abap_true.
          IF lv_is_cu = abap_true AND lv_cu_first = abap_true.
            lv_cu_first = abap_false.
            DATA(lv_eq_pos) = find( val = ls_prog_wc-include sub = '=' ).
            IF lv_eq_pos > 0. lv_class_name = substring( val = ls_prog_wc-include len = lv_eq_pos ). ENDIF.
          ENDIF.
          APPEND LINES OF ls_prog_wc-source_tab TO lt_whole_class.
        ENDLOOP.
        APPEND INITIAL LINE TO lt_whole_class.
        APPEND |ENDCLASS.| TO lt_whole_class.
        LOOP AT mo_viewer->mo_window->ms_sources-tt_progs INTO DATA(ls_cc) WHERE program = ls_wc_prog-program.
          DATA(lv_cc_inc) = to_upper( CONV string( ls_cc-include ) ).
          CHECK lv_cc_inc CP '*CCIMP' OR lv_cc_inc CP '*CCAU'.
          CHECK ls_cc-source_tab IS NOT INITIAL.
          APPEND INITIAL LINE TO lt_whole_class.
          APPEND LINES OF ls_cc-source_tab TO lt_whole_class.
        ENDLOOP.
        mo_code_viewer->set_text( table = lt_whole_class ).
        mo_box->set_caption( |Whole Class: { lv_class_name }| ).

    ENDCASE.
  ENDMETHOD.


  method ON_EDITOR_BORDER_CLICK.
      " Thin wrapper — the border click carries the line and the Ctrl state,
      " the work is shared with the HTML view's line-number clicks.
      toggle_breakpoint( i_line = line
                         i_external = xsdbool( cntrl_pressed_set IS NOT INITIAL ) ).
  endmethod.


  method TOGGLE_BREAKPOINT.
      DATA: type TYPE char1, program TYPE program, include TYPE program, code_line TYPE i.
      DATA(line) = i_line.
      DATA keyword TYPE zif_ace_parse_data=>ts_kword.
      DATA candidate TYPE zif_ace_parse_data=>ts_kword.
      IF i_external IS INITIAL. type = 'S'. ELSE. type = 'E'. ENDIF.
      IF m_prg-include = 'Code_Flow_Mix'.
        READ TABLE mo_viewer->mo_window->ms_sources-tt_progs
          WITH KEY include = 'Code_Flow_Mix' INTO DATA(prog_mix).
        LOOP AT prog_mix-t_keywords INTO candidate
          WHERE v_line <= line.
          IF keyword-v_line IS INITIAL OR candidate-v_line > keyword-v_line.
            keyword = candidate.
          ENDIF.
        ENDLOOP.
      ELSE.
        READ TABLE mo_viewer->mo_window->ms_sources-tt_progs
          WITH KEY include = m_prg-include INTO prog_mix.
        IF prog_mix-v_keywords IS NOT INITIAL.
          LOOP AT prog_mix-v_keywords INTO candidate
            WHERE v_line <= line.
            IF keyword-v_line IS INITIAL OR candidate-v_line > keyword-v_line.
              keyword = candidate.
            ENDIF.
          ENDLOOP.
        ELSE.
          LOOP AT prog_mix-t_keywords INTO candidate
            WHERE v_line <= line.
            IF keyword-v_line IS INITIAL OR candidate-v_line > keyword-v_line.
              keyword = candidate.
            ENDIF.
          ENDLOOP.
        ENDIF.
      ENDIF.
      CHECK keyword-include IS NOT INITIAL.
      program = m_prg-program. include = keyword-include. code_line = keyword-line.
      IF include IS INITIAL. program = m_prg-program. include = m_prg-include. code_line = line. ENDIF.
      LOOP AT mt_bpoints ASSIGNING FIELD-SYMBOL(<point>) WHERE line = code_line AND include = include.
        type = <point>-type.
        CALL FUNCTION 'RS_DELETE_BREAKPOINT'
          EXPORTING index = code_line mainprog = program program = include bp_type = type
          EXCEPTIONS not_executed = 1 OTHERS = 2.
        IF sy-subrc = 0. <point>-del = abap_true. ENDIF.
      ENDLOOP.
      IF sy-subrc <> 0.
        CALL FUNCTION 'RS_SET_BREAKPOINT'
          EXPORTING index = code_line program = include mainprogram = program bp_type = type
          EXCEPTIONS not_executed = 1 OTHERS = 2.
      ENDIF.
      DELETE mt_bpoints WHERE del IS NOT INITIAL.
      IF m_prg-include = 'Code_Flow_Mix'. set_mixprog_line( ). ELSE. set_program_line( ). ENDIF.
      " set_*_line refills MT_BPOINTS — redraw the HTML gutter from it,
      " keeping the viewport on the clicked line
      refresh_html_view( i_focus = line ).
  endmethod.


  METHOD on_editor_double_click.
    " Thin wrapper: the editor supplies the clicked line and word, the
    " actual resolution lives in NAVIGATE_TO_SOURCE so that the HTML
    " view's hyperlinks can reuse it unchanged.
    DATA lv_word TYPE string.
    sender->get_selection_pos(
      IMPORTING from_line = DATA(fr_line) from_pos = DATA(fr_pos)
                to_line   = DATA(to_line) to_pos   = DATA(to_pos) ).
    sender->get_selected_text_as_stream(
      IMPORTING selected_text = lv_word EXCEPTIONS OTHERS = 1 ).
    IF sy-subrc <> 0. CLEAR lv_word. ENDIF.
    navigate_to_source( i_line = fr_line i_word = lv_word ).
  ENDMETHOD.


  METHOD navigate_to_source.

    DATA(fr_line) = i_line.

    READ TABLE ms_sources-tt_progs WITH KEY include = m_prg-include INTO DATA(prog).
    IF sy-subrc <> 0.
      MESSAGE |DBG dblclick: include { m_prg-include } not in tt_progs| TYPE 'I'.
      RETURN.
    ENDIF.
    DATA(lr_kw) = REF #( prog-t_keywords ).
    IF prog-v_keywords IS NOT INITIAL. lr_kw = REF #( prog-v_keywords ). ENDIF.

    LOOP AT lr_kw->* INTO DATA(kw) WHERE v_line = fr_line. EXIT. ENDLOOP.
    IF sy-subrc <> 0.
      MESSAGE |DBG dblclick: no keyword for v_line { fr_line } in { m_prg-include }| TYPE 'I'.
      RETURN.
    ENDIF.
    MESSAGE |DBG dblclick: line { fr_line } kw={ kw-name } calls={ lines( kw-tt_calls ) }| TYPE 'S'.

    DATA lv_target_vline   TYPE i.
    DATA lv_target_include TYPE program.

    CASE kw-name.

      WHEN 'CLASS' OR 'INTERFACE'.
        " Find the statement by line
        LOOP AT prog-scan->statements INTO DATA(ls_stmt).
          READ TABLE prog-scan->tokens INDEX ls_stmt-from INTO DATA(ls_kw_tok).
          IF sy-subrc = 0 AND ls_kw_tok-row = kw-line. EXIT. ENDIF.
        ENDLOOP.
        CHECK sy-subrc = 0.
        READ TABLE prog-scan->tokens INDEX ls_stmt-from + 1 INTO DATA(ls_tok).
        CHECK sy-subrc = 0.
        DATA(lv_cls_name) = ls_tok-str.
        READ TABLE prog-scan->tokens INDEX ls_stmt-from + 2 INTO ls_tok.
        DATA(lv_kw2) = COND string( WHEN sy-subrc = 0 THEN ls_tok-str ELSE '' ).
        READ TABLE prog-scan->tokens INDEX ls_stmt-from + 3 INTO DATA(ls_tok3).
        DATA(lv_kw3) = COND string( WHEN sy-subrc = 0 THEN ls_tok3-str ELSE '' ).
        READ TABLE ms_sources-tt_class_defs WITH KEY class = lv_cls_name INTO DATA(ls_cd).
        CHECK sy-subrc = 0.
        CASE lv_kw2.
          WHEN 'IMPLEMENTATION'.
            lv_target_include = ls_cd-def_include.
            lv_target_vline   = ls_cd-def_line.
          WHEN 'DEFINITION'.
            IF lv_kw3 = 'DEFERRED'.
              lv_target_include = ls_cd-def_include.
              lv_target_vline   = ls_cd-def_line.
            ELSE.
              lv_target_include = ls_cd-impl_include.
              lv_target_vline   = ls_cd-impl_line.
            ENDIF.
          WHEN OTHERS.
            RETURN.
        ENDCASE.
        " Convert the real line → the virtual line in the target include
        IF lv_target_include IS NOT INITIAL AND lv_target_vline > 0.
          READ TABLE ms_sources-tt_progs WITH KEY include = lv_target_include INTO DATA(lv_tprog).
          IF sy-subrc = 0.
            DATA(lr_tkw) = REF #( lv_tprog-t_keywords ).
            IF lv_tprog-v_keywords IS NOT INITIAL. lr_tkw = REF #( lv_tprog-v_keywords ). ENDIF.
            LOOP AT lr_tkw->* INTO DATA(tkw) WHERE line = lv_target_vline. EXIT. ENDLOOP.
            IF sy-subrc = 0. lv_target_vline = tkw-v_line. ENDIF.
          ENDIF.
        ENDIF.

      WHEN 'METHOD'.
        " Read the method name from the tokens
        LOOP AT prog-scan->statements INTO ls_stmt.
          READ TABLE prog-scan->tokens INDEX ls_stmt-from INTO ls_kw_tok.
          IF sy-subrc = 0 AND ls_kw_tok-row = kw-line. EXIT. ENDIF.
        ENDLOOP.
        CHECK sy-subrc = 0.
        READ TABLE prog-scan->tokens INDEX ls_stmt-from + 1 INTO ls_tok.
        CHECK sy-subrc = 0.
        DATA(lv_meth_name) = ls_tok-str.
        " Find the signature in def_include via tt_calls_line
        READ TABLE ms_sources-tt_calls_line
          WITH KEY include = kw-include eventtype = 'METHOD' eventname = lv_meth_name
          INTO DATA(ls_cl).
        IF sy-subrc = 0 AND ls_cl-def_include IS NOT INITIAL AND ls_cl-def_line > 0.
          " Jump to METHODS name in def_include (CU/CO/CI include)
          lv_target_include = ls_cl-def_include.
          lv_target_vline   = ls_cl-def_line.
          " Convert the real line → the virtual line
          READ TABLE ms_sources-tt_progs WITH KEY include = lv_target_include INTO DATA(lv_defprog).
          IF sy-subrc = 0.
            DATA(lr_defkw) = REF #( lv_defprog-t_keywords ).
            IF lv_defprog-v_keywords IS NOT INITIAL. lr_defkw = REF #( lv_defprog-v_keywords ). ENDIF.
            LOOP AT lr_defkw->* INTO DATA(defkw) WHERE line = lv_target_vline. EXIT. ENDLOOP.
            IF sy-subrc = 0. lv_target_vline = defkw-v_line. ENDIF.
          ENDIF.
        ELSE.
          " Fallback — jump to ENDMETHOD in the same include
          LOOP AT lr_kw->* INTO DATA(kw2) WHERE name = 'ENDMETHOD' AND index > kw-index.
            lv_target_vline   = kw2-v_line.
            lv_target_include = m_prg-include.
            EXIT.
          ENDLOOP.
        ENDIF.

      WHEN 'METHODS' OR 'CLASS-METHODS'.
        " Read the method name
        LOOP AT prog-scan->statements INTO ls_stmt.
          READ TABLE prog-scan->tokens INDEX ls_stmt-from INTO ls_kw_tok.
          IF sy-subrc = 0 AND ls_kw_tok-row = kw-line. EXIT. ENDIF.
        ENDLOOP.
        CHECK sy-subrc = 0.
        READ TABLE prog-scan->tokens INDEX ls_stmt-from + 1 INTO ls_tok.
        CHECK sy-subrc = 0.
        lv_meth_name = ls_tok-str.
        " Find the method body in the include via tt_calls_line
        READ TABLE ms_sources-tt_calls_line
          WITH KEY eventtype = 'METHOD' eventname = lv_meth_name
          INTO ls_cl.
        IF sy-subrc = 0 AND ls_cl-include IS NOT INITIAL.
          " Jump to METHOD name in the CM include
          lv_target_include = ls_cl-include.
          " Find the v_line of the METHOD line in the CM include
          READ TABLE ms_sources-tt_progs WITH KEY include = lv_target_include INTO DATA(lv_implprog).
          IF sy-subrc = 0.
            DATA(lr_implkw) = REF #( lv_implprog-t_keywords ).
            IF lv_implprog-v_keywords IS NOT INITIAL. lr_implkw = REF #( lv_implprog-v_keywords ). ENDIF.
            LOOP AT lr_implkw->* INTO DATA(implkw) WHERE name = 'METHOD'.
              READ TABLE lv_implprog-scan->statements INDEX implkw-index INTO DATA(ls_impl_stmt).
              IF sy-subrc = 0.
                READ TABLE lv_implprog-scan->tokens INDEX ls_impl_stmt-from + 1 INTO DATA(ls_impl_tok).
                IF sy-subrc = 0 AND ls_impl_tok-str = lv_meth_name.
                  lv_target_vline = implkw-v_line.
                  IF lv_target_vline = 0. lv_target_vline = implkw-line. ENDIF.
                  EXIT.
                ENDIF.
              ENDIF.
            ENDLOOP.
          ENDIF.
        ENDIF.

      WHEN 'INCLUDE'.
        " Read the include program name from the tokens and jump to line 1
        LOOP AT prog-scan->statements INTO ls_stmt.
          READ TABLE prog-scan->tokens INDEX ls_stmt-from INTO ls_kw_tok.
          IF sy-subrc = 0 AND ls_kw_tok-row = kw-line. EXIT. ENDIF.
        ENDLOOP.
        IF sy-subrc = 0.
          READ TABLE prog-scan->tokens INDEX ls_stmt-from + 1 INTO ls_tok.
          IF sy-subrc = 0.
            lv_target_include = CONV #( ls_tok-str ).
            lv_target_vline   = 1.
          ENDIF.
        ENDIF.

      WHEN 'ENDMETHOD'.
        " → jump to the opening METHOD
        LOOP AT lr_kw->* INTO kw2 WHERE name = 'METHOD' AND index < kw-index.
          lv_target_vline   = kw2-v_line.
          lv_target_include = m_prg-include.
        ENDLOOP.

      WHEN 'PERFORM'.
        " Read the form name from the tokens, look it up in tt_calls_line
        LOOP AT prog-scan->statements INTO ls_stmt.
          READ TABLE prog-scan->tokens INDEX ls_stmt-from INTO ls_kw_tok.
          IF sy-subrc = 0 AND ls_kw_tok-row = kw-line. EXIT. ENDIF.
        ENDLOOP.
        IF sy-subrc = 0.
          READ TABLE prog-scan->tokens INDEX ls_stmt-from + 1 INTO ls_tok.
          IF sy-subrc = 0.
            DATA(lv_form_name) = ls_tok-str.
            READ TABLE ms_sources-tt_calls_line
              WITH KEY eventtype = 'FORM' eventname = lv_form_name
              INTO DATA(ls_form_cl).
            IF sy-subrc = 0.
              lv_target_include = ls_form_cl-include.
              " Find the v_line of the FORM line in the include
              READ TABLE ms_sources-tt_progs WITH KEY include = lv_target_include INTO DATA(ls_form_prog).
              IF sy-subrc = 0.
                DATA(lr_fkw) = REF #( ls_form_prog-t_keywords ).
                IF ls_form_prog-v_keywords IS NOT INITIAL. lr_fkw = REF #( ls_form_prog-v_keywords ). ENDIF.
                LOOP AT lr_fkw->* INTO DATA(fkw) WHERE name = 'FORM' AND index = ls_form_cl-index. EXIT. ENDLOOP.
                IF sy-subrc = 0.
                  lv_target_vline = fkw-v_line.
                ENDIF.
              ENDIF.
            ENDIF.
          ENDIF.
        ENDIF.

      WHEN OTHERS.
        " Double-click on a recorded call (obj->meth( ), meth( ), CALL METHOD,
        " CALL FUNCTION, chained/old/new syntax) → jump to its implementation.

        " Calls are parsed lazily — trigger the statement parse on demand,
        " same as the flow builder does via parse_tokens( i_stmt_idx ).
        IF kw-tt_calls IS INITIAL AND kw-calls_parsed = abap_false.
          DATA lv_ctx_class TYPE string.
          DATA lv_ctx_evty  TYPE string.
          DATA lv_ctx_evn   TYPE string.
          CLEAR: lv_ctx_class, lv_ctx_evty, lv_ctx_evn.
          " Containing unit (class/method) of the clicked include — needed
          " for variable type resolution inside the parser
          READ TABLE ms_sources-tt_calls_line
            WITH KEY include = kw-include INTO DATA(ls_ctx_cl).
          IF sy-subrc = 0.
            lv_ctx_class = ls_ctx_cl-class.
            lv_ctx_evty  = ls_ctx_cl-eventtype.
            lv_ctx_evn   = ls_ctx_cl-eventname.
          ENDIF.
          zcl_ace_parser=>parse_tokens(
            EXPORTING
              i_program  = CONV #( COND string( WHEN kw-program IS NOT INITIAL
                                                THEN kw-program ELSE m_prg-program ) )
              i_include  = CONV #( kw-include )
              i_stmt_idx = kw-index
              i_class    = lv_ctx_class
              i_evtype   = lv_ctx_evty
              i_ev_name  = lv_ctx_evn
            CHANGING
              cs_source  = ms_sources ).
          " Re-read: parse_tokens fills tt_calls in tt_progs-t_keywords
          READ TABLE ms_sources-tt_progs WITH KEY include = kw-include INTO DATA(ls_reprog).
          IF sy-subrc = 0.
            READ TABLE ls_reprog-t_keywords WITH KEY index = kw-index INTO DATA(ls_rekw).
            IF sy-subrc = 0. kw-tt_calls = ls_rekw-tt_calls. ENDIF.
          ENDIF.
        ENDIF.

        IF kw-tt_calls IS INITIAL.
          MESSAGE |DBG dblclick: kw={ kw-name } line { fr_line } — no calls after parse| TYPE 'I'.
          RETURN.
        ENDIF.

        " The clicked word (double-click selection in the editor, or the
        " hyperlink text in HTML view) — used to pick the right call when
        " the line contains several.
        DATA(lv_word) = to_upper( condense( i_word ) ).

        DATA ls_call LIKE LINE OF kw-tt_calls.
        CLEAR ls_call.
        IF lv_word IS NOT INITIAL.
          LOOP AT kw-tt_calls INTO DATA(ls_c) WHERE name = lv_word.
            ls_call = ls_c. EXIT.
          ENDLOOP.
        ENDIF.
        IF ls_call-name IS INITIAL.
          READ TABLE kw-tt_calls INDEX 1 INTO ls_call.
        ENDIF.
        IF ls_call-name IS INITIAL.
          MESSAGE |DBG dblclick: word={ lv_word } — no matching call entry| TYPE 'I'.
          RETURN.
        ENDIF.
        MESSAGE |DBG dblclick: word={ lv_word } call={ ls_call-class }/{ ls_call-event }/{ ls_call-name }| TYPE 'S'.

        " Find the implementation of the called unit in the parsed data
        DATA ls_tgt_cl LIKE LINE OF ms_sources-tt_calls_line.
        CLEAR ls_tgt_cl.
        IF ls_call-class IS NOT INITIAL.
          READ TABLE ms_sources-tt_calls_line
            WITH KEY class = ls_call-class eventtype = ls_call-event
                     eventname = ls_call-name
            INTO ls_tgt_cl.
        ENDIF.
        IF ls_tgt_cl-include IS INITIAL.
          " No class recorded (or not found under it) — match by name only
          READ TABLE ms_sources-tt_calls_line
            WITH KEY eventtype = ls_call-event eventname = ls_call-name
            INTO ls_tgt_cl.
        ENDIF.
        IF ls_tgt_cl-include IS INITIAL.
          " Not in the parsed set (standard FM/class etc.) → open externally
          navigate_external( ls_call ).
          RETURN.
        ENDIF.

        lv_target_include = ls_tgt_cl-include.
        " Locate the METHOD/FORM/FUNCTION keyword of the implementation
        " (by its statement index) to get the target viewer line
        READ TABLE ms_sources-tt_progs WITH KEY include = lv_target_include INTO lv_tprog.
        IF sy-subrc = 0.
          lr_tkw = REF #( lv_tprog-t_keywords ).
          IF lv_tprog-v_keywords IS NOT INITIAL. lr_tkw = REF #( lv_tprog-v_keywords ). ENDIF.
          LOOP AT lr_tkw->* INTO tkw WHERE index = ls_tgt_cl-index. EXIT. ENDLOOP.
          IF sy-subrc = 0.
            lv_target_vline = COND #( WHEN tkw-v_line > 0 THEN tkw-v_line ELSE tkw-line ).
          ELSE.
            MESSAGE |DBG dblclick: stmt index { ls_tgt_cl-index } not found in keywords of { lv_target_include }| TYPE 'I'.
          ENDIF.
        ELSE.
          MESSAGE |DBG dblclick: target include { lv_target_include } not in tt_progs| TYPE 'I'.
        ENDIF.

    ENDCASE.

    IF lv_target_vline <= 0.
      MESSAGE |DBG dblclick: kw={ kw-name } — no target line resolved| TYPE 'S'.
      RETURN.
    ENDIF.

    " Record the ORIGIN in the navigation history — without it NAV_BACK has
    " nowhere to return to when the start position was never navigated to.
    push_nav_entry( i_include = m_prg-include i_line = fr_line ).

    IF lv_target_include <> m_prg-include AND lv_target_include IS NOT INITIAL.
      m_prg-include = lv_target_include.
      set_program( lv_target_include ).
    ENDIF.
    set_program_line( lv_target_vline ).
    set_nav_caption( lv_target_include ).

  ENDMETHOD.


  method ON_STACK_DOUBLE_CLICK.
      READ TABLE mo_viewer->mo_window->mt_stack INDEX row INTO DATA(stack).
      MOVE-CORRESPONDING stack TO mo_viewer->mo_window->m_prg.
      MOVE-CORRESPONDING stack TO mo_viewer->ms_stack.
      mo_viewer->mo_window->m_prg-program = stack-prg.
      mo_viewer->show( ).
      CASE stack-eventtype.
        WHEN 'FUNCTION'.
          mo_viewer->mo_window->mo_box->set_caption( |FM: { stack-eventname }| ).
        WHEN OTHERS.
          mo_viewer->mo_window->mo_box->set_caption( |{ stack-program } : { stack-eventname }| ).
      ENDCASE.
  endmethod.


  method SET_MIXPROG_LINE.
      TYPES: lntab TYPE STANDARD TABLE OF i.
      DATA: lines TYPE lntab, flag TYPE boolean, programs TYPE TABLE OF program.
      FIELD-SYMBOLS: <line> TYPE i, <point> TYPE ts_bpoint.
      mo_code_viewer->remove_all_marker( 2 ).
      mo_code_viewer->remove_all_marker( 4 ).
      LOOP AT mo_viewer->mo_window->ms_sources-tt_progs INTO DATA(prog) WHERE include <> 'Code_Flow_Mix'.
        COLLECT prog-program INTO programs.
      ENDLOOP.
      READ TABLE mo_viewer->mo_window->ms_sources-tt_progs WITH KEY include = 'Code_Flow_Mix' INTO prog.
      flag = abap_true.
      DO 2 TIMES.
        LOOP AT programs INTO DATA(program).
          CALL METHOD cl_abap_debugger=>read_breakpoints
            EXPORTING main_program = program flag_other_session = flag
            IMPORTING breakpoints_complete = DATA(points)
            EXCEPTIONS c_call_error = 1 generate = 2 wrong_parameters = 3 OTHERS = 4.
          LOOP AT points INTO DATA(point).
            CLEAR lines.
            READ TABLE prog-t_keywords WITH KEY include = point-include line = point-line INTO DATA(keyword).
            IF sy-subrc = 0.
              APPEND INITIAL LINE TO lines ASSIGNING <line>.
              <line> = keyword-v_line.
              APPEND INITIAL LINE TO mt_bpoints ASSIGNING <point>.
              MOVE-CORRESPONDING point TO <point>.
              IF flag IS INITIAL. <point>-type = 'S'. ELSE. <point>-type = 'E'. ENDIF.
            ENDIF.
          ENDLOOP.
        ENDLOOP.
        IF flag IS NOT INITIAL.
          mo_code_viewer->set_marker( EXPORTING marker_number = 4 marker_lines = lines ).
        ELSE.
          mo_code_viewer->set_marker( EXPORTING marker_number = 2 marker_lines = lines ).
        ENDIF.
        CLEAR flag.
      ENDDO.
      IF i_line IS NOT INITIAL.
        CLEAR lines.
        APPEND INITIAL LINE TO lines ASSIGNING <line>.
        <line> = i_line.
        mo_code_viewer->set_marker( EXPORTING marker_number = 7 marker_lines = lines ).
        mo_code_viewer->select_lines( EXPORTING from_line = i_line to_line = i_line ).
      ENDIF.
      mo_code_viewer->clear_line_markers( 'S' ).
      mo_code_viewer->draw( ).
  endmethod.


  METHOD show_parse_time.
    DATA: lv_ts2 TYPE timestampl, lv_sec TYPE tzntstmpl, lv_str(20) TYPE c.
    GET TIME STAMP FIELD lv_ts2.
    CALL METHOD cl_abap_tstmp=>subtract
      EXPORTING tstmp1 = lv_ts2 tstmp2 = i_ts1 RECEIVING r_secs = lv_sec.
    WRITE lv_sec TO lv_str LEFT-JUSTIFIED DECIMALS 3.
    CONDENSE lv_str NO-GAPS.
    MESSAGE |parse_tokens: { lv_str } sec| TYPE 'I'.
  ENDMETHOD.


  METHOD parse_program.

    DATA lv_ts1 TYPE timestampl.
    IF mo_viewer->mv_show_parse_time = abap_true. GET TIME STAMP FIELD lv_ts1. ENDIF.
    ZCL_ACE_PARSER=>parse(
      EXPORTING i_program = i_include i_include = i_include
      CHANGING cs_source = mo_viewer->mo_window->ms_sources ).
    IF mo_viewer->mv_show_parse_time = abap_true. show_parse_time( lv_ts1 ). ENDIF.
    IF m_step IS INITIAL.
      DATA(ls_ctx) = ms_code_context.
      zcl_ace_source_parser=>code_execution_scanner(
        i_program = i_include i_include = i_include io_walk = me
        i_evtype = ls_ctx-evtype i_evname = ls_ctx-evname i_class = ls_ctx-class ).
    ENDIF.

  ENDMETHOD.


  METHOD set_program.
    IF i_include = 'VIRTUAL'.
      LOOP AT ms_sources-tt_progs ASSIGNING FIELD-SYMBOL(<sp_virt>).
        CLEAR <sp_virt>-selected.
      ENDLOOP.
      READ TABLE ms_sources-tt_progs WITH KEY include = 'VIRTUAL' ASSIGNING <sp_virt>.
      IF sy-subrc = 0.
        <sp_virt>-selected = abap_true.
        mo_code_viewer->set_text( table = <sp_virt>-source_tab ).
        refresh_html_view( ).
      ENDIF.
      RETURN.
    ENDIF.
    parse_program( i_include ).
    LOOP AT ms_sources-tt_progs ASSIGNING FIELD-SYMBOL(<sp_prog>).
      CLEAR <sp_prog>-selected.
    ENDLOOP.
    READ TABLE ms_sources-tt_progs WITH KEY include = i_include ASSIGNING <sp_prog>.
    IF sy-subrc = 0.
      <sp_prog>-selected = abap_true.
      " The include on display is decided here, not by whoever called: some
      " callers set M_PRG-INCLUDE only afterwards, and the HTML view and the
      " scheme, both refreshed below, would then render the previous unit.
      m_prg-include = i_include.
      IF <sp_prog>-v_source IS NOT INITIAL.
        mo_code_viewer->set_text( table = <sp_prog>-v_source ).
      ELSE.
        mo_code_viewer->set_text( table = <sp_prog>-source_tab ).
      ENDIF.
      refresh_html_view( ).
      " An open scheme follows the code: double-clicking through to another
      " method redraws it for that method. Expansion state is per unit —
      " the line numbers it refers to mean nothing in the next one.
      CLEAR mt_scheme_exp.
      refresh_scheme( ).
    ENDIF.
  ENDMETHOD.


  method SET_PROGRAM_LINE.
      TYPES: lntab TYPE STANDARD TABLE OF i.
      DATA: lines TYPE lntab, line_num TYPE i.
      FIELD-SYMBOLS: <line> TYPE i, <point> TYPE ts_bpoint.

      " The single place where navigation history is written
      IF i_line IS NOT INITIAL AND m_prg-include IS NOT INITIAL AND mv_nav_silent IS INITIAL.
        push_nav_entry( i_include = m_prg-include i_line = i_line ).
      ENDIF.
      CLEAR mv_nav_silent.

      mo_code_viewer->remove_all_marker( 2 ).
      mo_code_viewer->remove_all_marker( 4 ).
      mo_code_viewer->remove_all_marker( 7 ).
      CLEAR mt_bpoints.
      READ TABLE mo_viewer->mo_window->ms_sources-tt_progs WITH KEY include = m_prg-include INTO DATA(prog_cur).
      DATA(lr_kw) = REF #( prog_cur-t_keywords ).
      IF prog_cur-v_keywords IS NOT INITIAL. lr_kw = REF #( prog_cur-v_keywords ). ENDIF.
      DATA lt_includes TYPE STANDARD TABLE OF program WITH EMPTY KEY.
      DATA lv_inc      TYPE program.
      LOOP AT lr_kw->* INTO DATA(lv_kw_inc).
        lv_inc = lv_kw_inc-include.
        IF lv_inc IS NOT INITIAL.
          READ TABLE lt_includes WITH KEY table_line = lv_inc TRANSPORTING NO FIELDS.
          IF sy-subrc <> 0. APPEND lv_inc TO lt_includes. ENDIF.
        ENDIF.
      ENDLOOP.
      IF lt_includes IS INITIAL. lv_inc = m_prg-include. APPEND lv_inc TO lt_includes. ENDIF.
      CALL METHOD cl_abap_debugger=>read_breakpoints
        EXPORTING main_program = mo_viewer->mo_window->m_prg-program
        IMPORTING breakpoints_complete = DATA(points)
        EXCEPTIONS c_call_error = 1 generate = 2 wrong_parameters = 3 OTHERS = 4.
      LOOP AT points INTO DATA(point).
        READ TABLE lt_includes WITH KEY table_line = point-include TRANSPORTING NO FIELDS.
        CHECK sy-subrc = 0.
        LOOP AT lr_kw->* INTO DATA(bp_kw) WHERE include = point-include AND line = point-line. EXIT. ENDLOOP.
        IF sy-subrc = 0.
          APPEND INITIAL LINE TO lines ASSIGNING <line>.
          <line> = bp_kw-v_line.
          READ TABLE mt_bpoints TRANSPORTING NO FIELDS WITH KEY include = point-include line = point-line.
          IF sy-subrc <> 0.
            APPEND INITIAL LINE TO mt_bpoints ASSIGNING <point>.
            MOVE-CORRESPONDING point TO <point>. <point>-type = 'S'.
          ENDIF.
        ENDIF.
      ENDLOOP.
      mo_code_viewer->set_marker( EXPORTING marker_number = 2 marker_lines = lines ).
      CLEAR lines.
      LOOP AT lt_includes INTO lv_inc.
        CALL METHOD cl_abap_debugger=>read_breakpoints
          EXPORTING main_program = lv_inc flag_other_session = abap_true
          IMPORTING breakpoints_complete = points
          EXCEPTIONS c_call_error = 1 generate = 2 wrong_parameters = 3 OTHERS = 4.
        LOOP AT points INTO point WHERE include = lv_inc.
          LOOP AT lr_kw->* INTO bp_kw WHERE include = point-include AND line = point-line. EXIT. ENDLOOP.
          IF sy-subrc = 0.
            APPEND INITIAL LINE TO lines ASSIGNING <line>. <line> = bp_kw-v_line.
            READ TABLE mt_bpoints TRANSPORTING NO FIELDS WITH KEY include = point-include line = point-line.
            IF sy-subrc <> 0.
              APPEND INITIAL LINE TO mt_bpoints ASSIGNING <point>.
              MOVE-CORRESPONDING point TO <point>. <point>-type = 'E'.
            ENDIF.
          ENDIF.
        ENDLOOP.
      ENDLOOP.
      mo_code_viewer->set_marker( EXPORTING marker_number = 4 marker_lines = lines ).
      IF i_line IS NOT INITIAL.
        CLEAR lines.
        APPEND INITIAL LINE TO lines ASSIGNING <line>. <line> = i_line.
        mo_code_viewer->set_marker( EXPORTING marker_number = 7 marker_lines = lines ).
        mo_code_viewer->select_lines( EXPORTING from_line = i_line to_line = i_line ).
      ENDIF.
      mo_code_viewer->clear_line_markers( 'S' ).
      mo_code_viewer->draw( ).
  endmethod.


  METHOD show_coverage.
    DATA: split TYPE TABLE OF string.
    CLEAR: mt_watch, mt_coverage.
    LOOP AT mt_steps INTO DATA(step).
      READ TABLE mt_stack WITH KEY include = step-include TRANSPORTING NO FIELDS.
      IF sy-subrc <> 0.
        APPEND INITIAL LINE TO mt_stack ASSIGNING FIELD-SYMBOL(<stack>).
        MOVE-CORRESPONDING step TO <stack>.
        SPLIT <stack>-program AT '=' INTO TABLE split.
        <stack>-prg = <stack>-program.
        <stack>-program = VALUE #( split[ 1 ] OPTIONAL ).
      ENDIF.
      IF step-include <> mo_viewer->mo_window->m_prg-include. CONTINUE. ENDIF.
    ENDLOOP.
    IF mt_stack IS INITIAL.
      SORT ms_sources-tt_progs BY stack.
      LOOP AT ms_sources-tt_progs INTO DATA(prog) WHERE program IS NOT INITIAL.
        CHECK prog-t_keywords IS NOT INITIAL.
        APPEND INITIAL LINE TO mt_stack ASSIGNING <stack>.
        MOVE-CORRESPONDING prog TO <stack>.
        SPLIT <stack>-program AT '=' INTO TABLE split.
        <stack>-prg = <stack>-program.
        <stack>-program = VALUE #( split[ 1 ] OPTIONAL ).
        <stack>-stacklevel = prog-stack.
        DATA(pos) = strlen( <stack>-program ).
        pos = pos - 2.
        IF pos > 0.
          DATA(incl) = <stack>-include+pos(2).
          SELECT SINGLE funcname FROM tfdir
            WHERE pname_main = @<stack>-program AND include = @incl
            INTO @<stack>-eventname.
          IF sy-subrc = 0. <stack>-eventtype = 'FUNCTION'. CONTINUE. ENDIF.
        ENDIF.
        DATA: cl_key        TYPE seoclskey, meth_includes TYPE seop_methods_w_include.
        cl_key = <stack>-program.
        CALL FUNCTION 'SEO_CLASS_GET_METHOD_INCLUDES'
          EXPORTING
            clskey                       = cl_key
          IMPORTING
            includes                     = meth_includes
          EXCEPTIONS
            _internal_class_not_existing = 1
            OTHERS                       = 2.
        IF sy-subrc = 0.
          READ TABLE meth_includes[] WITH KEY incname = <stack>-include INTO DATA(include).
          IF sy-subrc = 0.
            <stack>-eventtype = 'METHOD'. <stack>-eventname = include-cpdkey-cpdname.
          ENDIF.
        ENDIF.
        SPLIT <stack>-include AT '=' INTO TABLE split.
        CASE VALUE string( split[ lines( split ) ] OPTIONAL ).
          WHEN 'CP'.    <stack>-eventtype = 'Class Pool'.
          WHEN 'CU'.    <stack>-eventtype = 'Public Section'.
          WHEN 'CI'.    <stack>-eventtype = 'Private Section'.
          WHEN 'CO'.    <stack>-eventtype = 'Protected Section'.
          WHEN 'IU'.    <stack>-eventtype = 'Interface Public Section'.
          WHEN 'CCAU'.  <stack>-eventtype = 'Unit Test Classes'.
          WHEN 'CCIMP'. <stack>-eventtype = 'Local helper classes'.
          WHEN 'CCDEF'. <stack>-eventtype = 'Local Definitions/Implementations'.
          WHEN 'CCMAC'. <stack>-eventtype = 'Macros'.
        ENDCASE.
      ENDLOOP.
    ENDIF.
    SORT mt_coverage. DELETE ADJACENT DUPLICATES FROM mt_coverage.
  ENDMETHOD.


  METHOD apply_depth.
    CLEAR: mt_steps, m_step,
           mo_viewer->mo_window->mt_stack, mo_viewer->mo_window->mt_calls.
    READ TABLE mo_viewer->mo_window->ms_sources-tt_progs
      WITH KEY selected = abap_true INTO DATA(source).
    IF sy-subrc <> 0 OR source-include = 'Code_Flow_Mix' OR source-include = 'VIRTUAL'.
      LOOP AT mo_viewer->mo_window->ms_sources-tt_progs INTO source
        WHERE include <> 'Code_Flow_Mix' AND include <> 'VIRTUAL'. EXIT.
      ENDLOOP.
    ENDIF.
    CLEAR: mt_steps, m_step,
           mo_viewer->mo_window->mt_stack, mo_viewer->mo_window->mt_calls.
            DATA(ls_ctx) = mo_viewer->mo_window->ms_code_context.
        IF ls_ctx-evtype = 'EVENT'."IS NOT INITIAL.
          zcl_ace_source_parser=>code_execution_scanner(
            i_program = mo_viewer->mo_window->m_prg-program
            i_include = source-include io_walk = me
            i_evtype = ls_ctx-evtype
            i_evname = ls_ctx-evname ).

        ELSEIF ls_ctx-evtype IS NOT INITIAL.
          DATA(ls_sc) = mo_viewer->mo_window->ms_sel_call.
          zcl_ace_source_parser=>parse_call(
            i_index = ls_sc-index i_e_name = ls_ctx-evname i_e_type = ls_ctx-evtype
            i_class = ls_ctx-class i_program = CONV #( ls_sc-program )
            i_include = CONV #( ls_sc-include ) i_stack = 0 io_walk = me ).

        ELSE.
          zcl_ace_source_parser=>code_execution_scanner(
            i_program = mo_viewer->mo_window->m_prg-program
            i_include = source-include io_walk = me ).
        ENDIF.

*    DATA(ls_ctx) = mo_viewer->mo_window->ms_code_context.
*        IF ls_ctx-evtype IS NOT INITIAL.
*          DATA(ls_sc) = mo_viewer->mo_window->ms_sel_call.
*          zcl_ace_source_parser=>parse_call(
*            i_index = ls_sc-index i_e_name = ls_ctx-evname i_e_type = ls_ctx-evtype
*            i_class = ls_ctx-class i_program = CONV #( ls_sc-program )
*            i_include = CONV #( ls_sc-include ) i_stack = 0 io_walk = me ).
*
*        ELSE.
*          IF ls_ctx-evtype <> 'EVENT'.
*            zcl_ace_source_parser=>code_execution_scanner(
*              i_program = mo_viewer->mo_window->m_prg-program
*              i_include = mo_viewer->mo_window->m_prg-program io_walk = me
*              i_evtype = ls_ctx-evtype
*              i_evname = ls_ctx-evname ).
*          ELSE.
*            zcl_ace_source_parser=>code_execution_scanner(
*              i_program = mo_viewer->mo_window->m_prg-program
*              i_include = mo_viewer->mo_window->m_prg-program io_walk = me ).
*          ENDIF.
*        ENDIF.
    mo_viewer->mo_window->show_coverage( ).
    mo_viewer->mo_window->show_stack( ).
    IF mo_mermaid IS NOT INITIAL AND mo_mermaid->mo_box IS NOT INITIAL.
      mo_mermaid->refresh( ).
    ENDIF.
    mo_toolbar->set_button_info( EXPORTING fcode = 'DEPTH' text = |Depth { m_hist_depth }| ).
    IF mo_viewer->mo_window->m_prg-include = 'Code_Flow_Mix'.
      mo_viewer->get_code_mix( ).
      mo_viewer->mo_window->show_stack( ).
    ENDIF.
  ENDMETHOD.


  METHOD open_in_adt.
    " Build an adt:// URL for the object currently on display and hand it
    " to the OS. If Eclipse with ADT is installed, it registers the adt://
    " protocol and jumps straight to the object (and line) in the editor.
    DATA: lv_include TYPE progname,
          lv_object  TYPE string,
          lv_path    TYPE string,
          lv_line    TYPE i,
          lv_url     TYPE string.

    lv_include = m_prg-include.
    IF lv_include IS INITIAL OR lv_include = 'Code_Flow_Mix' OR lv_include = 'VIRTUAL'.
      lv_include = m_prg-program.
    ENDIF.
    IF lv_include IS INITIAL.
      MESSAGE 'No source on display' TYPE 'S' DISPLAY LIKE 'W'.
      RETURN.
    ENDIF.

    " Current cursor line in the editor (best effort)
    IF mo_code_viewer IS NOT INITIAL.
      mo_code_viewer->get_selection_pos(
        IMPORTING from_line = lv_line
        EXCEPTIONS OTHERS = 1 ).
      IF sy-subrc <> 0. CLEAR lv_line. ENDIF.
    ENDIF.

    IF lv_include CS '='.
      " Class pool include (ZCL_X====CM001 / CP / CU ...) -> global class
      SPLIT lv_include AT '=' INTO lv_object DATA(lv_rest).
      lv_path = |oo/classes/{ lv_object }/source/main|.
    ELSE.
      SELECT SINGLE subc FROM trdir INTO @DATA(lv_subc) WHERE name = @lv_include.
      CASE lv_subc.
        WHEN 'K'. " class pool main program without '=' (unlikely, but safe)
          lv_object = lv_include.
          lv_path = |oo/classes/{ lv_object }/source/main|.
        WHEN 'I'.
          IF m_prg-program CP 'SAPL*' AND lv_include CP 'L*'.
            " Function group include -> open the function group
            lv_object = m_prg-program+4.
            lv_path = |functions/groups/{ lv_object }/source/main|.
          ELSE.
            lv_object = lv_include.
            lv_path = |programs/includes/{ lv_object }/source/main|.
          ENDIF.
        WHEN OTHERS. " '1', 'M', 'S' ... -> executable / module pool program
          lv_object = lv_include.
          lv_path = |programs/programs/{ lv_object }/source/main|.
      ENDCASE.
    ENDIF.

    " Namespaced objects: '/' must be URL-encoded inside the object name
    lv_path = replace( val = lv_path sub = lv_object
                       with = replace( val = lv_object sub = '/' with = '%2f' occ = 0 ) ).
    lv_url = to_lower( |adt://{ sy-sysid }/sap/bc/adt/{ lv_path }| ).
    IF lv_line > 0.
      lv_url = |{ lv_url }#start={ lv_line },1|.
    ENDIF.

    cl_gui_frontend_services=>execute(
      EXPORTING document = lv_url
      EXCEPTIONS OTHERS  = 1 ).
    IF sy-subrc <> 0.
      MESSAGE |Cannot open ADT link: { lv_url }| TYPE 'S' DISPLAY LIKE 'E'.
    ELSE.
      MESSAGE |ADT: { lv_url }| TYPE 'S'.
    ENDIF.
  ENDMETHOD.


  method SHOW_STACK.
      IF mo_salv_stack IS INITIAL.
        cl_salv_table=>factory(
          EXPORTING r_container = mo_tables_container
          IMPORTING r_salv_table = mo_salv_stack CHANGING t_table = mt_stack ).
        DATA: o_column TYPE REF TO cl_salv_column.
        DATA(o_columns) = mo_salv_stack->get_columns( ).
        o_column ?= o_columns->get_column( 'STEP' ).
        o_column->set_output_length( '3' ). o_column->set_short_text( 'STEP' ).
        o_column ?= o_columns->get_column( 'STACKLEVEL' ).
        o_column->set_output_length( '5' ).
        o_column ?= o_columns->get_column( 'PROGRAM' ).
        o_column->set_output_length( '20' ).
        o_column->set_long_text( 'Program/Class' ). o_column->set_medium_text( 'Program/Class' ).
        o_column ?= o_columns->get_column( 'EVENTTYPE' ).
        o_column->set_output_length( '10' ).
        o_column->set_long_text( 'Code TYPE' ). o_column->set_medium_text( 'Code TYPE' ).
        o_column ?= o_columns->get_column( 'INCLUDE' ).
        o_column->set_output_length( '40' ).
        o_column ?= o_columns->get_column( 'EVENTTYPE' ).
        o_column->set_output_length( '20' ).
        o_column ?= o_columns->get_column( 'EVENTNAME' ).
        o_column->set_output_length( '30' ).
        DATA(o_event) = mo_salv_stack->get_event( ).
        SET HANDLER on_stack_double_click FOR o_event.
        mo_salv_stack->display( ).
      ELSE.
        mo_salv_stack->refresh( ).
      ENDIF.
  endmethod.


  METHOD push_nav_entry.
    " When not at the end of the history, drop the "future" entries
    IF mv_nav_idx < lines( mt_nav_history ).
      DELETE mt_nav_history FROM mv_nav_idx + 1.
    ENDIF.
    " Never record the same entry twice in a row
    IF mt_nav_history IS NOT INITIAL.
      DATA(ls_last) = mt_nav_history[ lines( mt_nav_history ) ].
      IF ls_last-include = i_include AND ls_last-line = i_line.
        RETURN.
      ENDIF.
    ENDIF.
    APPEND VALUE ts_nav_entry( include = i_include line = i_line ) TO mt_nav_history.
    mv_nav_idx = lines( mt_nav_history ).
  ENDMETHOD.


  METHOD set_nav_caption.
    DATA lv_cap TYPE char200.

    " Explicit unit info wins (passed on navigation to a known target)
    IF i_evname IS NOT INITIAL.
      CASE i_evtype.
        WHEN 'METHOD'.
          lv_cap = COND #( WHEN i_class IS NOT INITIAL
                           THEN |{ i_class }->{ i_evname }|
                           ELSE |{ i_evname }| ).
        WHEN 'FUNCTION'.
          lv_cap = |FM: { i_evname }|.
        WHEN 'FORM'.
          lv_cap = |FORM { i_evname }|.
        WHEN OTHERS.
          lv_cap = |{ i_evtype } { i_evname }|.
      ENDCASE.
    ELSE.
      " Derive from parsed data by include
      READ TABLE ms_sources-tt_calls_line WITH KEY include = i_include INTO DATA(ls_cl).
      IF sy-subrc = 0 AND ls_cl-eventname IS NOT INITIAL.
        CASE ls_cl-eventtype.
          WHEN 'METHOD'.
            lv_cap = |{ ls_cl-class }->{ ls_cl-eventname }|.
          WHEN 'FUNCTION'.
            lv_cap = |FM: { ls_cl-eventname }|.
          WHEN 'FORM'.
            lv_cap = |FORM { ls_cl-eventname }|.
          WHEN OTHERS.
            lv_cap = |{ ls_cl-eventtype } { ls_cl-eventname }|.
        ENDCASE.
      ENDIF.
    ENDIF.

    " CLASS->METHOD already says everything; the CP / CM005 include pair
    " behind it is technical noise. Only units without a name of their own
    " fall back to the program and include.
    IF lv_cap IS INITIAL.
      READ TABLE ms_sources-tt_progs WITH KEY include = i_include INTO DATA(ls_pr).
      DATA(lv_prog) = COND string( WHEN sy-subrc = 0 AND ls_pr-program IS NOT INITIAL
                                   THEN ls_pr-program ELSE CONV #( m_prg-program ) ).
      lv_cap = COND #( WHEN lv_prog IS NOT INITIAL AND lv_prog <> i_include
                       THEN |{ lv_prog } - { i_include }|
                       ELSE |{ i_include }| ).
    ENDIF.
    IF mo_box IS NOT INITIAL.
      mo_box->set_caption( lv_cap ).
    ENDIF.
  ENDMETHOD.


  METHOD navigate_external.
    " The call target is not part of the parsed sources (e.g. a standard
    " FM or class) — open it in the SAP workbench editor instead.
    DATA lv_obj_type TYPE seu_obj.
    DATA lv_obj_name TYPE string.

    CASE i_call-event.
      WHEN 'FUNCTION'.
        lv_obj_type = 'FUNC'.
        lv_obj_name = i_call-name.
      WHEN 'METHOD'.
        IF i_call-class IS INITIAL. RETURN. ENDIF.
        lv_obj_type = 'CLAS'.
        lv_obj_name = i_call-class.
      WHEN OTHERS.
        RETURN.
    ENDCASE.

    DATA lv_obj_name_c TYPE e071-obj_name.
    lv_obj_name_c = lv_obj_name.
    CALL FUNCTION 'RS_TOOL_ACCESS'
      EXPORTING
        operation           = 'SHOW'
        object_name         = lv_obj_name_c
        object_type         = lv_obj_type
        in_new_window       = abap_true
      EXCEPTIONS
        not_executed        = 1
        invalid_object_type = 2
        OTHERS              = 3.
    IF sy-subrc <> 0.
      MESSAGE |Cannot open { lv_obj_type } { lv_obj_name } (rc={ sy-subrc })| TYPE 'S' DISPLAY LIKE 'E'.
    ENDIF.
  ENDMETHOD.
ENDCLASS.
