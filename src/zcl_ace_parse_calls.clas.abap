CLASS zcl_ace_parse_calls DEFINITION
  PUBLIC
  CREATE PUBLIC.

  PUBLIC SECTION.
    INTERFACES zif_ace_stmt_handler.

    "! Resolves the declared type of a variable from IS_SOURCE-T_VARS.
    "! Scopes are tried in order: locals of the current class/event, then
    "! attributes of the current class, then program globals.
    "! I_ANY_SCOPE adds a final fallback that accepts the first declaration
    "! of that name anywhere in the program — for callers that have no
    "! class/event context to narrow by (SET HANDLER resolution). Leave it
    "! off where an unresolved name is meaningful, e.g. CLS=>METH( , where
    "! a miss is what identifies CLS as a class rather than a variable.
    CLASS-METHODS resolve_var_type
      IMPORTING
        !is_source     TYPE zif_ace_parse_data=>ts_parse_data
        !i_program     TYPE program
        !i_evtype      TYPE string
        !i_evname      TYPE string
        !i_varname     TYPE string
        !i_class       TYPE string  OPTIONAL
        !i_any_scope   TYPE abap_bool DEFAULT abap_false
      RETURNING
        VALUE(rv_type) TYPE string .

protected section.
private section.

  data MV_CLASS_NAME type STRING .
  data MV_EVENT_TYPE type STRING .
  data MV_EVENT_NAME type STRING .
  data MV_IN_IMPL type ABAP_BOOL .
  data MV_SUPER_CLS type STRING .
  data MV_SUPER type STRING .

  " Lazily built lists (a CONSTANTS literal is limited to 255 chars,
  " so they are concatenated at runtime on first use):
  " mv_builtin_funcs — built-in functions and constructor expressions that
  " look like functional method calls (NAME( … )) but must not be recorded;
  " mv_skip_keywords — statement keywords that never contain method calls
  " (declarations, SQL, …), skipped by the generic fallback scan.
  class-data MV_BUILTIN_FUNCS type STRING .
  class-data MV_SKIP_KEYWORDS type STRING .

  " Resolves a reference chain like OBJ->MO_ATTR or CLS=>ATTR->SUB
  " to the class of the last segment.
  methods RESOLVE_CHAIN
    importing
      !IS_SOURCE type ZIF_ACE_PARSE_DATA=>TS_PARSE_DATA
      !I_PROGRAM type PROGRAM
      !I_EVTYPE type STRING
      !I_EVNAME type STRING
      !I_CHAIN type STRING
    returning
      value(RV_TYPE) type STRING .
  methods IS_BUILTIN
    importing
      !I_NAME type STRING
    returning
      value(RV_BUILTIN) type ABAP_BOOL .
  methods GET_SUPER
    importing
      !IS_SOURCE type ZIF_ACE_PARSE_DATA=>TS_PARSE_DATA
    returning
      value(RV_SUPER) type STRING .
  methods PARSE_STMT_CALLS
    importing
      !IO_SCAN type ref to CL_CI_SCAN
      !I_STMT_IDX type I
      !I_PROGRAM type PROGRAM
      !I_INCLUDE type PROGRAM
    changing
      !CS_SOURCE type ZIF_ACE_PARSE_DATA=>TS_PARSE_DATA .
  " Linear scan: recognises obj->meth( / cls=>meth( / NEW cls( and collects BINDINGS
  METHODS factory_targets
    IMPORTING is_source TYPE zif_ace_parse_data=>ts_parse_data
              i_program TYPE program
              is_call TYPE zif_ace_parse_data=>ts_calls
    RETURNING VALUE(rt_calls) TYPE zif_ace_parse_data=>tt_calls.

  methods COLLECT_METHOD_CALLS
    importing
      !IO_SCAN type ref to CL_CI_SCAN
      !I_STMT type SSTMNT
      !I_PROGRAM type PROGRAM
    changing
      !CS_SOURCE type ZIF_ACE_PARSE_DATA=>TS_PARSE_DATA
      !CT_CALLS type zif_ace_parse_data=>tt_calls .
ENDCLASS.



CLASS ZCL_ACE_PARSE_CALLS IMPLEMENTATION.


  METHOD zif_ace_stmt_handler~handle.

    CHECK i_stmt_idx > 0.

    READ TABLE io_scan->statements INDEX i_stmt_idx INTO DATA(ls_stmt).
    CHECK sy-subrc = 0.
    READ TABLE io_scan->tokens INDEX ls_stmt-from INTO DATA(ls_kw).
    CHECK sy-subrc = 0.

    mv_class_name = i_class.
    mv_event_name = i_ev_name.
    mv_event_type = i_evtype.

*    CASE ls_kw-str.
**      WHEN 'CLASS' OR 'INTERFACE'.
**        READ TABLE io_scan->tokens INDEX ls_stmt-from + 1 INTO DATA(ls_name).
**        IF sy-subrc = 0.
**          IF mv_class_name <> ls_name-str. CLEAR: mv_super_cls, mv_super. ENDIF.
**          mv_class_name = ls_name-str.
**          mv_in_impl    = abap_false.
**          IF ls_kw-str = 'CLASS'.
**            LOOP AT io_scan->tokens FROM ls_stmt-from TO ls_stmt-to INTO DATA(ls_t).
**              IF ls_t-str = 'IMPLEMENTATION'. mv_in_impl = abap_true. RETURN. ENDIF.
**            ENDLOOP.
**          ENDIF.
**        ENDIF.
**        RETURN.
**      WHEN 'ENDCLASS' OR 'ENDINTERFACE'.
**        CLEAR: mv_class_name, mv_in_impl, mv_event_type, mv_event_name, mv_super_cls, mv_super.
**        RETURN.
*      WHEN 'METHOD'.
*        mv_event_type = 'METHOD'.
*        READ TABLE io_scan->tokens INDEX ls_stmt-from + 1 INTO data(ls_name).
*        IF sy-subrc = 0. mv_event_name = ls_name-str. ENDIF.
*        RETURN.
**      WHEN 'ENDMETHOD'.
**        CLEAR: mv_event_type, mv_event_name. RETURN.
**      WHEN 'FORM'.
**        mv_event_type = 'FORM'.
**        READ TABLE io_scan->tokens INDEX ls_stmt-from + 1 INTO ls_name.
**        IF sy-subrc = 0. mv_event_name = ls_name-str. ENDIF.
**        RETURN.
**      WHEN 'ENDFORM'.
**        CLEAR: mv_event_type, mv_event_name. RETURN.
*      WHEN 'FUNCTION'.
*        mv_event_type = 'FUNCTION'.
*        READ TABLE io_scan->tokens INDEX ls_stmt-from + 1 INTO ls_name.
*        IF sy-subrc = 0.
*          mv_event_name = ls_name-str.
*          REPLACE ALL OCCURRENCES OF '''' IN mv_event_name WITH ''.
*        ENDIF.
*        RETURN.
**      WHEN 'ENDFUNCTION'.
**        CLEAR: mv_event_type, mv_event_name. RETURN.
*      WHEN 'MODULE'.
*        mv_event_type = 'MODULE'.
*        READ TABLE io_scan->tokens INDEX ls_stmt-from + 1 INTO ls_name.
*        IF sy-subrc = 0. mv_event_name = ls_name-str. ENDIF.
*        RETURN.
**      WHEN 'ENDMODULE'.
**        CLEAR: mv_event_type, mv_event_name. RETURN.
**      WHEN 'START-OF-SELECTION' OR 'END-OF-SELECTION'
**        OR 'INITIALIZATION' OR 'TOP-OF-PAGE' OR 'END-OF-PAGE'
**        OR 'AT' OR 'GET'.
**        mv_event_type = 'EVENT'.
**        mv_event_name = ls_kw-str.
**        RETURN.
*    ENDCASE.
*
*    CHECK mv_event_type IS NOT INITIAL.

    parse_stmt_calls(
      EXPORTING io_scan    = io_scan
                i_stmt_idx = i_stmt_idx
                i_program  = i_program
                i_include  = i_include
      CHANGING  cs_source  = cs_source ).

  ENDMETHOD.


  METHOD get_super.
    CHECK mv_class_name IS NOT INITIAL.
    IF mv_super_cls = mv_class_name.
      rv_super = mv_super. RETURN.
    ENDIF.
    READ TABLE is_source-tt_class_defs WITH KEY class = mv_class_name INTO DATA(ls_cd).
    IF sy-subrc = 0 AND ls_cd-super IS NOT INITIAL.
      rv_super = ls_cd-super.
    ELSE.
      SELECT SINGLE refclsname FROM seometarel
        WHERE clsname = @mv_class_name AND reltype = '1'
        INTO @rv_super.
    ENDIF.
    mv_super_cls = mv_class_name.
    mv_super     = rv_super.
  ENDMETHOD.


  METHOD resolve_var_type.
    " t_vars is pre-sorted by (program, eventtype, eventname, name)
    " before this pass runs — so READ with BINARY SEARCH is O(log n).

    " 1. Local scope (restricted to the current class when known,
    "    otherwise a same-named local of another class could match)
    READ TABLE is_source-t_vars
      WITH KEY program   = i_program
               class     = i_class
               eventtype = i_evtype
               eventname = i_evname
               name      = i_varname
      INTO DATA(ls_var).

    IF sy-subrc = 0 AND ls_var-type IS NOT INITIAL.
      rv_type = ls_var-type.
      RETURN.
    ENDIF.

    " 2. Attributes of the current class (eventtype = '', eventname = '')
    READ TABLE is_source-t_vars
      WITH KEY program   = i_program
               class     = i_class
               eventtype = ''
               eventname = ''
               name      = i_varname
      INTO ls_var.
    IF sy-subrc = 0 AND ls_var-type IS NOT INITIAL.
      rv_type = ls_var-type.
      RETURN.
    ENDIF.

    " 3. Globals (class = '', eventtype = '', eventname = '')
    READ TABLE is_source-t_vars
      WITH KEY program   = i_program
               class     = ''
               eventtype = ''
               eventname = ''
               name      = i_varname
      INTO ls_var.
    IF sy-subrc = 0 AND ls_var-type IS NOT INITIAL.
      rv_type = ls_var-type.
      RETURN.
    ENDIF.

    " 4. No scope to narrow by — take the first declaration of that name
    "    anywhere in the program. Opt-in, see I_ANY_SCOPE.
    IF i_any_scope = abap_true.
      READ TABLE is_source-t_vars
        WITH KEY program = i_program
                 name    = i_varname
        INTO ls_var.
      IF sy-subrc = 0.
        rv_type = ls_var-type.
      ENDIF.
    ENDIF.
  ENDMETHOD.


  METHOD resolve_chain.
    " OBJ->ATTR[->ATTR2…] or CLS=>ATTR[->…]: resolve the head, then walk
    " each attribute through the type of the previous segment.
    DATA lt_seg TYPE string_table.
    DATA lv_cur TYPE string.

    SPLIT i_chain AT '->' INTO TABLE lt_seg.
    READ TABLE lt_seg INDEX 1 INTO DATA(lv_head).
    IF sy-subrc <> 0 OR lv_head IS INITIAL. RETURN. ENDIF.

    IF lv_head CS '=>'.
      SPLIT lv_head AT '=>' INTO DATA(lv_hcls) DATA(lv_hattr).
      LOOP AT is_source-t_vars INTO DATA(ls_hv)
        WHERE class = lv_hcls AND name = lv_hattr AND type IS NOT INITIAL.
        lv_cur = ls_hv-type. EXIT.
      ENDLOOP.
    ELSEIF lv_head = 'ME'.
      lv_cur = mv_class_name.
    ELSE.
      lv_cur = resolve_var_type(
        is_source = is_source i_program = i_program
        i_evtype  = i_evtype  i_evname  = i_evname
        i_varname = lv_head   i_class   = mv_class_name ).
    ENDIF.
    IF lv_cur IS INITIAL. RETURN. ENDIF.

    LOOP AT lt_seg FROM 2 INTO DATA(lv_attr).
      DATA(lv_next) = ``.
      LOOP AT is_source-t_vars INTO DATA(ls_av)
        WHERE class = lv_cur AND name = lv_attr AND type IS NOT INITIAL.
        lv_next = ls_av-type. EXIT.
      ENDLOOP.
      IF lv_next IS INITIAL. RETURN. ENDIF.
      lv_cur = lv_next.
    ENDLOOP.
    rv_type = lv_cur.
  ENDMETHOD.


  METHOD is_builtin.
    IF mv_builtin_funcs IS INITIAL.
      mv_builtin_funcs =
        ` ABS CEIL FLOOR FRAC SIGN TRUNC IPOW NMAX NMIN SQRT EXP LOG LOG10 SIN COS TAN`
        && ` ASIN ACOS ATAN SINH COSH TANH ROUND RESCALE CHARLEN DBMAXLEN NUMOFCHAR STRLEN`
        && ` XSTRLEN LINES BOOLC BOOLX XSDBOOL CONCAT_LINES_OF CONDENSE ESCAPE MATCH REPEAT`
        && ` REPLACE REVERSE SEGMENT SHIFT_LEFT SHIFT_RIGHT SUBSTRING SUBSTRING_AFTER`
        && ` SUBSTRING_BEFORE SUBSTRING_FROM SUBSTRING_TO TO_LOWER TO_MIXED TO_UPPER FROM_MIXED`
        && ` TRANSLATE CMAX CMIN COUNT COUNT_ANY_OF COUNT_ANY_NOT_OF DISTANCE FIND FIND_END`
        && ` FIND_ANY_OF FIND_ANY_NOT_OF CONTAINS CONTAINS_ANY_OF CONTAINS_ANY_NOT_OF`
        && ` LINE_EXISTS LINE_INDEX UTCLONG_CURRENT UTCLONG_ADD UTCLONG_DIFF`
        && ` CORRESPONDING FILTER REDUCE EXACT VALUE CONV REF CAST COND SWITCH DATA FINAL FIELD-SYMBOL `.
    ENDIF.
    rv_builtin = xsdbool( mv_builtin_funcs CS | { i_name } | ).
  ENDMETHOD.


  METHOD factory_targets.
    " Resolve only an inline factory result in the caller's own scope.
    READ TABLE is_source-t_vars INTO DATA(ls_var)
      WITH KEY program = i_program class = mv_class_name
               eventtype = mv_event_type eventname = mv_event_name name = is_call-outer.
    CHECK sy-subrc = 0 AND ls_var-factory IS NOT INITIAL.
    DATA(lv_owner) = mv_class_name.
    DATA(lv_method) = ls_var-factory.
    IF lv_method CS '=>'.
      SPLIT ls_var-factory AT '=>' INTO lv_owner lv_method.
    ELSEIF lv_method CP 'ME->*'.
      lv_method = substring( val = lv_method off = 4 ).
    ENDIF.
    CHECK lv_owner IS NOT INITIAL AND strlen( lv_owner ) <= 30.
    cl_abap_typedescr=>describe_by_name(
      EXPORTING p_name = lv_owner RECEIVING p_descr_ref = DATA(lo_desc)
      EXCEPTIONS OTHERS = 1 ).
    CHECK sy-subrc = 0 AND lo_desc IS INSTANCE OF cl_abap_classdescr.
    DATA(lo_class) = CAST cl_abap_classdescr( lo_desc ).
    READ TABLE lo_class->methods INTO DATA(ls_method) WITH KEY name = lv_method.
    CHECK sy-subrc = 0.
    READ TABLE ls_method-parameters INTO DATA(ls_result)
      WITH KEY parm_kind = cl_abap_objectdescr=>returning.
    CHECK sy-subrc = 0 AND ls_result-type_kind = cl_abap_typedescr=>typekind_oref.
    lo_class->get_method_parameter_type(
      EXPORTING p_method_name = ls_method-name p_parameter_name = ls_result-name
      RECEIVING p_descr_ref = DATA(lo_param) EXCEPTIONS OTHERS = 1 ).
    CHECK sy-subrc = 0 AND lo_param IS INSTANCE OF cl_abap_refdescr.
    DATA(lo_target) = CAST cl_abap_refdescr( lo_param )->get_referenced_type( ).
    DATA(ls_call) = is_call.
    IF lo_target IS INSTANCE OF cl_abap_classdescr.
      ls_call-class = lo_target->get_relative_name( ).
      APPEND ls_call TO rt_calls.
      RETURN.
    ENDIF.
    CHECK lo_target IS INSTANCE OF cl_abap_intfdescr.
    IF ls_call-name NS '~'.
      ls_call-name = |{ lo_target->get_relative_name( ) }~{ is_call-name }|.
    ENDIF.

    " Keep every direct assignment to RETURNING across CASE / IF branches.
    DATA ls_key TYPE seoclskey.
    DATA lt_includes TYPE seop_methods_w_include.
    ls_key-clsname = lv_owner.
    CALL FUNCTION 'SEO_CLASS_GET_METHOD_INCLUDES'
      EXPORTING clskey = ls_key IMPORTING includes = lt_includes
      EXCEPTIONS OTHERS = 1.
    CHECK sy-subrc = 0.
    READ TABLE lt_includes INTO DATA(ls_inc) WITH KEY cpdkey-cpdname = lv_method.
    CHECK sy-subrc = 0.
    DATA lt_source TYPE string_table.
    READ REPORT ls_inc-incname INTO lt_source STATE 'A'.
    CHECK sy-subrc = 0.
    DATA lt_tokens TYPE STANDARD TABLE OF stokes WITH EMPTY KEY.
    DATA lt_stmts TYPE STANDARD TABLE OF sstmnt WITH EMPTY KEY.
    SCAN ABAP-SOURCE lt_source TOKENS INTO lt_tokens STATEMENTS INTO lt_stmts.
    CHECK sy-subrc = 0.
    LOOP AT lt_stmts INTO DATA(ls_stmt).
      CHECK ls_stmt-to >= ls_stmt-from + 3.
      CHECK lt_tokens[ ls_stmt-from ]-str = ls_result-name
        AND lt_tokens[ ls_stmt-from + 1 ]-str = '='
        AND lt_tokens[ ls_stmt-from + 2 ]-str = 'NEW'.
      DATA(lv_token) = lt_tokens[ ls_stmt-from + 3 ]-str.
      FIND REGEX '^([A-Z0-9_/]+)\($' IN lv_token SUBMATCHES ls_call-class.
      CHECK sy-subrc = 0 AND strlen( ls_call-class ) <= 30.
      IF NOT line_exists( rt_calls[ class = ls_call-class ] ).
        APPEND ls_call TO rt_calls.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

METHOD collect_method_calls.
    DATA lv_tstr     TYPE string.
    DATA lv_arrow    TYPE string.
    DATA lv_left     TYPE string.
    DATA lv_right    TYPE string.
    DATA lv_rpart    TYPE string.
    DATA lv_dummy    TYPE string.
    DATA ls_prev     LIKE LINE OF io_scan->tokens.
    DATA ls_next     LIKE LINE OF io_scan->tokens.
    DATA lv_c        TYPE zif_ace_parse_data=>ts_calls.
    DATA lv_rtype    TYPE string.
    DATA lt_bind     TYPE zif_ace_parse_data=>tt_param_bindings.
    DATA ls_b        TYPE zif_ace_parse_data=>ts_param_binding.
    DATA lv_single   TYPE string.
    DATA lv_pos      TYPE abap_bool.
    DATA lv_lhs      TYPE string.
    DATA lv_call_cls TYPE string.
    DATA lv_pref     TYPE string.
    DATA lv_ret      TYPE string.
    DATA lv_scan     TYPE i.
    DATA ls_sa       LIKE LINE OF io_scan->tokens.
    DATA ls_eq       LIKE LINE OF io_scan->tokens.
    DATA ls_val      LIKE LINE OF io_scan->tokens.
    DATA lv_sa_str   TYPE string.
    DATA lv_val_str  TYPE string.

    " In a statement of the form  VAR = expr, token[from] is the LHS variable
    " and token[from+1] is '='. That first token must not be taken for a call,
    " but the search must not stop there — the right-hand side can hold
    " several calls: RV = A * FUNC1(...) + FUNC2(...).
    DATA(lv_ti) = i_stmt-from.

    WHILE lv_ti <= i_stmt-to.
      READ TABLE io_scan->tokens INDEX lv_ti INTO DATA(ls_t).
      IF sy-subrc <> 0. EXIT. ENDIF.
      lv_tstr = ls_t-str.
      CLEAR: lv_arrow, lv_left, lv_right, lv_rpart, lv_dummy.

      " ── Recognise a call token ────────────────────────────────────
      " Split at the LAST arrow so that multi-level access
      " (obj->attr->meth( / cls=>attr->meth() yields the real method name
      " and the full reference chain on the left.
      DATA lv_p_inst TYPE i.
      DATA lv_p_stat TYPE i.
      lv_p_inst = find( val = lv_tstr sub = '->' occ = -1 ).
      lv_p_stat = find( val = lv_tstr sub = '=>' occ = -1 ).

      IF lv_p_stat >= 0 AND lv_p_stat > lv_p_inst AND lv_tstr CS '('.
        lv_arrow = '=>'.
        lv_left  = substring( val = lv_tstr len = lv_p_stat ).
        lv_rpart = substring( val = lv_tstr off = lv_p_stat + 2 ).
        SPLIT lv_rpart AT '(' INTO lv_right lv_dummy.

      ELSEIF lv_p_inst >= 0 AND lv_tstr CS '('.
        lv_arrow = '->'.
        lv_left  = substring( val = lv_tstr len = lv_p_inst ).
        lv_rpart = substring( val = lv_tstr off = lv_p_inst + 2 ).
        SPLIT lv_rpart AT '(' INTO lv_right lv_dummy.
        IF lv_left IS INITIAL OR lv_left CO ')'.
          READ TABLE io_scan->tokens INDEX lv_ti - 1 INTO DATA(ls_m1).
          READ TABLE io_scan->tokens INDEX lv_ti - 2 INTO DATA(ls_m2).
          IF ls_m2-str = 'NEW' AND ls_m1-str CS '('.
            lv_left = ls_m1-str.
            REPLACE ALL OCCURRENCES OF '(' IN lv_left WITH ''.
            REPLACE ALL OCCURRENCES OF ')' IN lv_left WITH ''.
            CONDENSE lv_left NO-GAPS.
            lv_arrow = '=>'.
          ELSE.
            READ TABLE io_scan->tokens INDEX lv_ti - 3 INTO DATA(ls_m3).
            READ TABLE io_scan->tokens INDEX lv_ti - 4 INTO DATA(ls_m4).
            IF ls_m4-str = 'NEW' AND ls_m2-str = '('.
              lv_left  = ls_m3-str.
              lv_arrow = '=>'.
            ENDIF.
          ENDIF.
        ENDIF.

      ELSEIF lv_tstr = '=>' OR lv_tstr = '->'.
        lv_arrow = lv_tstr.
        READ TABLE io_scan->tokens INDEX lv_ti - 1 INTO ls_prev.
        READ TABLE io_scan->tokens INDEX lv_ti + 1 INTO ls_next.
        IF sy-subrc = 0 AND ls_next-str CS '(' AND NOT ls_next-str CO '()'.
          lv_left  = ls_prev-str.
          lv_right = ls_next-str.
          REPLACE ALL OCCURRENCES OF '(' IN lv_right WITH ''.
          lv_ti += 1.
          IF lv_tstr = '->' AND ( ls_prev-str IS INITIAL OR ls_prev-str CO ')' ).
            READ TABLE io_scan->tokens INDEX lv_ti - 2 INTO DATA(ls_nk1).
            READ TABLE io_scan->tokens INDEX lv_ti - 3 INTO DATA(ls_nk2).
            READ TABLE io_scan->tokens INDEX lv_ti - 4 INTO DATA(ls_nk3).
            IF ls_nk2-str = 'NEW' AND ls_nk1-str CS '('.
              lv_left = ls_nk1-str.
              REPLACE ALL OCCURRENCES OF '(' IN lv_left WITH ''.
              CONDENSE lv_left NO-GAPS.
              lv_arrow = '=>'.
            ELSEIF ls_nk3-str = 'NEW' AND ls_nk1-str = '('.
              lv_left  = ls_nk2-str.
              lv_arrow = '=>'.
            ENDIF.
          ENDIF.
        ELSE.
          lv_ti += 1. CONTINUE.
        ENDIF.

      ELSEIF lv_tstr = 'NEW'.
        READ TABLE io_scan->tokens INDEX lv_ti + 1 INTO ls_next.
        IF sy-subrc = 0 AND ls_next-str CS '('.
          lv_arrow = '=>'.
          lv_left  = ls_next-str.
          REPLACE ALL OCCURRENCES OF '(' IN lv_left WITH ''.
          CONDENSE lv_left NO-GAPS.
          " NEW #( ) — the class is inferred by the compiler, nothing to record
          IF lv_left = '#'.
            lv_ti += 1. CONTINUE.
          ENDIF.
          lv_right = 'CONSTRUCTOR'.
          lv_ti += 1.
        ELSE.
          lv_ti += 1. CONTINUE.
        ENDIF.

      ELSEIF lv_tstr CA '(' AND NOT lv_tstr CS '->' AND NOT lv_tstr CS '=>'.
        READ TABLE io_scan->tokens INDEX lv_ti + 1 INTO DATA(ls_after).
        IF ls_after-str = '='.
          lv_ti += 1. CONTINUE.
        ENDIF.
        " The method name is everything before the first '(' — a token like
        " FOO(BAR) must not collapse into FOOBAR, and DATA(LV_X) / VALUE(…)
        " style tokens are filtered out via the builtin list.
        DATA(lv_par_off) = find( val = lv_tstr sub = '(' ).
        IF lv_par_off <= 0.
          lv_ti += 1. CONTINUE.
        ENDIF.
        lv_right = substring( val = lv_tstr len = lv_par_off ).
        CONDENSE lv_right NO-GAPS.
        " Built-in functions and constructor expressions are not method calls
        IF lv_right IS INITIAL OR is_builtin( lv_right ) = abap_true.
          CLEAR lv_right.
          lv_ti += 1. CONTINUE.
        ENDIF.
        " Length/offset specifications lv_x(10) / lv_x+2(3) are not calls
        DATA(lv_par_rem) = substring( val = lv_tstr off = lv_par_off + 1 ).
        REPLACE ALL OCCURRENCES OF ')' IN lv_par_rem WITH ''.
        CONDENSE lv_par_rem NO-GAPS.
        IF lv_right CA '+'
          OR ( lv_par_rem IS NOT INITIAL AND lv_par_rem CO '0123456789*' ).
          CLEAR lv_right.
          lv_ti += 1. CONTINUE.
        ENDIF.
        " Implicit self-call: record ONLY when such a method really exists —
        " otherwise every FUNC( token (unknown builtins, macros, …) becomes
        " a phantom call and floods the diagrams.
        READ TABLE cs_source-tt_calls_line
          WITH KEY eventtype = 'METHOD' eventname = lv_right
          TRANSPORTING NO FIELDS.
        IF sy-subrc <> 0.
          READ TABLE cs_source-tt_calls_line
            WITH KEY eventtype = 'FORM' eventname = lv_right
            TRANSPORTING NO FIELDS.
        ENDIF.
        IF sy-subrc <> 0.
          CLEAR lv_right.
          lv_ti += 1. CONTINUE.
        ENDIF.
        lv_arrow = '->'.
        lv_left  = 'ME'.

      ELSE.
        lv_ti += 1. CONTINUE.
      ENDIF.

      REPLACE ALL OCCURRENCES OF '(' IN lv_right WITH ''.
      REPLACE ALL OCCURRENCES OF ')' IN lv_right WITH ''.
      CONDENSE lv_right NO-GAPS.
      IF lv_right IS INITIAL. lv_ti += 1. CONTINUE. ENDIF.

      " ── Build the call record ─────────────────────────────────────
      CLEAR lv_c.
      lv_c-event = 'METHOD'.
      lv_c-name  = lv_right.
      " Leftover ')' from a chained call ( a->b( )->c( ) ) is not a variable —
      " record the call by name only instead of a garbage outer reference.
      IF lv_left CO ')' AND lv_left IS NOT INITIAL.
        CLEAR lv_left.
      ENDIF.

      IF lv_left = 'ME'.
        lv_c-class = mv_class_name.
      ELSEIF lv_left = 'SUPER'.
        lv_c-super = abap_true.
        lv_c-class = COND #( WHEN mv_super IS NOT INITIAL THEN mv_super ELSE mv_class_name ).
      ELSEIF lv_left CS '->' OR lv_left CS '=>'.
        " Multi-level access: obj->attr->meth( / cls=>attr->meth(
        lv_rtype = resolve_chain(
          is_source = cs_source i_program = i_program
          i_evtype  = mv_event_type i_evname = mv_event_name
          i_chain   = lv_left ).
        lv_c-class = lv_rtype.
        lv_c-outer = lv_left.
        lv_c-inner = lv_right.
      ELSE.
        lv_rtype = resolve_var_type(
          is_source = cs_source i_program = i_program
          i_evtype  = mv_event_type i_evname = mv_event_name
          i_varname = lv_left   i_class   = mv_class_name ).
        IF lv_rtype IS NOT INITIAL.
          lv_c-class = lv_rtype.
          lv_c-outer = lv_left.
          lv_c-inner = lv_right.
        ELSEIF lv_arrow = '=>'.
          lv_c-class = lv_left.
        ELSE.
          lv_c-outer = lv_left.
          lv_c-inner = lv_right.
        ENDIF.
      ENDIF.

      " ── CONSTRUCTOR: record it only when actually defined ─────────
      IF lv_c-name = 'CONSTRUCTOR' AND lv_c-class IS NOT INITIAL.
        READ TABLE cs_source-tt_calls_line
          WITH KEY class     = lv_c-class
                   eventtype = 'METHOD'
                   eventname = 'CONSTRUCTOR'
          TRANSPORTING NO FIELDS.
        IF sy-subrc <> 0.
          lv_ti += 1. CONTINUE.
        ENDIF.
      ENDIF.

      lv_call_cls = COND #( WHEN lv_c-class IS NOT INITIAL THEN lv_c-class ELSE mv_class_name ).

      " ── LHS: lv_x = meth(…) → RETURNING ──────────────────────────
      " First check the token right before the call (the simple case).
      " If it is not '=', look for '=' near the statement start — the
      " rv_payment = iv_amount * get_factor( case, where '=' is far back.
      CLEAR lv_lhs.
      DATA(lv_lhs_pos) = lv_ti - 1.
      IF lv_lhs_pos >= i_stmt-from.
        READ TABLE io_scan->tokens INDEX lv_lhs_pos INTO DATA(ls_leq).
        IF ls_leq-str = '='.
          READ TABLE io_scan->tokens INDEX lv_lhs_pos - 1 INTO DATA(ls_lvar).
          IF sy-subrc = 0.
            lv_lhs = ls_lvar-str.
            REPLACE ALL OCCURRENCES OF 'DATA(' IN lv_lhs WITH ''.
            REPLACE ALL OCCURRENCES OF ')' IN lv_lhs WITH ''.
            CONDENSE lv_lhs NO-GAPS.
          ENDIF.
        ENDIF.
      ENDIF.
      " Fallback: rv_x = a * b * get_factor( — '=' sits at position from+1
      IF lv_lhs IS INITIAL.
        DATA(lv_stmt_eq_pos) = i_stmt-from + 1.
        IF lv_stmt_eq_pos <= i_stmt-to.
          READ TABLE io_scan->tokens INDEX lv_stmt_eq_pos INTO DATA(ls_stmt_eq).
          IF ls_stmt_eq-str = '='.
            READ TABLE io_scan->tokens INDEX i_stmt-from INTO DATA(ls_stmt_lhs).
            IF sy-subrc = 0.
              lv_lhs = ls_stmt_lhs-str.
              REPLACE ALL OCCURRENCES OF 'DATA(' IN lv_lhs WITH ''.
              REPLACE ALL OCCURRENCES OF ')' IN lv_lhs WITH ''.
              CONDENSE lv_lhs NO-GAPS.
            ENDIF.
          ENDIF.
        ENDIF.
      ENDIF.

      " ── Linear argument collection ────────────────────────────────
      CLEAR: lt_bind, lv_single, lv_pos.
      lv_pos  = abap_true.
      lv_scan = lv_ti + 1.
      DATA lv_cur_sec TYPE string.
      CLEAR lv_cur_sec.
      WHILE lv_scan <= i_stmt-to.
        READ TABLE io_scan->tokens INDEX lv_scan INTO ls_sa.
        IF sy-subrc <> 0. EXIT. ENDIF.
        lv_sa_str = ls_sa-str.
        IF lv_sa_str = ')' OR lv_sa_str CO ')'. EXIT. ENDIF.
        IF lv_sa_str = '(' OR lv_sa_str = ','. lv_scan += 1. CONTINUE. ENDIF.
        " EXCEPTIONS entries are not data bindings — stop collecting
        IF lv_sa_str = 'EXCEPTIONS'. EXIT. ENDIF.
        IF lv_sa_str = 'EXPORTING' OR lv_sa_str = 'IMPORTING' OR
           lv_sa_str = 'CHANGING'  OR lv_sa_str = 'RECEIVING'.
          lv_cur_sec = lv_sa_str.
          lv_pos = abap_false.
          lv_scan += 1. CONTINUE.
        ENDIF.
        CLEAR ls_eq.
        READ TABLE io_scan->tokens INDEX lv_scan + 1 INTO ls_eq.
        IF ls_eq-str = '='.
          CLEAR ls_val.
          READ TABLE io_scan->tokens INDEX lv_scan + 2 INTO ls_val.
          IF sy-subrc = 0.
            lv_pos = abap_false.
            lv_val_str = ls_val-str.
            REPLACE ALL OCCURRENCES OF ')' IN lv_val_str WITH ''.
            CONDENSE lv_val_str NO-GAPS.
            DATA(lv_bind_dir) = SWITCH char1( lv_cur_sec
              WHEN 'EXPORTING'  THEN 'I'
              WHEN 'IMPORTING'  THEN 'E'
              WHEN 'RECEIVING'  THEN 'E'
              WHEN 'CHANGING'   THEN 'C'
              ELSE                   'I' ).
            CLEAR ls_b. ls_b-inner = lv_sa_str. ls_b-outer = lv_val_str.
            ls_b-dir = lv_bind_dir.
            APPEND ls_b TO lt_bind.
            lv_scan += 3. CONTINUE.
          ENDIF.
        ENDIF.
        IF lv_pos = abap_true AND lv_single IS INITIAL AND lv_sa_str IS NOT INITIAL.
          lv_single = lv_sa_str.
          REPLACE ALL OCCURRENCES OF ')' IN lv_single WITH ''.
          CONDENSE lv_single NO-GAPS.
        ENDIF.
        lv_scan += 1.
      ENDWHILE.

      IF lv_pos = abap_true AND lv_single IS NOT INITIAL.
        CLEAR lv_pref.
        LOOP AT cs_source-t_params INTO DATA(ls_pm)
          WHERE program = i_program
            AND include = i_program
            AND class = lv_call_cls
            AND event = 'METHOD'
            AND name = lv_c-name
            AND type  = 'I'.
          IF ls_pm-preferred = 'X' OR lv_pref IS INITIAL. lv_pref = ls_pm-param. ENDIF.
          IF ls_pm-preferred = 'X'. EXIT. ENDIF.
        ENDLOOP.
        CLEAR ls_b. ls_b-outer = lv_single. ls_b-inner = lv_pref.
        APPEND ls_b TO lt_bind.
      ENDIF.

      " ── RETURNING: always bind when the parameter exists ──────────
      " inner = name of the RETURNING parameter; outer = LHS variable (may be empty)
      CLEAR lv_ret.
      LOOP AT cs_source-t_params INTO DATA(ls_ret)
        WHERE class = lv_call_cls AND event = 'METHOD'
          AND name  = lv_c-name   AND type  = 'R'.
        lv_ret = ls_ret-param. EXIT.
      ENDLOOP.
      IF lv_ret IS NOT INITIAL.
        CLEAR ls_b.
        ls_b-inner = lv_ret.
        ls_b-outer = lv_lhs.   " empty when there is no explicit assignment
        ls_b-dir   = 'E'.
        APPEND ls_b TO lt_bind.
      ENDIF.

      lv_c-bindings = lt_bind.
      IF lv_c-class IS INITIAL AND lv_c-outer IS NOT INITIAL AND lv_arrow = '->'.
        DATA(lt_targets) = factory_targets( is_source = cs_source i_program = i_program is_call = lv_c ).
        IF lt_targets IS NOT INITIAL.
          APPEND LINES OF lt_targets TO ct_calls.
          lv_ti += 1.
          CONTINUE.
        ENDIF.
      ENDIF.
      APPEND lv_c TO ct_calls.
      lv_ti += 1.
    ENDWHILE.
  ENDMETHOD.


  METHOD parse_stmt_calls.

    READ TABLE io_scan->statements INDEX i_stmt_idx INTO DATA(ls_stmt).
    CHECK sy-subrc = 0.
    READ TABLE io_scan->tokens INDEX ls_stmt-from INTO DATA(ls_kw_tok).
    CHECK sy-subrc = 0.

    DATA(lv_kw) = SWITCH string( ls_stmt-type
      WHEN 'C' THEN 'COMPUTE'
      WHEN 'D' THEN 'COMPUTE'
      WHEN 'A' THEN '+CALL_METHOD'
      ELSE          ls_kw_tok-str ).

    IF lv_kw = 'CALL'.
      READ TABLE io_scan->tokens INDEX ls_stmt-from + 1 INTO DATA(ls_tok2).
      IF sy-subrc = 0. lv_kw = |CALL { ls_tok2-str }|. ENDIF.
    ENDIF.

    IF lv_kw = 'RAISE'.
      READ TABLE io_scan->tokens INDEX ls_stmt-from + 1 INTO ls_tok2.
      IF sy-subrc = 0.
        CASE ls_tok2-str.
          WHEN 'EVENT'.     lv_kw = 'RAISE EVENT'.
          WHEN 'EXCEPTION'. lv_kw = 'RAISE EXCEPTION'.
          WHEN 'SHORTDUMP'. lv_kw = 'RAISE EXCEPTION'.
        ENDCASE.
      ENDIF.
    ENDIF.

    IF lv_kw = 'NEW'. lv_kw = 'COMPUTE'. ENDIF.

    " CREATE OBJECT may be classified as a generic call statement — force the
    " dedicated branch so the CONSTRUCTOR of the referenced class is recorded.
    IF ls_kw_tok-str = 'CREATE'.
      READ TABLE io_scan->tokens INDEX ls_stmt-from + 1 INTO ls_tok2.
      IF sy-subrc = 0 AND ls_tok2-str = 'OBJECT'. lv_kw = 'CREATE OBJECT'. ENDIF.
    ENDIF.

    DATA(lv_super) = get_super( is_source = cs_source ).
    DATA lt_new_calls TYPE zif_ace_parse_data=>tt_calls.

    CASE lv_kw.

      " ── PERFORM ──────────────────────────────────────────────────
      WHEN 'PERFORM'.
        READ TABLE io_scan->tokens INDEX ls_stmt-from + 1 INTO DATA(ls_tok).
        CHECK sy-subrc = 0.
        DATA ls_pf_call  TYPE zif_ace_parse_data=>ts_calls.
        DATA lv_pf_sec   TYPE string.
        DATA lv_pf_act_i TYPE i.
        DATA ls_pf_bind  TYPE zif_ace_parse_data=>ts_param_binding.
        ls_pf_call-event = 'FORM'.
        ls_pf_call-name  = ls_tok-str.
        DATA lt_pf_actuals   TYPE string_table.
        DATA lt_pf_act_dirs  TYPE TABLE OF char1 WITH EMPTY KEY.
        DATA lv_pf_cur_dir   TYPE char1 VALUE 'I'.
        DATA(lv_pf_i) = ls_stmt-from + 2.
        WHILE lv_pf_i <= ls_stmt-to.
          READ TABLE io_scan->tokens INDEX lv_pf_i INTO DATA(ls_pf_t).
          IF sy-subrc <> 0. EXIT. ENDIF.
          CASE ls_pf_t-str.
            WHEN 'USING'.    lv_pf_cur_dir = 'I'.
            WHEN 'CHANGING'. lv_pf_cur_dir = 'C'.
            WHEN 'TABLES'.   lv_pf_cur_dir = 'C'.
            WHEN OTHERS.
              IF ls_pf_t-str IS NOT INITIAL.
                APPEND ls_pf_t-str TO lt_pf_actuals.
                APPEND lv_pf_cur_dir TO lt_pf_act_dirs.
              ENDIF.
          ENDCASE.
          lv_pf_i += 1.
        ENDWHILE.
        DATA lt_pf_params TYPE TABLE OF zif_ace_parse_data=>ts_params WITH EMPTY KEY.
        lt_pf_params = VALUE #( FOR p IN cs_source-t_params
          WHERE ( event = 'FORM' AND name = ls_pf_call-name ) ( p ) ).
        SORT lt_pf_params BY line.
        lv_pf_act_i = 1.
        LOOP AT lt_pf_params INTO DATA(ls_pf_p).
          READ TABLE lt_pf_actuals  INDEX lv_pf_act_i INTO DATA(lv_pf_act).
          READ TABLE lt_pf_act_dirs INDEX lv_pf_act_i INTO DATA(lv_pf_dir).
          CLEAR ls_pf_bind.
          ls_pf_bind-outer = lv_pf_act.
          ls_pf_bind-inner = ls_pf_p-param.
          ls_pf_bind-dir   = COND #( WHEN lv_pf_dir IS NOT INITIAL THEN lv_pf_dir ELSE 'I' ).
          APPEND ls_pf_bind TO ls_pf_call-bindings.
          lv_pf_act_i += 1.
        ENDLOOP.
        IF lt_pf_params IS INITIAL.
          lv_pf_act_i = 1.
          LOOP AT lt_pf_actuals INTO DATA(lv_pf_only).
            READ TABLE lt_pf_act_dirs INDEX lv_pf_act_i INTO DATA(lv_pf_only_dir).
            CLEAR ls_pf_bind.
            ls_pf_bind-outer = lv_pf_only.
            ls_pf_bind-dir   = COND #( WHEN lv_pf_only_dir IS NOT INITIAL THEN lv_pf_only_dir ELSE 'I' ).
            APPEND ls_pf_bind TO ls_pf_call-bindings.
            lv_pf_act_i += 1.
          ENDLOOP.
        ENDIF.
        APPEND ls_pf_call TO lt_new_calls.

      " ── CALL FUNCTION ────────────────────────────────────────────
      WHEN 'CALL FUNCTION'.
        READ TABLE io_scan->tokens INDEX ls_stmt-from + 2 INTO ls_tok.
        CHECK sy-subrc = 0.
        DATA(lv_fname) = ls_tok-str.
        REPLACE ALL OCCURRENCES OF '''' IN lv_fname WITH ''.
        DATA(ls_cf_call) = VALUE zif_ace_parse_data=>ts_calls( event = 'FUNCTION' name = lv_fname ).
        " Collect parameter bindings (formal = actual) per section
        DATA lv_cf_sec TYPE string.
        DATA lv_cf_i   TYPE i.
        CLEAR lv_cf_sec.
        lv_cf_i = ls_stmt-from + 3.
        WHILE lv_cf_i <= ls_stmt-to.
          READ TABLE io_scan->tokens INDEX lv_cf_i INTO DATA(ls_cf_t).
          IF sy-subrc <> 0. EXIT. ENDIF.
          CASE ls_cf_t-str.
            WHEN 'EXCEPTIONS'. EXIT.
            WHEN 'EXPORTING' OR 'IMPORTING' OR 'CHANGING' OR 'TABLES'.
              lv_cf_sec = ls_cf_t-str.
            WHEN 'DESTINATION' OR 'STARTING' OR 'IN' OR 'PERFORMING' OR 'CALLING'.
              " control clauses, no bindings here
            WHEN '='. " skip
            WHEN OTHERS.
              IF lv_cf_sec IS NOT INITIAL AND ls_cf_t-str IS NOT INITIAL.
                DATA ls_cf_eq LIKE LINE OF io_scan->tokens.
                CLEAR ls_cf_eq.
                READ TABLE io_scan->tokens INDEX lv_cf_i + 1 INTO ls_cf_eq.
                IF sy-subrc = 0 AND ls_cf_eq-str = '='.
                  READ TABLE io_scan->tokens INDEX lv_cf_i + 2 INTO DATA(ls_cf_val).
                  IF sy-subrc = 0 AND ls_cf_val-str IS NOT INITIAL.
                    DATA(lv_cf_act) = ls_cf_val-str.
                    REPLACE ALL OCCURRENCES OF ')' IN lv_cf_act WITH ''.
                    CONDENSE lv_cf_act NO-GAPS.
                    APPEND VALUE zif_ace_parse_data=>ts_param_binding(
                      inner = ls_cf_t-str
                      outer = lv_cf_act
                      dir   = SWITCH char1( lv_cf_sec
                                WHEN 'EXPORTING' THEN 'I'
                                WHEN 'IMPORTING' THEN 'E'
                                WHEN 'TABLES'    THEN 'C'
                                WHEN 'CHANGING'  THEN 'C'
                                ELSE                  'I' ) )
                      TO ls_cf_call-bindings.
                    lv_cf_i += 2.
                  ENDIF.
                ENDIF.
              ENDIF.
          ENDCASE.
          lv_cf_i += 1.
        ENDWHILE.
        APPEND ls_cf_call TO lt_new_calls.

      " ── CALL METHOD / CALL BADI ──────────────────────────────────
      WHEN 'CALL METHOD' OR 'CALL BADI'.
        READ TABLE io_scan->tokens INDEX ls_stmt-from + 2 INTO ls_tok.
        CHECK sy-subrc = 0 AND ls_tok-str IS NOT INITIAL.
        DATA(lv_call) = VALUE zif_ace_parse_data=>ts_calls( event = 'METHOD' ).
        DATA(lv_str)  = ls_tok-str.
        " Split at the LAST arrow so obj->attr->meth keeps its full chain
        DATA(lv_cm_pi) = find( val = lv_str sub = '->' occ = -1 ).
        DATA(lv_cm_ps) = find( val = lv_str sub = '=>' occ = -1 ).
        IF lv_cm_pi >= 0 AND lv_cm_pi > lv_cm_ps.
          lv_call-class = substring( val = lv_str len = lv_cm_pi ).
          lv_call-name  = substring( val = lv_str off = lv_cm_pi + 2 ).
        ELSEIF lv_cm_ps >= 0.
          lv_call-class = substring( val = lv_str len = lv_cm_ps ).
          lv_call-name  = substring( val = lv_str off = lv_cm_ps + 2 ).
        ELSE.
          lv_call-name = lv_str.
        ENDIF.
        REPLACE ALL OCCURRENCES OF '(' IN lv_call-name WITH ''.
        CONDENSE lv_call-name NO-GAPS.
        IF lv_call-class = 'ME'.
          lv_call-class = mv_class_name.
        ELSEIF lv_call-class = 'SUPER'.
          lv_call-super = abap_true.
          lv_call-class = COND #( WHEN lv_super IS NOT INITIAL THEN lv_super ELSE mv_class_name ).
        ELSEIF lv_call-class CS '->' OR lv_call-class CS '=>'.
          DATA(lv_resolved) = resolve_chain(
            is_source = cs_source i_program = i_program
            i_evtype  = mv_event_type i_evname = mv_event_name
            i_chain   = lv_call-class ).
          IF lv_resolved IS NOT INITIAL.
            lv_call-outer = lv_call-class.
            lv_call-inner = lv_call-name.
            lv_call-class = lv_resolved.
          ENDIF.
        ELSEIF lv_call-class IS NOT INITIAL.
          " The variable is looked up in the scope of the CONTAINING method,
          " not the called one
          lv_resolved = resolve_var_type(
            is_source = cs_source i_program = i_program
            i_evtype  = mv_event_type i_evname = mv_event_name
            i_varname = lv_call-class i_class = mv_class_name ).
          IF lv_resolved IS NOT INITIAL.
            lv_call-outer = lv_call-class.
            lv_call-inner = lv_call-name.
            lv_call-class = lv_resolved.
          ENDIF.
        ENDIF.
        DATA(lv_section_cm) = ``.
        DATA(lv_tok_cm)     = ls_stmt-from + 3.
        WHILE lv_tok_cm <= ls_stmt-to.
          READ TABLE io_scan->tokens INDEX lv_tok_cm INTO DATA(ls_t_cm).
          IF sy-subrc <> 0. EXIT. ENDIF.
          CASE ls_t_cm-str.
            WHEN 'EXPORTING' OR 'IMPORTING' OR 'CHANGING' OR 'RECEIVING'.
              lv_section_cm = ls_t_cm-str.
            WHEN '='. " skip
            WHEN OTHERS.
              IF lv_section_cm IS NOT INITIAL AND ls_t_cm-str IS NOT INITIAL.
                DATA ls_eq_cm LIKE LINE OF io_scan->tokens.
                CLEAR ls_eq_cm.
                READ TABLE io_scan->tokens INDEX lv_tok_cm + 1 INTO ls_eq_cm.
                IF sy-subrc = 0 AND ls_eq_cm-str = '='.
                  READ TABLE io_scan->tokens INDEX lv_tok_cm + 2 INTO DATA(ls_var_cm).
                  IF sy-subrc = 0 AND ls_var_cm-str IS NOT INITIAL.
                    DATA(lv_cm_actual) = ls_var_cm-str.
                    REPLACE ALL OCCURRENCES OF ')' IN lv_cm_actual WITH ''.
                    CONDENSE lv_cm_actual NO-GAPS.
                    DATA(lv_cm_dir) = SWITCH char1( lv_section_cm
                      WHEN 'EXPORTING'  THEN 'I'
                      WHEN 'IMPORTING'  THEN 'E'
                      WHEN 'RECEIVING'  THEN 'E'
                      WHEN 'CHANGING'   THEN 'C'
                      ELSE                   'I' ).
                    APPEND VALUE zif_ace_parse_data=>ts_param_binding(
                      inner = ls_t_cm-str outer = lv_cm_actual dir = lv_cm_dir )
                      TO lv_call-bindings.
                    lv_tok_cm += 2.
                  ENDIF.
                ENDIF.
              ENDIF.
          ENDCASE.
          lv_tok_cm += 1.
        ENDWHILE.
        APPEND lv_call TO lt_new_calls.

      " ── RAISE EVENT ──────────────────────────────────────────────
      WHEN 'RAISE EVENT'.
        READ TABLE io_scan->tokens INDEX ls_stmt-from + 2 INTO ls_tok.
        CHECK sy-subrc = 0.
        DATA(lv_ev_name) = ls_tok-str.
        LOOP AT cs_source-tt_handler_map INTO DATA(ls_hm)
          WHERE event_name = lv_ev_name.
          APPEND VALUE zif_ace_parse_data=>ts_calls(
            event = 'METHOD' class = ls_hm-hdl_class name = ls_hm-hdl_method type = 'H' )
            TO lt_new_calls.
        ENDLOOP.
        IF lt_new_calls IS INITIAL.
          APPEND VALUE zif_ace_parse_data=>ts_calls( event = 'EVENT' name = lv_ev_name class = mv_class_name )
            TO lt_new_calls.
        ENDIF.

      " ── COMPUTE / NEW ────────────────────────────────────────────
      WHEN 'COMPUTE'.
        DATA lv_ci TYPE i.
        DATA ls_ct LIKE LINE OF io_scan->tokens.
        DATA ls_cn LIKE LINE OF io_scan->tokens.
        DATA lv_cn TYPE string.
        lv_ci = ls_stmt-from.
        WHILE lv_ci <= ls_stmt-to.
          READ TABLE io_scan->tokens INDEX lv_ci INTO ls_ct.
          IF sy-subrc <> 0. EXIT. ENDIF.
          IF ls_ct-str = 'NEW'.
            READ TABLE io_scan->tokens INDEX lv_ci + 1 INTO ls_cn.
            IF sy-subrc = 0 AND ls_cn-str CS '('.
              lv_cn = ls_cn-str.
              REPLACE ALL OCCURRENCES OF '(' IN lv_cn WITH ''.
              CONDENSE lv_cn NO-GAPS.
              " NEW #( ) — inferred type, no class to record
              IF lv_cn IS NOT INITIAL AND lv_cn <> '#'.
                APPEND VALUE zif_ace_parse_data=>ts_calls(
                  event = 'METHOD' class = lv_cn name = 'CONSTRUCTOR' ) TO lt_new_calls.
              ENDIF.
              lv_ci += 1.
            ENDIF.
          ENDIF.
          lv_ci += 1.
        ENDWHILE.
        collect_method_calls(
          EXPORTING io_scan = io_scan i_stmt = ls_stmt i_program = i_program
          CHANGING  cs_source = cs_source ct_calls = lt_new_calls ).

      " ── CREATE OBJECT ────────────────────────────────────────────
      " CREATE OBJECT obj [TYPE cls] [EXPORTING p = a ...] → CONSTRUCTOR call.
      " The class is taken from an explicit TYPE clause, otherwise from the
      " declared type (TYPE REF TO cls) of the object variable. This lets the
      " flow descend into the constructor of a global class that is not part
      " of the current program.
      WHEN 'CREATE OBJECT'.
        DATA lv_co_i     TYPE i.
        DATA ls_co_tok   LIKE LINE OF io_scan->tokens.
        DATA lv_co_class TYPE string.
        DATA lv_co_sec   TYPE string.
        READ TABLE io_scan->tokens INDEX ls_stmt-from + 2 INTO DATA(ls_co_var).
        CHECK sy-subrc = 0 AND ls_co_var-str IS NOT INITIAL.
        DATA(lv_co_var) = ls_co_var-str.
        CONDENSE lv_co_var NO-GAPS.
        " Strip an object prefix (ME->attr / obj->attr) so the attribute name
        " alone is resolved against the variable table. The prefix identifies
        " the owning class: ME → the current class, otherwise the referenced
        " object variable.
        DATA lv_co_pref TYPE string.
        CLEAR lv_co_pref.
        IF lv_co_var CS '->'.
          SPLIT lv_co_var AT '->' INTO lv_co_pref lv_co_var.
        ENDIF.

        " Explicit TYPE <class> overrides the declared reference type
        CLEAR lv_co_class.
        lv_co_i = ls_stmt-from + 3.
        WHILE lv_co_i <= ls_stmt-to.
          READ TABLE io_scan->tokens INDEX lv_co_i INTO ls_co_tok.
          IF sy-subrc <> 0. EXIT. ENDIF.
          IF ls_co_tok-str = 'EXPORTING'. EXIT. ENDIF.
          IF ls_co_tok-str = 'TYPE'.
            READ TABLE io_scan->tokens INDEX lv_co_i + 1 INTO DATA(ls_co_type).
            IF sy-subrc = 0. lv_co_class = ls_co_type-str. ENDIF.
            EXIT.
          ENDIF.
          lv_co_i += 1.
        ENDWHILE.

        IF lv_co_class IS INITIAL.
          lv_co_class = resolve_var_type(
            is_source = cs_source i_program = i_program
            i_evtype  = mv_event_type i_evname = mv_event_name i_varname = lv_co_var
            i_class   = mv_class_name ).
        ENDIF.

        " Fallback: resolve the attribute in the context of its owning class.
        " For ME-> the owner is the current (real) class, not literally 'ME';
        " for obj-> it is the type of that object variable.
        IF lv_co_class IS INITIAL AND lv_co_pref IS NOT INITIAL.
          DATA(lv_co_owner) = COND string(
            WHEN lv_co_pref = 'ME' OR lv_co_pref = 'SUPER' THEN mv_class_name
            ELSE resolve_var_type(
              is_source = cs_source i_program = i_program
              i_evtype  = mv_event_type i_evname = mv_event_name i_varname = lv_co_pref
              i_class   = mv_class_name ) ).
          IF lv_co_owner IS NOT INITIAL.
            LOOP AT cs_source-t_vars INTO DATA(ls_co_attr)
              WHERE class = lv_co_owner AND name = lv_co_var AND type IS NOT INITIAL.
              lv_co_class = ls_co_attr-type. EXIT.
            ENDLOOP.
          ENDIF.
        ENDIF.

        REPLACE ALL OCCURRENCES OF '''' IN lv_co_class WITH ''.
        REPLACE ALL OCCURRENCES OF '(' IN lv_co_class WITH ''.
        REPLACE ALL OCCURRENCES OF ')' IN lv_co_class WITH ''.
        CONDENSE lv_co_class NO-GAPS.
        CHECK lv_co_class IS NOT INITIAL.

        DATA(ls_co_call) = VALUE zif_ace_parse_data=>ts_calls(
          event = 'METHOD' class = lv_co_class name = 'CONSTRUCTOR' ).

        " Collect EXPORTING bindings (actual → formal, direction 'I')
        CLEAR lv_co_sec.
        lv_co_i = ls_stmt-from + 3.
        WHILE lv_co_i <= ls_stmt-to.
          READ TABLE io_scan->tokens INDEX lv_co_i INTO ls_co_tok.
          IF sy-subrc <> 0. EXIT. ENDIF.
          CASE ls_co_tok-str.
            WHEN 'EXPORTING'. lv_co_sec = ls_co_tok-str.
            WHEN '='. " skip
            WHEN OTHERS.
              IF lv_co_sec IS NOT INITIAL AND ls_co_tok-str IS NOT INITIAL.
                READ TABLE io_scan->tokens INDEX lv_co_i + 1 INTO DATA(ls_co_eq).
                IF ls_co_eq-str = '='.
                  READ TABLE io_scan->tokens INDEX lv_co_i + 2 INTO DATA(ls_co_val).
                  IF sy-subrc = 0 AND ls_co_val-str IS NOT INITIAL.
                    DATA(lv_co_act) = ls_co_val-str.
                    REPLACE ALL OCCURRENCES OF ')' IN lv_co_act WITH ''.
                    CONDENSE lv_co_act NO-GAPS.
                    APPEND VALUE zif_ace_parse_data=>ts_param_binding(
                      inner = ls_co_tok-str outer = lv_co_act dir = 'I' )
                      TO ls_co_call-bindings.
                    lv_co_i += 2.
                  ENDIF.
                ENDIF.
              ENDIF.
          ENDCASE.
          lv_co_i += 1.
        ENDWHILE.

        APPEND ls_co_call TO lt_new_calls.

      " ── +CALL_METHOD ─────────────────────────────────────────────
      WHEN '+CALL_METHOD'.
        collect_method_calls(
          EXPORTING io_scan = io_scan i_stmt = ls_stmt i_program = i_program
          CHANGING  cs_source = cs_source ct_calls = lt_new_calls ).

      " ── RAISE EXCEPTION / RAISE SHORTDUMP ────────────────────────
      " RAISE EXCEPTION TYPE cls [EXPORTING …] → CONSTRUCTOR call;
      " RAISE EXCEPTION NEW cls( … ) is picked up by collect_method_calls.
      WHEN 'RAISE EXCEPTION'.
        DATA lv_rx_i TYPE i.
        lv_rx_i = ls_stmt-from + 2.
        WHILE lv_rx_i <= ls_stmt-to.
          READ TABLE io_scan->tokens INDEX lv_rx_i INTO DATA(ls_rx_t).
          IF sy-subrc <> 0. EXIT. ENDIF.
          IF ls_rx_t-str = 'TYPE'.
            READ TABLE io_scan->tokens INDEX lv_rx_i + 1 INTO DATA(ls_rx_cls).
            IF sy-subrc = 0 AND ls_rx_cls-str IS NOT INITIAL.
              APPEND VALUE zif_ace_parse_data=>ts_calls(
                event = 'METHOD' class = ls_rx_cls-str name = 'CONSTRUCTOR' )
                TO lt_new_calls.
            ENDIF.
            EXIT.
          ENDIF.
          lv_rx_i += 1.
        ENDWHILE.
        collect_method_calls(
          EXPORTING io_scan = io_scan i_stmt = ls_stmt i_program = i_program
          CHANGING  cs_source = cs_source ct_calls = lt_new_calls ).

      " ── Fallback: functional calls inside any other statement ────
      " IF check( ) = abap_true. / WHILE has_next( ). / APPEND build( ) TO …
      " / RETURN meth( ). / string templates — everything that is neither a
      " COMPUTE nor an explicit call statement. Declarations and SQL are
      " skipped via C_SKIP_KEYWORDS.
      WHEN OTHERS.
        IF mv_skip_keywords IS INITIAL.
          mv_skip_keywords =
            `;CLASS;ENDCLASS;INTERFACE;ENDINTERFACE;INTERFACES;ALIASES;METHODS;CLASS-METHODS;`
            && `METHOD;ENDMETHOD;EVENTS;CLASS-EVENTS;DATA;CLASS-DATA;TYPES;CONSTANTS;STATICS;`
            && `FIELD-SYMBOLS;PARAMETERS;SELECT-OPTIONS;SELECTION-SCREEN;TABLES;RANGES;NODES;`
            && `FORM;ENDFORM;FUNCTION;ENDFUNCTION;MODULE;ENDMODULE;REPORT;PROGRAM;INCLUDE;`
            && `TYPE-POOLS;SELECT;ENDSELECT;WITH;UPDATE;DELETE;MODIFY;INSERT;OPEN;FETCH;CLOSE;`
            && `EXEC;ENDEXEC;DEFINE;END-OF-DEFINITION;`.
        ENDIF.
        IF mv_skip_keywords NS |;{ lv_kw };|.
          DATA lv_fb_i    TYPE i.
          DATA lv_fb_hit  TYPE abap_bool.
          CLEAR lv_fb_hit.
          lv_fb_i = ls_stmt-from.
          WHILE lv_fb_i <= ls_stmt-to.
            READ TABLE io_scan->tokens INDEX lv_fb_i INTO DATA(ls_fb_t).
            IF sy-subrc <> 0. EXIT. ENDIF.
            IF ls_fb_t-str CS '->' OR ls_fb_t-str CS '=>'
              OR ls_fb_t-str = 'NEW'
              OR ( ls_fb_t-str CA '(' AND lv_fb_i > ls_stmt-from ).
              lv_fb_hit = abap_true.
              EXIT.
            ENDIF.
            lv_fb_i += 1.
          ENDWHILE.
          IF lv_fb_hit = abap_true.
            collect_method_calls(
              EXPORTING io_scan = io_scan i_stmt = ls_stmt i_program = i_program
              CHANGING  cs_source = cs_source ct_calls = lt_new_calls ).
          ENDIF.
        ENDIF.

    ENDCASE.

    CHECK lt_new_calls IS NOT INITIAL.

    LOOP AT cs_source-tt_progs ASSIGNING FIELD-SYMBOL(<prog>)
      WHERE include = i_include.
      READ TABLE <prog>-t_keywords WITH KEY index = i_stmt_idx ASSIGNING FIELD-SYMBOL(<kw>) BINARY SEARCH.
      IF sy-subrc = 0.
        LOOP AT lt_new_calls INTO DATA(ls_nc).
          " tt_calls is a plain STANDARD TABLE (unsorted) — a BINARY SEARCH
          " dedup here silently misses existing rows and lets duplicates in,
          " which then make code_execution_scanner descend twice and produce
          " duplicated blocks in the flow diagram. Use a linear key read.
          READ TABLE <kw>-tt_calls WITH KEY event = ls_nc-event
                                            name  = ls_nc-name
                                            class = ls_nc-class
            TRANSPORTING NO FIELDS.
          IF sy-subrc <> 0.
            APPEND ls_nc TO <kw>-tt_calls.
          ENDIF.
        ENDLOOP.
      ENDIF.
      EXIT.
    ENDLOOP.

  ENDMETHOD.
ENDCLASS.
