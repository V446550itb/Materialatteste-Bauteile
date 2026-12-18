************************************************************************
* smartShift project S/4HANA Transformation
* Change ID   MR2211
* Rules applied:  712
************************************************************************

*&---------------------------------------------------------------------*
*& Report ZEKF_CHECK_WZ
*&---------------------------------------------------------------------*
*&
*&---------------------------------------------------------------------*
REPORT zekf_check_wz.

*----------------------------------------------------------------------*
* PROGRAM DESCRIPTION: Lesen Bestellungen und dazugehörige WZ
* Übernommen von R3P, Report zcheck_wz
* DEVELOPER NAME     : M.Hapke,
* CREATION DATE      : 2018-04-13
* WRICEF ID          :
* TRANSPORT NUMBER(S):
*----------------------------------------------------------------------*

* -------------------------REVISION HISTORY----------------------------*
* REVISION NO   : <SEQUANCE NUMBERING R1,R2,R3…FOR EACH REVISION>
* REFERENCE NO  : <DEFECT NO. / CHANGE REQUEST NO.>
* DEVELOPER NAME:
* DATE          : YYYY-MM-DD
* TRANSPORT NO. :
* DESCRIPTION   : <E.G. ERROR CORRECTION OR FUNCTIONAL ENHANCEMENT, ETC.>
*----------------------------------------------------------------------*

* Changes in comparison to R3P
* 05/2019 M.Hapke
* Old DMS no longer in use but new xECM:
* Read and display of the uploaded attestations (Werkszeugnisse):
* Now with read of tables ZTLM_ECM_WKZ and ZPQS_ATTESTPARAM
* and display with 'ALINK_DISPLAY_IMC'

DATA:
  lv_lifnr   TYPE ekko-lifnr,
  lv_ekgrp   TYPE ekko-ekgrp,
  lv_bedat   TYPE ekko-bedat,
  lv_ebeln   TYPE ekko-ebeln,
  lv_ebelp   TYPE ekpo-ebelp,
  lv_matnr   TYPE ekpo-matnr,
  lv_matkl   TYPE ekpo-matkl,
  lt_drad    TYPE TABLE OF drad,
  ls_drad    TYPE drad,
  lt_charact TYPE TABLE OF bapi_characteristic_values,
  ls_charact TYPE bapi_characteristic_values,
  lv_tabix   TYPE sy-tabix,
  o_alv      TYPE REF TO cl_salv_table.

DATA:
  lo_column   TYPE REF TO cl_salv_column,
  lo_cols     TYPE REF TO cl_salv_columns,
  lo_functions TYPE REF TO cl_salv_functions_list,
  lo_layout   TYPE REF TO cl_salv_layout,
  gs_key      TYPE salv_s_layout_key,
  lo_events   TYPE REF TO cl_salv_events_table.

DATA:
  BEGIN OF ls_out.
    INCLUDE TYPE mequeryekkoekpo.
    DATA wz_av      TYPE c.
    DATA edi_uniatt TYPE zz_att_number.
    DATA edi_filena TYPE file_name.
    DATA archiv_id  TYPE saearchivi.
    DATA arc_doc_id TYPE saeardoid.
  DATA:
  END OF ls_out.

DATA lt_out LIKE TABLE OF ls_out.

SELECT-OPTIONS:
  so_lifnr FOR lv_lifnr,
  so_ekgrp FOR lv_ekgrp,
  so_bedat FOR lv_bedat,
  so_ebeln FOR lv_ebeln,
  so_ebelp FOR lv_ebelp,
  so_matnr FOR lv_matnr,
  so_matkl FOR lv_matkl.

*----------------------------------------------------------------------*
*       CLASS LCL_HANDLER DEFINITION
*----------------------------------------------------------------------*
CLASS lcl_handler DEFINITION.
  PUBLIC SECTION.
    DATA lv_obj_id TYPE toav0-object_id.

    METHODS:
      on_link_click
        FOR EVENT link_click OF cl_salv_events_table
        IMPORTING row column,
      set_hotspot
        CHANGING co_alv TYPE REF TO cl_salv_table.
ENDCLASS.

*----------------------------------------------------------------------*
*       CLASS LCL_HANDLER IMPLEMENTATION
*----------------------------------------------------------------------*
CLASS lcl_handler IMPLEMENTATION.
  METHOD on_link_click.
    READ TABLE lt_out INTO ls_out INDEX row.

    IF column = 'EBELN' OR column = 'EBELP'.
      CALL FUNCTION 'ME_DISPLAY_PURCHASE_DOCUMENT'
        EXPORTING
          i_ebeln = ls_out-ebeln
          i_ebelp = ls_out-ebelp
        EXCEPTIONS
          not_found            = 1
          no_authority         = 2
          invalid_call         = 3
          preview_not_possible = 4
          OTHERS               = 5.
      IF sy-subrc <> 0.
        MESSAGE ID sy-msgid TYPE sy-msgty NUMBER sy-msgno
          WITH sy-msgv1 sy-msgv2 sy-msgv3 sy-msgv4.
      ENDIF.
    ELSEIF column = 'EDI_UNIATT'.
      IF ls_out-arc_doc_id IS NOT INITIAL.
        MOVE ls_out-ebeln TO lv_obj_id.
        CALL FUNCTION 'ALINK_DISPLAY_IMC'
          EXPORTING
            archiv_doc_id = ls_out-arc_doc_id
            archiv_id     = ls_out-archiv_id
            object_type   = 'BUS2012'
            object_id     = lv_obj_id
            document_type = 'ZIATTEDI1'.
        IF sy-subrc <> 0.
          MESSAGE ID sy-msgid TYPE sy-msgty NUMBER sy-msgno
            WITH sy-msgv1 sy-msgv2 sy-msgv3 sy-msgv4.
        ENDIF.
      ELSE.
        MESSAGE i011(zmm_bestell) WITH TEXT-t06.
      ENDIF.
    ENDIF.
  ENDMETHOD.

  METHOD set_hotspot.
    DATA:
      lo_cols_tab TYPE REF TO cl_salv_columns_table,
      lo_col_tab  TYPE REF TO cl_salv_column_table.

    lo_cols_tab = co_alv->get_columns( ).

    TRY.
        lo_col_tab ?= lo_cols_tab->get_column( 'EBELN' ).
        lo_col_tab->set_cell_type(
          value = if_salv_c_cell_type=>hotspot ).

        lo_col_tab ?= lo_cols_tab->get_column( 'EDI_UNIATT' ).
        lo_col_tab->set_cell_type(
          value = if_salv_c_cell_type=>hotspot ).

        lo_col_tab ?= lo_cols_tab->get_column( 'EBELP' ).
        lo_col_tab->set_cell_type(
          value = if_salv_c_cell_type=>hotspot ).
      CATCH cx_salv_not_found.
    ENDTRY.
  ENDMETHOD.
ENDCLASS.

DATA lcl_handler TYPE REF TO lcl_handler.

DATA:
  lv_obj_type TYPE swetypecou-objtype,
  lv_obj_key  TYPE sweinstcou-objkey,
  lv_ws_id    TYPE /otx/rm_de_cs_node_id.

TYPES:
  BEGIN OF gty_zpqs_attestparam_sel,
    archiv_id  TYPE zpqs_attestparam-archiv_id,
    arc_doc_id TYPE zpqs_attestparam-arc_doc_id,
  END OF gty_zpqs_attestparam_sel,
  BEGIN OF gty_ztlm_ecm_wkz_sel,
    edi_uniatt TYPE ztlm_ecm_wkz-edi_uniatt,
    edi_filena TYPE ztlm_ecm_wkz-edi_filena,
  END OF gty_ztlm_ecm_wkz_sel.

DATA:
  ld_zpqs_attestparam TYPE gty_zpqs_attestparam_sel,
  ls_ztlm_ecm_wkz     TYPE gty_ztlm_ecm_wkz_sel.

PARAMETERS p_miss TYPE c AS CHECKBOX.

START-OF-SELECTION.
  SELECT *
    FROM ekko AS k
    JOIN ekpo AS p ON k~ebeln = p~ebeln
    INTO CORRESPONDING FIELDS OF TABLE lt_out
    WHERE k~ebeln IN so_ebeln
      AND k~lifnr IN so_lifnr
      AND k~ekgrp IN so_ekgrp
      AND p~matkl IN so_matkl
      AND k~bedat IN so_bedat
      AND p~ebelp IN so_ebelp
      AND p~matnr IN so_matnr
    ORDER BY k~ebeln ASCENDING.

  LOOP AT lt_out INTO ls_out.
    SELECT edi_uniatt edi_filena UP TO 1 ROWS
      FROM ztlm_ecm_wkz
      INTO ls_ztlm_ecm_wkz
      WHERE edi_bestnr = ls_out-ebeln
        AND edi_bestpo = ls_out-ebelp
        AND success = 'X'
      ORDER BY PRIMARY KEY.
    ENDSELECT.

    IF sy-subrc = 0.
      lv_obj_type = 'BUS2012'.

      SELECT archiv_id arc_doc_id UP TO 1 ROWS
        FROM zpqs_attestparam
        INTO ld_zpqs_attestparam
        WHERE sap_object = lv_obj_type
          AND object_id = ls_out-ebeln
          AND ebelp = ls_out-ebelp
        ORDER BY PRIMARY KEY.
      ENDSELECT.

      IF sy-subrc = 0
          AND ld_zpqs_attestparam-arc_doc_id IS NOT INITIAL.
        IF p_miss = 'X'.
          DELETE lt_out.
        ELSE.
          ls_out-wz_av      = 'X'.
          ls_out-edi_filena = ls_ztlm_ecm_wkz-edi_filena.
          ls_out-edi_uniatt = ls_ztlm_ecm_wkz-edi_uniatt.
          ls_out-archiv_id  = ld_zpqs_attestparam-archiv_id.
          ls_out-arc_doc_id = ld_zpqs_attestparam-arc_doc_id.

          MODIFY lt_out FROM ls_out
            TRANSPORTING wz_av edi_filena archiv_id edi_uniatt arc_doc_id.
        ENDIF.
      ENDIF.
    ENDIF.
  ENDLOOP.

DATA lx_msg TYPE REF TO cx_salv_msg.

TRY.
    cl_salv_table=>factory(
      IMPORTING
        r_salv_table = o_alv
      CHANGING
        t_table      = lt_out ).
  CATCH cx_salv_msg INTO lx_msg.
    MESSAGE lx_msg->get_text( ) TYPE 'E'.
ENDTRY.

CREATE OBJECT lcl_handler.
lcl_handler->set_hotspot(
  CHANGING
    co_alv = o_alv ).

lo_events = o_alv->get_event( ).
lo_cols   = o_alv->get_columns( ).

TRY.
    IF sy-langu = 'D'.
      lo_column = lo_cols->get_column( 'WZ_AV' ).
      lo_column->set_long_text( 'Werkszeugnis vorhanden' ).
      lo_column->set_medium_text( 'WZ vorhanden' ).
      lo_column->set_short_text( 'WZ vorh.' ).
    ELSE.
      lo_column = lo_cols->get_column( 'WZ_AV' ).
      lo_column->set_long_text( 'Plant certificate exists' ).
      lo_column->set_medium_text( 'PC exists' ).
      lo_column->set_short_text( 'PC exists' ).
    ENDIF.
    lo_column->set_output_length( 10 ).
  CATCH cx_salv_not_found.
ENDTRY.

gs_key = sy-repid.
lo_layout = o_alv->get_layout( ).
lo_layout->set_key( gs_key ).
lo_layout->set_save_restriction( cl_salv_layout=>restrict_none ).

lo_functions = o_alv->get_functions( ).
lo_functions->set_default( abap_true ).
lo_functions->set_all( ).

SET HANDLER lcl_handler->on_link_click FOR lo_events.

o_alv->display( ).
