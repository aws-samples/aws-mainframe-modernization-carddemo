package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: COTRTLIC
 * @citation cpy/COTRTLIC.cpy
 * 332 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cotrtlic")
public class Cotrtlic implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: LIT-THISPGM X(8) (line 43)
     * PIC clause: X(8)
     */
    @Column(name = "lit_thispgm")
    @JsonProperty("LIT_THISPGM")
    private String litThispgm;

    /**
     * Original: LIT-THISTRANID X(4) (line 44)
     * PIC clause: X(4)
     */
    @Id
    @Column(name = "lit_thistranid", nullable = false)
    @JsonProperty("LIT_THISTRANID")
    private String litThistranid;

    /**
     * Original: LIT-THISMAPSET X(7) (line 45)
     * PIC clause: X(7)
     */
    @Column(name = "lit_thismapset")
    @JsonProperty("LIT_THISMAPSET")
    private String litThismapset;

    /**
     * Original: LIT-THISMAP X(7) (line 46)
     * PIC clause: X(7)
     */
    @Column(name = "lit_thismap")
    @JsonProperty("LIT_THISMAP")
    private String litThismap;

    /**
     * Original: LIT-ADMINPGM X(8) (line 47)
     * PIC clause: X(8)
     */
    @Column(name = "lit_adminpgm")
    @JsonProperty("LIT_ADMINPGM")
    private String litAdminpgm;

    /**
     * Original: LIT-ADMINTRANID X(4) (line 48)
     * PIC clause: X(4)
     */
    @Column(name = "lit_admintranid")
    @JsonProperty("LIT_ADMINTRANID")
    private String litAdmintranid;

    /**
     * Original: LIT-ADMINMAPSET X(7) (line 49)
     * PIC clause: X(7)
     */
    @Column(name = "lit_adminmapset")
    @JsonProperty("LIT_ADMINMAPSET")
    private String litAdminmapset;

    /**
     * Original: LIT-ADDTPGM X(8) (line 50)
     * PIC clause: X(8)
     */
    @Column(name = "lit_addtpgm")
    @JsonProperty("LIT_ADDTPGM")
    private String litAddtpgm;

    /**
     * Original: LIT-ADDTTRANID X(4) (line 51)
     * PIC clause: X(4)
     */
    @Column(name = "lit_addttranid")
    @JsonProperty("LIT_ADDTTRANID")
    private String litAddttranid;

    /**
     * Original: LIT-ADDTMAPSET X(7) (line 52)
     * PIC clause: X(7)
     */
    @Column(name = "lit_addtmapset")
    @JsonProperty("LIT_ADDTMAPSET")
    private String litAddtmapset;

    /**
     * Original: LIT-ADDTMAP X(7) (line 53)
     * PIC clause: X(7)
     */
    @Column(name = "lit_addtmap")
    @JsonProperty("LIT_ADDTMAP")
    private String litAddtmap;

    /**
     * Original: LIT-DSNTIAC X(7) (line 54)
     * PIC clause: X(7)
     */
    @Column(name = "lit_dsntiac")
    @JsonProperty("LIT_DSNTIAC")
    private String litDsntiac;

    /**
     * Original: LIT-ASTERISK X(7) (line 55)
     * PIC clause: X(7)
     */
    @Column(name = "lit_asterisk")
    @JsonProperty("LIT_ASTERISK")
    private String litAsterisk;

    /**
     * Original: LIT-TRANTYPE-TABLE X(30) (line 56)
     * PIC clause: X(30)
     */
    @Column(name = "lit_trantype_table")
    @JsonProperty("LIT_TRANTYPE_TABLE")
    private String litTrantypeTable;

    /**
     * Original: LIT-DELETE-FLAG X(1) (line 58)
     * PIC clause: X(1)
     */
    @Column(name = "lit_delete_flag")
    @JsonProperty("LIT_DELETE_FLAG")
    private String litDeleteFlag;

    /**
     * Original: LIT-UPDATE-FLAG X(1) (line 59)
     * PIC clause: X(1)
     */
    @Column(name = "lit_update_flag")
    @JsonProperty("LIT_UPDATE_FLAG")
    private String litUpdateFlag;

    /**
     * Original: WS-MAX-SCREEN-LINES S9(4) (line 60)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_max_screen_lines")
    @JsonProperty("WS_MAX_SCREEN_LINES")
    private Integer wsMaxScreenLines;

    /**
     * Original: LIT-UPPER X(26) (line 67)
     * PIC clause: X(26)
     */
    @Column(name = "lit_upper")
    @JsonProperty("LIT_UPPER")
    private String litUpper;

    /**
     * Original: LIT-LOWER X(26) (line 69)
     * PIC clause: X(26)
     */
    @Column(name = "lit_lower")
    @JsonProperty("LIT_LOWER")
    private String litLower;

    /**
     * Original: LIT-NUMBERS X(10) (line 71)
     * PIC clause: X(10)
     */
    @Column(name = "lit_numbers")
    @JsonProperty("LIT_NUMBERS")
    private String litNumbers;

    /**
     * Original: LIT-ALL-ALPHA-FROM X(52) (line 77)
     * PIC clause: X(52)
     */
    @Column(name = "lit_all_alpha_from")
    @JsonProperty("LIT_ALL_ALPHA_FROM")
    private String litAllAlphaFrom;

    /**
     * Original: LIT-ALL-ALPHANUM-FROM X(62) (line 78)
     * PIC clause: X(62)
     */
    @Column(name = "lit_all_alphanum_from")
    @JsonProperty("LIT_ALL_ALPHANUM_FROM")
    private String litAllAlphanumFrom;

    /**
     * Original: LIT-ALL-NUM-FROM X(10) (line 79)
     * PIC clause: X(10)
     */
    @Column(name = "lit_all_num_from")
    @JsonProperty("LIT_ALL_NUM_FROM")
    private String litAllNumFrom;

    /**
     * Original: LIT-ALPHA-SPACES-TO X(52) (line 80)
     * PIC clause: X(52)
     */
    @Column(name = "lit_alpha_spaces_to")
    @JsonProperty("LIT_ALPHA_SPACES_TO")
    private String litAlphaSpacesTo;

    /**
     * Original: LIT-ALPHANUM-SPACES-TO X(62) (line 81)
     * PIC clause: X(62)
     */
    @Column(name = "lit_alphanum_spaces_to")
    @JsonProperty("LIT_ALPHANUM_SPACES_TO")
    private String litAlphanumSpacesTo;

    /**
     * Original: LIT-NUM-SPACES-TO X(10) (line 82)
     * PIC clause: X(10)
     */
    @Column(name = "lit_num_spaces_to")
    @JsonProperty("LIT_NUM_SPACES_TO")
    private String litNumSpacesTo;

    /**
     * Original: WS-RESP-CD S9(9) (line 90)
     * PIC clause: S9(9)
     */
    @Column(name = "ws_resp_cd")
    @JsonProperty("WS_RESP_CD")
    private Integer wsRespCd;

    /**
     * Original: WS-REAS-CD S9(9) (line 91)
     * PIC clause: S9(9)
     */
    @Column(name = "ws_reas_cd")
    @JsonProperty("WS_REAS_CD")
    private Integer wsReasCd;

    /**
     * Original: WS-TRANID X(4) (line 92)
     * PIC clause: X(4)
     */
    @Column(name = "ws_tranid")
    @JsonProperty("WS_TRANID")
    private String wsTranid;

    /**
     * Original: WS-INPUT-FLAG X(1) (line 98)
     * PIC clause: X(1)
     */
    @Column(name = "ws_input_flag")
    @JsonProperty("WS_INPUT_FLAG")
    private String wsInputFlag;

    /**
     * Original: WS-EDIT-TYPE-FLAG X(1) (line 103)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_type_flag")
    @JsonProperty("WS_EDIT_TYPE_FLAG")
    private String wsEditTypeFlag;

    /**
     * Original: WS-EDIT-DESC-FLAG X(1) (line 107)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_desc_flag")
    @JsonProperty("WS_EDIT_DESC_FLAG")
    private String wsEditDescFlag;

    /**
     * Original: WS-TYPEFILTER-CHANGED X(1) (line 111)
     * PIC clause: X(1)
     */
    @Column(name = "ws_typefilter_changed")
    @JsonProperty("WS_TYPEFILTER_CHANGED")
    private String wsTypefilterChanged;

    /**
     * Original: WS-DESCFILTER-CHANGED X(1) (line 114)
     * PIC clause: X(1)
     */
    @Column(name = "ws_descfilter_changed")
    @JsonProperty("WS_DESCFILTER_CHANGED")
    private String wsDescfilterChanged;

    /**
     * Original: WS-ROW-RECORDS-CHANGED X(01) (line 117)
     * PIC clause: X(01)
     */
    @Column(name = "ws_row_records_changed")
    @JsonProperty("WS_ROW_RECORDS_CHANGED")
    private String wsRowRecordsChanged;

    /**
     * Original: WS-ROW-RECORDS-CHANGED X(01) occurrence 2 (line 117)
     * PIC clause: X(01)
     */
    @Column(name = "ws_row_records_changed_2")
    @JsonProperty("WS_ROW_RECORDS_CHANGED_2")
    private String wsRowRecordsChanged2;

    /**
     * Original: WS-ROW-RECORDS-CHANGED X(01) occurrence 3 (line 117)
     * PIC clause: X(01)
     */
    @Column(name = "ws_row_records_changed_3")
    @JsonProperty("WS_ROW_RECORDS_CHANGED_3")
    private String wsRowRecordsChanged3;

    /**
     * Original: WS-ROW-RECORDS-CHANGED X(01) occurrence 4 (line 117)
     * PIC clause: X(01)
     */
    @Column(name = "ws_row_records_changed_4")
    @JsonProperty("WS_ROW_RECORDS_CHANGED_4")
    private String wsRowRecordsChanged4;

    /**
     * Original: WS-ROW-RECORDS-CHANGED X(01) occurrence 5 (line 117)
     * PIC clause: X(01)
     */
    @Column(name = "ws_row_records_changed_5")
    @JsonProperty("WS_ROW_RECORDS_CHANGED_5")
    private String wsRowRecordsChanged5;

    /**
     * Original: WS-ROW-RECORDS-CHANGED X(01) occurrence 6 (line 117)
     * PIC clause: X(01)
     */
    @Column(name = "ws_row_records_changed_6")
    @JsonProperty("WS_ROW_RECORDS_CHANGED_6")
    private String wsRowRecordsChanged6;

    /**
     * Original: WS-ROW-RECORDS-CHANGED X(01) occurrence 7 (line 117)
     * PIC clause: X(01)
     */
    @Column(name = "ws_row_records_changed_7")
    @JsonProperty("WS_ROW_RECORDS_CHANGED_7")
    private String wsRowRecordsChanged7;

    /**
     * Original: WS-DELETE-STATUS X(1) (line 121)
     * PIC clause: X(1)
     */
    @Column(name = "ws_delete_status")
    @JsonProperty("WS_DELETE_STATUS")
    private String wsDeleteStatus;

    /**
     * Original: WS-UPDATE-STATUS X(1) (line 124)
     * PIC clause: X(1)
     */
    @Column(name = "ws_update_status")
    @JsonProperty("WS_UPDATE_STATUS")
    private String wsUpdateStatus;

    /**
     * Original: WS-ROW-SELECTION-CHANGED X(1) (line 127)
     * PIC clause: X(1)
     */
    @Column(name = "ws_row_selection_changed")
    @JsonProperty("WS_ROW_SELECTION_CHANGED")
    private String wsRowSelectionChanged;

    /**
     * Original: WS-BAD-SELECTION-ACTION X(1) (line 130)
     * PIC clause: X(1)
     */
    @Column(name = "ws_bad_selection_action")
    @JsonProperty("WS_BAD_SELECTION_ACTION")
    private String wsBadSelectionAction;

    /**
     * Original: WS-ARRAY-DESCRIPTION-FLGS X(1) (line 133)
     * PIC clause: X(1)
     */
    @Column(name = "ws_array_description_flgs")
    @JsonProperty("WS_ARRAY_DESCRIPTION_FLGS")
    private String wsArrayDescriptionFlgs;

    /**
     * Original: WS-DATACHANGED-FLAG X(1) (line 138)
     * PIC clause: X(1)
     */
    @Column(name = "ws_datachanged_flag")
    @JsonProperty("WS_DATACHANGED_FLAG")
    private String wsDatachangedFlag;

    /**
     * Original: WS-EDIT-VARIABLE-NAME X(25) (line 144)
     * PIC clause: X(25)
     */
    @Column(name = "ws_edit_variable_name")
    @JsonProperty("WS_EDIT_VARIABLE_NAME")
    private String wsEditVariableName;

    /**
     * Original: WS-EDIT-ALPHANUM-ONLY X(256) (line 146)
     * PIC clause: X(256)
     */
    @Column(name = "ws_edit_alphanum_only")
    @JsonProperty("WS_EDIT_ALPHANUM_ONLY")
    private String wsEditAlphanumOnly;

    /**
     * Original: WS-EDIT-ALPHANUM-LENGTH S9(4) (line 147)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_edit_alphanum_length")
    @JsonProperty("WS_EDIT_ALPHANUM_LENGTH")
    private Integer wsEditAlphanumLength;

    /**
     * Original: WS-EDIT-ALPHANUM-ONLY-FLAGS X(1) (line 149)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_alphanum_only_flags")
    @JsonProperty("WS_EDIT_ALPHANUM_ONLY_FLAGS")
    private String wsEditAlphanumOnlyFlags;

    /**
     * Original: WS-RECORDS-COUNT S9(4) (line 155)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_records_count")
    @JsonProperty("WS_RECORDS_COUNT")
    private Integer wsRecordsCount;

    /**
     * Original: WS-ALL-ROWS-IN X(364) (line 166)
     * PIC clause: X(364)
     */
    @Column(name = "ws_all_rows_in")
    @JsonProperty("WS_ALL_ROWS_IN")
    private String wsAllRowsIn;

    /**
     * Original: WS-ROW-TR-CODE-IN X(02) (line 171)
     * PIC clause: X(02)
     */
    @Column(name = "ws_row_tr_code_in")
    @JsonProperty("WS_ROW_TR_CODE_IN")
    private String wsRowTrCodeIn;

    /**
     * Original: WS-ROW-TR-CODE-IN X(02) occurrence 2 (line 171)
     * PIC clause: X(02)
     */
    @Column(name = "ws_row_tr_code_in_2")
    @JsonProperty("WS_ROW_TR_CODE_IN_2")
    private String wsRowTrCodeIn2;

    /**
     * Original: WS-ROW-TR-CODE-IN X(02) occurrence 3 (line 171)
     * PIC clause: X(02)
     */
    @Column(name = "ws_row_tr_code_in_3")
    @JsonProperty("WS_ROW_TR_CODE_IN_3")
    private String wsRowTrCodeIn3;

    /**
     * Original: WS-ROW-TR-CODE-IN X(02) occurrence 4 (line 171)
     * PIC clause: X(02)
     */
    @Column(name = "ws_row_tr_code_in_4")
    @JsonProperty("WS_ROW_TR_CODE_IN_4")
    private String wsRowTrCodeIn4;

    /**
     * Original: WS-ROW-TR-CODE-IN X(02) occurrence 5 (line 171)
     * PIC clause: X(02)
     */
    @Column(name = "ws_row_tr_code_in_5")
    @JsonProperty("WS_ROW_TR_CODE_IN_5")
    private String wsRowTrCodeIn5;

    /**
     * Original: WS-ROW-TR-CODE-IN X(02) occurrence 6 (line 171)
     * PIC clause: X(02)
     */
    @Column(name = "ws_row_tr_code_in_6")
    @JsonProperty("WS_ROW_TR_CODE_IN_6")
    private String wsRowTrCodeIn6;

    /**
     * Original: WS-ROW-TR-CODE-IN X(02) occurrence 7 (line 171)
     * PIC clause: X(02)
     */
    @Column(name = "ws_row_tr_code_in_7")
    @JsonProperty("WS_ROW_TR_CODE_IN_7")
    private String wsRowTrCodeIn7;

    /**
     * Original: WS-ROW-TR-DESC-IN X(50) (line 172)
     * PIC clause: X(50)
     */
    @Column(name = "ws_row_tr_desc_in")
    @JsonProperty("WS_ROW_TR_DESC_IN")
    private String wsRowTrDescIn;

    /**
     * Original: WS-ROW-TR-DESC-IN X(50) occurrence 2 (line 172)
     * PIC clause: X(50)
     */
    @Column(name = "ws_row_tr_desc_in_2")
    @JsonProperty("WS_ROW_TR_DESC_IN_2")
    private String wsRowTrDescIn2;

    /**
     * Original: WS-ROW-TR-DESC-IN X(50) occurrence 3 (line 172)
     * PIC clause: X(50)
     */
    @Column(name = "ws_row_tr_desc_in_3")
    @JsonProperty("WS_ROW_TR_DESC_IN_3")
    private String wsRowTrDescIn3;

    /**
     * Original: WS-ROW-TR-DESC-IN X(50) occurrence 4 (line 172)
     * PIC clause: X(50)
     */
    @Column(name = "ws_row_tr_desc_in_4")
    @JsonProperty("WS_ROW_TR_DESC_IN_4")
    private String wsRowTrDescIn4;

    /**
     * Original: WS-ROW-TR-DESC-IN X(50) occurrence 5 (line 172)
     * PIC clause: X(50)
     */
    @Column(name = "ws_row_tr_desc_in_5")
    @JsonProperty("WS_ROW_TR_DESC_IN_5")
    private String wsRowTrDescIn5;

    /**
     * Original: WS-ROW-TR-DESC-IN X(50) occurrence 6 (line 172)
     * PIC clause: X(50)
     */
    @Column(name = "ws_row_tr_desc_in_6")
    @JsonProperty("WS_ROW_TR_DESC_IN_6")
    private String wsRowTrDescIn6;

    /**
     * Original: WS-ROW-TR-DESC-IN X(50) occurrence 7 (line 172)
     * PIC clause: X(50)
     */
    @Column(name = "ws_row_tr_desc_in_7")
    @JsonProperty("WS_ROW_TR_DESC_IN_7")
    private String wsRowTrDescIn7;

    /**
     * Original: WS-EDIT-SELECT-COUNTER S9(04) (line 175)
     * PIC clause: S9(04)
     */
    @Column(name = "ws_edit_select_counter")
    @JsonProperty("WS_EDIT_SELECT_COUNTER")
    private Integer wsEditSelectCounter;

    /**
     * Original: WS-EDIT-SELECT-FLAGS X(7) (line 178)
     * PIC clause: X(7)
     */
    @Column(name = "ws_edit_select_flags")
    @JsonProperty("WS_EDIT_SELECT_FLAGS")
    private String wsEditSelectFlags;

    /**
     * Original: WS-EDIT-SELECT X(1) (line 181)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_select")
    @JsonProperty("WS_EDIT_SELECT")
    private String wsEditSelect;

    /**
     * Original: WS-EDIT-SELECT X(1) occurrence 2 (line 181)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_select_2")
    @JsonProperty("WS_EDIT_SELECT_2")
    private String wsEditSelect2;

    /**
     * Original: WS-EDIT-SELECT X(1) occurrence 3 (line 181)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_select_3")
    @JsonProperty("WS_EDIT_SELECT_3")
    private String wsEditSelect3;

    /**
     * Original: WS-EDIT-SELECT X(1) occurrence 4 (line 181)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_select_4")
    @JsonProperty("WS_EDIT_SELECT_4")
    private String wsEditSelect4;

    /**
     * Original: WS-EDIT-SELECT X(1) occurrence 5 (line 181)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_select_5")
    @JsonProperty("WS_EDIT_SELECT_5")
    private String wsEditSelect5;

    /**
     * Original: WS-EDIT-SELECT X(1) occurrence 6 (line 181)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_select_6")
    @JsonProperty("WS_EDIT_SELECT_6")
    private String wsEditSelect6;

    /**
     * Original: WS-EDIT-SELECT X(1) occurrence 7 (line 181)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_select_7")
    @JsonProperty("WS_EDIT_SELECT_7")
    private String wsEditSelect7;

    /**
     * Original: WS-EDIT-SELECT-ERROR-FLAGS X(7) (line 190)
     * PIC clause: X(7)
     */
    @Column(name = "ws_edit_select_error_flags")
    @JsonProperty("WS_EDIT_SELECT_ERROR_FLAGS")
    private String wsEditSelectErrorFlags;

    /**
     * Original: WS-ROW-TRTSELECT-ERROR X(1) (line 194)
     * PIC clause: X(1)
     */
    @Column(name = "ws_row_trtselect_error")
    @JsonProperty("WS_ROW_TRTSELECT_ERROR")
    private String wsRowTrtselectError;

    /**
     * Original: WS-ROW-TRTSELECT-ERROR X(1) occurrence 2 (line 194)
     * PIC clause: X(1)
     */
    @Column(name = "ws_row_trtselect_error_2")
    @JsonProperty("WS_ROW_TRTSELECT_ERROR_2")
    private String wsRowTrtselectError2;

    /**
     * Original: WS-ROW-TRTSELECT-ERROR X(1) occurrence 3 (line 194)
     * PIC clause: X(1)
     */
    @Column(name = "ws_row_trtselect_error_3")
    @JsonProperty("WS_ROW_TRTSELECT_ERROR_3")
    private String wsRowTrtselectError3;

    /**
     * Original: WS-ROW-TRTSELECT-ERROR X(1) occurrence 4 (line 194)
     * PIC clause: X(1)
     */
    @Column(name = "ws_row_trtselect_error_4")
    @JsonProperty("WS_ROW_TRTSELECT_ERROR_4")
    private String wsRowTrtselectError4;

    /**
     * Original: WS-ROW-TRTSELECT-ERROR X(1) occurrence 5 (line 194)
     * PIC clause: X(1)
     */
    @Column(name = "ws_row_trtselect_error_5")
    @JsonProperty("WS_ROW_TRTSELECT_ERROR_5")
    private String wsRowTrtselectError5;

    /**
     * Original: WS-ROW-TRTSELECT-ERROR X(1) occurrence 6 (line 194)
     * PIC clause: X(1)
     */
    @Column(name = "ws_row_trtselect_error_6")
    @JsonProperty("WS_ROW_TRTSELECT_ERROR_6")
    private String wsRowTrtselectError6;

    /**
     * Original: WS-ROW-TRTSELECT-ERROR X(1) occurrence 7 (line 194)
     * PIC clause: X(1)
     */
    @Column(name = "ws_row_trtselect_error_7")
    @JsonProperty("WS_ROW_TRTSELECT_ERROR_7")
    private String wsRowTrtselectError7;

    /**
     * Original: I S9(4) (line 198)
     * PIC clause: S9(4)
     */
    @Column(name = "i")
    @JsonProperty("I")
    private Integer i;

    /**
     * Original: I-SELECTED S9(4) (line 200)
     * PIC clause: S9(4)
     */
    @Column(name = "i_selected")
    @JsonProperty("I_SELECTED")
    private Integer iSelected;

    /**
     * Original: WS-ACTIONS-REQUESTED S9(04) (line 203)
     * PIC clause: S9(04)
     */
    @Column(name = "ws_actions_requested")
    @JsonProperty("WS_ACTIONS_REQUESTED")
    private Integer wsActionsRequested;

    /**
     * Original: WS-DELETES-REQUESTED S9(04) (line 208)
     * PIC clause: S9(04)
     */
    @Column(name = "ws_deletes_requested")
    @JsonProperty("WS_DELETES_REQUESTED")
    private Integer wsDeletesRequested;

    /**
     * Original: WS-UPDATES-REQUESTED S9(04) (line 211)
     * PIC clause: S9(04)
     */
    @Column(name = "ws_updates_requested")
    @JsonProperty("WS_UPDATES_REQUESTED")
    private Integer wsUpdatesRequested;

    /**
     * Original: WS-NO-ACTIONS-SELECTED S9(04) (line 214)
     * PIC clause: S9(04)
     */
    @Column(name = "ws_no_actions_selected")
    @JsonProperty("WS_NO_ACTIONS_SELECTED")
    private Integer wsNoActionsSelected;

    /**
     * Original: WS-VALID-ACTIONS-SELECTED S9(04) (line 217)
     * PIC clause: S9(04)
     */
    @Column(name = "ws_valid_actions_selected")
    @JsonProperty("WS_VALID_ACTIONS_SELECTED")
    private Integer wsValidActionsSelected;

    /**
     * Original: TRAN-TYPE-CD-X X(02) (line 226)
     * PIC clause: X(02)
     */
    @Column(name = "tran_type_cd_x")
    @JsonProperty("TRAN_TYPE_CD_X")
    private String tranTypeCdX;

    /**
     * Original: TRAN-TYPE-CD-N 9(02) (line 227)
     * PIC clause: 9(02)
     */
    @Column(name = "tran_type_cd_n")
    @JsonProperty("TRAN_TYPE_CD_N")
    private Integer tranTypeCdN;

    /**
     * Original: FLG-PROTECT-SELECT-ROWS X(1) (line 229)
     * PIC clause: X(1)
     */
    @Column(name = "flg_protect_select_rows")
    @JsonProperty("FLG_PROTECT_SELECT_ROWS")
    private String flgProtectSelectRows;

    /**
     * Original: WS-LONG-MSG X(800) (line 235)
     * PIC clause: X(800)
     */
    @Column(name = "ws_long_msg")
    @JsonProperty("WS_LONG_MSG")
    private String wsLongMsg;

    /**
     * Original: WS-INFO-MSG X(45) (line 236)
     * PIC clause: X(45)
     */
    @Column(name = "ws_info_msg")
    @JsonProperty("WS_INFO_MSG")
    private String wsInfoMsg;

    /**
     * Original: WS-RETURN-MSG X(75) (line 249)
     * PIC clause: X(75)
     */
    @Column(name = "ws_return_msg")
    @JsonProperty("WS_RETURN_MSG")
    private String wsReturnMsg;

    /**
     * Original: WS-PFK-FLAG X(1) (line 263)
     * PIC clause: X(1)
     */
    @Column(name = "ws_pfk_flag")
    @JsonProperty("WS_PFK_FLAG")
    private String wsPfkFlag;

    /**
     * Original: WS-STRING-MID 9(3) (line 267)
     * PIC clause: 9(3)
     */
    @Column(name = "ws_string_mid")
    @JsonProperty("WS_STRING_MID")
    private Integer wsStringMid;

    /**
     * Original: WS-STRING-LEN 9(3) (line 268)
     * PIC clause: 9(3)
     */
    @Column(name = "ws_string_len")
    @JsonProperty("WS_STRING_LEN")
    private Integer wsStringLen;

    /**
     * Original: WS-STRING-OUT X(45) (line 269)
     * PIC clause: X(45)
     */
    @Column(name = "ws_string_out")
    @JsonProperty("WS_STRING_OUT")
    private String wsStringOut;

    /**
     * Original: WS-START-KEY X(02) (line 275)
     * PIC clause: X(02)
     */
    @Column(name = "ws_start_key")
    @JsonProperty("WS_START_KEY")
    private String wsStartKey;

    /**
     * Original: WS-TYPE-CD-FILTER X(02) (line 276)
     * PIC clause: X(02)
     */
    @Column(name = "ws_type_cd_filter")
    @JsonProperty("WS_TYPE_CD_FILTER")
    private String wsTypeCdFilter;

    /**
     * Original: WS-TYPE-DESC-FILTER X(52) (line 278)
     * PIC clause: X(52)
     */
    @Column(name = "ws_type_desc_filter")
    @JsonProperty("WS_TYPE_DESC_FILTER")
    private String wsTypeDescFilter;

    /**
     * Original: WS-TYPE-CD-DELETE-KEY X(02) (line 286)
     * PIC clause: X(02)
     */
    @Column(name = "ws_type_cd_delete_key")
    @JsonProperty("WS_TYPE_CD_DELETE_KEY")
    private String wsTypeCdDeleteKey;

    /**
     * Original: WS-TYPE-CD-DELETE-KEY X(02) occurrence 2 (line 286)
     * PIC clause: X(02)
     */
    @Column(name = "ws_type_cd_delete_key_2")
    @JsonProperty("WS_TYPE_CD_DELETE_KEY_2")
    private String wsTypeCdDeleteKey2;

    /**
     * Original: WS-TYPE-CD-DELETE-KEY X(02) occurrence 3 (line 286)
     * PIC clause: X(02)
     */
    @Column(name = "ws_type_cd_delete_key_3")
    @JsonProperty("WS_TYPE_CD_DELETE_KEY_3")
    private String wsTypeCdDeleteKey3;

    /**
     * Original: WS-TYPE-CD-DELETE-KEY X(02) occurrence 4 (line 286)
     * PIC clause: X(02)
     */
    @Column(name = "ws_type_cd_delete_key_4")
    @JsonProperty("WS_TYPE_CD_DELETE_KEY_4")
    private String wsTypeCdDeleteKey4;

    /**
     * Original: WS-TYPE-CD-DELETE-KEY X(02) occurrence 5 (line 286)
     * PIC clause: X(02)
     */
    @Column(name = "ws_type_cd_delete_key_5")
    @JsonProperty("WS_TYPE_CD_DELETE_KEY_5")
    private String wsTypeCdDeleteKey5;

    /**
     * Original: WS-TYPE-CD-DELETE-KEY X(02) occurrence 6 (line 286)
     * PIC clause: X(02)
     */
    @Column(name = "ws_type_cd_delete_key_6")
    @JsonProperty("WS_TYPE_CD_DELETE_KEY_6")
    private String wsTypeCdDeleteKey6;

    /**
     * Original: WS-TYPE-CD-DELETE-KEY X(02) occurrence 7 (line 286)
     * PIC clause: X(02)
     */
    @Column(name = "ws_type_cd_delete_key_7")
    @JsonProperty("WS_TYPE_CD_DELETE_KEY_7")
    private String wsTypeCdDeleteKey7;

    /**
     * Original: WS-IN-TYPE-CD X(02) (line 310)
     * PIC clause: X(02)
     */
    @Column(name = "ws_in_type_cd")
    @JsonProperty("WS_IN_TYPE_CD")
    private String wsInTypeCd;

    /**
     * Original: WS-IN-TYPE-CD-N 9(02) (line 312)
     * PIC clause: 9(02)
     */
    @Column(name = "ws_in_type_cd_n")
    @JsonProperty("WS_IN_TYPE_CD_N")
    private Integer wsInTypeCdN;

    /**
     * Original: WS-IN-TYPE-DESC X(50) (line 313)
     * PIC clause: X(50)
     */
    @Column(name = "ws_in_type_desc")
    @JsonProperty("WS_IN_TYPE_DESC")
    private String wsInTypeDesc;

    /**
     * Original: WS-ROW-NUMBER S9(4) (line 318)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_row_number")
    @JsonProperty("WS_ROW_NUMBER")
    private Integer wsRowNumber;

    /**
     * Original: WS-RECORDS-TO-PROCESS-FLAG X(1) (line 320)
     * PIC clause: X(1)
     */
    @Column(name = "ws_records_to_process_flag")
    @JsonProperty("WS_RECORDS_TO_PROCESS_FLAG")
    private String wsRecordsToProcessFlag;

    /**
     * Original: WS-CA-TYPE-CD X(02) (line 378)
     * PIC clause: X(02)
     */
    @Column(name = "ws_ca_type_cd")
    @JsonProperty("WS_CA_TYPE_CD")
    private String wsCaTypeCd;

    /**
     * Original: WS-CA-TYPE-CD-N 9(02) (line 380)
     * PIC clause: 9(02)
     */
    @Column(name = "ws_ca_type_cd_n")
    @JsonProperty("WS_CA_TYPE_CD_N")
    private Integer wsCaTypeCdN;

    /**
     * Original: WS-CA-TYPE-DESC X(50) (line 381)
     * PIC clause: X(50)
     */
    @Column(name = "ws_ca_type_desc")
    @JsonProperty("WS_CA_TYPE_DESC")
    private String wsCaTypeDesc;

    /**
     * Original: WS-CA-ALL-ROWS-OUT X(364) (line 387)
     * PIC clause: X(364)
     */
    @Column(name = "ws_ca_all_rows_out")
    @JsonProperty("WS_CA_ALL_ROWS_OUT")
    private String wsCaAllRowsOut;

    /**
     * Original: WS-CA-ROW-TR-CODE-OUT X(02) (line 391)
     * PIC clause: X(02)
     */
    @Column(name = "ws_ca_row_tr_code_out")
    @JsonProperty("WS_CA_ROW_TR_CODE_OUT")
    private String wsCaRowTrCodeOut;

    /**
     * Original: WS-CA-ROW-TR-CODE-OUT X(02) occurrence 2 (line 391)
     * PIC clause: X(02)
     */
    @Column(name = "ws_ca_row_tr_code_out_2")
    @JsonProperty("WS_CA_ROW_TR_CODE_OUT_2")
    private String wsCaRowTrCodeOut2;

    /**
     * Original: WS-CA-ROW-TR-CODE-OUT X(02) occurrence 3 (line 391)
     * PIC clause: X(02)
     */
    @Column(name = "ws_ca_row_tr_code_out_3")
    @JsonProperty("WS_CA_ROW_TR_CODE_OUT_3")
    private String wsCaRowTrCodeOut3;

    /**
     * Original: WS-CA-ROW-TR-CODE-OUT X(02) occurrence 4 (line 391)
     * PIC clause: X(02)
     */
    @Column(name = "ws_ca_row_tr_code_out_4")
    @JsonProperty("WS_CA_ROW_TR_CODE_OUT_4")
    private String wsCaRowTrCodeOut4;

    /**
     * Original: WS-CA-ROW-TR-CODE-OUT X(02) occurrence 5 (line 391)
     * PIC clause: X(02)
     */
    @Column(name = "ws_ca_row_tr_code_out_5")
    @JsonProperty("WS_CA_ROW_TR_CODE_OUT_5")
    private String wsCaRowTrCodeOut5;

    /**
     * Original: WS-CA-ROW-TR-CODE-OUT X(02) occurrence 6 (line 391)
     * PIC clause: X(02)
     */
    @Column(name = "ws_ca_row_tr_code_out_6")
    @JsonProperty("WS_CA_ROW_TR_CODE_OUT_6")
    private String wsCaRowTrCodeOut6;

    /**
     * Original: WS-CA-ROW-TR-CODE-OUT X(02) occurrence 7 (line 391)
     * PIC clause: X(02)
     */
    @Column(name = "ws_ca_row_tr_code_out_7")
    @JsonProperty("WS_CA_ROW_TR_CODE_OUT_7")
    private String wsCaRowTrCodeOut7;

    /**
     * Original: WS-CA-ROW-TR-DESC-OUT X(50) (line 392)
     * PIC clause: X(50)
     */
    @Column(name = "ws_ca_row_tr_desc_out")
    @JsonProperty("WS_CA_ROW_TR_DESC_OUT")
    private String wsCaRowTrDescOut;

    /**
     * Original: WS-CA-ROW-TR-DESC-OUT X(50) occurrence 2 (line 392)
     * PIC clause: X(50)
     */
    @Column(name = "ws_ca_row_tr_desc_out_2")
    @JsonProperty("WS_CA_ROW_TR_DESC_OUT_2")
    private String wsCaRowTrDescOut2;

    /**
     * Original: WS-CA-ROW-TR-DESC-OUT X(50) occurrence 3 (line 392)
     * PIC clause: X(50)
     */
    @Column(name = "ws_ca_row_tr_desc_out_3")
    @JsonProperty("WS_CA_ROW_TR_DESC_OUT_3")
    private String wsCaRowTrDescOut3;

    /**
     * Original: WS-CA-ROW-TR-DESC-OUT X(50) occurrence 4 (line 392)
     * PIC clause: X(50)
     */
    @Column(name = "ws_ca_row_tr_desc_out_4")
    @JsonProperty("WS_CA_ROW_TR_DESC_OUT_4")
    private String wsCaRowTrDescOut4;

    /**
     * Original: WS-CA-ROW-TR-DESC-OUT X(50) occurrence 5 (line 392)
     * PIC clause: X(50)
     */
    @Column(name = "ws_ca_row_tr_desc_out_5")
    @JsonProperty("WS_CA_ROW_TR_DESC_OUT_5")
    private String wsCaRowTrDescOut5;

    /**
     * Original: WS-CA-ROW-TR-DESC-OUT X(50) occurrence 6 (line 392)
     * PIC clause: X(50)
     */
    @Column(name = "ws_ca_row_tr_desc_out_6")
    @JsonProperty("WS_CA_ROW_TR_DESC_OUT_6")
    private String wsCaRowTrDescOut6;

    /**
     * Original: WS-CA-ROW-TR-DESC-OUT X(50) occurrence 7 (line 392)
     * PIC clause: X(50)
     */
    @Column(name = "ws_ca_row_tr_desc_out_7")
    @JsonProperty("WS_CA_ROW_TR_DESC_OUT_7")
    private String wsCaRowTrDescOut7;

    /**
     * Original: WS-CA-ROW-SELECTED S9(4) (line 395)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_ca_row_selected")
    @JsonProperty("WS_CA_ROW_SELECTED")
    private Integer wsCaRowSelected;

    /**
     * Original: WS-CA-LAST-TR-CODE X(02) (line 399)
     * PIC clause: X(02)
     */
    @Column(name = "ws_ca_last_tr_code")
    @JsonProperty("WS_CA_LAST_TR_CODE")
    private String wsCaLastTrCode;

    /**
     * Original: WS-CA-FIRST-TR-CODE X(02) (line 401)
     * PIC clause: X(02)
     */
    @Column(name = "ws_ca_first_tr_code")
    @JsonProperty("WS_CA_FIRST_TR_CODE")
    private String wsCaFirstTrCode;

    /**
     * Original: WS-CA-SCREEN-NUM 9(1) (line 403)
     * PIC clause: 9(1)
     */
    @Column(name = "ws_ca_screen_num")
    @JsonProperty("WS_CA_SCREEN_NUM")
    private Integer wsCaScreenNum;

    /**
     * Original: WS-CA-LAST-PAGE-DISPLAYED 9(1) (line 405)
     * PIC clause: 9(1)
     */
    @Column(name = "ws_ca_last_page_displayed")
    @JsonProperty("WS_CA_LAST_PAGE_DISPLAYED")
    private Integer wsCaLastPageDisplayed;

    /**
     * Original: WS-CA-NEXT-PAGE-IND X(1) (line 408)
     * PIC clause: X(1)
     */
    @Column(name = "ws_ca_next_page_ind")
    @JsonProperty("WS_CA_NEXT_PAGE_IND")
    private String wsCaNextPageInd;

    /**
     * Original: WS-CA-DELETE-FLAG X (line 411)
     * PIC clause: X
     */
    @Column(name = "ws_ca_delete_flag")
    @JsonProperty("WS_CA_DELETE_FLAG")
    private String wsCaDeleteFlag;

    /**
     * Original: WS-CA-UPDATE-FLAG X (line 415)
     * PIC clause: X
     */
    @Column(name = "ws_ca_update_flag")
    @JsonProperty("WS_CA_UPDATE_FLAG")
    private String wsCaUpdateFlag;

    /**
     * Original: WS-COMMAREA X(2000) (line 420)
     * PIC clause: X(2000)
     */
    @Column(name = "ws_commarea")
    @JsonProperty("WS_COMMAREA")
    private String wsCommarea;

    /**
     * Original: TRTSELL S9(4) (line 438)
     * PIC clause: S9(4)
     */
    @Column(name = "trtsell")
    @JsonProperty("TRTSELL")
    private Integer trtsell;

    /**
     * Original: TRTSELL S9(4) occurrence 2 (line 438)
     * PIC clause: S9(4)
     */
    @Column(name = "trtsell_2")
    @JsonProperty("TRTSELL_2")
    private Integer trtsell2;

    /**
     * Original: TRTSELL S9(4) occurrence 3 (line 438)
     * PIC clause: S9(4)
     */
    @Column(name = "trtsell_3")
    @JsonProperty("TRTSELL_3")
    private Integer trtsell3;

    /**
     * Original: TRTSELL S9(4) occurrence 4 (line 438)
     * PIC clause: S9(4)
     */
    @Column(name = "trtsell_4")
    @JsonProperty("TRTSELL_4")
    private Integer trtsell4;

    /**
     * Original: TRTSELL S9(4) occurrence 5 (line 438)
     * PIC clause: S9(4)
     */
    @Column(name = "trtsell_5")
    @JsonProperty("TRTSELL_5")
    private Integer trtsell5;

    /**
     * Original: TRTSELL S9(4) occurrence 6 (line 438)
     * PIC clause: S9(4)
     */
    @Column(name = "trtsell_6")
    @JsonProperty("TRTSELL_6")
    private Integer trtsell6;

    /**
     * Original: TRTSELL S9(4) occurrence 7 (line 438)
     * PIC clause: S9(4)
     */
    @Column(name = "trtsell_7")
    @JsonProperty("TRTSELL_7")
    private Integer trtsell7;

    /**
     * Original: TRTSELF X (line 439)
     * PIC clause: X
     */
    @Column(name = "trtself")
    @JsonProperty("TRTSELF")
    private String trtself;

    /**
     * Original: TRTSELF X occurrence 2 (line 439)
     * PIC clause: X
     */
    @Column(name = "trtself_2")
    @JsonProperty("TRTSELF_2")
    private String trtself2;

    /**
     * Original: TRTSELF X occurrence 3 (line 439)
     * PIC clause: X
     */
    @Column(name = "trtself_3")
    @JsonProperty("TRTSELF_3")
    private String trtself3;

    /**
     * Original: TRTSELF X occurrence 4 (line 439)
     * PIC clause: X
     */
    @Column(name = "trtself_4")
    @JsonProperty("TRTSELF_4")
    private String trtself4;

    /**
     * Original: TRTSELF X occurrence 5 (line 439)
     * PIC clause: X
     */
    @Column(name = "trtself_5")
    @JsonProperty("TRTSELF_5")
    private String trtself5;

    /**
     * Original: TRTSELF X occurrence 6 (line 439)
     * PIC clause: X
     */
    @Column(name = "trtself_6")
    @JsonProperty("TRTSELF_6")
    private String trtself6;

    /**
     * Original: TRTSELF X occurrence 7 (line 439)
     * PIC clause: X
     */
    @Column(name = "trtself_7")
    @JsonProperty("TRTSELF_7")
    private String trtself7;

    /**
     * Original: TRTSELA X (line 441)
     * PIC clause: X
     */
    @Column(name = "trtsela")
    @JsonProperty("TRTSELA")
    private String trtsela;

    /**
     * Original: TRTSELA X occurrence 2 (line 441)
     * PIC clause: X
     */
    @Column(name = "trtsela_2")
    @JsonProperty("TRTSELA_2")
    private String trtsela2;

    /**
     * Original: TRTSELA X occurrence 3 (line 441)
     * PIC clause: X
     */
    @Column(name = "trtsela_3")
    @JsonProperty("TRTSELA_3")
    private String trtsela3;

    /**
     * Original: TRTSELA X occurrence 4 (line 441)
     * PIC clause: X
     */
    @Column(name = "trtsela_4")
    @JsonProperty("TRTSELA_4")
    private String trtsela4;

    /**
     * Original: TRTSELA X occurrence 5 (line 441)
     * PIC clause: X
     */
    @Column(name = "trtsela_5")
    @JsonProperty("TRTSELA_5")
    private String trtsela5;

    /**
     * Original: TRTSELA X occurrence 6 (line 441)
     * PIC clause: X
     */
    @Column(name = "trtsela_6")
    @JsonProperty("TRTSELA_6")
    private String trtsela6;

    /**
     * Original: TRTSELA X occurrence 7 (line 441)
     * PIC clause: X
     */
    @Column(name = "trtsela_7")
    @JsonProperty("TRTSELA_7")
    private String trtsela7;

    /**
     * Original: TRTSELI X(1) (line 443)
     * PIC clause: X(1)
     */
    @Column(name = "trtseli")
    @JsonProperty("TRTSELI")
    private String trtseli;

    /**
     * Original: TRTSELI X(1) occurrence 2 (line 443)
     * PIC clause: X(1)
     */
    @Column(name = "trtseli_2")
    @JsonProperty("TRTSELI_2")
    private String trtseli2;

    /**
     * Original: TRTSELI X(1) occurrence 3 (line 443)
     * PIC clause: X(1)
     */
    @Column(name = "trtseli_3")
    @JsonProperty("TRTSELI_3")
    private String trtseli3;

    /**
     * Original: TRTSELI X(1) occurrence 4 (line 443)
     * PIC clause: X(1)
     */
    @Column(name = "trtseli_4")
    @JsonProperty("TRTSELI_4")
    private String trtseli4;

    /**
     * Original: TRTSELI X(1) occurrence 5 (line 443)
     * PIC clause: X(1)
     */
    @Column(name = "trtseli_5")
    @JsonProperty("TRTSELI_5")
    private String trtseli5;

    /**
     * Original: TRTSELI X(1) occurrence 6 (line 443)
     * PIC clause: X(1)
     */
    @Column(name = "trtseli_6")
    @JsonProperty("TRTSELI_6")
    private String trtseli6;

    /**
     * Original: TRTSELI X(1) occurrence 7 (line 443)
     * PIC clause: X(1)
     */
    @Column(name = "trtseli_7")
    @JsonProperty("TRTSELI_7")
    private String trtseli7;

    /**
     * Original: TRTTYPL S9(4) (line 444)
     * PIC clause: S9(4)
     */
    @Column(name = "trttypl")
    @JsonProperty("TRTTYPL")
    private Integer trttypl;

    /**
     * Original: TRTTYPL S9(4) occurrence 2 (line 444)
     * PIC clause: S9(4)
     */
    @Column(name = "trttypl_2")
    @JsonProperty("TRTTYPL_2")
    private Integer trttypl2;

    /**
     * Original: TRTTYPL S9(4) occurrence 3 (line 444)
     * PIC clause: S9(4)
     */
    @Column(name = "trttypl_3")
    @JsonProperty("TRTTYPL_3")
    private Integer trttypl3;

    /**
     * Original: TRTTYPL S9(4) occurrence 4 (line 444)
     * PIC clause: S9(4)
     */
    @Column(name = "trttypl_4")
    @JsonProperty("TRTTYPL_4")
    private Integer trttypl4;

    /**
     * Original: TRTTYPL S9(4) occurrence 5 (line 444)
     * PIC clause: S9(4)
     */
    @Column(name = "trttypl_5")
    @JsonProperty("TRTTYPL_5")
    private Integer trttypl5;

    /**
     * Original: TRTTYPL S9(4) occurrence 6 (line 444)
     * PIC clause: S9(4)
     */
    @Column(name = "trttypl_6")
    @JsonProperty("TRTTYPL_6")
    private Integer trttypl6;

    /**
     * Original: TRTTYPL S9(4) occurrence 7 (line 444)
     * PIC clause: S9(4)
     */
    @Column(name = "trttypl_7")
    @JsonProperty("TRTTYPL_7")
    private Integer trttypl7;

    /**
     * Original: TRTTYPF X (line 445)
     * PIC clause: X
     */
    @Column(name = "trttypf")
    @JsonProperty("TRTTYPF")
    private String trttypf;

    /**
     * Original: TRTTYPF X occurrence 2 (line 445)
     * PIC clause: X
     */
    @Column(name = "trttypf_2")
    @JsonProperty("TRTTYPF_2")
    private String trttypf2;

    /**
     * Original: TRTTYPF X occurrence 3 (line 445)
     * PIC clause: X
     */
    @Column(name = "trttypf_3")
    @JsonProperty("TRTTYPF_3")
    private String trttypf3;

    /**
     * Original: TRTTYPF X occurrence 4 (line 445)
     * PIC clause: X
     */
    @Column(name = "trttypf_4")
    @JsonProperty("TRTTYPF_4")
    private String trttypf4;

    /**
     * Original: TRTTYPF X occurrence 5 (line 445)
     * PIC clause: X
     */
    @Column(name = "trttypf_5")
    @JsonProperty("TRTTYPF_5")
    private String trttypf5;

    /**
     * Original: TRTTYPF X occurrence 6 (line 445)
     * PIC clause: X
     */
    @Column(name = "trttypf_6")
    @JsonProperty("TRTTYPF_6")
    private String trttypf6;

    /**
     * Original: TRTTYPF X occurrence 7 (line 445)
     * PIC clause: X
     */
    @Column(name = "trttypf_7")
    @JsonProperty("TRTTYPF_7")
    private String trttypf7;

    /**
     * Original: TRTTYPA X (line 447)
     * PIC clause: X
     */
    @Column(name = "trttypa")
    @JsonProperty("TRTTYPA")
    private String trttypa;

    /**
     * Original: TRTTYPA X occurrence 2 (line 447)
     * PIC clause: X
     */
    @Column(name = "trttypa_2")
    @JsonProperty("TRTTYPA_2")
    private String trttypa2;

    /**
     * Original: TRTTYPA X occurrence 3 (line 447)
     * PIC clause: X
     */
    @Column(name = "trttypa_3")
    @JsonProperty("TRTTYPA_3")
    private String trttypa3;

    /**
     * Original: TRTTYPA X occurrence 4 (line 447)
     * PIC clause: X
     */
    @Column(name = "trttypa_4")
    @JsonProperty("TRTTYPA_4")
    private String trttypa4;

    /**
     * Original: TRTTYPA X occurrence 5 (line 447)
     * PIC clause: X
     */
    @Column(name = "trttypa_5")
    @JsonProperty("TRTTYPA_5")
    private String trttypa5;

    /**
     * Original: TRTTYPA X occurrence 6 (line 447)
     * PIC clause: X
     */
    @Column(name = "trttypa_6")
    @JsonProperty("TRTTYPA_6")
    private String trttypa6;

    /**
     * Original: TRTTYPA X occurrence 7 (line 447)
     * PIC clause: X
     */
    @Column(name = "trttypa_7")
    @JsonProperty("TRTTYPA_7")
    private String trttypa7;

    /**
     * Original: TRTTYPI X(2) (line 449)
     * PIC clause: X(2)
     */
    @Column(name = "trttypi")
    @JsonProperty("TRTTYPI")
    private String trttypi;

    /**
     * Original: TRTTYPI X(2) occurrence 2 (line 449)
     * PIC clause: X(2)
     */
    @Column(name = "trttypi_2")
    @JsonProperty("TRTTYPI_2")
    private String trttypi2;

    /**
     * Original: TRTTYPI X(2) occurrence 3 (line 449)
     * PIC clause: X(2)
     */
    @Column(name = "trttypi_3")
    @JsonProperty("TRTTYPI_3")
    private String trttypi3;

    /**
     * Original: TRTTYPI X(2) occurrence 4 (line 449)
     * PIC clause: X(2)
     */
    @Column(name = "trttypi_4")
    @JsonProperty("TRTTYPI_4")
    private String trttypi4;

    /**
     * Original: TRTTYPI X(2) occurrence 5 (line 449)
     * PIC clause: X(2)
     */
    @Column(name = "trttypi_5")
    @JsonProperty("TRTTYPI_5")
    private String trttypi5;

    /**
     * Original: TRTTYPI X(2) occurrence 6 (line 449)
     * PIC clause: X(2)
     */
    @Column(name = "trttypi_6")
    @JsonProperty("TRTTYPI_6")
    private String trttypi6;

    /**
     * Original: TRTTYPI X(2) occurrence 7 (line 449)
     * PIC clause: X(2)
     */
    @Column(name = "trttypi_7")
    @JsonProperty("TRTTYPI_7")
    private String trttypi7;

    /**
     * Original: TRTYPDL S9(4) (line 450)
     * PIC clause: S9(4)
     */
    @Column(name = "trtypdl")
    @JsonProperty("TRTYPDL")
    private Integer trtypdl;

    /**
     * Original: TRTYPDL S9(4) occurrence 2 (line 450)
     * PIC clause: S9(4)
     */
    @Column(name = "trtypdl_2")
    @JsonProperty("TRTYPDL_2")
    private Integer trtypdl2;

    /**
     * Original: TRTYPDL S9(4) occurrence 3 (line 450)
     * PIC clause: S9(4)
     */
    @Column(name = "trtypdl_3")
    @JsonProperty("TRTYPDL_3")
    private Integer trtypdl3;

    /**
     * Original: TRTYPDL S9(4) occurrence 4 (line 450)
     * PIC clause: S9(4)
     */
    @Column(name = "trtypdl_4")
    @JsonProperty("TRTYPDL_4")
    private Integer trtypdl4;

    /**
     * Original: TRTYPDL S9(4) occurrence 5 (line 450)
     * PIC clause: S9(4)
     */
    @Column(name = "trtypdl_5")
    @JsonProperty("TRTYPDL_5")
    private Integer trtypdl5;

    /**
     * Original: TRTYPDL S9(4) occurrence 6 (line 450)
     * PIC clause: S9(4)
     */
    @Column(name = "trtypdl_6")
    @JsonProperty("TRTYPDL_6")
    private Integer trtypdl6;

    /**
     * Original: TRTYPDL S9(4) occurrence 7 (line 450)
     * PIC clause: S9(4)
     */
    @Column(name = "trtypdl_7")
    @JsonProperty("TRTYPDL_7")
    private Integer trtypdl7;

    /**
     * Original: TRTYPDF X (line 451)
     * PIC clause: X
     */
    @Column(name = "trtypdf")
    @JsonProperty("TRTYPDF")
    private String trtypdf;

    /**
     * Original: TRTYPDF X occurrence 2 (line 451)
     * PIC clause: X
     */
    @Column(name = "trtypdf_2")
    @JsonProperty("TRTYPDF_2")
    private String trtypdf2;

    /**
     * Original: TRTYPDF X occurrence 3 (line 451)
     * PIC clause: X
     */
    @Column(name = "trtypdf_3")
    @JsonProperty("TRTYPDF_3")
    private String trtypdf3;

    /**
     * Original: TRTYPDF X occurrence 4 (line 451)
     * PIC clause: X
     */
    @Column(name = "trtypdf_4")
    @JsonProperty("TRTYPDF_4")
    private String trtypdf4;

    /**
     * Original: TRTYPDF X occurrence 5 (line 451)
     * PIC clause: X
     */
    @Column(name = "trtypdf_5")
    @JsonProperty("TRTYPDF_5")
    private String trtypdf5;

    /**
     * Original: TRTYPDF X occurrence 6 (line 451)
     * PIC clause: X
     */
    @Column(name = "trtypdf_6")
    @JsonProperty("TRTYPDF_6")
    private String trtypdf6;

    /**
     * Original: TRTYPDF X occurrence 7 (line 451)
     * PIC clause: X
     */
    @Column(name = "trtypdf_7")
    @JsonProperty("TRTYPDF_7")
    private String trtypdf7;

    /**
     * Original: TRTYPDA X (line 453)
     * PIC clause: X
     */
    @Column(name = "trtypda")
    @JsonProperty("TRTYPDA")
    private String trtypda;

    /**
     * Original: TRTYPDA X occurrence 2 (line 453)
     * PIC clause: X
     */
    @Column(name = "trtypda_2")
    @JsonProperty("TRTYPDA_2")
    private String trtypda2;

    /**
     * Original: TRTYPDA X occurrence 3 (line 453)
     * PIC clause: X
     */
    @Column(name = "trtypda_3")
    @JsonProperty("TRTYPDA_3")
    private String trtypda3;

    /**
     * Original: TRTYPDA X occurrence 4 (line 453)
     * PIC clause: X
     */
    @Column(name = "trtypda_4")
    @JsonProperty("TRTYPDA_4")
    private String trtypda4;

    /**
     * Original: TRTYPDA X occurrence 5 (line 453)
     * PIC clause: X
     */
    @Column(name = "trtypda_5")
    @JsonProperty("TRTYPDA_5")
    private String trtypda5;

    /**
     * Original: TRTYPDA X occurrence 6 (line 453)
     * PIC clause: X
     */
    @Column(name = "trtypda_6")
    @JsonProperty("TRTYPDA_6")
    private String trtypda6;

    /**
     * Original: TRTYPDA X occurrence 7 (line 453)
     * PIC clause: X
     */
    @Column(name = "trtypda_7")
    @JsonProperty("TRTYPDA_7")
    private String trtypda7;

    /**
     * Original: TRTYPDI X(50) (line 455)
     * PIC clause: X(50)
     */
    @Column(name = "trtypdi")
    @JsonProperty("TRTYPDI")
    private String trtypdi;

    /**
     * Original: TRTYPDI X(50) occurrence 2 (line 455)
     * PIC clause: X(50)
     */
    @Column(name = "trtypdi_2")
    @JsonProperty("TRTYPDI_2")
    private String trtypdi2;

    /**
     * Original: TRTYPDI X(50) occurrence 3 (line 455)
     * PIC clause: X(50)
     */
    @Column(name = "trtypdi_3")
    @JsonProperty("TRTYPDI_3")
    private String trtypdi3;

    /**
     * Original: TRTYPDI X(50) occurrence 4 (line 455)
     * PIC clause: X(50)
     */
    @Column(name = "trtypdi_4")
    @JsonProperty("TRTYPDI_4")
    private String trtypdi4;

    /**
     * Original: TRTYPDI X(50) occurrence 5 (line 455)
     * PIC clause: X(50)
     */
    @Column(name = "trtypdi_5")
    @JsonProperty("TRTYPDI_5")
    private String trtypdi5;

    /**
     * Original: TRTYPDI X(50) occurrence 6 (line 455)
     * PIC clause: X(50)
     */
    @Column(name = "trtypdi_6")
    @JsonProperty("TRTYPDI_6")
    private String trtypdi6;

    /**
     * Original: TRTYPDI X(50) occurrence 7 (line 455)
     * PIC clause: X(50)
     */
    @Column(name = "trtypdi_7")
    @JsonProperty("TRTYPDI_7")
    private String trtypdi7;

    /**
     * Original: TRTSELC X (line 461)
     * PIC clause: X
     */
    @Column(name = "trtselc")
    @JsonProperty("TRTSELC")
    private String trtselc;

    /**
     * Original: TRTSELC X occurrence 2 (line 461)
     * PIC clause: X
     */
    @Column(name = "trtselc_2")
    @JsonProperty("TRTSELC_2")
    private String trtselc2;

    /**
     * Original: TRTSELC X occurrence 3 (line 461)
     * PIC clause: X
     */
    @Column(name = "trtselc_3")
    @JsonProperty("TRTSELC_3")
    private String trtselc3;

    /**
     * Original: TRTSELC X occurrence 4 (line 461)
     * PIC clause: X
     */
    @Column(name = "trtselc_4")
    @JsonProperty("TRTSELC_4")
    private String trtselc4;

    /**
     * Original: TRTSELC X occurrence 5 (line 461)
     * PIC clause: X
     */
    @Column(name = "trtselc_5")
    @JsonProperty("TRTSELC_5")
    private String trtselc5;

    /**
     * Original: TRTSELC X occurrence 6 (line 461)
     * PIC clause: X
     */
    @Column(name = "trtselc_6")
    @JsonProperty("TRTSELC_6")
    private String trtselc6;

    /**
     * Original: TRTSELC X occurrence 7 (line 461)
     * PIC clause: X
     */
    @Column(name = "trtselc_7")
    @JsonProperty("TRTSELC_7")
    private String trtselc7;

    /**
     * Original: TRTSELP X (line 462)
     * PIC clause: X
     */
    @Column(name = "trtselp")
    @JsonProperty("TRTSELP")
    private String trtselp;

    /**
     * Original: TRTSELP X occurrence 2 (line 462)
     * PIC clause: X
     */
    @Column(name = "trtselp_2")
    @JsonProperty("TRTSELP_2")
    private String trtselp2;

    /**
     * Original: TRTSELP X occurrence 3 (line 462)
     * PIC clause: X
     */
    @Column(name = "trtselp_3")
    @JsonProperty("TRTSELP_3")
    private String trtselp3;

    /**
     * Original: TRTSELP X occurrence 4 (line 462)
     * PIC clause: X
     */
    @Column(name = "trtselp_4")
    @JsonProperty("TRTSELP_4")
    private String trtselp4;

    /**
     * Original: TRTSELP X occurrence 5 (line 462)
     * PIC clause: X
     */
    @Column(name = "trtselp_5")
    @JsonProperty("TRTSELP_5")
    private String trtselp5;

    /**
     * Original: TRTSELP X occurrence 6 (line 462)
     * PIC clause: X
     */
    @Column(name = "trtselp_6")
    @JsonProperty("TRTSELP_6")
    private String trtselp6;

    /**
     * Original: TRTSELP X occurrence 7 (line 462)
     * PIC clause: X
     */
    @Column(name = "trtselp_7")
    @JsonProperty("TRTSELP_7")
    private String trtselp7;

    /**
     * Original: TRTSELH X (line 463)
     * PIC clause: X
     */
    @Column(name = "trtselh")
    @JsonProperty("TRTSELH")
    private String trtselh;

    /**
     * Original: TRTSELH X occurrence 2 (line 463)
     * PIC clause: X
     */
    @Column(name = "trtselh_2")
    @JsonProperty("TRTSELH_2")
    private String trtselh2;

    /**
     * Original: TRTSELH X occurrence 3 (line 463)
     * PIC clause: X
     */
    @Column(name = "trtselh_3")
    @JsonProperty("TRTSELH_3")
    private String trtselh3;

    /**
     * Original: TRTSELH X occurrence 4 (line 463)
     * PIC clause: X
     */
    @Column(name = "trtselh_4")
    @JsonProperty("TRTSELH_4")
    private String trtselh4;

    /**
     * Original: TRTSELH X occurrence 5 (line 463)
     * PIC clause: X
     */
    @Column(name = "trtselh_5")
    @JsonProperty("TRTSELH_5")
    private String trtselh5;

    /**
     * Original: TRTSELH X occurrence 6 (line 463)
     * PIC clause: X
     */
    @Column(name = "trtselh_6")
    @JsonProperty("TRTSELH_6")
    private String trtselh6;

    /**
     * Original: TRTSELH X occurrence 7 (line 463)
     * PIC clause: X
     */
    @Column(name = "trtselh_7")
    @JsonProperty("TRTSELH_7")
    private String trtselh7;

    /**
     * Original: TRTSELV X (line 464)
     * PIC clause: X
     */
    @Column(name = "trtselv")
    @JsonProperty("TRTSELV")
    private String trtselv;

    /**
     * Original: TRTSELV X occurrence 2 (line 464)
     * PIC clause: X
     */
    @Column(name = "trtselv_2")
    @JsonProperty("TRTSELV_2")
    private String trtselv2;

    /**
     * Original: TRTSELV X occurrence 3 (line 464)
     * PIC clause: X
     */
    @Column(name = "trtselv_3")
    @JsonProperty("TRTSELV_3")
    private String trtselv3;

    /**
     * Original: TRTSELV X occurrence 4 (line 464)
     * PIC clause: X
     */
    @Column(name = "trtselv_4")
    @JsonProperty("TRTSELV_4")
    private String trtselv4;

    /**
     * Original: TRTSELV X occurrence 5 (line 464)
     * PIC clause: X
     */
    @Column(name = "trtselv_5")
    @JsonProperty("TRTSELV_5")
    private String trtselv5;

    /**
     * Original: TRTSELV X occurrence 6 (line 464)
     * PIC clause: X
     */
    @Column(name = "trtselv_6")
    @JsonProperty("TRTSELV_6")
    private String trtselv6;

    /**
     * Original: TRTSELV X occurrence 7 (line 464)
     * PIC clause: X
     */
    @Column(name = "trtselv_7")
    @JsonProperty("TRTSELV_7")
    private String trtselv7;

    /**
     * Original: TRTSELO X(1) (line 465)
     * PIC clause: X(1)
     */
    @Column(name = "trtselo")
    @JsonProperty("TRTSELO")
    private String trtselo;

    /**
     * Original: TRTSELO X(1) occurrence 2 (line 465)
     * PIC clause: X(1)
     */
    @Column(name = "trtselo_2")
    @JsonProperty("TRTSELO_2")
    private String trtselo2;

    /**
     * Original: TRTSELO X(1) occurrence 3 (line 465)
     * PIC clause: X(1)
     */
    @Column(name = "trtselo_3")
    @JsonProperty("TRTSELO_3")
    private String trtselo3;

    /**
     * Original: TRTSELO X(1) occurrence 4 (line 465)
     * PIC clause: X(1)
     */
    @Column(name = "trtselo_4")
    @JsonProperty("TRTSELO_4")
    private String trtselo4;

    /**
     * Original: TRTSELO X(1) occurrence 5 (line 465)
     * PIC clause: X(1)
     */
    @Column(name = "trtselo_5")
    @JsonProperty("TRTSELO_5")
    private String trtselo5;

    /**
     * Original: TRTSELO X(1) occurrence 6 (line 465)
     * PIC clause: X(1)
     */
    @Column(name = "trtselo_6")
    @JsonProperty("TRTSELO_6")
    private String trtselo6;

    /**
     * Original: TRTSELO X(1) occurrence 7 (line 465)
     * PIC clause: X(1)
     */
    @Column(name = "trtselo_7")
    @JsonProperty("TRTSELO_7")
    private String trtselo7;

    /**
     * Original: TRTTYPC X (line 467)
     * PIC clause: X
     */
    @Column(name = "trttypc")
    @JsonProperty("TRTTYPC")
    private String trttypc;

    /**
     * Original: TRTTYPC X occurrence 2 (line 467)
     * PIC clause: X
     */
    @Column(name = "trttypc_2")
    @JsonProperty("TRTTYPC_2")
    private String trttypc2;

    /**
     * Original: TRTTYPC X occurrence 3 (line 467)
     * PIC clause: X
     */
    @Column(name = "trttypc_3")
    @JsonProperty("TRTTYPC_3")
    private String trttypc3;

    /**
     * Original: TRTTYPC X occurrence 4 (line 467)
     * PIC clause: X
     */
    @Column(name = "trttypc_4")
    @JsonProperty("TRTTYPC_4")
    private String trttypc4;

    /**
     * Original: TRTTYPC X occurrence 5 (line 467)
     * PIC clause: X
     */
    @Column(name = "trttypc_5")
    @JsonProperty("TRTTYPC_5")
    private String trttypc5;

    /**
     * Original: TRTTYPC X occurrence 6 (line 467)
     * PIC clause: X
     */
    @Column(name = "trttypc_6")
    @JsonProperty("TRTTYPC_6")
    private String trttypc6;

    /**
     * Original: TRTTYPC X occurrence 7 (line 467)
     * PIC clause: X
     */
    @Column(name = "trttypc_7")
    @JsonProperty("TRTTYPC_7")
    private String trttypc7;

    /**
     * Original: TRTTYPP X (line 468)
     * PIC clause: X
     */
    @Column(name = "trttypp")
    @JsonProperty("TRTTYPP")
    private String trttypp;

    /**
     * Original: TRTTYPP X occurrence 2 (line 468)
     * PIC clause: X
     */
    @Column(name = "trttypp_2")
    @JsonProperty("TRTTYPP_2")
    private String trttypp2;

    /**
     * Original: TRTTYPP X occurrence 3 (line 468)
     * PIC clause: X
     */
    @Column(name = "trttypp_3")
    @JsonProperty("TRTTYPP_3")
    private String trttypp3;

    /**
     * Original: TRTTYPP X occurrence 4 (line 468)
     * PIC clause: X
     */
    @Column(name = "trttypp_4")
    @JsonProperty("TRTTYPP_4")
    private String trttypp4;

    /**
     * Original: TRTTYPP X occurrence 5 (line 468)
     * PIC clause: X
     */
    @Column(name = "trttypp_5")
    @JsonProperty("TRTTYPP_5")
    private String trttypp5;

    /**
     * Original: TRTTYPP X occurrence 6 (line 468)
     * PIC clause: X
     */
    @Column(name = "trttypp_6")
    @JsonProperty("TRTTYPP_6")
    private String trttypp6;

    /**
     * Original: TRTTYPP X occurrence 7 (line 468)
     * PIC clause: X
     */
    @Column(name = "trttypp_7")
    @JsonProperty("TRTTYPP_7")
    private String trttypp7;

    /**
     * Original: TRTTYPH X (line 469)
     * PIC clause: X
     */
    @Column(name = "trttyph")
    @JsonProperty("TRTTYPH")
    private String trttyph;

    /**
     * Original: TRTTYPH X occurrence 2 (line 469)
     * PIC clause: X
     */
    @Column(name = "trttyph_2")
    @JsonProperty("TRTTYPH_2")
    private String trttyph2;

    /**
     * Original: TRTTYPH X occurrence 3 (line 469)
     * PIC clause: X
     */
    @Column(name = "trttyph_3")
    @JsonProperty("TRTTYPH_3")
    private String trttyph3;

    /**
     * Original: TRTTYPH X occurrence 4 (line 469)
     * PIC clause: X
     */
    @Column(name = "trttyph_4")
    @JsonProperty("TRTTYPH_4")
    private String trttyph4;

    /**
     * Original: TRTTYPH X occurrence 5 (line 469)
     * PIC clause: X
     */
    @Column(name = "trttyph_5")
    @JsonProperty("TRTTYPH_5")
    private String trttyph5;

    /**
     * Original: TRTTYPH X occurrence 6 (line 469)
     * PIC clause: X
     */
    @Column(name = "trttyph_6")
    @JsonProperty("TRTTYPH_6")
    private String trttyph6;

    /**
     * Original: TRTTYPH X occurrence 7 (line 469)
     * PIC clause: X
     */
    @Column(name = "trttyph_7")
    @JsonProperty("TRTTYPH_7")
    private String trttyph7;

    /**
     * Original: TRTTYPV X (line 470)
     * PIC clause: X
     */
    @Column(name = "trttypv")
    @JsonProperty("TRTTYPV")
    private String trttypv;

    /**
     * Original: TRTTYPV X occurrence 2 (line 470)
     * PIC clause: X
     */
    @Column(name = "trttypv_2")
    @JsonProperty("TRTTYPV_2")
    private String trttypv2;

    /**
     * Original: TRTTYPV X occurrence 3 (line 470)
     * PIC clause: X
     */
    @Column(name = "trttypv_3")
    @JsonProperty("TRTTYPV_3")
    private String trttypv3;

    /**
     * Original: TRTTYPV X occurrence 4 (line 470)
     * PIC clause: X
     */
    @Column(name = "trttypv_4")
    @JsonProperty("TRTTYPV_4")
    private String trttypv4;

    /**
     * Original: TRTTYPV X occurrence 5 (line 470)
     * PIC clause: X
     */
    @Column(name = "trttypv_5")
    @JsonProperty("TRTTYPV_5")
    private String trttypv5;

    /**
     * Original: TRTTYPV X occurrence 6 (line 470)
     * PIC clause: X
     */
    @Column(name = "trttypv_6")
    @JsonProperty("TRTTYPV_6")
    private String trttypv6;

    /**
     * Original: TRTTYPV X occurrence 7 (line 470)
     * PIC clause: X
     */
    @Column(name = "trttypv_7")
    @JsonProperty("TRTTYPV_7")
    private String trttypv7;

    /**
     * Original: TRTTYPO X(2) (line 471)
     * PIC clause: X(2)
     */
    @Column(name = "trttypo")
    @JsonProperty("TRTTYPO")
    private String trttypo;

    /**
     * Original: TRTTYPO X(2) occurrence 2 (line 471)
     * PIC clause: X(2)
     */
    @Column(name = "trttypo_2")
    @JsonProperty("TRTTYPO_2")
    private String trttypo2;

    /**
     * Original: TRTTYPO X(2) occurrence 3 (line 471)
     * PIC clause: X(2)
     */
    @Column(name = "trttypo_3")
    @JsonProperty("TRTTYPO_3")
    private String trttypo3;

    /**
     * Original: TRTTYPO X(2) occurrence 4 (line 471)
     * PIC clause: X(2)
     */
    @Column(name = "trttypo_4")
    @JsonProperty("TRTTYPO_4")
    private String trttypo4;

    /**
     * Original: TRTTYPO X(2) occurrence 5 (line 471)
     * PIC clause: X(2)
     */
    @Column(name = "trttypo_5")
    @JsonProperty("TRTTYPO_5")
    private String trttypo5;

    /**
     * Original: TRTTYPO X(2) occurrence 6 (line 471)
     * PIC clause: X(2)
     */
    @Column(name = "trttypo_6")
    @JsonProperty("TRTTYPO_6")
    private String trttypo6;

    /**
     * Original: TRTTYPO X(2) occurrence 7 (line 471)
     * PIC clause: X(2)
     */
    @Column(name = "trttypo_7")
    @JsonProperty("TRTTYPO_7")
    private String trttypo7;

    /**
     * Original: TRTYPDC X (line 473)
     * PIC clause: X
     */
    @Column(name = "trtypdc")
    @JsonProperty("TRTYPDC")
    private String trtypdc;

    /**
     * Original: TRTYPDC X occurrence 2 (line 473)
     * PIC clause: X
     */
    @Column(name = "trtypdc_2")
    @JsonProperty("TRTYPDC_2")
    private String trtypdc2;

    /**
     * Original: TRTYPDC X occurrence 3 (line 473)
     * PIC clause: X
     */
    @Column(name = "trtypdc_3")
    @JsonProperty("TRTYPDC_3")
    private String trtypdc3;

    /**
     * Original: TRTYPDC X occurrence 4 (line 473)
     * PIC clause: X
     */
    @Column(name = "trtypdc_4")
    @JsonProperty("TRTYPDC_4")
    private String trtypdc4;

    /**
     * Original: TRTYPDC X occurrence 5 (line 473)
     * PIC clause: X
     */
    @Column(name = "trtypdc_5")
    @JsonProperty("TRTYPDC_5")
    private String trtypdc5;

    /**
     * Original: TRTYPDC X occurrence 6 (line 473)
     * PIC clause: X
     */
    @Column(name = "trtypdc_6")
    @JsonProperty("TRTYPDC_6")
    private String trtypdc6;

    /**
     * Original: TRTYPDC X occurrence 7 (line 473)
     * PIC clause: X
     */
    @Column(name = "trtypdc_7")
    @JsonProperty("TRTYPDC_7")
    private String trtypdc7;

    /**
     * Original: TRTYPDP X (line 474)
     * PIC clause: X
     */
    @Column(name = "trtypdp")
    @JsonProperty("TRTYPDP")
    private String trtypdp;

    /**
     * Original: TRTYPDP X occurrence 2 (line 474)
     * PIC clause: X
     */
    @Column(name = "trtypdp_2")
    @JsonProperty("TRTYPDP_2")
    private String trtypdp2;

    /**
     * Original: TRTYPDP X occurrence 3 (line 474)
     * PIC clause: X
     */
    @Column(name = "trtypdp_3")
    @JsonProperty("TRTYPDP_3")
    private String trtypdp3;

    /**
     * Original: TRTYPDP X occurrence 4 (line 474)
     * PIC clause: X
     */
    @Column(name = "trtypdp_4")
    @JsonProperty("TRTYPDP_4")
    private String trtypdp4;

    /**
     * Original: TRTYPDP X occurrence 5 (line 474)
     * PIC clause: X
     */
    @Column(name = "trtypdp_5")
    @JsonProperty("TRTYPDP_5")
    private String trtypdp5;

    /**
     * Original: TRTYPDP X occurrence 6 (line 474)
     * PIC clause: X
     */
    @Column(name = "trtypdp_6")
    @JsonProperty("TRTYPDP_6")
    private String trtypdp6;

    /**
     * Original: TRTYPDP X occurrence 7 (line 474)
     * PIC clause: X
     */
    @Column(name = "trtypdp_7")
    @JsonProperty("TRTYPDP_7")
    private String trtypdp7;

    /**
     * Original: TRTYPDH X (line 475)
     * PIC clause: X
     */
    @Column(name = "trtypdh")
    @JsonProperty("TRTYPDH")
    private String trtypdh;

    /**
     * Original: TRTYPDH X occurrence 2 (line 475)
     * PIC clause: X
     */
    @Column(name = "trtypdh_2")
    @JsonProperty("TRTYPDH_2")
    private String trtypdh2;

    /**
     * Original: TRTYPDH X occurrence 3 (line 475)
     * PIC clause: X
     */
    @Column(name = "trtypdh_3")
    @JsonProperty("TRTYPDH_3")
    private String trtypdh3;

    /**
     * Original: TRTYPDH X occurrence 4 (line 475)
     * PIC clause: X
     */
    @Column(name = "trtypdh_4")
    @JsonProperty("TRTYPDH_4")
    private String trtypdh4;

    /**
     * Original: TRTYPDH X occurrence 5 (line 475)
     * PIC clause: X
     */
    @Column(name = "trtypdh_5")
    @JsonProperty("TRTYPDH_5")
    private String trtypdh5;

    /**
     * Original: TRTYPDH X occurrence 6 (line 475)
     * PIC clause: X
     */
    @Column(name = "trtypdh_6")
    @JsonProperty("TRTYPDH_6")
    private String trtypdh6;

    /**
     * Original: TRTYPDH X occurrence 7 (line 475)
     * PIC clause: X
     */
    @Column(name = "trtypdh_7")
    @JsonProperty("TRTYPDH_7")
    private String trtypdh7;

    /**
     * Original: TRTYPDV X (line 476)
     * PIC clause: X
     */
    @Column(name = "trtypdv")
    @JsonProperty("TRTYPDV")
    private String trtypdv;

    /**
     * Original: TRTYPDV X occurrence 2 (line 476)
     * PIC clause: X
     */
    @Column(name = "trtypdv_2")
    @JsonProperty("TRTYPDV_2")
    private String trtypdv2;

    /**
     * Original: TRTYPDV X occurrence 3 (line 476)
     * PIC clause: X
     */
    @Column(name = "trtypdv_3")
    @JsonProperty("TRTYPDV_3")
    private String trtypdv3;

    /**
     * Original: TRTYPDV X occurrence 4 (line 476)
     * PIC clause: X
     */
    @Column(name = "trtypdv_4")
    @JsonProperty("TRTYPDV_4")
    private String trtypdv4;

    /**
     * Original: TRTYPDV X occurrence 5 (line 476)
     * PIC clause: X
     */
    @Column(name = "trtypdv_5")
    @JsonProperty("TRTYPDV_5")
    private String trtypdv5;

    /**
     * Original: TRTYPDV X occurrence 6 (line 476)
     * PIC clause: X
     */
    @Column(name = "trtypdv_6")
    @JsonProperty("TRTYPDV_6")
    private String trtypdv6;

    /**
     * Original: TRTYPDV X occurrence 7 (line 476)
     * PIC clause: X
     */
    @Column(name = "trtypdv_7")
    @JsonProperty("TRTYPDV_7")
    private String trtypdv7;

    /**
     * Original: TRTYPDO X(50) (line 477)
     * PIC clause: X(50)
     */
    @Column(name = "trtypdo")
    @JsonProperty("TRTYPDO")
    private String trtypdo;

    /**
     * Original: TRTYPDO X(50) occurrence 2 (line 477)
     * PIC clause: X(50)
     */
    @Column(name = "trtypdo_2")
    @JsonProperty("TRTYPDO_2")
    private String trtypdo2;

    /**
     * Original: TRTYPDO X(50) occurrence 3 (line 477)
     * PIC clause: X(50)
     */
    @Column(name = "trtypdo_3")
    @JsonProperty("TRTYPDO_3")
    private String trtypdo3;

    /**
     * Original: TRTYPDO X(50) occurrence 4 (line 477)
     * PIC clause: X(50)
     */
    @Column(name = "trtypdo_4")
    @JsonProperty("TRTYPDO_4")
    private String trtypdo4;

    /**
     * Original: TRTYPDO X(50) occurrence 5 (line 477)
     * PIC clause: X(50)
     */
    @Column(name = "trtypdo_5")
    @JsonProperty("TRTYPDO_5")
    private String trtypdo5;

    /**
     * Original: TRTYPDO X(50) occurrence 6 (line 477)
     * PIC clause: X(50)
     */
    @Column(name = "trtypdo_6")
    @JsonProperty("TRTYPDO_6")
    private String trtypdo6;

    /**
     * Original: TRTYPDO X(50) occurrence 7 (line 477)
     * PIC clause: X(50)
     */
    @Column(name = "trtypdo_7")
    @JsonProperty("TRTYPDO_7")
    private String trtypdo7;

}
