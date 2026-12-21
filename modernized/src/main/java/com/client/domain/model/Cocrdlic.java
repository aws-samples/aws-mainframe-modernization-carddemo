package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: COCRDLIC
 * @citation cpy/COCRDLIC.cpy
 * 95 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cocrdlic")
public class Cocrdlic implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: WS-RESP-CD S9(09) (line 47)
     * PIC clause: S9(09)
     */
    @Column(name = "ws_resp_cd")
    @JsonProperty("WS_RESP_CD")
    private Integer wsRespCd;

    /**
     * Original: WS-REAS-CD S9(09) (line 49)
     * PIC clause: S9(09)
     */
    @Column(name = "ws_reas_cd")
    @JsonProperty("WS_REAS_CD")
    private Integer wsReasCd;

    /**
     * Original: WS-TRANID X(4) (line 51)
     * PIC clause: X(4)
     */
    @Id
    @Column(name = "ws_tranid", nullable = false)
    @JsonProperty("WS_TRANID")
    private String wsTranid;

    /**
     * Original: WS-INPUT-FLAG X(1) (line 56)
     * PIC clause: X(1)
     */
    @Column(name = "ws_input_flag")
    @JsonProperty("WS_INPUT_FLAG")
    private String wsInputFlag;

    /**
     * Original: WS-EDIT-ACCT-FLAG X(1) (line 61)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_acct_flag")
    @JsonProperty("WS_EDIT_ACCT_FLAG")
    private String wsEditAcctFlag;

    /**
     * Original: WS-EDIT-CARD-FLAG X(1) (line 65)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_card_flag")
    @JsonProperty("WS_EDIT_CARD_FLAG")
    private String wsEditCardFlag;

    /**
     * Original: WS-EDIT-SELECT-COUNTER S9(04) (line 69)
     * PIC clause: S9(04)
     */
    @Column(name = "ws_edit_select_counter")
    @JsonProperty("WS_EDIT_SELECT_COUNTER")
    private Integer wsEditSelectCounter;

    /**
     * Original: WS-EDIT-SELECT-FLAGS X(7) (line 72)
     * PIC clause: X(7)
     */
    @Column(name = "ws_edit_select_flags")
    @JsonProperty("WS_EDIT_SELECT_FLAGS")
    private String wsEditSelectFlags;

    /**
     * Original: WS-EDIT-SELECT X(1) (line 75)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_select")
    @JsonProperty("WS_EDIT_SELECT")
    private String wsEditSelect;

    /**
     * Original: WS-EDIT-SELECT X(1) occurrence 2 (line 75)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_select_2")
    @JsonProperty("WS_EDIT_SELECT_2")
    private String wsEditSelect2;

    /**
     * Original: WS-EDIT-SELECT X(1) occurrence 3 (line 75)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_select_3")
    @JsonProperty("WS_EDIT_SELECT_3")
    private String wsEditSelect3;

    /**
     * Original: WS-EDIT-SELECT X(1) occurrence 4 (line 75)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_select_4")
    @JsonProperty("WS_EDIT_SELECT_4")
    private String wsEditSelect4;

    /**
     * Original: WS-EDIT-SELECT X(1) occurrence 5 (line 75)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_select_5")
    @JsonProperty("WS_EDIT_SELECT_5")
    private String wsEditSelect5;

    /**
     * Original: WS-EDIT-SELECT X(1) occurrence 6 (line 75)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_select_6")
    @JsonProperty("WS_EDIT_SELECT_6")
    private String wsEditSelect6;

    /**
     * Original: WS-EDIT-SELECT X(1) occurrence 7 (line 75)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_select_7")
    @JsonProperty("WS_EDIT_SELECT_7")
    private String wsEditSelect7;

    /**
     * Original: WS-EDIT-SELECT-ERROR-FLAGS X(7) (line 83)
     * PIC clause: X(7)
     */
    @Column(name = "ws_edit_select_error_flags")
    @JsonProperty("WS_EDIT_SELECT_ERROR_FLAGS")
    private String wsEditSelectErrorFlags;

    /**
     * Original: WS-ROW-CRDSELECT-ERROR X(1) (line 87)
     * PIC clause: X(1)
     */
    @Column(name = "ws_row_crdselect_error")
    @JsonProperty("WS_ROW_CRDSELECT_ERROR")
    private String wsRowCrdselectError;

    /**
     * Original: WS-ROW-CRDSELECT-ERROR X(1) occurrence 2 (line 87)
     * PIC clause: X(1)
     */
    @Column(name = "ws_row_crdselect_error_2")
    @JsonProperty("WS_ROW_CRDSELECT_ERROR_2")
    private String wsRowCrdselectError2;

    /**
     * Original: WS-ROW-CRDSELECT-ERROR X(1) occurrence 3 (line 87)
     * PIC clause: X(1)
     */
    @Column(name = "ws_row_crdselect_error_3")
    @JsonProperty("WS_ROW_CRDSELECT_ERROR_3")
    private String wsRowCrdselectError3;

    /**
     * Original: WS-ROW-CRDSELECT-ERROR X(1) occurrence 4 (line 87)
     * PIC clause: X(1)
     */
    @Column(name = "ws_row_crdselect_error_4")
    @JsonProperty("WS_ROW_CRDSELECT_ERROR_4")
    private String wsRowCrdselectError4;

    /**
     * Original: WS-ROW-CRDSELECT-ERROR X(1) occurrence 5 (line 87)
     * PIC clause: X(1)
     */
    @Column(name = "ws_row_crdselect_error_5")
    @JsonProperty("WS_ROW_CRDSELECT_ERROR_5")
    private String wsRowCrdselectError5;

    /**
     * Original: WS-ROW-CRDSELECT-ERROR X(1) occurrence 6 (line 87)
     * PIC clause: X(1)
     */
    @Column(name = "ws_row_crdselect_error_6")
    @JsonProperty("WS_ROW_CRDSELECT_ERROR_6")
    private String wsRowCrdselectError6;

    /**
     * Original: WS-ROW-CRDSELECT-ERROR X(1) occurrence 7 (line 87)
     * PIC clause: X(1)
     */
    @Column(name = "ws_row_crdselect_error_7")
    @JsonProperty("WS_ROW_CRDSELECT_ERROR_7")
    private String wsRowCrdselectError7;

    /**
     * Original: I S9(4) (line 90)
     * PIC clause: S9(4)
     */
    @Column(name = "i")
    @JsonProperty("I")
    private Integer i;

    /**
     * Original: I-SELECTED S9(4) (line 92)
     * PIC clause: S9(4)
     */
    @Column(name = "i_selected")
    @JsonProperty("I_SELECTED")
    private Integer iSelected;

    /**
     * Original: CARD-ACCT-ID-X X(11) (line 99)
     * PIC clause: X(11)
     */
    @Column(name = "card_acct_id_x")
    @JsonProperty("CARD_ACCT_ID_X")
    private String cardAcctIdX;

    /**
     * Original: CARD-ACCT-ID-N 9(11) (line 100)
     * PIC clause: 9(11)
     */
    @Column(name = "card_acct_id_n")
    @JsonProperty("CARD_ACCT_ID_N")
    private Long cardAcctIdN;

    /**
     * Original: CARD-CVV-CD-X X(03) (line 102)
     * PIC clause: X(03)
     * Note: PCI-DSS 3.2 Prohibited Storage - Excluded from persistent database columns.
     */
    @Transient
    @JsonProperty("CARD_CVV_CD_X")
    private String cardCvvCdX;

    /**
     * Original: CARD-CVV-CD-N 9(03) (line 103)
     * PIC clause: 9(03)
     * Note: PCI-DSS 3.2 Prohibited Storage - Excluded from persistent database columns.
     */
    @Transient
    @JsonProperty("CARD_CVV_CD_N")
    private Integer cardCvvCdN;

    /**
     * Original: FLG-PROTECT-SELECT-ROWS X(1) (line 105)
     * PIC clause: X(1)
     */
    @Column(name = "flg_protect_select_rows")
    @JsonProperty("FLG_PROTECT_SELECT_ROWS")
    private String flgProtectSelectRows;

    /**
     * Original: WS-LONG-MSG X(500) (line 111)
     * PIC clause: X(500)
     */
    @Column(name = "ws_long_msg")
    @JsonProperty("WS_LONG_MSG")
    private String wsLongMsg;

    /**
     * Original: WS-INFO-MSG X(45) (line 112)
     * PIC clause: X(45)
     */
    @Column(name = "ws_info_msg")
    @JsonProperty("WS_INFO_MSG")
    private String wsInfoMsg;

    /**
     * Original: WS-ERROR-MSG X(75) (line 117)
     * PIC clause: X(75)
     */
    @Column(name = "ws_error_msg")
    @JsonProperty("WS_ERROR_MSG")
    private String wsErrorMsg;

    /**
     * Original: WS-PFK-FLAG X(1) (line 127)
     * PIC clause: X(1)
     */
    @Column(name = "ws_pfk_flag")
    @JsonProperty("WS_PFK_FLAG")
    private String wsPfkFlag;

    /**
     * Original: WS-CONTEXT-FLAG X(1) (line 130)
     * PIC clause: X(1)
     */
    @Column(name = "ws_context_flag")
    @JsonProperty("WS_CONTEXT_FLAG")
    private String wsContextFlag;

    /**
     * Original: WS-CARD-RID-CARDNUM X(16) (line 138)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_rid_cardnum")
    @JsonProperty("WS_CARD_RID_CARDNUM")
    private String wsCardRidCardnum;

    /**
     * Original: WS-CARD-RID-ACCT-ID 9(11) (line 139)
     * PIC clause: 9(11)
     */
    @Column(name = "ws_card_rid_acct_id")
    @JsonProperty("WS_CARD_RID_ACCT_ID")
    private Long wsCardRidAcctId;

    /**
     * Original: WS-CARD-RID-ACCT-ID-X X(11) (line 140)
     * PIC clause: X(11)
     */
    @Column(name = "ws_card_rid_acct_id_x")
    @JsonProperty("WS_CARD_RID_ACCT_ID_X")
    private String wsCardRidAcctIdX;

    /**
     * Original: WS-SCRN-COUNTER S9(4) (line 145)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_scrn_counter")
    @JsonProperty("WS_SCRN_COUNTER")
    private Integer wsScrnCounter;

    /**
     * Original: WS-FILTER-RECORD-FLAG X(1) (line 147)
     * PIC clause: X(1)
     */
    @Column(name = "ws_filter_record_flag")
    @JsonProperty("WS_FILTER_RECORD_FLAG")
    private String wsFilterRecordFlag;

    /**
     * Original: WS-RECORDS-TO-PROCESS-FLAG X(1) (line 150)
     * PIC clause: X(1)
     */
    @Column(name = "ws_records_to_process_flag")
    @JsonProperty("WS_RECORDS_TO_PROCESS_FLAG")
    private String wsRecordsToProcessFlag;

    /**
     * Original: ERROR-OPNAME X(8) (line 156)
     * PIC clause: X(8)
     */
    @Column(name = "error_opname")
    @JsonProperty("ERROR_OPNAME")
    private String errorOpname;

    /**
     * Original: ERROR-FILE X(9) (line 160)
     * PIC clause: X(9)
     */
    @Column(name = "error_file")
    @JsonProperty("ERROR_FILE")
    private String errorFile;

    /**
     * Original: ERROR-RESP X(10) (line 165)
     * PIC clause: X(10)
     */
    @Column(name = "error_resp")
    @JsonProperty("ERROR_RESP")
    private String errorResp;

    /**
     * Original: ERROR-RESP2 X(10) (line 169)
     * PIC clause: X(10)
     */
    @Column(name = "error_resp2")
    @JsonProperty("ERROR_RESP2")
    private String errorResp2;

    /**
     * Original: WS-MAX-SCREEN-LINES S9(4) (line 177)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_max_screen_lines")
    @JsonProperty("WS_MAX_SCREEN_LINES")
    private Integer wsMaxScreenLines;

    /**
     * Original: LIT-THISPGM X(8) (line 179)
     * PIC clause: X(8)
     */
    @Column(name = "lit_thispgm")
    @JsonProperty("LIT_THISPGM")
    private String litThispgm;

    /**
     * Original: LIT-THISTRANID X(4) (line 181)
     * PIC clause: X(4)
     */
    @Column(name = "lit_thistranid")
    @JsonProperty("LIT_THISTRANID")
    private String litThistranid;

    /**
     * Original: LIT-THISMAPSET X(7) (line 183)
     * PIC clause: X(7)
     */
    @Column(name = "lit_thismapset")
    @JsonProperty("LIT_THISMAPSET")
    private String litThismapset;

    /**
     * Original: LIT-THISMAP X(7) (line 185)
     * PIC clause: X(7)
     */
    @Column(name = "lit_thismap")
    @JsonProperty("LIT_THISMAP")
    private String litThismap;

    /**
     * Original: LIT-MENUPGM X(8) (line 187)
     * PIC clause: X(8)
     */
    @Column(name = "lit_menupgm")
    @JsonProperty("LIT_MENUPGM")
    private String litMenupgm;

    /**
     * Original: LIT-MENUTRANID X(4) (line 189)
     * PIC clause: X(4)
     */
    @Column(name = "lit_menutranid")
    @JsonProperty("LIT_MENUTRANID")
    private String litMenutranid;

    /**
     * Original: LIT-MENUMAPSET X(7) (line 191)
     * PIC clause: X(7)
     */
    @Column(name = "lit_menumapset")
    @JsonProperty("LIT_MENUMAPSET")
    private String litMenumapset;

    /**
     * Original: LIT-MENUMAP X(7) (line 193)
     * PIC clause: X(7)
     */
    @Column(name = "lit_menumap")
    @JsonProperty("LIT_MENUMAP")
    private String litMenumap;

    /**
     * Original: LIT-CARDDTLPGM X(8) (line 195)
     * PIC clause: X(8)
     */
    @Column(name = "lit_carddtlpgm")
    @JsonProperty("LIT_CARDDTLPGM")
    private String litCarddtlpgm;

    /**
     * Original: LIT-CARDDTLTRANID X(4) (line 197)
     * PIC clause: X(4)
     */
    @Column(name = "lit_carddtltranid")
    @JsonProperty("LIT_CARDDTLTRANID")
    private String litCarddtltranid;

    /**
     * Original: LIT-CARDDTLMAPSET X(7) (line 199)
     * PIC clause: X(7)
     */
    @Column(name = "lit_carddtlmapset")
    @JsonProperty("LIT_CARDDTLMAPSET")
    private String litCarddtlmapset;

    /**
     * Original: LIT-CARDDTLMAP X(7) (line 201)
     * PIC clause: X(7)
     */
    @Column(name = "lit_carddtlmap")
    @JsonProperty("LIT_CARDDTLMAP")
    private String litCarddtlmap;

    /**
     * Original: LIT-CARDUPDPGM X(8) (line 203)
     * PIC clause: X(8)
     */
    @Column(name = "lit_cardupdpgm")
    @JsonProperty("LIT_CARDUPDPGM")
    private String litCardupdpgm;

    /**
     * Original: LIT-CARDUPDTRANID X(4) (line 205)
     * PIC clause: X(4)
     */
    @Column(name = "lit_cardupdtranid")
    @JsonProperty("LIT_CARDUPDTRANID")
    private String litCardupdtranid;

    /**
     * Original: LIT-CARDUPDMAPSET X(7) (line 207)
     * PIC clause: X(7)
     */
    @Column(name = "lit_cardupdmapset")
    @JsonProperty("LIT_CARDUPDMAPSET")
    private String litCardupdmapset;

    /**
     * Original: LIT-CARDUPDMAP X(7) (line 209)
     * PIC clause: X(7)
     */
    @Column(name = "lit_cardupdmap")
    @JsonProperty("LIT_CARDUPDMAP")
    private String litCardupdmap;

    /**
     * Original: LIT-CARD-FILE X(8) (line 213)
     * PIC clause: X(8)
     */
    @Column(name = "lit_card_file")
    @JsonProperty("LIT_CARD_FILE")
    private String litCardFile;

    /**
     * Original: LIT-CARD-FILE-ACCT-PATH X(8) (line 215)
     * PIC clause: X(8)
     */
    @Column(name = "lit_card_file_acct_path")
    @JsonProperty("LIT_CARD_FILE_ACCT_PATH")
    private String litCardFileAcctPath;

    /**
     * Original: WS-CA-LAST-CARD-NUM X(16) (line 231)
     * PIC clause: X(16)
     */
    @Column(name = "ws_ca_last_card_num")
    @JsonProperty("WS_CA_LAST_CARD_NUM")
    private String wsCaLastCardNum;

    /**
     * Original: WS-CA-LAST-CARD-ACCT-ID 9(11) (line 232)
     * PIC clause: 9(11)
     */
    @Column(name = "ws_ca_last_card_acct_id")
    @JsonProperty("WS_CA_LAST_CARD_ACCT_ID")
    private Long wsCaLastCardAcctId;

    /**
     * Original: WS-CA-FIRST-CARD-NUM X(16) (line 234)
     * PIC clause: X(16)
     */
    @Column(name = "ws_ca_first_card_num")
    @JsonProperty("WS_CA_FIRST_CARD_NUM")
    private String wsCaFirstCardNum;

    /**
     * Original: WS-CA-FIRST-CARD-ACCT-ID 9(11) (line 235)
     * PIC clause: 9(11)
     */
    @Column(name = "ws_ca_first_card_acct_id")
    @JsonProperty("WS_CA_FIRST_CARD_ACCT_ID")
    private Long wsCaFirstCardAcctId;

    /**
     * Original: WS-CA-SCREEN-NUM 9(1) (line 237)
     * PIC clause: 9(1)
     */
    @Column(name = "ws_ca_screen_num")
    @JsonProperty("WS_CA_SCREEN_NUM")
    private Integer wsCaScreenNum;

    /**
     * Original: WS-CA-LAST-PAGE-DISPLAYED 9(1) (line 239)
     * PIC clause: 9(1)
     */
    @Column(name = "ws_ca_last_page_displayed")
    @JsonProperty("WS_CA_LAST_PAGE_DISPLAYED")
    private Integer wsCaLastPageDisplayed;

    /**
     * Original: WS-CA-NEXT-PAGE-IND X(1) (line 242)
     * PIC clause: X(1)
     */
    @Column(name = "ws_ca_next_page_ind")
    @JsonProperty("WS_CA_NEXT_PAGE_IND")
    private String wsCaNextPageInd;

    /**
     * Original: WS-RETURN-FLAG X(1) (line 246)
     * PIC clause: X(1)
     */
    @Column(name = "ws_return_flag")
    @JsonProperty("WS_RETURN_FLAG")
    private String wsReturnFlag;

    /**
     * Original: WS-ALL-ROWS X(196) (line 253)
     * PIC clause: X(196)
     */
    @Column(name = "ws_all_rows")
    @JsonProperty("WS_ALL_ROWS")
    private String wsAllRows;

    /**
     * Original: WS-ROW-ACCTNO X(11) (line 258)
     * PIC clause: X(11)
     */
    @Column(name = "ws_row_acctno")
    @JsonProperty("WS_ROW_ACCTNO")
    private String wsRowAcctno;

    /**
     * Original: WS-ROW-ACCTNO X(11) occurrence 2 (line 258)
     * PIC clause: X(11)
     */
    @Column(name = "ws_row_acctno_2")
    @JsonProperty("WS_ROW_ACCTNO_2")
    private String wsRowAcctno2;

    /**
     * Original: WS-ROW-ACCTNO X(11) occurrence 3 (line 258)
     * PIC clause: X(11)
     */
    @Column(name = "ws_row_acctno_3")
    @JsonProperty("WS_ROW_ACCTNO_3")
    private String wsRowAcctno3;

    /**
     * Original: WS-ROW-ACCTNO X(11) occurrence 4 (line 258)
     * PIC clause: X(11)
     */
    @Column(name = "ws_row_acctno_4")
    @JsonProperty("WS_ROW_ACCTNO_4")
    private String wsRowAcctno4;

    /**
     * Original: WS-ROW-ACCTNO X(11) occurrence 5 (line 258)
     * PIC clause: X(11)
     */
    @Column(name = "ws_row_acctno_5")
    @JsonProperty("WS_ROW_ACCTNO_5")
    private String wsRowAcctno5;

    /**
     * Original: WS-ROW-ACCTNO X(11) occurrence 6 (line 258)
     * PIC clause: X(11)
     */
    @Column(name = "ws_row_acctno_6")
    @JsonProperty("WS_ROW_ACCTNO_6")
    private String wsRowAcctno6;

    /**
     * Original: WS-ROW-ACCTNO X(11) occurrence 7 (line 258)
     * PIC clause: X(11)
     */
    @Column(name = "ws_row_acctno_7")
    @JsonProperty("WS_ROW_ACCTNO_7")
    private String wsRowAcctno7;

    /**
     * Original: WS-ROW-CARD-NUM X(16) (line 259)
     * PIC clause: X(16)
     */
    @Column(name = "ws_row_card_num")
    @JsonProperty("WS_ROW_CARD_NUM")
    private String wsRowCardNum;

    /**
     * Original: WS-ROW-CARD-NUM X(16) occurrence 2 (line 259)
     * PIC clause: X(16)
     */
    @Column(name = "ws_row_card_num_2")
    @JsonProperty("WS_ROW_CARD_NUM_2")
    private String wsRowCardNum2;

    /**
     * Original: WS-ROW-CARD-NUM X(16) occurrence 3 (line 259)
     * PIC clause: X(16)
     */
    @Column(name = "ws_row_card_num_3")
    @JsonProperty("WS_ROW_CARD_NUM_3")
    private String wsRowCardNum3;

    /**
     * Original: WS-ROW-CARD-NUM X(16) occurrence 4 (line 259)
     * PIC clause: X(16)
     */
    @Column(name = "ws_row_card_num_4")
    @JsonProperty("WS_ROW_CARD_NUM_4")
    private String wsRowCardNum4;

    /**
     * Original: WS-ROW-CARD-NUM X(16) occurrence 5 (line 259)
     * PIC clause: X(16)
     */
    @Column(name = "ws_row_card_num_5")
    @JsonProperty("WS_ROW_CARD_NUM_5")
    private String wsRowCardNum5;

    /**
     * Original: WS-ROW-CARD-NUM X(16) occurrence 6 (line 259)
     * PIC clause: X(16)
     */
    @Column(name = "ws_row_card_num_6")
    @JsonProperty("WS_ROW_CARD_NUM_6")
    private String wsRowCardNum6;

    /**
     * Original: WS-ROW-CARD-NUM X(16) occurrence 7 (line 259)
     * PIC clause: X(16)
     */
    @Column(name = "ws_row_card_num_7")
    @JsonProperty("WS_ROW_CARD_NUM_7")
    private String wsRowCardNum7;

    /**
     * Original: WS-ROW-CARD-STATUS X(1) (line 260)
     * PIC clause: X(1)
     */
    @Column(name = "ws_row_card_status")
    @JsonProperty("WS_ROW_CARD_STATUS")
    private String wsRowCardStatus;

    /**
     * Original: WS-ROW-CARD-STATUS X(1) occurrence 2 (line 260)
     * PIC clause: X(1)
     */
    @Column(name = "ws_row_card_status_2")
    @JsonProperty("WS_ROW_CARD_STATUS_2")
    private String wsRowCardStatus2;

    /**
     * Original: WS-ROW-CARD-STATUS X(1) occurrence 3 (line 260)
     * PIC clause: X(1)
     */
    @Column(name = "ws_row_card_status_3")
    @JsonProperty("WS_ROW_CARD_STATUS_3")
    private String wsRowCardStatus3;

    /**
     * Original: WS-ROW-CARD-STATUS X(1) occurrence 4 (line 260)
     * PIC clause: X(1)
     */
    @Column(name = "ws_row_card_status_4")
    @JsonProperty("WS_ROW_CARD_STATUS_4")
    private String wsRowCardStatus4;

    /**
     * Original: WS-ROW-CARD-STATUS X(1) occurrence 5 (line 260)
     * PIC clause: X(1)
     */
    @Column(name = "ws_row_card_status_5")
    @JsonProperty("WS_ROW_CARD_STATUS_5")
    private String wsRowCardStatus5;

    /**
     * Original: WS-ROW-CARD-STATUS X(1) occurrence 6 (line 260)
     * PIC clause: X(1)
     */
    @Column(name = "ws_row_card_status_6")
    @JsonProperty("WS_ROW_CARD_STATUS_6")
    private String wsRowCardStatus6;

    /**
     * Original: WS-ROW-CARD-STATUS X(1) occurrence 7 (line 260)
     * PIC clause: X(1)
     */
    @Column(name = "ws_row_card_status_7")
    @JsonProperty("WS_ROW_CARD_STATUS_7")
    private String wsRowCardStatus7;

    /**
     * Original: WS-COMMAREA X(2000) (line 262)
     * PIC clause: X(2000)
     */
    @Column(name = "ws_commarea")
    @JsonProperty("WS_COMMAREA")
    private String wsCommarea;

}
