package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: COCRDUPC
 * @citation cpy/COCRDUPC.cpy
 * 88 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cocrdupc")
public class Cocrdupc implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: WS-RESP-CD S9(09) (line 41)
     * PIC clause: S9(09)
     */
    @Column(name = "ws_resp_cd")
    @JsonProperty("WS_RESP_CD")
    private Integer wsRespCd;

    /**
     * Original: WS-REAS-CD S9(09) (line 43)
     * PIC clause: S9(09)
     */
    @Column(name = "ws_reas_cd")
    @JsonProperty("WS_REAS_CD")
    private Integer wsReasCd;

    /**
     * Original: WS-TRANID X(4) (line 45)
     * PIC clause: X(4)
     */
    @Id
    @Column(name = "ws_tranid", nullable = false)
    @JsonProperty("WS_TRANID")
    private String wsTranid;

    /**
     * Original: WS-UCTRANS X(4) (line 47)
     * PIC clause: X(4)
     */
    @Column(name = "ws_uctrans")
    @JsonProperty("WS_UCTRANS")
    private String wsUctrans;

    /**
     * Original: WS-INPUT-FLAG X(1) (line 53)
     * PIC clause: X(1)
     */
    @Column(name = "ws_input_flag")
    @JsonProperty("WS_INPUT_FLAG")
    private String wsInputFlag;

    /**
     * Original: WS-EDIT-ACCT-FLAG X(1) (line 57)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_acct_flag")
    @JsonProperty("WS_EDIT_ACCT_FLAG")
    private String wsEditAcctFlag;

    /**
     * Original: WS-EDIT-CARD-FLAG X(1) (line 61)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_card_flag")
    @JsonProperty("WS_EDIT_CARD_FLAG")
    private String wsEditCardFlag;

    /**
     * Original: WS-EDIT-CARDNAME-FLAG X(1) (line 65)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_cardname_flag")
    @JsonProperty("WS_EDIT_CARDNAME_FLAG")
    private String wsEditCardnameFlag;

    /**
     * Original: WS-EDIT-CARDSTATUS-FLAG X(1) (line 69)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_cardstatus_flag")
    @JsonProperty("WS_EDIT_CARDSTATUS_FLAG")
    private String wsEditCardstatusFlag;

    /**
     * Original: WS-EDIT-CARDEXPMON-FLAG X(1) (line 73)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_cardexpmon_flag")
    @JsonProperty("WS_EDIT_CARDEXPMON_FLAG")
    private String wsEditCardexpmonFlag;

    /**
     * Original: WS-EDIT-CARDEXPYEAR-FLAG X(1) (line 77)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_cardexpyear_flag")
    @JsonProperty("WS_EDIT_CARDEXPYEAR_FLAG")
    private String wsEditCardexpyearFlag;

    /**
     * Original: WS-RETURN-FLAG X(1) (line 81)
     * PIC clause: X(1)
     */
    @Column(name = "ws_return_flag")
    @JsonProperty("WS_RETURN_FLAG")
    private String wsReturnFlag;

    /**
     * Original: WS-PFK-FLAG X(1) (line 84)
     * PIC clause: X(1)
     */
    @Column(name = "ws_pfk_flag")
    @JsonProperty("WS_PFK_FLAG")
    private String wsPfkFlag;

    /**
     * Original: CARD-NAME-CHECK X(50) (line 87)
     * PIC clause: X(50)
     */
    @Column(name = "card_name_check")
    @JsonProperty("CARD_NAME_CHECK")
    private String cardNameCheck;

    /**
     * Original: FLG-YES-NO-CHECK X(1) (line 89)
     * PIC clause: X(1)
     */
    @Column(name = "flg_yes_no_check")
    @JsonProperty("FLG_YES_NO_CHECK")
    private String flgYesNoCheck;

    /**
     * Original: CARD-MONTH-CHECK X(2) (line 92)
     * PIC clause: X(2)
     */
    @Column(name = "card_month_check")
    @JsonProperty("CARD_MONTH_CHECK")
    private String cardMonthCheck;

    /**
     * Original: CARD-MONTH-CHECK-N 9(2) (line 93)
     * PIC clause: 9(2)
     */
    @Column(name = "card_month_check_n")
    @JsonProperty("CARD_MONTH_CHECK_N")
    private Integer cardMonthCheckN;

    /**
     * Original: CARD-YEAR-CHECK X(4) (line 96)
     * PIC clause: X(4)
     */
    @Column(name = "card_year_check")
    @JsonProperty("CARD_YEAR_CHECK")
    private String cardYearCheck;

    /**
     * Original: CARD-YEAR-CHECK-N 9(4) (line 97)
     * PIC clause: 9(4)
     */
    @Column(name = "card_year_check_n")
    @JsonProperty("CARD_YEAR_CHECK_N")
    private Integer cardYearCheckN;

    /**
     * Original: CARD-ACCT-ID-X X(11) (line 104)
     * PIC clause: X(11)
     */
    @Column(name = "card_acct_id_x")
    @JsonProperty("CARD_ACCT_ID_X")
    private String cardAcctIdX;

    /**
     * Original: CARD-ACCT-ID-N 9(11) (line 105)
     * PIC clause: 9(11)
     */
    @Column(name = "card_acct_id_n")
    @JsonProperty("CARD_ACCT_ID_N")
    private Long cardAcctIdN;

    /**
     * Original: CARD-CVV-CD-X X(03) (line 107)
     * PIC clause: X(03)
     * Note: PCI-DSS 3.2 Prohibited Storage - Excluded from persistent database columns.
     */
    @Transient
    @JsonProperty("CARD_CVV_CD_X")
    private String cardCvvCdX;

    /**
     * Original: CARD-CVV-CD-N 9(03) (line 108)
     * PIC clause: 9(03)
     * Note: PCI-DSS 3.2 Prohibited Storage - Excluded from persistent database columns.
     */
    @Transient
    @JsonProperty("CARD_CVV_CD_N")
    private Integer cardCvvCdN;

    /**
     * Original: CARD-CARD-NUM-X X(16) (line 110)
     * PIC clause: X(16)
     */
    @Column(name = "card_card_num_x")
    @JsonProperty("CARD_CARD_NUM_X")
    private String cardCardNumX;

    /**
     * Original: CARD-CARD-NUM-N 9(16) (line 111)
     * PIC clause: 9(16)
     */
    @Column(name = "card_card_num_n")
    @JsonProperty("CARD_CARD_NUM_N")
    private Long cardCardNumN;

    /**
     * Original: CARD-NAME-EMBOSSED-X X(50) (line 113)
     * PIC clause: X(50)
     */
    @Column(name = "card_name_embossed_x")
    @JsonProperty("CARD_NAME_EMBOSSED_X")
    private String cardNameEmbossedX;

    /**
     * Original: CARD-STATUS-X X (line 114)
     * PIC clause: X
     */
    @Column(name = "card_status_x")
    @JsonProperty("CARD_STATUS_X")
    private String cardStatusX;

    /**
     * Original: CARD-EXPIRAION-DATE-X X(10) (line 115)
     * PIC clause: X(10)
     */
    @Column(name = "card_expiraion_date_x")
    @JsonProperty("CARD_EXPIRAION_DATE_X")
    private String cardExpiraionDateX;

    /**
     * Original: CARD-EXPIRY-YEAR X(4) (line 117)
     * PIC clause: X(4)
     */
    @Column(name = "card_expiry_year")
    @JsonProperty("CARD_EXPIRY_YEAR")
    private String cardExpiryYear;

    /**
     * Original: CARD-EXPIRY-MONTH X(2) (line 119)
     * PIC clause: X(2)
     */
    @Column(name = "card_expiry_month")
    @JsonProperty("CARD_EXPIRY_MONTH")
    private String cardExpiryMonth;

    /**
     * Original: CARD-EXPIRY-DAY X(2) (line 121)
     * PIC clause: X(2)
     */
    @Column(name = "card_expiry_day")
    @JsonProperty("CARD_EXPIRY_DAY")
    private String cardExpiryDay;

    /**
     * Original: CARD-EXPIRAION-DATE-N 9(10) (line 122)
     * PIC clause: 9(10)
     */
    @Column(name = "card_expiraion_date_n")
    @JsonProperty("CARD_EXPIRAION_DATE_N")
    private Long cardExpiraionDateN;

    /**
     * Original: WS-CARD-RID-CARDNUM X(16) (line 129)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_rid_cardnum")
    @JsonProperty("WS_CARD_RID_CARDNUM")
    private String wsCardRidCardnum;

    /**
     * Original: WS-CARD-RID-ACCT-ID 9(11) (line 130)
     * PIC clause: 9(11)
     */
    @Column(name = "ws_card_rid_acct_id")
    @JsonProperty("WS_CARD_RID_ACCT_ID")
    private Long wsCardRidAcctId;

    /**
     * Original: WS-CARD-RID-ACCT-ID-X X(11) (line 131)
     * PIC clause: X(11)
     */
    @Column(name = "ws_card_rid_acct_id_x")
    @JsonProperty("WS_CARD_RID_ACCT_ID_X")
    private String wsCardRidAcctIdX;

    /**
     * Original: ERROR-OPNAME X(8) (line 136)
     * PIC clause: X(8)
     */
    @Column(name = "error_opname")
    @JsonProperty("ERROR_OPNAME")
    private String errorOpname;

    /**
     * Original: ERROR-FILE X(9) (line 140)
     * PIC clause: X(9)
     */
    @Column(name = "error_file")
    @JsonProperty("ERROR_FILE")
    private String errorFile;

    /**
     * Original: ERROR-RESP X(10) (line 145)
     * PIC clause: X(10)
     */
    @Column(name = "error_resp")
    @JsonProperty("ERROR_RESP")
    private String errorResp;

    /**
     * Original: ERROR-RESP2 X(10) (line 149)
     * PIC clause: X(10)
     */
    @Column(name = "error_resp2")
    @JsonProperty("ERROR_RESP2")
    private String errorResp2;

    /**
     * Original: WS-LONG-MSG X(500) (line 156)
     * PIC clause: X(500)
     */
    @Column(name = "ws_long_msg")
    @JsonProperty("WS_LONG_MSG")
    private String wsLongMsg;

    /**
     * Original: WS-INFO-MSG X(40) (line 157)
     * PIC clause: X(40)
     */
    @Column(name = "ws_info_msg")
    @JsonProperty("WS_INFO_MSG")
    private String wsInfoMsg;

    /**
     * Original: WS-RETURN-MSG X(75) (line 173)
     * PIC clause: X(75)
     */
    @Column(name = "ws_return_msg")
    @JsonProperty("WS_RETURN_MSG")
    private String wsReturnMsg;

    /**
     * Original: LIT-THISPGM X(8) (line 219)
     * PIC clause: X(8)
     */
    @Column(name = "lit_thispgm")
    @JsonProperty("LIT_THISPGM")
    private String litThispgm;

    /**
     * Original: LIT-THISTRANID X(4) (line 221)
     * PIC clause: X(4)
     */
    @Column(name = "lit_thistranid")
    @JsonProperty("LIT_THISTRANID")
    private String litThistranid;

    /**
     * Original: LIT-THISMAPSET X(8) (line 223)
     * PIC clause: X(8)
     */
    @Column(name = "lit_thismapset")
    @JsonProperty("LIT_THISMAPSET")
    private String litThismapset;

    /**
     * Original: LIT-THISMAP X(7) (line 225)
     * PIC clause: X(7)
     */
    @Column(name = "lit_thismap")
    @JsonProperty("LIT_THISMAP")
    private String litThismap;

    /**
     * Original: LIT-CCLISTPGM X(8) (line 227)
     * PIC clause: X(8)
     */
    @Column(name = "lit_cclistpgm")
    @JsonProperty("LIT_CCLISTPGM")
    private String litCclistpgm;

    /**
     * Original: LIT-CCLISTTRANID X(4) (line 229)
     * PIC clause: X(4)
     */
    @Column(name = "lit_cclisttranid")
    @JsonProperty("LIT_CCLISTTRANID")
    private String litCclisttranid;

    /**
     * Original: LIT-CCLISTMAPSET X(7) (line 231)
     * PIC clause: X(7)
     */
    @Column(name = "lit_cclistmapset")
    @JsonProperty("LIT_CCLISTMAPSET")
    private String litCclistmapset;

    /**
     * Original: LIT-CCLISTMAP X(7) (line 233)
     * PIC clause: X(7)
     */
    @Column(name = "lit_cclistmap")
    @JsonProperty("LIT_CCLISTMAP")
    private String litCclistmap;

    /**
     * Original: LIT-MENUPGM X(8) (line 235)
     * PIC clause: X(8)
     */
    @Column(name = "lit_menupgm")
    @JsonProperty("LIT_MENUPGM")
    private String litMenupgm;

    /**
     * Original: LIT-MENUTRANID X(4) (line 237)
     * PIC clause: X(4)
     */
    @Column(name = "lit_menutranid")
    @JsonProperty("LIT_MENUTRANID")
    private String litMenutranid;

    /**
     * Original: LIT-MENUMAPSET X(7) (line 239)
     * PIC clause: X(7)
     */
    @Column(name = "lit_menumapset")
    @JsonProperty("LIT_MENUMAPSET")
    private String litMenumapset;

    /**
     * Original: LIT-MENUMAP X(7) (line 241)
     * PIC clause: X(7)
     */
    @Column(name = "lit_menumap")
    @JsonProperty("LIT_MENUMAP")
    private String litMenumap;

    /**
     * Original: LIT-CARDDTLPGM X(8) (line 243)
     * PIC clause: X(8)
     */
    @Column(name = "lit_carddtlpgm")
    @JsonProperty("LIT_CARDDTLPGM")
    private String litCarddtlpgm;

    /**
     * Original: LIT-CARDDTLTRANID X(4) (line 245)
     * PIC clause: X(4)
     */
    @Column(name = "lit_carddtltranid")
    @JsonProperty("LIT_CARDDTLTRANID")
    private String litCarddtltranid;

    /**
     * Original: LIT-CARDDTLMAPSET X(7) (line 247)
     * PIC clause: X(7)
     */
    @Column(name = "lit_carddtlmapset")
    @JsonProperty("LIT_CARDDTLMAPSET")
    private String litCarddtlmapset;

    /**
     * Original: LIT-CARDDTLMAP X(7) (line 249)
     * PIC clause: X(7)
     */
    @Column(name = "lit_carddtlmap")
    @JsonProperty("LIT_CARDDTLMAP")
    private String litCarddtlmap;

    /**
     * Original: LIT-CARDFILENAME X(8) (line 251)
     * PIC clause: X(8)
     */
    @Column(name = "lit_cardfilename")
    @JsonProperty("LIT_CARDFILENAME")
    private String litCardfilename;

    /**
     * Original: LIT-CARDFILENAME-ACCT-PATH X(8) (line 253)
     * PIC clause: X(8)
     */
    @Column(name = "lit_cardfilename_acct_path")
    @JsonProperty("LIT_CARDFILENAME_ACCT_PATH")
    private String litCardfilenameAcctPath;

    /**
     * Original: LIT-ALL-ALPHA-FROM X(52) (line 255)
     * PIC clause: X(52)
     */
    @Column(name = "lit_all_alpha_from")
    @JsonProperty("LIT_ALL_ALPHA_FROM")
    private String litAllAlphaFrom;

    /**
     * Original: LIT-ALL-SPACES-TO X(52) (line 258)
     * PIC clause: X(52)
     */
    @Column(name = "lit_all_spaces_to")
    @JsonProperty("LIT_ALL_SPACES_TO")
    private String litAllSpacesTo;

    /**
     * Original: LIT-UPPER X(26) (line 260)
     * PIC clause: X(26)
     */
    @Column(name = "lit_upper")
    @JsonProperty("LIT_UPPER")
    private String litUpper;

    /**
     * Original: LIT-LOWER X(26) (line 262)
     * PIC clause: X(26)
     */
    @Column(name = "lit_lower")
    @JsonProperty("LIT_LOWER")
    private String litLower;

    /**
     * Original: CCUP-CHANGE-ACTION X(1) (line 276)
     * PIC clause: X(1)
     */
    @Column(name = "ccup_change_action")
    @JsonProperty("CCUP_CHANGE_ACTION")
    private String ccupChangeAction;

    /**
     * Original: CCUP-OLD-ACCTID X(11) (line 292)
     * PIC clause: X(11)
     */
    @Column(name = "ccup_old_acctid")
    @JsonProperty("CCUP_OLD_ACCTID")
    private String ccupOldAcctid;

    /**
     * Original: CCUP-OLD-CARDID X(16) (line 293)
     * PIC clause: X(16)
     */
    @Column(name = "ccup_old_cardid")
    @JsonProperty("CCUP_OLD_CARDID")
    private String ccupOldCardid;

    /**
     * Original: CCUP-OLD-CVV-CD X(3) (line 294)
     * PIC clause: X(3)
     * Note: PCI-DSS 3.2 Prohibited Storage - Excluded from persistent database columns.
     */
    @Transient
    @JsonProperty("CCUP_OLD_CVV_CD")
    private String ccupOldCvvCd;

    /**
     * Original: CCUP-OLD-CRDNAME X(50) (line 296)
     * PIC clause: X(50)
     */
    @Column(name = "ccup_old_crdname")
    @JsonProperty("CCUP_OLD_CRDNAME")
    private String ccupOldCrdname;

    /**
     * Original: CCUP-OLD-EXPYEAR X(4) (line 298)
     * PIC clause: X(4)
     */
    @Column(name = "ccup_old_expyear")
    @JsonProperty("CCUP_OLD_EXPYEAR")
    private String ccupOldExpyear;

    /**
     * Original: CCUP-OLD-EXPMON X(2) (line 299)
     * PIC clause: X(2)
     */
    @Column(name = "ccup_old_expmon")
    @JsonProperty("CCUP_OLD_EXPMON")
    private String ccupOldExpmon;

    /**
     * Original: CCUP-OLD-EXPDAY X(2) (line 300)
     * PIC clause: X(2)
     */
    @Column(name = "ccup_old_expday")
    @JsonProperty("CCUP_OLD_EXPDAY")
    private String ccupOldExpday;

    /**
     * Original: CCUP-OLD-CRDSTCD X(1) (line 301)
     * PIC clause: X(1)
     */
    @Column(name = "ccup_old_crdstcd")
    @JsonProperty("CCUP_OLD_CRDSTCD")
    private String ccupOldCrdstcd;

    /**
     * Original: CCUP-NEW-ACCTID X(11) (line 304)
     * PIC clause: X(11)
     */
    @Column(name = "ccup_new_acctid")
    @JsonProperty("CCUP_NEW_ACCTID")
    private String ccupNewAcctid;

    /**
     * Original: CCUP-NEW-CARDID X(16) (line 305)
     * PIC clause: X(16)
     */
    @Column(name = "ccup_new_cardid")
    @JsonProperty("CCUP_NEW_CARDID")
    private String ccupNewCardid;

    /**
     * Original: CCUP-NEW-CVV-CD X(3) (line 306)
     * PIC clause: X(3)
     * Note: PCI-DSS 3.2 Prohibited Storage - Excluded from persistent database columns.
     */
    @Transient
    @JsonProperty("CCUP_NEW_CVV_CD")
    private String ccupNewCvvCd;

    /**
     * Original: CCUP-NEW-CRDNAME X(50) (line 308)
     * PIC clause: X(50)
     */
    @Column(name = "ccup_new_crdname")
    @JsonProperty("CCUP_NEW_CRDNAME")
    private String ccupNewCrdname;

    /**
     * Original: CCUP-NEW-EXPYEAR X(4) (line 310)
     * PIC clause: X(4)
     */
    @Column(name = "ccup_new_expyear")
    @JsonProperty("CCUP_NEW_EXPYEAR")
    private String ccupNewExpyear;

    /**
     * Original: CCUP-NEW-EXPMON X(2) (line 311)
     * PIC clause: X(2)
     */
    @Column(name = "ccup_new_expmon")
    @JsonProperty("CCUP_NEW_EXPMON")
    private String ccupNewExpmon;

    /**
     * Original: CCUP-NEW-EXPDAY X(2) (line 312)
     * PIC clause: X(2)
     */
    @Column(name = "ccup_new_expday")
    @JsonProperty("CCUP_NEW_EXPDAY")
    private String ccupNewExpday;

    /**
     * Original: CCUP-NEW-CRDSTCD X(1) (line 313)
     * PIC clause: X(1)
     */
    @Column(name = "ccup_new_crdstcd")
    @JsonProperty("CCUP_NEW_CRDSTCD")
    private String ccupNewCrdstcd;

    /**
     * Original: CARD-UPDATE-NUM X(16) (line 315)
     * PIC clause: X(16)
     */
    @Column(name = "card_update_num")
    @JsonProperty("CARD_UPDATE_NUM")
    private String cardUpdateNum;

    /**
     * Original: CARD-UPDATE-ACCT-ID 9(11) (line 316)
     * PIC clause: 9(11)
     */
    @Column(name = "card_update_acct_id")
    @JsonProperty("CARD_UPDATE_ACCT_ID")
    private Long cardUpdateAcctId;

    /**
     * Original: CARD-UPDATE-CVV-CD 9(03) (line 317)
     * PIC clause: 9(03)
     * Note: PCI-DSS 3.2 Prohibited Storage - Excluded from persistent database columns.
     */
    @Transient
    @JsonProperty("CARD_UPDATE_CVV_CD")
    private Integer cardUpdateCvvCd;

    /**
     * Original: CARD-UPDATE-EMBOSSED-NAME X(50) (line 318)
     * PIC clause: X(50)
     */
    @Column(name = "card_update_embossed_name")
    @JsonProperty("CARD_UPDATE_EMBOSSED_NAME")
    private String cardUpdateEmbossedName;

    /**
     * Original: CARD-UPDATE-EXPIRAION-DATE X(10) (line 319)
     * PIC clause: X(10)
     */
    @Column(name = "card_update_expiraion_date")
    @JsonProperty("CARD_UPDATE_EXPIRAION_DATE")
    private String cardUpdateExpiraionDate;

    /**
     * Original: CARD-UPDATE-ACTIVE-STATUS X(01) (line 320)
     * PIC clause: X(01)
     */
    @Column(name = "card_update_active_status")
    @JsonProperty("CARD_UPDATE_ACTIVE_STATUS")
    private String cardUpdateActiveStatus;

    /**
     * Original: WS-COMMAREA X(2000) (line 324)
     * PIC clause: X(2000)
     */
    @Column(name = "ws_commarea")
    @JsonProperty("WS_COMMAREA")
    private String wsCommarea;

}
