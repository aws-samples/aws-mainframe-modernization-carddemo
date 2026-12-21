package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: COCRDSLC
 * @citation cpy/COCRDSLC.cpy
 * 48 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cocrdslc")
public class Cocrdslc implements Serializable {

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
     * Original: WS-INPUT-FLAG X(1) (line 51)
     * PIC clause: X(1)
     */
    @Column(name = "ws_input_flag")
    @JsonProperty("WS_INPUT_FLAG")
    private String wsInputFlag;

    /**
     * Original: WS-EDIT-ACCT-FLAG X(1) (line 55)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_acct_flag")
    @JsonProperty("WS_EDIT_ACCT_FLAG")
    private String wsEditAcctFlag;

    /**
     * Original: WS-EDIT-CARD-FLAG X(1) (line 59)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_card_flag")
    @JsonProperty("WS_EDIT_CARD_FLAG")
    private String wsEditCardFlag;

    /**
     * Original: WS-RETURN-FLAG X(1) (line 63)
     * PIC clause: X(1)
     */
    @Column(name = "ws_return_flag")
    @JsonProperty("WS_RETURN_FLAG")
    private String wsReturnFlag;

    /**
     * Original: WS-PFK-FLAG X(1) (line 66)
     * PIC clause: X(1)
     */
    @Column(name = "ws_pfk_flag")
    @JsonProperty("WS_PFK_FLAG")
    private String wsPfkFlag;

    /**
     * Original: CARD-ACCT-ID-X X(11) (line 73)
     * PIC clause: X(11)
     */
    @Column(name = "card_acct_id_x")
    @JsonProperty("CARD_ACCT_ID_X")
    private String cardAcctIdX;

    /**
     * Original: CARD-ACCT-ID-N 9(11) (line 74)
     * PIC clause: 9(11)
     */
    @Column(name = "card_acct_id_n")
    @JsonProperty("CARD_ACCT_ID_N")
    private Long cardAcctIdN;

    /**
     * Original: CARD-CVV-CD-X X(03) (line 76)
     * PIC clause: X(03)
     * Note: PCI-DSS 3.2 Prohibited Storage - Excluded from persistent database columns.
     */
    @Transient
    @JsonProperty("CARD_CVV_CD_X")
    private String cardCvvCdX;

    /**
     * Original: CARD-CVV-CD-N 9(03) (line 77)
     * PIC clause: 9(03)
     * Note: PCI-DSS 3.2 Prohibited Storage - Excluded from persistent database columns.
     */
    @Transient
    @JsonProperty("CARD_CVV_CD_N")
    private Integer cardCvvCdN;

    /**
     * Original: CARD-CARD-NUM-X X(16) (line 79)
     * PIC clause: X(16)
     */
    @Column(name = "card_card_num_x")
    @JsonProperty("CARD_CARD_NUM_X")
    private String cardCardNumX;

    /**
     * Original: CARD-CARD-NUM-N 9(16) (line 80)
     * PIC clause: 9(16)
     */
    @Column(name = "card_card_num_n")
    @JsonProperty("CARD_CARD_NUM_N")
    private Long cardCardNumN;

    /**
     * Original: CARD-NAME-EMBOSSED-X X(50) (line 82)
     * PIC clause: X(50)
     */
    @Column(name = "card_name_embossed_x")
    @JsonProperty("CARD_NAME_EMBOSSED_X")
    private String cardNameEmbossedX;

    /**
     * Original: CARD-STATUS-X X (line 83)
     * PIC clause: X
     */
    @Column(name = "card_status_x")
    @JsonProperty("CARD_STATUS_X")
    private String cardStatusX;

    /**
     * Original: CARD-EXPIRAION-DATE-X X(10) (line 84)
     * PIC clause: X(10)
     */
    @Column(name = "card_expiraion_date_x")
    @JsonProperty("CARD_EXPIRAION_DATE_X")
    private String cardExpiraionDateX;

    /**
     * Original: CARD-EXPIRY-YEAR X(4) (line 86)
     * PIC clause: X(4)
     */
    @Column(name = "card_expiry_year")
    @JsonProperty("CARD_EXPIRY_YEAR")
    private String cardExpiryYear;

    /**
     * Original: CARD-EXPIRY-MONTH X(2) (line 88)
     * PIC clause: X(2)
     */
    @Column(name = "card_expiry_month")
    @JsonProperty("CARD_EXPIRY_MONTH")
    private String cardExpiryMonth;

    /**
     * Original: CARD-EXPIRY-DAY X(2) (line 90)
     * PIC clause: X(2)
     */
    @Column(name = "card_expiry_day")
    @JsonProperty("CARD_EXPIRY_DAY")
    private String cardExpiryDay;

    /**
     * Original: CARD-EXPIRAION-DATE-N 9(10) (line 91)
     * PIC clause: 9(10)
     */
    @Column(name = "card_expiraion_date_n")
    @JsonProperty("CARD_EXPIRAION_DATE_N")
    private Long cardExpiraionDateN;

    /**
     * Original: WS-CARD-RID-CARDNUM X(16) (line 98)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_rid_cardnum")
    @JsonProperty("WS_CARD_RID_CARDNUM")
    private String wsCardRidCardnum;

    /**
     * Original: WS-CARD-RID-ACCT-ID 9(11) (line 99)
     * PIC clause: 9(11)
     */
    @Column(name = "ws_card_rid_acct_id")
    @JsonProperty("WS_CARD_RID_ACCT_ID")
    private Long wsCardRidAcctId;

    /**
     * Original: WS-CARD-RID-ACCT-ID-X X(11) (line 100)
     * PIC clause: X(11)
     */
    @Column(name = "ws_card_rid_acct_id_x")
    @JsonProperty("WS_CARD_RID_ACCT_ID_X")
    private String wsCardRidAcctIdX;

    /**
     * Original: ERROR-OPNAME X(8) (line 105)
     * PIC clause: X(8)
     */
    @Column(name = "error_opname")
    @JsonProperty("ERROR_OPNAME")
    private String errorOpname;

    /**
     * Original: ERROR-FILE X(9) (line 109)
     * PIC clause: X(9)
     */
    @Column(name = "error_file")
    @JsonProperty("ERROR_FILE")
    private String errorFile;

    /**
     * Original: ERROR-RESP X(10) (line 114)
     * PIC clause: X(10)
     */
    @Column(name = "error_resp")
    @JsonProperty("ERROR_RESP")
    private String errorResp;

    /**
     * Original: ERROR-RESP2 X(10) (line 118)
     * PIC clause: X(10)
     */
    @Column(name = "error_resp2")
    @JsonProperty("ERROR_RESP2")
    private String errorResp2;

    /**
     * Original: WS-LONG-MSG X(500) (line 125)
     * PIC clause: X(500)
     */
    @Column(name = "ws_long_msg")
    @JsonProperty("WS_LONG_MSG")
    private String wsLongMsg;

    /**
     * Original: WS-INFO-MSG X(40) (line 126)
     * PIC clause: X(40)
     */
    @Column(name = "ws_info_msg")
    @JsonProperty("WS_INFO_MSG")
    private String wsInfoMsg;

    /**
     * Original: WS-RETURN-MSG X(75) (line 134)
     * PIC clause: X(75)
     */
    @Column(name = "ws_return_msg")
    @JsonProperty("WS_RETURN_MSG")
    private String wsReturnMsg;

    /**
     * Original: LIT-THISPGM X(8) (line 163)
     * PIC clause: X(8)
     */
    @Column(name = "lit_thispgm")
    @JsonProperty("LIT_THISPGM")
    private String litThispgm;

    /**
     * Original: LIT-THISTRANID X(4) (line 165)
     * PIC clause: X(4)
     */
    @Column(name = "lit_thistranid")
    @JsonProperty("LIT_THISTRANID")
    private String litThistranid;

    /**
     * Original: LIT-THISMAPSET X(8) (line 167)
     * PIC clause: X(8)
     */
    @Column(name = "lit_thismapset")
    @JsonProperty("LIT_THISMAPSET")
    private String litThismapset;

    /**
     * Original: LIT-THISMAP X(7) (line 169)
     * PIC clause: X(7)
     */
    @Column(name = "lit_thismap")
    @JsonProperty("LIT_THISMAP")
    private String litThismap;

    /**
     * Original: LIT-CCLISTPGM X(8) (line 171)
     * PIC clause: X(8)
     */
    @Column(name = "lit_cclistpgm")
    @JsonProperty("LIT_CCLISTPGM")
    private String litCclistpgm;

    /**
     * Original: LIT-CCLISTTRANID X(4) (line 173)
     * PIC clause: X(4)
     */
    @Column(name = "lit_cclisttranid")
    @JsonProperty("LIT_CCLISTTRANID")
    private String litCclisttranid;

    /**
     * Original: LIT-CCLISTMAPSET X(7) (line 175)
     * PIC clause: X(7)
     */
    @Column(name = "lit_cclistmapset")
    @JsonProperty("LIT_CCLISTMAPSET")
    private String litCclistmapset;

    /**
     * Original: LIT-CCLISTMAP X(7) (line 177)
     * PIC clause: X(7)
     */
    @Column(name = "lit_cclistmap")
    @JsonProperty("LIT_CCLISTMAP")
    private String litCclistmap;

    /**
     * Original: LIT-MENUPGM X(8) (line 179)
     * PIC clause: X(8)
     */
    @Column(name = "lit_menupgm")
    @JsonProperty("LIT_MENUPGM")
    private String litMenupgm;

    /**
     * Original: LIT-MENUTRANID X(4) (line 181)
     * PIC clause: X(4)
     */
    @Column(name = "lit_menutranid")
    @JsonProperty("LIT_MENUTRANID")
    private String litMenutranid;

    /**
     * Original: LIT-MENUMAPSET X(7) (line 183)
     * PIC clause: X(7)
     */
    @Column(name = "lit_menumapset")
    @JsonProperty("LIT_MENUMAPSET")
    private String litMenumapset;

    /**
     * Original: LIT-MENUMAP X(7) (line 185)
     * PIC clause: X(7)
     */
    @Column(name = "lit_menumap")
    @JsonProperty("LIT_MENUMAP")
    private String litMenumap;

    /**
     * Original: LIT-CARDFILENAME X(8) (line 187)
     * PIC clause: X(8)
     */
    @Column(name = "lit_cardfilename")
    @JsonProperty("LIT_CARDFILENAME")
    private String litCardfilename;

    /**
     * Original: LIT-CARDFILENAME-ACCT-PATH X(8) (line 189)
     * PIC clause: X(8)
     */
    @Column(name = "lit_cardfilename_acct_path")
    @JsonProperty("LIT_CARDFILENAME_ACCT_PATH")
    private String litCardfilenameAcctPath;

    /**
     * Original: CA-FROM-PROGRAM X(08) (line 202)
     * PIC clause: X(08)
     */
    @Column(name = "ca_from_program")
    @JsonProperty("CA_FROM_PROGRAM")
    private String caFromProgram;

    /**
     * Original: CA-FROM-TRANID X(04) (line 203)
     * PIC clause: X(04)
     */
    @Column(name = "ca_from_tranid")
    @JsonProperty("CA_FROM_TRANID")
    private String caFromTranid;

    /**
     * Original: WS-COMMAREA X(2000) (line 205)
     * PIC clause: X(2000)
     */
    @Column(name = "ws_commarea")
    @JsonProperty("WS_COMMAREA")
    private String wsCommarea;

}
