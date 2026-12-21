package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: COACTVWC
 * @citation cpy/COACTVWC.cpy
 * 53 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "coactvwc")
public class Coactvwc implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: WS-RESP-CD S9(09) (line 40)
     * PIC clause: S9(09)
     */
    @Column(name = "ws_resp_cd")
    @JsonProperty("WS_RESP_CD")
    private Integer wsRespCd;

    /**
     * Original: WS-REAS-CD S9(09) (line 42)
     * PIC clause: S9(09)
     */
    @Column(name = "ws_reas_cd")
    @JsonProperty("WS_REAS_CD")
    private Integer wsReasCd;

    /**
     * Original: WS-TRANID X(4) (line 44)
     * PIC clause: X(4)
     */
    @Id
    @Column(name = "ws_tranid", nullable = false)
    @JsonProperty("WS_TRANID")
    private String wsTranid;

    /**
     * Original: WS-INPUT-FLAG X(1) (line 50)
     * PIC clause: X(1)
     */
    @Column(name = "ws_input_flag")
    @JsonProperty("WS_INPUT_FLAG")
    private String wsInputFlag;

    /**
     * Original: WS-PFK-FLAG X(1) (line 54)
     * PIC clause: X(1)
     */
    @Column(name = "ws_pfk_flag")
    @JsonProperty("WS_PFK_FLAG")
    private String wsPfkFlag;

    /**
     * Original: WS-EDIT-ACCT-FLAG X(1) (line 58)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_acct_flag")
    @JsonProperty("WS_EDIT_ACCT_FLAG")
    private String wsEditAcctFlag;

    /**
     * Original: WS-EDIT-CUST-FLAG X(1) (line 62)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_cust_flag")
    @JsonProperty("WS_EDIT_CUST_FLAG")
    private String wsEditCustFlag;

    /**
     * Original: WS-CARD-RID-CARDNUM X(16) (line 74)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_rid_cardnum")
    @JsonProperty("WS_CARD_RID_CARDNUM")
    private String wsCardRidCardnum;

    /**
     * Original: WS-CARD-RID-CUST-ID 9(09) (line 75)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_card_rid_cust_id")
    @JsonProperty("WS_CARD_RID_CUST_ID")
    private Integer wsCardRidCustId;

    /**
     * Original: WS-CARD-RID-CUST-ID-X X(09) (line 76)
     * PIC clause: X(09)
     */
    @Column(name = "ws_card_rid_cust_id_x")
    @JsonProperty("WS_CARD_RID_CUST_ID_X")
    private String wsCardRidCustIdX;

    /**
     * Original: WS-CARD-RID-ACCT-ID 9(11) (line 78)
     * PIC clause: 9(11)
     */
    @Column(name = "ws_card_rid_acct_id")
    @JsonProperty("WS_CARD_RID_ACCT_ID")
    private Long wsCardRidAcctId;

    /**
     * Original: WS-CARD-RID-ACCT-ID-X X(11) (line 79)
     * PIC clause: X(11)
     */
    @Column(name = "ws_card_rid_acct_id_x")
    @JsonProperty("WS_CARD_RID_ACCT_ID_X")
    private String wsCardRidAcctIdX;

    /**
     * Original: WS-ACCOUNT-MASTER-READ-FLAG X(1) (line 82)
     * PIC clause: X(1)
     */
    @Column(name = "ws_account_master_read_flag")
    @JsonProperty("WS_ACCOUNT_MASTER_READ_FLAG")
    private String wsAccountMasterReadFlag;

    /**
     * Original: WS-CUST-MASTER-READ-FLAG X(1) (line 84)
     * PIC clause: X(1)
     */
    @Column(name = "ws_cust_master_read_flag")
    @JsonProperty("WS_CUST_MASTER_READ_FLAG")
    private String wsCustMasterReadFlag;

    /**
     * Original: ERROR-OPNAME X(8) (line 89)
     * PIC clause: X(8)
     */
    @Column(name = "error_opname")
    @JsonProperty("ERROR_OPNAME")
    private String errorOpname;

    /**
     * Original: ERROR-FILE X(9) (line 93)
     * PIC clause: X(9)
     */
    @Column(name = "error_file")
    @JsonProperty("ERROR_FILE")
    private String errorFile;

    /**
     * Original: ERROR-RESP X(10) (line 98)
     * PIC clause: X(10)
     */
    @Column(name = "error_resp")
    @JsonProperty("ERROR_RESP")
    private String errorResp;

    /**
     * Original: ERROR-RESP2 X(10) (line 102)
     * PIC clause: X(10)
     */
    @Column(name = "error_resp2")
    @JsonProperty("ERROR_RESP2")
    private String errorResp2;

    /**
     * Original: WS-LONG-MSG X(500) (line 109)
     * PIC clause: X(500)
     */
    @Column(name = "ws_long_msg")
    @JsonProperty("WS_LONG_MSG")
    private String wsLongMsg;

    /**
     * Original: WS-INFO-MSG X(40) (line 110)
     * PIC clause: X(40)
     */
    @Column(name = "ws_info_msg")
    @JsonProperty("WS_INFO_MSG")
    private String wsInfoMsg;

    /**
     * Original: WS-RETURN-MSG X(75) (line 117)
     * PIC clause: X(75)
     */
    @Column(name = "ws_return_msg")
    @JsonProperty("WS_RETURN_MSG")
    private String wsReturnMsg;

    /**
     * Original: LIT-THISPGM X(8) (line 143)
     * PIC clause: X(8)
     */
    @Column(name = "lit_thispgm")
    @JsonProperty("LIT_THISPGM")
    private String litThispgm;

    /**
     * Original: LIT-THISTRANID X(4) (line 145)
     * PIC clause: X(4)
     */
    @Column(name = "lit_thistranid")
    @JsonProperty("LIT_THISTRANID")
    private String litThistranid;

    /**
     * Original: LIT-THISMAPSET X(8) (line 147)
     * PIC clause: X(8)
     */
    @Column(name = "lit_thismapset")
    @JsonProperty("LIT_THISMAPSET")
    private String litThismapset;

    /**
     * Original: LIT-THISMAP X(7) (line 149)
     * PIC clause: X(7)
     */
    @Column(name = "lit_thismap")
    @JsonProperty("LIT_THISMAP")
    private String litThismap;

    /**
     * Original: LIT-CCLISTPGM X(8) (line 151)
     * PIC clause: X(8)
     */
    @Column(name = "lit_cclistpgm")
    @JsonProperty("LIT_CCLISTPGM")
    private String litCclistpgm;

    /**
     * Original: LIT-CCLISTTRANID X(4) (line 153)
     * PIC clause: X(4)
     */
    @Column(name = "lit_cclisttranid")
    @JsonProperty("LIT_CCLISTTRANID")
    private String litCclisttranid;

    /**
     * Original: LIT-CCLISTMAPSET X(7) (line 155)
     * PIC clause: X(7)
     */
    @Column(name = "lit_cclistmapset")
    @JsonProperty("LIT_CCLISTMAPSET")
    private String litCclistmapset;

    /**
     * Original: LIT-CCLISTMAP X(7) (line 157)
     * PIC clause: X(7)
     */
    @Column(name = "lit_cclistmap")
    @JsonProperty("LIT_CCLISTMAP")
    private String litCclistmap;

    /**
     * Original: LIT-CARDUPDATEPGM X(8) (line 159)
     * PIC clause: X(8)
     */
    @Column(name = "lit_cardupdatepgm")
    @JsonProperty("LIT_CARDUPDATEPGM")
    private String litCardupdatepgm;

    /**
     * Original: LIT-CARDUDPATETRANID X(4) (line 161)
     * PIC clause: X(4)
     */
    @Column(name = "lit_cardudpatetranid")
    @JsonProperty("LIT_CARDUDPATETRANID")
    private String litCardudpatetranid;

    /**
     * Original: LIT-CARDUPDATEMAPSET X(8) (line 163)
     * PIC clause: X(8)
     */
    @Column(name = "lit_cardupdatemapset")
    @JsonProperty("LIT_CARDUPDATEMAPSET")
    private String litCardupdatemapset;

    /**
     * Original: LIT-CARDUPDATEMAP X(7) (line 165)
     * PIC clause: X(7)
     */
    @Column(name = "lit_cardupdatemap")
    @JsonProperty("LIT_CARDUPDATEMAP")
    private String litCardupdatemap;

    /**
     * Original: LIT-MENUPGM X(8) (line 168)
     * PIC clause: X(8)
     */
    @Column(name = "lit_menupgm")
    @JsonProperty("LIT_MENUPGM")
    private String litMenupgm;

    /**
     * Original: LIT-MENUTRANID X(4) (line 170)
     * PIC clause: X(4)
     */
    @Column(name = "lit_menutranid")
    @JsonProperty("LIT_MENUTRANID")
    private String litMenutranid;

    /**
     * Original: LIT-MENUMAPSET X(7) (line 172)
     * PIC clause: X(7)
     */
    @Column(name = "lit_menumapset")
    @JsonProperty("LIT_MENUMAPSET")
    private String litMenumapset;

    /**
     * Original: LIT-MENUMAP X(7) (line 174)
     * PIC clause: X(7)
     */
    @Column(name = "lit_menumap")
    @JsonProperty("LIT_MENUMAP")
    private String litMenumap;

    /**
     * Original: LIT-CARDDTLPGM X(8) (line 176)
     * PIC clause: X(8)
     */
    @Column(name = "lit_carddtlpgm")
    @JsonProperty("LIT_CARDDTLPGM")
    private String litCarddtlpgm;

    /**
     * Original: LIT-CARDDTLTRANID X(4) (line 178)
     * PIC clause: X(4)
     */
    @Column(name = "lit_carddtltranid")
    @JsonProperty("LIT_CARDDTLTRANID")
    private String litCarddtltranid;

    /**
     * Original: LIT-CARDDTLMAPSET X(7) (line 180)
     * PIC clause: X(7)
     */
    @Column(name = "lit_carddtlmapset")
    @JsonProperty("LIT_CARDDTLMAPSET")
    private String litCarddtlmapset;

    /**
     * Original: LIT-CARDDTLMAP X(7) (line 182)
     * PIC clause: X(7)
     */
    @Column(name = "lit_carddtlmap")
    @JsonProperty("LIT_CARDDTLMAP")
    private String litCarddtlmap;

    /**
     * Original: LIT-ACCTFILENAME X(8) (line 184)
     * PIC clause: X(8)
     */
    @Column(name = "lit_acctfilename")
    @JsonProperty("LIT_ACCTFILENAME")
    private String litAcctfilename;

    /**
     * Original: LIT-CARDFILENAME X(8) (line 186)
     * PIC clause: X(8)
     */
    @Column(name = "lit_cardfilename")
    @JsonProperty("LIT_CARDFILENAME")
    private String litCardfilename;

    /**
     * Original: LIT-CUSTFILENAME X(8) (line 188)
     * PIC clause: X(8)
     */
    @Column(name = "lit_custfilename")
    @JsonProperty("LIT_CUSTFILENAME")
    private String litCustfilename;

    /**
     * Original: LIT-CARDFILENAME-ACCT-PATH X(8) (line 190)
     * PIC clause: X(8)
     */
    @Column(name = "lit_cardfilename_acct_path")
    @JsonProperty("LIT_CARDFILENAME_ACCT_PATH")
    private String litCardfilenameAcctPath;

    /**
     * Original: LIT-CARDXREFNAME-ACCT-PATH X(8) (line 192)
     * PIC clause: X(8)
     */
    @Column(name = "lit_cardxrefname_acct_path")
    @JsonProperty("LIT_CARDXREFNAME_ACCT_PATH")
    private String litCardxrefnameAcctPath;

    /**
     * Original: LIT-ALL-ALPHA-FROM X(52) (line 194)
     * PIC clause: X(52)
     */
    @Column(name = "lit_all_alpha_from")
    @JsonProperty("LIT_ALL_ALPHA_FROM")
    private String litAllAlphaFrom;

    /**
     * Original: LIT-ALL-SPACES-TO X(52) (line 197)
     * PIC clause: X(52)
     */
    @Column(name = "lit_all_spaces_to")
    @JsonProperty("LIT_ALL_SPACES_TO")
    private String litAllSpacesTo;

    /**
     * Original: LIT-UPPER X(26) (line 199)
     * PIC clause: X(26)
     */
    @Column(name = "lit_upper")
    @JsonProperty("LIT_UPPER")
    private String litUpper;

    /**
     * Original: LIT-LOWER X(26) (line 201)
     * PIC clause: X(26)
     */
    @Column(name = "lit_lower")
    @JsonProperty("LIT_LOWER")
    private String litLower;

    /**
     * Original: CA-FROM-PROGRAM X(08) (line 215)
     * PIC clause: X(08)
     */
    @Column(name = "ca_from_program")
    @JsonProperty("CA_FROM_PROGRAM")
    private String caFromProgram;

    /**
     * Original: CA-FROM-TRANID X(04) (line 216)
     * PIC clause: X(04)
     */
    @Column(name = "ca_from_tranid")
    @JsonProperty("CA_FROM_TRANID")
    private String caFromTranid;

    /**
     * Original: WS-COMMAREA X(2000) (line 218)
     * PIC clause: X(2000)
     */
    @Column(name = "ws_commarea")
    @JsonProperty("WS_COMMAREA")
    private String wsCommarea;

}
