package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: COPAUS1C
 * @citation cpy/COPAUS1C.cpy
 * 77 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "copaus1c")
public class Copaus1c implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: WS-PGM-AUTH-DTL X(08) (line 33)
     * PIC clause: X(08)
     */
    @Column(name = "ws_pgm_auth_dtl")
    @JsonProperty("WS_PGM_AUTH_DTL")
    private String wsPgmAuthDtl;

    /**
     * Original: WS-PGM-AUTH-SMRY X(08) (line 34)
     * PIC clause: X(08)
     */
    @Column(name = "ws_pgm_auth_smry")
    @JsonProperty("WS_PGM_AUTH_SMRY")
    private String wsPgmAuthSmry;

    /**
     * Original: WS-PGM-AUTH-FRAUD X(08) (line 35)
     * PIC clause: X(08)
     */
    @Column(name = "ws_pgm_auth_fraud")
    @JsonProperty("WS_PGM_AUTH_FRAUD")
    private String wsPgmAuthFraud;

    /**
     * Original: WS-CICS-TRANID X(04) (line 36)
     * PIC clause: X(04)
     */
    @Id
    @Column(name = "ws_cics_tranid", nullable = false)
    @JsonProperty("WS_CICS_TRANID")
    private String wsCicsTranid;

    /**
     * Original: WS-MESSAGE X(80) (line 37)
     * PIC clause: X(80)
     */
    @Column(name = "ws_message")
    @JsonProperty("WS_MESSAGE")
    private String wsMessage;

    /**
     * Original: WS-ERR-FLG X(01) (line 38)
     * PIC clause: X(01)
     */
    @Column(name = "ws_err_flg")
    @JsonProperty("WS_ERR_FLG")
    private String wsErrFlg;

    /**
     * Original: WS-AUTHS-EOF X(01) (line 41)
     * PIC clause: X(01)
     */
    @Column(name = "ws_auths_eof")
    @JsonProperty("WS_AUTHS_EOF")
    private String wsAuthsEof;

    /**
     * Original: WS-SEND-ERASE-FLG X(01) (line 44)
     * PIC clause: X(01)
     */
    @Column(name = "ws_send_erase_flg")
    @JsonProperty("WS_SEND_ERASE_FLG")
    private String wsSendEraseFlg;

    /**
     * Original: WS-RESP-CD S9(09) (line 47)
     * PIC clause: S9(09)
     */
    @Column(name = "ws_resp_cd")
    @JsonProperty("WS_RESP_CD")
    private Integer wsRespCd;

    /**
     * Original: WS-REAS-CD S9(09) (line 48)
     * PIC clause: S9(09)
     */
    @Column(name = "ws_reas_cd")
    @JsonProperty("WS_REAS_CD")
    private Integer wsReasCd;

    /**
     * Original: WS-ACCT-ID 9(11) (line 50)
     * PIC clause: 9(11)
     */
    @Column(name = "ws_acct_id")
    @JsonProperty("WS_ACCT_ID")
    private Long wsAcctId;

    /**
     * Original: WS-AUTH-KEY X(08) (line 51)
     * PIC clause: X(08)
     */
    @Column(name = "ws_auth_key")
    @JsonProperty("WS_AUTH_KEY")
    private String wsAuthKey;

    /**
     * Original: WS-AUTH-AMT -zzzzzzz9 (line 52)
     * PIC clause: -zzzzzzz9
     */
    @Column(name = "ws_auth_amt")
    @JsonProperty("WS_AUTH_AMT")
    private String wsAuthAmt;

    /**
     * Original: WS-AUTH-DATE X(08) (line 53)
     * PIC clause: X(08)
     */
    @Column(name = "ws_auth_date")
    @JsonProperty("WS_AUTH_DATE")
    private String wsAuthDate;

    /**
     * Original: WS-AUTH-TIME X(08) (line 54)
     * PIC clause: X(08)
     */
    @Column(name = "ws_auth_time")
    @JsonProperty("WS_AUTH_TIME")
    private String wsAuthTime;

    /**
     * Original: DECL-CODE X(4) (line 72)
     * PIC clause: X(4)
     */
    @Column(name = "decl_code")
    @JsonProperty("DECL_CODE")
    private String declCode;

    /**
     * Original: DECL-CODE X(4) occurrence 2 (line 72)
     * PIC clause: X(4)
     */
    @Column(name = "decl_code_2")
    @JsonProperty("DECL_CODE_2")
    private String declCode2;

    /**
     * Original: DECL-CODE X(4) occurrence 3 (line 72)
     * PIC clause: X(4)
     */
    @Column(name = "decl_code_3")
    @JsonProperty("DECL_CODE_3")
    private String declCode3;

    /**
     * Original: DECL-CODE X(4) occurrence 4 (line 72)
     * PIC clause: X(4)
     */
    @Column(name = "decl_code_4")
    @JsonProperty("DECL_CODE_4")
    private String declCode4;

    /**
     * Original: DECL-CODE X(4) occurrence 5 (line 72)
     * PIC clause: X(4)
     */
    @Column(name = "decl_code_5")
    @JsonProperty("DECL_CODE_5")
    private String declCode5;

    /**
     * Original: DECL-CODE X(4) occurrence 6 (line 72)
     * PIC clause: X(4)
     */
    @Column(name = "decl_code_6")
    @JsonProperty("DECL_CODE_6")
    private String declCode6;

    /**
     * Original: DECL-CODE X(4) occurrence 7 (line 72)
     * PIC clause: X(4)
     */
    @Column(name = "decl_code_7")
    @JsonProperty("DECL_CODE_7")
    private String declCode7;

    /**
     * Original: DECL-CODE X(4) occurrence 8 (line 72)
     * PIC clause: X(4)
     */
    @Column(name = "decl_code_8")
    @JsonProperty("DECL_CODE_8")
    private String declCode8;

    /**
     * Original: DECL-CODE X(4) occurrence 9 (line 72)
     * PIC clause: X(4)
     */
    @Column(name = "decl_code_9")
    @JsonProperty("DECL_CODE_9")
    private String declCode9;

    /**
     * Original: DECL-CODE X(4) occurrence 10 (line 72)
     * PIC clause: X(4)
     */
    @Column(name = "decl_code_10")
    @JsonProperty("DECL_CODE_10")
    private String declCode10;

    /**
     * Original: DECL-DESC X(16) (line 73)
     * PIC clause: X(16)
     */
    @Column(name = "decl_desc")
    @JsonProperty("DECL_DESC")
    private String declDesc;

    /**
     * Original: DECL-DESC X(16) occurrence 2 (line 73)
     * PIC clause: X(16)
     */
    @Column(name = "decl_desc_2")
    @JsonProperty("DECL_DESC_2")
    private String declDesc2;

    /**
     * Original: DECL-DESC X(16) occurrence 3 (line 73)
     * PIC clause: X(16)
     */
    @Column(name = "decl_desc_3")
    @JsonProperty("DECL_DESC_3")
    private String declDesc3;

    /**
     * Original: DECL-DESC X(16) occurrence 4 (line 73)
     * PIC clause: X(16)
     */
    @Column(name = "decl_desc_4")
    @JsonProperty("DECL_DESC_4")
    private String declDesc4;

    /**
     * Original: DECL-DESC X(16) occurrence 5 (line 73)
     * PIC clause: X(16)
     */
    @Column(name = "decl_desc_5")
    @JsonProperty("DECL_DESC_5")
    private String declDesc5;

    /**
     * Original: DECL-DESC X(16) occurrence 6 (line 73)
     * PIC clause: X(16)
     */
    @Column(name = "decl_desc_6")
    @JsonProperty("DECL_DESC_6")
    private String declDesc6;

    /**
     * Original: DECL-DESC X(16) occurrence 7 (line 73)
     * PIC clause: X(16)
     */
    @Column(name = "decl_desc_7")
    @JsonProperty("DECL_DESC_7")
    private String declDesc7;

    /**
     * Original: DECL-DESC X(16) occurrence 8 (line 73)
     * PIC clause: X(16)
     */
    @Column(name = "decl_desc_8")
    @JsonProperty("DECL_DESC_8")
    private String declDesc8;

    /**
     * Original: DECL-DESC X(16) occurrence 9 (line 73)
     * PIC clause: X(16)
     */
    @Column(name = "decl_desc_9")
    @JsonProperty("DECL_DESC_9")
    private String declDesc9;

    /**
     * Original: DECL-DESC X(16) occurrence 10 (line 73)
     * PIC clause: X(16)
     */
    @Column(name = "decl_desc_10")
    @JsonProperty("DECL_DESC_10")
    private String declDesc10;

    /**
     * Original: PSB-NAME X(8) (line 76)
     * PIC clause: X(8)
     */
    @Column(name = "psb_name")
    @JsonProperty("PSB_NAME")
    private String psbName;

    /**
     * Original: PAUT-PCB-NUM S9(4) (line 78)
     * PIC clause: S9(4)
     */
    @Column(name = "paut_pcb_num")
    @JsonProperty("PAUT_PCB_NUM")
    private Integer pautPcbNum;

    /**
     * Original: IMS-RETURN-CODE X(02) (line 79)
     * PIC clause: X(02)
     */
    @Column(name = "ims_return_code")
    @JsonProperty("IMS_RETURN_CODE")
    private String imsReturnCode;

    /**
     * Original: WS-IMS-PSB-SCHD-FLG X(1) (line 89)
     * PIC clause: X(1)
     */
    @Column(name = "ws_ims_psb_schd_flg")
    @JsonProperty("WS_IMS_PSB_SCHD_FLG")
    private String wsImsPsbSchdFlg;

    /**
     * Original: WS-FRD-ACCT-ID 9(11) (line 94)
     * PIC clause: 9(11)
     */
    @Column(name = "ws_frd_acct_id")
    @JsonProperty("WS_FRD_ACCT_ID")
    private Long wsFrdAcctId;

    /**
     * Original: WS-FRD-CUST-ID 9(9) (line 95)
     * PIC clause: 9(9)
     */
    @Column(name = "ws_frd_cust_id")
    @JsonProperty("WS_FRD_CUST_ID")
    private Integer wsFrdCustId;

    /**
     * Original: WS-FRAUD-AUTH-RECORD X(200) (line 96)
     * PIC clause: X(200)
     */
    @Column(name = "ws_fraud_auth_record")
    @JsonProperty("WS_FRAUD_AUTH_RECORD")
    private String wsFraudAuthRecord;

    /**
     * Original: WS-FRD-ACTION X(01) (line 98)
     * PIC clause: X(01)
     */
    @Column(name = "ws_frd_action")
    @JsonProperty("WS_FRD_ACTION")
    private String wsFrdAction;

    /**
     * Original: WS-FRD-UPDATE-STATUS X(01) (line 101)
     * PIC clause: X(01)
     */
    @Column(name = "ws_frd_update_status")
    @JsonProperty("WS_FRD_UPDATE_STATUS")
    private String wsFrdUpdateStatus;

    /**
     * Original: WS-FRD-ACT-MSG X(50) (line 104)
     * PIC clause: X(50)
     */
    @Column(name = "ws_frd_act_msg")
    @JsonProperty("WS_FRD_ACT_MSG")
    private String wsFrdActMsg;

    /**
     * Original: CDEMO-CPVD-PAU-SEL-FLG X(01) (line 111)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cpvd_pau_sel_flg")
    @JsonProperty("CDEMO_CPVD_PAU_SEL_FLG")
    private String cdemoCpvdPauSelFlg;

    /**
     * Original: CDEMO-CPVD-PAU-SELECTED X(08) (line 112)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_pau_selected")
    @JsonProperty("CDEMO_CPVD_PAU_SELECTED")
    private String cdemoCpvdPauSelected;

    /**
     * Original: CDEMO-CPVD-PAUKEY-PREV-PG X(08) (line 113)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_paukey_prev_pg")
    @JsonProperty("CDEMO_CPVD_PAUKEY_PREV_PG")
    private String cdemoCpvdPaukeyPrevPg;

    /**
     * Original: CDEMO-CPVD-PAUKEY-PREV-PG X(08) occurrence 2 (line 113)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_paukey_prev_pg_2")
    @JsonProperty("CDEMO_CPVD_PAUKEY_PREV_PG_2")
    private String cdemoCpvdPaukeyPrevPg2;

    /**
     * Original: CDEMO-CPVD-PAUKEY-PREV-PG X(08) occurrence 3 (line 113)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_paukey_prev_pg_3")
    @JsonProperty("CDEMO_CPVD_PAUKEY_PREV_PG_3")
    private String cdemoCpvdPaukeyPrevPg3;

    /**
     * Original: CDEMO-CPVD-PAUKEY-PREV-PG X(08) occurrence 4 (line 113)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_paukey_prev_pg_4")
    @JsonProperty("CDEMO_CPVD_PAUKEY_PREV_PG_4")
    private String cdemoCpvdPaukeyPrevPg4;

    /**
     * Original: CDEMO-CPVD-PAUKEY-PREV-PG X(08) occurrence 5 (line 113)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_paukey_prev_pg_5")
    @JsonProperty("CDEMO_CPVD_PAUKEY_PREV_PG_5")
    private String cdemoCpvdPaukeyPrevPg5;

    /**
     * Original: CDEMO-CPVD-PAUKEY-PREV-PG X(08) occurrence 6 (line 113)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_paukey_prev_pg_6")
    @JsonProperty("CDEMO_CPVD_PAUKEY_PREV_PG_6")
    private String cdemoCpvdPaukeyPrevPg6;

    /**
     * Original: CDEMO-CPVD-PAUKEY-PREV-PG X(08) occurrence 7 (line 113)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_paukey_prev_pg_7")
    @JsonProperty("CDEMO_CPVD_PAUKEY_PREV_PG_7")
    private String cdemoCpvdPaukeyPrevPg7;

    /**
     * Original: CDEMO-CPVD-PAUKEY-PREV-PG X(08) occurrence 8 (line 113)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_paukey_prev_pg_8")
    @JsonProperty("CDEMO_CPVD_PAUKEY_PREV_PG_8")
    private String cdemoCpvdPaukeyPrevPg8;

    /**
     * Original: CDEMO-CPVD-PAUKEY-PREV-PG X(08) occurrence 9 (line 113)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_paukey_prev_pg_9")
    @JsonProperty("CDEMO_CPVD_PAUKEY_PREV_PG_9")
    private String cdemoCpvdPaukeyPrevPg9;

    /**
     * Original: CDEMO-CPVD-PAUKEY-PREV-PG X(08) occurrence 10 (line 113)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_paukey_prev_pg_10")
    @JsonProperty("CDEMO_CPVD_PAUKEY_PREV_PG_10")
    private String cdemoCpvdPaukeyPrevPg10;

    /**
     * Original: CDEMO-CPVD-PAUKEY-PREV-PG X(08) occurrence 11 (line 113)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_paukey_prev_pg_11")
    @JsonProperty("CDEMO_CPVD_PAUKEY_PREV_PG_11")
    private String cdemoCpvdPaukeyPrevPg11;

    /**
     * Original: CDEMO-CPVD-PAUKEY-PREV-PG X(08) occurrence 12 (line 113)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_paukey_prev_pg_12")
    @JsonProperty("CDEMO_CPVD_PAUKEY_PREV_PG_12")
    private String cdemoCpvdPaukeyPrevPg12;

    /**
     * Original: CDEMO-CPVD-PAUKEY-PREV-PG X(08) occurrence 13 (line 113)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_paukey_prev_pg_13")
    @JsonProperty("CDEMO_CPVD_PAUKEY_PREV_PG_13")
    private String cdemoCpvdPaukeyPrevPg13;

    /**
     * Original: CDEMO-CPVD-PAUKEY-PREV-PG X(08) occurrence 14 (line 113)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_paukey_prev_pg_14")
    @JsonProperty("CDEMO_CPVD_PAUKEY_PREV_PG_14")
    private String cdemoCpvdPaukeyPrevPg14;

    /**
     * Original: CDEMO-CPVD-PAUKEY-PREV-PG X(08) occurrence 15 (line 113)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_paukey_prev_pg_15")
    @JsonProperty("CDEMO_CPVD_PAUKEY_PREV_PG_15")
    private String cdemoCpvdPaukeyPrevPg15;

    /**
     * Original: CDEMO-CPVD-PAUKEY-PREV-PG X(08) occurrence 16 (line 113)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_paukey_prev_pg_16")
    @JsonProperty("CDEMO_CPVD_PAUKEY_PREV_PG_16")
    private String cdemoCpvdPaukeyPrevPg16;

    /**
     * Original: CDEMO-CPVD-PAUKEY-PREV-PG X(08) occurrence 17 (line 113)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_paukey_prev_pg_17")
    @JsonProperty("CDEMO_CPVD_PAUKEY_PREV_PG_17")
    private String cdemoCpvdPaukeyPrevPg17;

    /**
     * Original: CDEMO-CPVD-PAUKEY-PREV-PG X(08) occurrence 18 (line 113)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_paukey_prev_pg_18")
    @JsonProperty("CDEMO_CPVD_PAUKEY_PREV_PG_18")
    private String cdemoCpvdPaukeyPrevPg18;

    /**
     * Original: CDEMO-CPVD-PAUKEY-PREV-PG X(08) occurrence 19 (line 113)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_paukey_prev_pg_19")
    @JsonProperty("CDEMO_CPVD_PAUKEY_PREV_PG_19")
    private String cdemoCpvdPaukeyPrevPg19;

    /**
     * Original: CDEMO-CPVD-PAUKEY-PREV-PG X(08) occurrence 20 (line 113)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_paukey_prev_pg_20")
    @JsonProperty("CDEMO_CPVD_PAUKEY_PREV_PG_20")
    private String cdemoCpvdPaukeyPrevPg20;

    /**
     * Original: CDEMO-CPVD-PAUKEY-LAST X(08) (line 114)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_paukey_last")
    @JsonProperty("CDEMO_CPVD_PAUKEY_LAST")
    private String cdemoCpvdPaukeyLast;

    /**
     * Original: CDEMO-CPVD-PAGE-NUM S9(04) (line 115)
     * PIC clause: S9(04)
     */
    @Column(name = "cdemo_cpvd_page_num")
    @JsonProperty("CDEMO_CPVD_PAGE_NUM")
    private Integer cdemoCpvdPageNum;

    /**
     * Original: CDEMO-CPVD-NEXT-PAGE-FLG X(01) (line 116)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cpvd_next_page_flg")
    @JsonProperty("CDEMO_CPVD_NEXT_PAGE_FLG")
    private String cdemoCpvdNextPageFlg;

    /**
     * Original: CDEMO-CPVD-AUTH-KEYS X(08) (line 119)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_auth_keys")
    @JsonProperty("CDEMO_CPVD_AUTH_KEYS")
    private String cdemoCpvdAuthKeys;

    /**
     * Original: CDEMO-CPVD-AUTH-KEYS X(08) occurrence 2 (line 119)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_auth_keys_2")
    @JsonProperty("CDEMO_CPVD_AUTH_KEYS_2")
    private String cdemoCpvdAuthKeys2;

    /**
     * Original: CDEMO-CPVD-AUTH-KEYS X(08) occurrence 3 (line 119)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_auth_keys_3")
    @JsonProperty("CDEMO_CPVD_AUTH_KEYS_3")
    private String cdemoCpvdAuthKeys3;

    /**
     * Original: CDEMO-CPVD-AUTH-KEYS X(08) occurrence 4 (line 119)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_auth_keys_4")
    @JsonProperty("CDEMO_CPVD_AUTH_KEYS_4")
    private String cdemoCpvdAuthKeys4;

    /**
     * Original: CDEMO-CPVD-AUTH-KEYS X(08) occurrence 5 (line 119)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvd_auth_keys_5")
    @JsonProperty("CDEMO_CPVD_AUTH_KEYS_5")
    private String cdemoCpvdAuthKeys5;

    /**
     * Original: CDEMO-CPVD-FRAUD-DATA X(100) (line 120)
     * PIC clause: X(100)
     */
    @Column(name = "cdemo_cpvd_fraud_data")
    @JsonProperty("CDEMO_CPVD_FRAUD_DATA")
    private String cdemoCpvdFraudData;

    /**
     * Original: LK-COMMAREA X(01) (line 153)
     * PIC clause: X(01)
     */
    @Column(name = "lk_commarea")
    @JsonProperty("LK_COMMAREA")
    private String lkCommarea;

}
