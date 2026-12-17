package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: COPAUS0C
 * @citation cpy/COPAUS0C.cpy
 * 73 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "copaus0c")
public class Copaus0c implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: WS-PGM-AUTH-SMRY X(08) (line 33)
     * PIC clause: X(08)
     */
    @Column(name = "ws_pgm_auth_smry")
    @JsonProperty("WS_PGM_AUTH_SMRY")
    private String wsPgmAuthSmry;

    /**
     * Original: WS-PGM-AUTH-DTL X(08) (line 34)
     * PIC clause: X(08)
     */
    @Column(name = "ws_pgm_auth_dtl")
    @JsonProperty("WS_PGM_AUTH_DTL")
    private String wsPgmAuthDtl;

    /**
     * Original: WS-PGM-MENU X(08) (line 35)
     * PIC clause: X(08)
     */
    @Column(name = "ws_pgm_menu")
    @JsonProperty("WS_PGM_MENU")
    private String wsPgmMenu;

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
     * Original: WS-ACCTFILENAME X(8) (line 38)
     * PIC clause: X(8)
     */
    @Column(name = "ws_acctfilename")
    @JsonProperty("WS_ACCTFILENAME")
    private String wsAcctfilename;

    /**
     * Original: WS-CUSTFILENAME X(8) (line 39)
     * PIC clause: X(8)
     */
    @Column(name = "ws_custfilename")
    @JsonProperty("WS_CUSTFILENAME")
    private String wsCustfilename;

    /**
     * Original: WS-CARDFILENAME X(8) (line 40)
     * PIC clause: X(8)
     */
    @Column(name = "ws_cardfilename")
    @JsonProperty("WS_CARDFILENAME")
    private String wsCardfilename;

    /**
     * Original: WS-CARDXREFNAME-ACCT-PATH X(8) (line 41)
     * PIC clause: X(8)
     */
    @Column(name = "ws_cardxrefname_acct_path")
    @JsonProperty("WS_CARDXREFNAME_ACCT_PATH")
    private String wsCardxrefnameAcctPath;

    /**
     * Original: WS-CCXREF-FILE X(08) (line 42)
     * PIC clause: X(08)
     */
    @Column(name = "ws_ccxref_file")
    @JsonProperty("WS_CCXREF_FILE")
    private String wsCcxrefFile;

    /**
     * Original: WS-ACCT-ID X(11) (line 44)
     * PIC clause: X(11)
     */
    @Column(name = "ws_acct_id")
    @JsonProperty("WS_ACCT_ID")
    private String wsAcctId;

    /**
     * Original: WS-AUTH-KEY-SAVE X(08) (line 45)
     * PIC clause: X(08)
     */
    @Column(name = "ws_auth_key_save")
    @JsonProperty("WS_AUTH_KEY_SAVE")
    private String wsAuthKeySave;

    /**
     * Original: WS-AUTH-APRV-STAT X(01) (line 46)
     * PIC clause: X(01)
     */
    @Column(name = "ws_auth_aprv_stat")
    @JsonProperty("WS_AUTH_APRV_STAT")
    private String wsAuthAprvStat;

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
     * Original: WS-RESP-CD-DIS 9(09) (line 49)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_resp_cd_dis")
    @JsonProperty("WS_RESP_CD_DIS")
    private Integer wsRespCdDis;

    /**
     * Original: WS-REAS-CD-DIS 9(09) (line 50)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_reas_cd_dis")
    @JsonProperty("WS_REAS_CD_DIS")
    private Integer wsReasCdDis;

    /**
     * Original: WS-REC-COUNT S9(04) (line 51)
     * PIC clause: S9(04)
     */
    @Column(name = "ws_rec_count")
    @JsonProperty("WS_REC_COUNT")
    private Integer wsRecCount;

    /**
     * Original: WS-IDX S9(04) (line 52)
     * PIC clause: S9(04)
     */
    @Column(name = "ws_idx")
    @JsonProperty("WS_IDX")
    private Integer wsIdx;

    /**
     * Original: WS-PAGE-NUM S9(04) (line 53)
     * PIC clause: S9(04)
     */
    @Column(name = "ws_page_num")
    @JsonProperty("WS_PAGE_NUM")
    private Integer wsPageNum;

    /**
     * Original: WS-AUTH-AMT -zzzzzzz9 (line 55)
     * PIC clause: -zzzzzzz9
     */
    @Column(name = "ws_auth_amt")
    @JsonProperty("WS_AUTH_AMT")
    private String wsAuthAmt;

    /**
     * Original: WS-DISPLAY-AMT12 -zzzzzzz9 (line 56)
     * PIC clause: -zzzzzzz9
     */
    @Column(name = "ws_display_amt12")
    @JsonProperty("WS_DISPLAY_AMT12")
    private String wsDisplayAmt12;

    /**
     * Original: WS-DISPLAY-AMT9 -zzzz9 (line 57)
     * PIC clause: -zzzz9
     */
    @Column(name = "ws_display_amt9")
    @JsonProperty("WS_DISPLAY_AMT9")
    private String wsDisplayAmt9;

    /**
     * Original: WS-DISPLAY-COUNT 9(03) (line 58)
     * PIC clause: 9(03)
     */
    @Column(name = "ws_display_count")
    @JsonProperty("WS_DISPLAY_COUNT")
    private Integer wsDisplayCount;

    /**
     * Original: WS-AUTH-DATE X(08) (line 59)
     * PIC clause: X(08)
     */
    @Column(name = "ws_auth_date")
    @JsonProperty("WS_AUTH_DATE")
    private String wsAuthDate;

    /**
     * Original: WS-AUTH-TIME X(08) (line 60)
     * PIC clause: X(08)
     */
    @Column(name = "ws_auth_time")
    @JsonProperty("WS_AUTH_TIME")
    private String wsAuthTime;

    /**
     * Original: WS-CARD-RID-CARDNUM X(16) (line 66)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_rid_cardnum")
    @JsonProperty("WS_CARD_RID_CARDNUM")
    private String wsCardRidCardnum;

    /**
     * Original: WS-CARD-RID-CUST-ID 9(09) (line 67)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_card_rid_cust_id")
    @JsonProperty("WS_CARD_RID_CUST_ID")
    private Integer wsCardRidCustId;

    /**
     * Original: WS-CARD-RID-CUST-ID-X X(09) (line 68)
     * PIC clause: X(09)
     */
    @Column(name = "ws_card_rid_cust_id_x")
    @JsonProperty("WS_CARD_RID_CUST_ID_X")
    private String wsCardRidCustIdX;

    /**
     * Original: WS-CARD-RID-ACCT-ID 9(11) (line 70)
     * PIC clause: 9(11)
     */
    @Column(name = "ws_card_rid_acct_id")
    @JsonProperty("WS_CARD_RID_ACCT_ID")
    private Long wsCardRidAcctId;

    /**
     * Original: WS-CARD-RID-ACCT-ID-X X(11) (line 71)
     * PIC clause: X(11)
     */
    @Column(name = "ws_card_rid_acct_id_x")
    @JsonProperty("WS_CARD_RID_ACCT_ID_X")
    private String wsCardRidAcctIdX;

    /**
     * Original: PSB-NAME X(8) (line 75)
     * PIC clause: X(8)
     */
    @Column(name = "psb_name")
    @JsonProperty("PSB_NAME")
    private String psbName;

    /**
     * Original: PAUT-PCB-NUM S9(4) (line 77)
     * PIC clause: S9(4)
     */
    @Column(name = "paut_pcb_num")
    @JsonProperty("PAUT_PCB_NUM")
    private Integer pautPcbNum;

    /**
     * Original: IMS-RETURN-CODE X(02) (line 78)
     * PIC clause: X(02)
     */
    @Column(name = "ims_return_code")
    @JsonProperty("IMS_RETURN_CODE")
    private String imsReturnCode;

    /**
     * Original: WS-IMS-PSB-SCHD-FLG X(1) (line 88)
     * PIC clause: X(1)
     */
    @Column(name = "ws_ims_psb_schd_flg")
    @JsonProperty("WS_IMS_PSB_SCHD_FLG")
    private String wsImsPsbSchdFlg;

    /**
     * Original: WS-XREF-READ-FLG X(1) (line 94)
     * PIC clause: X(1)
     */
    @Column(name = "ws_xref_read_flg")
    @JsonProperty("WS_XREF_READ_FLG")
    private String wsXrefReadFlg;

    /**
     * Original: WS-ACCT-MASTER-READ-FLG X(1) (line 97)
     * PIC clause: X(1)
     */
    @Column(name = "ws_acct_master_read_flg")
    @JsonProperty("WS_ACCT_MASTER_READ_FLG")
    private String wsAcctMasterReadFlg;

    /**
     * Original: WS-CUST-MASTER-READ-FLG X(1) (line 100)
     * PIC clause: X(1)
     */
    @Column(name = "ws_cust_master_read_flg")
    @JsonProperty("WS_CUST_MASTER_READ_FLG")
    private String wsCustMasterReadFlg;

    /**
     * Original: WS-PAUT-SMRY-SEG-FLG X(1) (line 103)
     * PIC clause: X(1)
     */
    @Column(name = "ws_paut_smry_seg_flg")
    @JsonProperty("WS_PAUT_SMRY_SEG_FLG")
    private String wsPautSmrySegFlg;

    /**
     * Original: WS-ERR-FLG X(1) (line 106)
     * PIC clause: X(1)
     */
    @Column(name = "ws_err_flg")
    @JsonProperty("WS_ERR_FLG")
    private String wsErrFlg;

    /**
     * Original: WS-AUTHS-EOF X(1) (line 109)
     * PIC clause: X(1)
     */
    @Column(name = "ws_auths_eof")
    @JsonProperty("WS_AUTHS_EOF")
    private String wsAuthsEof;

    /**
     * Original: WS-SEND-ERASE-FLG X(1) (line 112)
     * PIC clause: X(1)
     */
    @Column(name = "ws_send_erase_flg")
    @JsonProperty("WS_SEND_ERASE_FLG")
    private String wsSendEraseFlg;

    /**
     * Original: CDEMO-CPVS-PAU-SEL-FLG X(01) (line 118)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cpvs_pau_sel_flg")
    @JsonProperty("CDEMO_CPVS_PAU_SEL_FLG")
    private String cdemoCpvsPauSelFlg;

    /**
     * Original: CDEMO-CPVS-PAU-SELECTED X(08) (line 119)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_pau_selected")
    @JsonProperty("CDEMO_CPVS_PAU_SELECTED")
    private String cdemoCpvsPauSelected;

    /**
     * Original: CDEMO-CPVS-PAUKEY-PREV-PG X(08) (line 120)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_paukey_prev_pg")
    @JsonProperty("CDEMO_CPVS_PAUKEY_PREV_PG")
    private String cdemoCpvsPaukeyPrevPg;

    /**
     * Original: CDEMO-CPVS-PAUKEY-PREV-PG X(08) occurrence 2 (line 120)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_paukey_prev_pg_2")
    @JsonProperty("CDEMO_CPVS_PAUKEY_PREV_PG_2")
    private String cdemoCpvsPaukeyPrevPg2;

    /**
     * Original: CDEMO-CPVS-PAUKEY-PREV-PG X(08) occurrence 3 (line 120)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_paukey_prev_pg_3")
    @JsonProperty("CDEMO_CPVS_PAUKEY_PREV_PG_3")
    private String cdemoCpvsPaukeyPrevPg3;

    /**
     * Original: CDEMO-CPVS-PAUKEY-PREV-PG X(08) occurrence 4 (line 120)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_paukey_prev_pg_4")
    @JsonProperty("CDEMO_CPVS_PAUKEY_PREV_PG_4")
    private String cdemoCpvsPaukeyPrevPg4;

    /**
     * Original: CDEMO-CPVS-PAUKEY-PREV-PG X(08) occurrence 5 (line 120)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_paukey_prev_pg_5")
    @JsonProperty("CDEMO_CPVS_PAUKEY_PREV_PG_5")
    private String cdemoCpvsPaukeyPrevPg5;

    /**
     * Original: CDEMO-CPVS-PAUKEY-PREV-PG X(08) occurrence 6 (line 120)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_paukey_prev_pg_6")
    @JsonProperty("CDEMO_CPVS_PAUKEY_PREV_PG_6")
    private String cdemoCpvsPaukeyPrevPg6;

    /**
     * Original: CDEMO-CPVS-PAUKEY-PREV-PG X(08) occurrence 7 (line 120)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_paukey_prev_pg_7")
    @JsonProperty("CDEMO_CPVS_PAUKEY_PREV_PG_7")
    private String cdemoCpvsPaukeyPrevPg7;

    /**
     * Original: CDEMO-CPVS-PAUKEY-PREV-PG X(08) occurrence 8 (line 120)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_paukey_prev_pg_8")
    @JsonProperty("CDEMO_CPVS_PAUKEY_PREV_PG_8")
    private String cdemoCpvsPaukeyPrevPg8;

    /**
     * Original: CDEMO-CPVS-PAUKEY-PREV-PG X(08) occurrence 9 (line 120)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_paukey_prev_pg_9")
    @JsonProperty("CDEMO_CPVS_PAUKEY_PREV_PG_9")
    private String cdemoCpvsPaukeyPrevPg9;

    /**
     * Original: CDEMO-CPVS-PAUKEY-PREV-PG X(08) occurrence 10 (line 120)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_paukey_prev_pg_10")
    @JsonProperty("CDEMO_CPVS_PAUKEY_PREV_PG_10")
    private String cdemoCpvsPaukeyPrevPg10;

    /**
     * Original: CDEMO-CPVS-PAUKEY-PREV-PG X(08) occurrence 11 (line 120)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_paukey_prev_pg_11")
    @JsonProperty("CDEMO_CPVS_PAUKEY_PREV_PG_11")
    private String cdemoCpvsPaukeyPrevPg11;

    /**
     * Original: CDEMO-CPVS-PAUKEY-PREV-PG X(08) occurrence 12 (line 120)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_paukey_prev_pg_12")
    @JsonProperty("CDEMO_CPVS_PAUKEY_PREV_PG_12")
    private String cdemoCpvsPaukeyPrevPg12;

    /**
     * Original: CDEMO-CPVS-PAUKEY-PREV-PG X(08) occurrence 13 (line 120)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_paukey_prev_pg_13")
    @JsonProperty("CDEMO_CPVS_PAUKEY_PREV_PG_13")
    private String cdemoCpvsPaukeyPrevPg13;

    /**
     * Original: CDEMO-CPVS-PAUKEY-PREV-PG X(08) occurrence 14 (line 120)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_paukey_prev_pg_14")
    @JsonProperty("CDEMO_CPVS_PAUKEY_PREV_PG_14")
    private String cdemoCpvsPaukeyPrevPg14;

    /**
     * Original: CDEMO-CPVS-PAUKEY-PREV-PG X(08) occurrence 15 (line 120)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_paukey_prev_pg_15")
    @JsonProperty("CDEMO_CPVS_PAUKEY_PREV_PG_15")
    private String cdemoCpvsPaukeyPrevPg15;

    /**
     * Original: CDEMO-CPVS-PAUKEY-PREV-PG X(08) occurrence 16 (line 120)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_paukey_prev_pg_16")
    @JsonProperty("CDEMO_CPVS_PAUKEY_PREV_PG_16")
    private String cdemoCpvsPaukeyPrevPg16;

    /**
     * Original: CDEMO-CPVS-PAUKEY-PREV-PG X(08) occurrence 17 (line 120)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_paukey_prev_pg_17")
    @JsonProperty("CDEMO_CPVS_PAUKEY_PREV_PG_17")
    private String cdemoCpvsPaukeyPrevPg17;

    /**
     * Original: CDEMO-CPVS-PAUKEY-PREV-PG X(08) occurrence 18 (line 120)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_paukey_prev_pg_18")
    @JsonProperty("CDEMO_CPVS_PAUKEY_PREV_PG_18")
    private String cdemoCpvsPaukeyPrevPg18;

    /**
     * Original: CDEMO-CPVS-PAUKEY-PREV-PG X(08) occurrence 19 (line 120)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_paukey_prev_pg_19")
    @JsonProperty("CDEMO_CPVS_PAUKEY_PREV_PG_19")
    private String cdemoCpvsPaukeyPrevPg19;

    /**
     * Original: CDEMO-CPVS-PAUKEY-PREV-PG X(08) occurrence 20 (line 120)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_paukey_prev_pg_20")
    @JsonProperty("CDEMO_CPVS_PAUKEY_PREV_PG_20")
    private String cdemoCpvsPaukeyPrevPg20;

    /**
     * Original: CDEMO-CPVS-PAUKEY-LAST X(08) (line 121)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_paukey_last")
    @JsonProperty("CDEMO_CPVS_PAUKEY_LAST")
    private String cdemoCpvsPaukeyLast;

    /**
     * Original: CDEMO-CPVS-PAGE-NUM S9(04) (line 122)
     * PIC clause: S9(04)
     */
    @Column(name = "cdemo_cpvs_page_num")
    @JsonProperty("CDEMO_CPVS_PAGE_NUM")
    private Integer cdemoCpvsPageNum;

    /**
     * Original: CDEMO-CPVS-NEXT-PAGE-FLG X(01) (line 123)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cpvs_next_page_flg")
    @JsonProperty("CDEMO_CPVS_NEXT_PAGE_FLG")
    private String cdemoCpvsNextPageFlg;

    /**
     * Original: CDEMO-CPVS-AUTH-KEYS X(08) (line 126)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_auth_keys")
    @JsonProperty("CDEMO_CPVS_AUTH_KEYS")
    private String cdemoCpvsAuthKeys;

    /**
     * Original: CDEMO-CPVS-AUTH-KEYS X(08) occurrence 2 (line 126)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_auth_keys_2")
    @JsonProperty("CDEMO_CPVS_AUTH_KEYS_2")
    private String cdemoCpvsAuthKeys2;

    /**
     * Original: CDEMO-CPVS-AUTH-KEYS X(08) occurrence 3 (line 126)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_auth_keys_3")
    @JsonProperty("CDEMO_CPVS_AUTH_KEYS_3")
    private String cdemoCpvsAuthKeys3;

    /**
     * Original: CDEMO-CPVS-AUTH-KEYS X(08) occurrence 4 (line 126)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_auth_keys_4")
    @JsonProperty("CDEMO_CPVS_AUTH_KEYS_4")
    private String cdemoCpvsAuthKeys4;

    /**
     * Original: CDEMO-CPVS-AUTH-KEYS X(08) occurrence 5 (line 126)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cpvs_auth_keys_5")
    @JsonProperty("CDEMO_CPVS_AUTH_KEYS_5")
    private String cdemoCpvsAuthKeys5;

    /**
     * Original: LK-COMMAREA X(01) (line 173)
     * PIC clause: X(01)
     */
    @Column(name = "lk_commarea")
    @JsonProperty("LK_COMMAREA")
    private String lkCommarea;

}
