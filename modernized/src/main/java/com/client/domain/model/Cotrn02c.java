package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;
import java.math.BigDecimal;

/**
 * Modernized JPA Entity generated from Copybook: COTRN02C
 * @citation cpy/COTRN02C.cpy
 * 31 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cotrn02c")
public class Cotrn02c implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: WS-PGMNAME X(08) (line 36)
     * PIC clause: X(08)
     */
    @Column(name = "ws_pgmname")
    @JsonProperty("WS_PGMNAME")
    private String wsPgmname;

    /**
     * Original: WS-TRANID X(04) (line 37)
     * PIC clause: X(04)
     */
    @Id
    @Column(name = "ws_tranid", nullable = false)
    @JsonProperty("WS_TRANID")
    private String wsTranid;

    /**
     * Original: WS-MESSAGE X(80) (line 38)
     * PIC clause: X(80)
     */
    @Column(name = "ws_message")
    @JsonProperty("WS_MESSAGE")
    private String wsMessage;

    /**
     * Original: WS-TRANSACT-FILE X(08) (line 39)
     * PIC clause: X(08)
     */
    @Column(name = "ws_transact_file")
    @JsonProperty("WS_TRANSACT_FILE")
    private String wsTransactFile;

    /**
     * Original: WS-ACCTDAT-FILE X(08) (line 40)
     * PIC clause: X(08)
     */
    @Column(name = "ws_acctdat_file")
    @JsonProperty("WS_ACCTDAT_FILE")
    private String wsAcctdatFile;

    /**
     * Original: WS-CCXREF-FILE X(08) (line 41)
     * PIC clause: X(08)
     */
    @Column(name = "ws_ccxref_file")
    @JsonProperty("WS_CCXREF_FILE")
    private String wsCcxrefFile;

    /**
     * Original: WS-CXACAIX-FILE X(08) (line 42)
     * PIC clause: X(08)
     */
    @Column(name = "ws_cxacaix_file")
    @JsonProperty("WS_CXACAIX_FILE")
    private String wsCxacaixFile;

    /**
     * Original: WS-ERR-FLG X(01) (line 44)
     * PIC clause: X(01)
     */
    @Column(name = "ws_err_flg")
    @JsonProperty("WS_ERR_FLG")
    private String wsErrFlg;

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
     * Original: WS-USR-MODIFIED X(01) (line 49)
     * PIC clause: X(01)
     */
    @Column(name = "ws_usr_modified")
    @JsonProperty("WS_USR_MODIFIED")
    private String wsUsrModified;

    /**
     * Original: WS-TRAN-AMT +99999999 (line 53)
     * PIC clause: +99999999
     */
    @Column(name = "ws_tran_amt")
    @JsonProperty("WS_TRAN_AMT")
    private String wsTranAmt;

    /**
     * Original: WS-TRAN-DATE X(08) (line 54)
     * PIC clause: X(08)
     */
    @Column(name = "ws_tran_date")
    @JsonProperty("WS_TRAN_DATE")
    private String wsTranDate;

    /**
     * Original: WS-ACCT-ID-N 9(11) (line 55)
     * PIC clause: 9(11)
     */
    @Column(name = "ws_acct_id_n")
    @JsonProperty("WS_ACCT_ID_N")
    private Long wsAcctIdN;

    /**
     * Original: WS-CARD-NUM-N 9(16) (line 56)
     * PIC clause: 9(16)
     */
    @Column(name = "ws_card_num_n")
    @JsonProperty("WS_CARD_NUM_N")
    private Long wsCardNumN;

    /**
     * Original: WS-TRAN-ID-N 9(16) (line 57)
     * PIC clause: 9(16)
     */
    @Column(name = "ws_tran_id_n")
    @JsonProperty("WS_TRAN_ID_N")
    private Long wsTranIdN;

    /**
     * Original: WS-TRAN-AMT-N S9(9)V99 (line 58)
     * PIC clause: S9(9)V99
     */
    @Column(name = "ws_tran_amt_n")
    @JsonProperty("WS_TRAN_AMT_N")
    private BigDecimal wsTranAmtN;

    /**
     * Original: WS-TRAN-AMT-E +99999999 (line 59)
     * PIC clause: +99999999
     */
    @Column(name = "ws_tran_amt_e")
    @JsonProperty("WS_TRAN_AMT_E")
    private String wsTranAmtE;

    /**
     * Original: WS-DATE-FORMAT X(10) (line 60)
     * PIC clause: X(10)
     */
    @Column(name = "ws_date_format")
    @JsonProperty("WS_DATE_FORMAT")
    private String wsDateFormat;

    /**
     * Original: CSUTLDTC-DATE X(10) (line 63)
     * PIC clause: X(10)
     */
    @Column(name = "csutldtc_date")
    @JsonProperty("CSUTLDTC_DATE")
    private String csutldtcDate;

    /**
     * Original: CSUTLDTC-DATE-FORMAT X(10) (line 64)
     * PIC clause: X(10)
     */
    @Column(name = "csutldtc_date_format")
    @JsonProperty("CSUTLDTC_DATE_FORMAT")
    private String csutldtcDateFormat;

    /**
     * Original: CSUTLDTC-RESULT-SEV-CD X(04) (line 66)
     * PIC clause: X(04)
     */
    @Column(name = "csutldtc_result_sev_cd")
    @JsonProperty("CSUTLDTC_RESULT_SEV_CD")
    private String csutldtcResultSevCd;

    /**
     * Original: CSUTLDTC-RESULT-MSG-NUM X(04) (line 68)
     * PIC clause: X(04)
     */
    @Column(name = "csutldtc_result_msg_num")
    @JsonProperty("CSUTLDTC_RESULT_MSG_NUM")
    private String csutldtcResultMsgNum;

    /**
     * Original: CSUTLDTC-RESULT-MSG X(61) (line 69)
     * PIC clause: X(61)
     */
    @Column(name = "csutldtc_result_msg")
    @JsonProperty("CSUTLDTC_RESULT_MSG")
    private String csutldtcResultMsg;

    /**
     * Original: CDEMO-CT02-TRNID-FIRST X(16) (line 73)
     * PIC clause: X(16)
     */
    @Column(name = "cdemo_ct02_trnid_first")
    @JsonProperty("CDEMO_CT02_TRNID_FIRST")
    private String cdemoCt02TrnidFirst;

    /**
     * Original: CDEMO-CT02-TRNID-LAST X(16) (line 74)
     * PIC clause: X(16)
     */
    @Column(name = "cdemo_ct02_trnid_last")
    @JsonProperty("CDEMO_CT02_TRNID_LAST")
    private String cdemoCt02TrnidLast;

    /**
     * Original: CDEMO-CT02-PAGE-NUM 9(08) (line 75)
     * PIC clause: 9(08)
     */
    @Column(name = "cdemo_ct02_page_num")
    @JsonProperty("CDEMO_CT02_PAGE_NUM")
    private Integer cdemoCt02PageNum;

    /**
     * Original: CDEMO-CT02-NEXT-PAGE-FLG X(01) (line 76)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_ct02_next_page_flg")
    @JsonProperty("CDEMO_CT02_NEXT_PAGE_FLG")
    private String cdemoCt02NextPageFlg;

    /**
     * Original: CDEMO-CT02-TRN-SEL-FLG X(01) (line 79)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_ct02_trn_sel_flg")
    @JsonProperty("CDEMO_CT02_TRN_SEL_FLG")
    private String cdemoCt02TrnSelFlg;

    /**
     * Original: CDEMO-CT02-TRN-SELECTED X(16) (line 80)
     * PIC clause: X(16)
     */
    @Column(name = "cdemo_ct02_trn_selected")
    @JsonProperty("CDEMO_CT02_TRN_SELECTED")
    private String cdemoCt02TrnSelected;

    /**
     * Original: LK-COMMAREA X(01) (line 100)
     * PIC clause: X(01)
     */
    @Column(name = "lk_commarea")
    @JsonProperty("LK_COMMAREA")
    private String lkCommarea;

}
