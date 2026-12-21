package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: COBIL00C
 * @citation cpy/COBIL00C.cpy
 * 25 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cobil00c")
public class Cobil00c implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: WS-PGMNAME X(08) (line 37)
     * PIC clause: X(08)
     */
    @Column(name = "ws_pgmname")
    @JsonProperty("WS_PGMNAME")
    private String wsPgmname;

    /**
     * Original: WS-TRANID X(04) (line 38)
     * PIC clause: X(04)
     */
    @Id
    @Column(name = "ws_tranid", nullable = false)
    @JsonProperty("WS_TRANID")
    private String wsTranid;

    /**
     * Original: WS-MESSAGE X(80) (line 39)
     * PIC clause: X(80)
     */
    @Column(name = "ws_message")
    @JsonProperty("WS_MESSAGE")
    private String wsMessage;

    /**
     * Original: WS-TRANSACT-FILE X(08) (line 40)
     * PIC clause: X(08)
     */
    @Column(name = "ws_transact_file")
    @JsonProperty("WS_TRANSACT_FILE")
    private String wsTransactFile;

    /**
     * Original: WS-ACCTDAT-FILE X(08) (line 41)
     * PIC clause: X(08)
     */
    @Column(name = "ws_acctdat_file")
    @JsonProperty("WS_ACCTDAT_FILE")
    private String wsAcctdatFile;

    /**
     * Original: WS-CXACAIX-FILE X(08) (line 42)
     * PIC clause: X(08)
     */
    @Column(name = "ws_cxacaix_file")
    @JsonProperty("WS_CXACAIX_FILE")
    private String wsCxacaixFile;

    /**
     * Original: WS-ERR-FLG X(01) (line 43)
     * PIC clause: X(01)
     */
    @Column(name = "ws_err_flg")
    @JsonProperty("WS_ERR_FLG")
    private String wsErrFlg;

    /**
     * Original: WS-RESP-CD S9(09) (line 46)
     * PIC clause: S9(09)
     */
    @Column(name = "ws_resp_cd")
    @JsonProperty("WS_RESP_CD")
    private Integer wsRespCd;

    /**
     * Original: WS-REAS-CD S9(09) (line 47)
     * PIC clause: S9(09)
     */
    @Column(name = "ws_reas_cd")
    @JsonProperty("WS_REAS_CD")
    private Integer wsReasCd;

    /**
     * Original: WS-USR-MODIFIED X(01) (line 48)
     * PIC clause: X(01)
     */
    @Column(name = "ws_usr_modified")
    @JsonProperty("WS_USR_MODIFIED")
    private String wsUsrModified;

    /**
     * Original: WS-CONF-PAY-FLG X(01) (line 51)
     * PIC clause: X(01)
     */
    @Column(name = "ws_conf_pay_flg")
    @JsonProperty("WS_CONF_PAY_FLG")
    private String wsConfPayFlg;

    /**
     * Original: WS-TRAN-AMT +99999999 (line 55)
     * PIC clause: +99999999
     */
    @Column(name = "ws_tran_amt")
    @JsonProperty("WS_TRAN_AMT")
    private String wsTranAmt;

    /**
     * Original: WS-CURR-BAL +9999999999 (line 56)
     * PIC clause: +9999999999
     */
    @Column(name = "ws_curr_bal")
    @JsonProperty("WS_CURR_BAL")
    private String wsCurrBal;

    /**
     * Original: WS-TRAN-ID-NUM 9(16) (line 57)
     * PIC clause: 9(16)
     */
    @Column(name = "ws_tran_id_num")
    @JsonProperty("WS_TRAN_ID_NUM")
    private Long wsTranIdNum;

    /**
     * Original: WS-TRAN-DATE X(08) (line 58)
     * PIC clause: X(08)
     */
    @Column(name = "ws_tran_date")
    @JsonProperty("WS_TRAN_DATE")
    private String wsTranDate;

    /**
     * Original: WS-ABS-TIME S9(15) (line 59)
     * PIC clause: S9(15)
     */
    @Column(name = "ws_abs_time")
    @JsonProperty("WS_ABS_TIME")
    private Long wsAbsTime;

    /**
     * Original: WS-CUR-DATE-X10 X(10) (line 60)
     * PIC clause: X(10)
     */
    @Column(name = "ws_cur_date_x10")
    @JsonProperty("WS_CUR_DATE_X10")
    private String wsCurDateX10;

    /**
     * Original: WS-CUR-TIME-X08 X(08) (line 61)
     * PIC clause: X(08)
     */
    @Column(name = "ws_cur_time_x08")
    @JsonProperty("WS_CUR_TIME_X08")
    private String wsCurTimeX08;

    /**
     * Original: CDEMO-CB00-TRNID-FIRST X(16) (line 65)
     * PIC clause: X(16)
     */
    @Column(name = "cdemo_cb00_trnid_first")
    @JsonProperty("CDEMO_CB00_TRNID_FIRST")
    private String cdemoCb00TrnidFirst;

    /**
     * Original: CDEMO-CB00-TRNID-LAST X(16) (line 66)
     * PIC clause: X(16)
     */
    @Column(name = "cdemo_cb00_trnid_last")
    @JsonProperty("CDEMO_CB00_TRNID_LAST")
    private String cdemoCb00TrnidLast;

    /**
     * Original: CDEMO-CB00-PAGE-NUM 9(08) (line 67)
     * PIC clause: 9(08)
     */
    @Column(name = "cdemo_cb00_page_num")
    @JsonProperty("CDEMO_CB00_PAGE_NUM")
    private Integer cdemoCb00PageNum;

    /**
     * Original: CDEMO-CB00-NEXT-PAGE-FLG X(01) (line 68)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cb00_next_page_flg")
    @JsonProperty("CDEMO_CB00_NEXT_PAGE_FLG")
    private String cdemoCb00NextPageFlg;

    /**
     * Original: CDEMO-CB00-TRN-SEL-FLG X(01) (line 71)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cb00_trn_sel_flg")
    @JsonProperty("CDEMO_CB00_TRN_SEL_FLG")
    private String cdemoCb00TrnSelFlg;

    /**
     * Original: CDEMO-CB00-TRN-SELECTED X(16) (line 72)
     * PIC clause: X(16)
     */
    @Column(name = "cdemo_cb00_trn_selected")
    @JsonProperty("CDEMO_CB00_TRN_SELECTED")
    private String cdemoCb00TrnSelected;

    /**
     * Original: LK-COMMAREA X(01) (line 92)
     * PIC clause: X(01)
     */
    @Column(name = "lk_commarea")
    @JsonProperty("LK_COMMAREA")
    private String lkCommarea;

}
