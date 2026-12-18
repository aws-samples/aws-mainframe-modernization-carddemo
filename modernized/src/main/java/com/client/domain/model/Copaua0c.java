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
 * Modernized JPA Entity generated from Copybook: COPAUA0C
 * @citation cpy/COPAUA0C.cpy
 * 63 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "copaua0c")
public class Copaua0c implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: WS-PGM-AUTH X(08) (line 33)
     * PIC clause: X(08)
     */
    @Column(name = "ws_pgm_auth")
    @JsonProperty("WS_PGM_AUTH")
    private String wsPgmAuth;

    /**
     * Original: WS-CICS-TRANID X(04) (line 34)
     * PIC clause: X(04)
     */
    @Id
    @Column(name = "ws_cics_tranid", nullable = false)
    @JsonProperty("WS_CICS_TRANID")
    private String wsCicsTranid;

    /**
     * Original: WS-ACCTFILENAME X(8) (line 35)
     * PIC clause: X(8)
     */
    @Column(name = "ws_acctfilename")
    @JsonProperty("WS_ACCTFILENAME")
    private String wsAcctfilename;

    /**
     * Original: WS-CUSTFILENAME X(8) (line 36)
     * PIC clause: X(8)
     */
    @Column(name = "ws_custfilename")
    @JsonProperty("WS_CUSTFILENAME")
    private String wsCustfilename;

    /**
     * Original: WS-CARDFILENAME X(8) (line 37)
     * PIC clause: X(8)
     */
    @Column(name = "ws_cardfilename")
    @JsonProperty("WS_CARDFILENAME")
    private String wsCardfilename;

    /**
     * Original: WS-CARDFILENAME-ACCT-PATH X(8) (line 38)
     * PIC clause: X(8)
     */
    @Column(name = "ws_cardfilename_acct_path")
    @JsonProperty("WS_CARDFILENAME_ACCT_PATH")
    private String wsCardfilenameAcctPath;

    /**
     * Original: WS-CCXREF-FILE X(08) (line 39)
     * PIC clause: X(08)
     */
    @Column(name = "ws_ccxref_file")
    @JsonProperty("WS_CCXREF_FILE")
    private String wsCcxrefFile;

    /**
     * Original: WS-REQSTS-PROCESS-LIMIT S9(4) (line 40)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_reqsts_process_limit")
    @JsonProperty("WS_REQSTS_PROCESS_LIMIT")
    private Integer wsReqstsProcessLimit;

    /**
     * Original: WS-MSG-PROCESSED S9(4) (line 42)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_msg_processed")
    @JsonProperty("WS_MSG_PROCESSED")
    private Integer wsMsgProcessed;

    /**
     * Original: WS-REQUEST-QNAME X(48) (line 43)
     * PIC clause: X(48)
     */
    @Column(name = "ws_request_qname")
    @JsonProperty("WS_REQUEST_QNAME")
    private String wsRequestQname;

    /**
     * Original: WS-REPLY-QNAME X(48) (line 44)
     * PIC clause: X(48)
     */
    @Column(name = "ws_reply_qname")
    @JsonProperty("WS_REPLY_QNAME")
    private String wsReplyQname;

    /**
     * Original: WS-SAVE-CORRELID X(24) (line 45)
     * PIC clause: X(24)
     */
    @Column(name = "ws_save_correlid")
    @JsonProperty("WS_SAVE_CORRELID")
    private String wsSaveCorrelid;

    /**
     * Original: WS-RESP-LENGTH S9(4) (line 46)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_resp_length")
    @JsonProperty("WS_RESP_LENGTH")
    private Integer wsRespLength;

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
     * Original: WS-ABS-TIME S9(15) (line 50)
     * PIC clause: S9(15)
     */
    @Column(name = "ws_abs_time")
    @JsonProperty("WS_ABS_TIME")
    private Long wsAbsTime;

    /**
     * Original: WS-CUR-DATE-X6 X(06) (line 51)
     * PIC clause: X(06)
     */
    @Column(name = "ws_cur_date_x6")
    @JsonProperty("WS_CUR_DATE_X6")
    private String wsCurDateX6;

    /**
     * Original: WS-CUR-TIME-X6 X(06) (line 52)
     * PIC clause: X(06)
     */
    @Column(name = "ws_cur_time_x6")
    @JsonProperty("WS_CUR_TIME_X6")
    private String wsCurTimeX6;

    /**
     * Original: WS-CUR-TIME-N6 9(06) (line 53)
     * PIC clause: 9(06)
     */
    @Column(name = "ws_cur_time_n6")
    @JsonProperty("WS_CUR_TIME_N6")
    private Integer wsCurTimeN6;

    /**
     * Original: WS-CUR-TIME-MS S9(08) (line 54)
     * PIC clause: S9(08)
     */
    @Column(name = "ws_cur_time_ms")
    @JsonProperty("WS_CUR_TIME_MS")
    private Integer wsCurTimeMs;

    /**
     * Original: WS-YYDDD 9(05) (line 55)
     * PIC clause: 9(05)
     */
    @Column(name = "ws_yyddd")
    @JsonProperty("WS_YYDDD")
    private Integer wsYyddd;

    /**
     * Original: WS-TIME-WITH-MS S9(09) (line 56)
     * PIC clause: S9(09)
     */
    @Column(name = "ws_time_with_ms")
    @JsonProperty("WS_TIME_WITH_MS")
    private Integer wsTimeWithMs;

    /**
     * Original: WS-OPTIONS S9(9) (line 57)
     * PIC clause: S9(9)
     */
    @Column(name = "ws_options")
    @JsonProperty("WS_OPTIONS")
    private Integer wsOptions;

    /**
     * Original: WS-COMPCODE S9(9) (line 58)
     * PIC clause: S9(9)
     */
    @Column(name = "ws_compcode")
    @JsonProperty("WS_COMPCODE")
    private Integer wsCompcode;

    /**
     * Original: WS-REASON S9(9) (line 59)
     * PIC clause: S9(9)
     */
    @Column(name = "ws_reason")
    @JsonProperty("WS_REASON")
    private Integer wsReason;

    /**
     * Original: WS-WAIT-INTERVAL S9(9) (line 60)
     * PIC clause: S9(9)
     */
    @Column(name = "ws_wait_interval")
    @JsonProperty("WS_WAIT_INTERVAL")
    private Integer wsWaitInterval;

    /**
     * Original: WS-CODE-DISPLAY 9(9) (line 61)
     * PIC clause: 9(9)
     */
    @Column(name = "ws_code_display")
    @JsonProperty("WS_CODE_DISPLAY")
    private Integer wsCodeDisplay;

    /**
     * Original: WS-AVAILABLE-AMT S9(09)V99 (line 62)
     * PIC clause: S9(09)V99
     */
    @Column(name = "ws_available_amt")
    @JsonProperty("WS_AVAILABLE_AMT")
    private BigDecimal wsAvailableAmt;

    /**
     * Original: WS-TRANSACTION-AMT-AN X(13) (line 63)
     * PIC clause: X(13)
     */
    @Column(name = "ws_transaction_amt_an")
    @JsonProperty("WS_TRANSACTION_AMT_AN")
    private String wsTransactionAmtAn;

    /**
     * Original: WS-TRANSACTION-AMT S9(10)V99 (line 64)
     * PIC clause: S9(10)V99
     */
    @Column(name = "ws_transaction_amt")
    @JsonProperty("WS_TRANSACTION_AMT")
    private BigDecimal wsTransactionAmt;

    /**
     * Original: WS-APPROVED-AMT S9(10)V99 (line 65)
     * PIC clause: S9(10)V99
     */
    @Column(name = "ws_approved_amt")
    @JsonProperty("WS_APPROVED_AMT")
    private BigDecimal wsApprovedAmt;

    /**
     * Original: WS-APPROVED-AMT-DIS -zzzzzzzzz9 (line 66)
     * PIC clause: -zzzzzzzzz9
     */
    @Column(name = "ws_approved_amt_dis")
    @JsonProperty("WS_APPROVED_AMT_DIS")
    private String wsApprovedAmtDis;

    /**
     * Original: WS-TRIGGER-DATA X(64) (line 67)
     * PIC clause: X(64)
     */
    @Column(name = "ws_trigger_data")
    @JsonProperty("WS_TRIGGER_DATA")
    private String wsTriggerData;

    /**
     * Original: WS-CARD-RID-CARDNUM X(16) (line 73)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_rid_cardnum")
    @JsonProperty("WS_CARD_RID_CARDNUM")
    private String wsCardRidCardnum;

    /**
     * Original: WS-CARD-RID-CUST-ID 9(09) (line 74)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_card_rid_cust_id")
    @JsonProperty("WS_CARD_RID_CUST_ID")
    private Integer wsCardRidCustId;

    /**
     * Original: WS-CARD-RID-CUST-ID-X X(09) (line 75)
     * PIC clause: X(09)
     */
    @Column(name = "ws_card_rid_cust_id_x")
    @JsonProperty("WS_CARD_RID_CUST_ID_X")
    private String wsCardRidCustIdX;

    /**
     * Original: WS-CARD-RID-ACCT-ID 9(11) (line 77)
     * PIC clause: 9(11)
     */
    @Column(name = "ws_card_rid_acct_id")
    @JsonProperty("WS_CARD_RID_ACCT_ID")
    private Long wsCardRidAcctId;

    /**
     * Original: WS-CARD-RID-ACCT-ID-X X(11) (line 78)
     * PIC clause: X(11)
     */
    @Column(name = "ws_card_rid_acct_id_x")
    @JsonProperty("WS_CARD_RID_ACCT_ID_X")
    private String wsCardRidAcctIdX;

    /**
     * Original: PSB-NAME X(8) (line 82)
     * PIC clause: X(8)
     */
    @Column(name = "psb_name")
    @JsonProperty("PSB_NAME")
    private String psbName;

    /**
     * Original: PAUT-PCB-NUM S9(4) (line 84)
     * PIC clause: S9(4)
     */
    @Column(name = "paut_pcb_num")
    @JsonProperty("PAUT_PCB_NUM")
    private Integer pautPcbNum;

    /**
     * Original: IMS-RETURN-CODE X(02) (line 85)
     * PIC clause: X(02)
     */
    @Column(name = "ims_return_code")
    @JsonProperty("IMS_RETURN_CODE")
    private String imsReturnCode;

    /**
     * Original: WS-IMS-PSB-SCHD-FLG X(1) (line 95)
     * PIC clause: X(1)
     */
    @Column(name = "ws_ims_psb_schd_flg")
    @JsonProperty("WS_IMS_PSB_SCHD_FLG")
    private String wsImsPsbSchdFlg;

    /**
     * Original: W01-HCONN-REQUEST S9(9) (line 99)
     * PIC clause: S9(9)
     */
    @Column(name = "w01_hconn_request")
    @JsonProperty("W01_HCONN_REQUEST")
    private Integer w01HconnRequest;

    /**
     * Original: W01-HOBJ-REQUEST S9(9) (line 100)
     * PIC clause: S9(9)
     */
    @Column(name = "w01_hobj_request")
    @JsonProperty("W01_HOBJ_REQUEST")
    private Integer w01HobjRequest;

    /**
     * Original: W01-BUFFLEN S9(9) (line 101)
     * PIC clause: S9(9)
     */
    @Column(name = "w01_bufflen")
    @JsonProperty("W01_BUFFLEN")
    private Integer w01Bufflen;

    /**
     * Original: W01-DATALEN S9(9) (line 102)
     * PIC clause: S9(9)
     */
    @Column(name = "w01_datalen")
    @JsonProperty("W01_DATALEN")
    private Integer w01Datalen;

    /**
     * Original: W01-GET-BUFFER X(500) (line 103)
     * PIC clause: X(500)
     */
    @Column(name = "w01_get_buffer")
    @JsonProperty("W01_GET_BUFFER")
    private String w01GetBuffer;

    /**
     * Original: W02-HCONN-REPLY S9(9) (line 105)
     * PIC clause: S9(9)
     */
    @Column(name = "w02_hconn_reply")
    @JsonProperty("W02_HCONN_REPLY")
    private Integer w02HconnReply;

    /**
     * Original: W02-BUFFLEN S9(9) (line 106)
     * PIC clause: S9(9)
     */
    @Column(name = "w02_bufflen")
    @JsonProperty("W02_BUFFLEN")
    private Integer w02Bufflen;

    /**
     * Original: W02-DATALEN S9(9) (line 107)
     * PIC clause: S9(9)
     */
    @Column(name = "w02_datalen")
    @JsonProperty("W02_DATALEN")
    private Integer w02Datalen;

    /**
     * Original: W02-PUT-BUFFER X(200) (line 108)
     * PIC clause: X(200)
     */
    @Column(name = "w02_put_buffer")
    @JsonProperty("W02_PUT_BUFFER")
    private String w02PutBuffer;

    /**
     * Original: WS-AUTH-RESP-FLG X(01) (line 111)
     * PIC clause: X(01)
     */
    @Column(name = "ws_auth_resp_flg")
    @JsonProperty("WS_AUTH_RESP_FLG")
    private String wsAuthRespFlg;

    /**
     * Original: WS-MSG-LOOP-FLG X(01) (line 114)
     * PIC clause: X(01)
     */
    @Column(name = "ws_msg_loop_flg")
    @JsonProperty("WS_MSG_LOOP_FLG")
    private String wsMsgLoopFlg;

    /**
     * Original: WS-MSG-AVAILABLE-FLG X(01) (line 116)
     * PIC clause: X(01)
     */
    @Column(name = "ws_msg_available_flg")
    @JsonProperty("WS_MSG_AVAILABLE_FLG")
    private String wsMsgAvailableFlg;

    /**
     * Original: WS-REQUEST-MQ-FLG X(01) (line 119)
     * PIC clause: X(01)
     */
    @Column(name = "ws_request_mq_flg")
    @JsonProperty("WS_REQUEST_MQ_FLG")
    private String wsRequestMqFlg;

    /**
     * Original: WS-REPLY-MQ-FLG X(01) (line 122)
     * PIC clause: X(01)
     */
    @Column(name = "ws_reply_mq_flg")
    @JsonProperty("WS_REPLY_MQ_FLG")
    private String wsReplyMqFlg;

    /**
     * Original: WS-XREF-READ-FLG X(1) (line 125)
     * PIC clause: X(1)
     */
    @Column(name = "ws_xref_read_flg")
    @JsonProperty("WS_XREF_READ_FLG")
    private String wsXrefReadFlg;

    /**
     * Original: WS-ACCT-MASTER-READ-FLG X(1) (line 128)
     * PIC clause: X(1)
     */
    @Column(name = "ws_acct_master_read_flg")
    @JsonProperty("WS_ACCT_MASTER_READ_FLG")
    private String wsAcctMasterReadFlg;

    /**
     * Original: WS-CUST-MASTER-READ-FLG X(1) (line 131)
     * PIC clause: X(1)
     */
    @Column(name = "ws_cust_master_read_flg")
    @JsonProperty("WS_CUST_MASTER_READ_FLG")
    private String wsCustMasterReadFlg;

    /**
     * Original: WS-PAUT-SMRY-SEG-FLG X(1) (line 134)
     * PIC clause: X(1)
     */
    @Column(name = "ws_paut_smry_seg_flg")
    @JsonProperty("WS_PAUT_SMRY_SEG_FLG")
    private String wsPautSmrySegFlg;

    /**
     * Original: WS-DECLINE-FLG X(1) (line 137)
     * PIC clause: X(1)
     */
    @Column(name = "ws_decline_flg")
    @JsonProperty("WS_DECLINE_FLG")
    private String wsDeclineFlg;

    /**
     * Original: WS-DECLINE-REASON-FLG X(1) (line 140)
     * PIC clause: X(1)
     */
    @Column(name = "ws_decline_reason_flg")
    @JsonProperty("WS_DECLINE_REASON_FLG")
    private String wsDeclineReasonFlg;

    /**
     * Original: LK-COMMAREA X(4096) (line 215)
     * PIC clause: X(4096)
     */
    @Column(name = "lk_commarea")
    @JsonProperty("LK_COMMAREA")
    private String lkCommarea;

}
