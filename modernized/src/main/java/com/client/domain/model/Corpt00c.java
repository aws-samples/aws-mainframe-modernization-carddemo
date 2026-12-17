package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: CORPT00C
 * @citation cpy/CORPT00C.cpy
 * 85 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "corpt00c")
public class Corpt00c implements Serializable {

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
     * Original: WS-ERR-FLG X(01) (line 41)
     * PIC clause: X(01)
     */
    @Column(name = "ws_err_flg")
    @JsonProperty("WS_ERR_FLG")
    private String wsErrFlg;

    /**
     * Original: WS-TRANSACT-EOF X(01) (line 44)
     * PIC clause: X(01)
     */
    @Column(name = "ws_transact_eof")
    @JsonProperty("WS_TRANSACT_EOF")
    private String wsTransactEof;

    /**
     * Original: WS-SEND-ERASE-FLG X(01) (line 47)
     * PIC clause: X(01)
     */
    @Column(name = "ws_send_erase_flg")
    @JsonProperty("WS_SEND_ERASE_FLG")
    private String wsSendEraseFlg;

    /**
     * Original: WS-END-LOOP X(01) (line 50)
     * PIC clause: X(01)
     */
    @Column(name = "ws_end_loop")
    @JsonProperty("WS_END_LOOP")
    private String wsEndLoop;

    /**
     * Original: WS-RESP-CD S9(09) (line 54)
     * PIC clause: S9(09)
     */
    @Column(name = "ws_resp_cd")
    @JsonProperty("WS_RESP_CD")
    private Integer wsRespCd;

    /**
     * Original: WS-REAS-CD S9(09) (line 55)
     * PIC clause: S9(09)
     */
    @Column(name = "ws_reas_cd")
    @JsonProperty("WS_REAS_CD")
    private Integer wsReasCd;

    /**
     * Original: WS-REC-COUNT S9(04) (line 56)
     * PIC clause: S9(04)
     */
    @Column(name = "ws_rec_count")
    @JsonProperty("WS_REC_COUNT")
    private Integer wsRecCount;

    /**
     * Original: WS-IDX S9(04) (line 57)
     * PIC clause: S9(04)
     */
    @Column(name = "ws_idx")
    @JsonProperty("WS_IDX")
    private Integer wsIdx;

    /**
     * Original: WS-REPORT-NAME X(10) (line 58)
     * PIC clause: X(10)
     */
    @Column(name = "ws_report_name")
    @JsonProperty("WS_REPORT_NAME")
    private String wsReportName;

    /**
     * Original: WS-START-DATE-YYYY X(04) (line 61)
     * PIC clause: X(04)
     */
    @Column(name = "ws_start_date_yyyy")
    @JsonProperty("WS_START_DATE_YYYY")
    private String wsStartDateYyyy;

    /**
     * Original: WS-START-DATE-MM X(02) (line 63)
     * PIC clause: X(02)
     */
    @Column(name = "ws_start_date_mm")
    @JsonProperty("WS_START_DATE_MM")
    private String wsStartDateMm;

    /**
     * Original: WS-START-DATE-DD X(02) (line 65)
     * PIC clause: X(02)
     */
    @Column(name = "ws_start_date_dd")
    @JsonProperty("WS_START_DATE_DD")
    private String wsStartDateDd;

    /**
     * Original: WS-END-DATE-YYYY X(04) (line 67)
     * PIC clause: X(04)
     */
    @Column(name = "ws_end_date_yyyy")
    @JsonProperty("WS_END_DATE_YYYY")
    private String wsEndDateYyyy;

    /**
     * Original: WS-END-DATE-MM X(02) (line 69)
     * PIC clause: X(02)
     */
    @Column(name = "ws_end_date_mm")
    @JsonProperty("WS_END_DATE_MM")
    private String wsEndDateMm;

    /**
     * Original: WS-END-DATE-DD X(02) (line 71)
     * PIC clause: X(02)
     */
    @Column(name = "ws_end_date_dd")
    @JsonProperty("WS_END_DATE_DD")
    private String wsEndDateDd;

    /**
     * Original: WS-DATE-FORMAT X(10) (line 72)
     * PIC clause: X(10)
     */
    @Column(name = "ws_date_format")
    @JsonProperty("WS_DATE_FORMAT")
    private String wsDateFormat;

    /**
     * Original: WS-NUM-99 99 (line 74)
     * PIC clause: 99
     */
    @Column(name = "ws_num_99")
    @JsonProperty("WS_NUM_99")
    private Integer wsNum99;

    /**
     * Original: WS-NUM-9999 9999 (line 75)
     * PIC clause: 9999
     */
    @Column(name = "ws_num_9999")
    @JsonProperty("WS_NUM_9999")
    private Integer wsNum9999;

    /**
     * Original: WS-TRAN-AMT +99999999 (line 77)
     * PIC clause: +99999999
     */
    @Column(name = "ws_tran_amt")
    @JsonProperty("WS_TRAN_AMT")
    private String wsTranAmt;

    /**
     * Original: WS-TRAN-DATE X(08) (line 78)
     * PIC clause: X(08)
     */
    @Column(name = "ws_tran_date")
    @JsonProperty("WS_TRAN_DATE")
    private String wsTranDate;

    /**
     * Original: JCL-RECORD X(80) (line 79)
     * PIC clause: X(80)
     */
    @Column(name = "jcl_record")
    @JsonProperty("JCL_RECORD")
    private String jclRecord;

    /**
     * Original: PARM-START-DATE-1 X(10) (line 106)
     * PIC clause: X(10)
     */
    @Column(name = "parm_start_date_1")
    @JsonProperty("PARM_START_DATE_1")
    private String parmStartDate1;

    /**
     * Original: PARM-END-DATE-1 X(10) (line 111)
     * PIC clause: X(10)
     */
    @Column(name = "parm_end_date_1")
    @JsonProperty("PARM_END_DATE_1")
    private String parmEndDate1;

    /**
     * Original: PARM-START-DATE-2 X(10) (line 118)
     * PIC clause: X(10)
     */
    @Column(name = "parm_start_date_2")
    @JsonProperty("PARM_START_DATE_2")
    private String parmStartDate2;

    /**
     * Original: PARM-END-DATE-2 X(10) (line 120)
     * PIC clause: X(10)
     */
    @Column(name = "parm_end_date_2")
    @JsonProperty("PARM_END_DATE_2")
    private String parmEndDate2;

    /**
     * Original: JOB-LINES 1000 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines")
    @JsonProperty("JOB_LINES")
    private String jobLines;

    /**
     * Original: JOB-LINES 1000 occurrence 2 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_2")
    @JsonProperty("JOB_LINES_2")
    private String jobLines2;

    /**
     * Original: JOB-LINES 1000 occurrence 3 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_3")
    @JsonProperty("JOB_LINES_3")
    private String jobLines3;

    /**
     * Original: JOB-LINES 1000 occurrence 4 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_4")
    @JsonProperty("JOB_LINES_4")
    private String jobLines4;

    /**
     * Original: JOB-LINES 1000 occurrence 5 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_5")
    @JsonProperty("JOB_LINES_5")
    private String jobLines5;

    /**
     * Original: JOB-LINES 1000 occurrence 6 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_6")
    @JsonProperty("JOB_LINES_6")
    private String jobLines6;

    /**
     * Original: JOB-LINES 1000 occurrence 7 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_7")
    @JsonProperty("JOB_LINES_7")
    private String jobLines7;

    /**
     * Original: JOB-LINES 1000 occurrence 8 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_8")
    @JsonProperty("JOB_LINES_8")
    private String jobLines8;

    /**
     * Original: JOB-LINES 1000 occurrence 9 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_9")
    @JsonProperty("JOB_LINES_9")
    private String jobLines9;

    /**
     * Original: JOB-LINES 1000 occurrence 10 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_10")
    @JsonProperty("JOB_LINES_10")
    private String jobLines10;

    /**
     * Original: JOB-LINES 1000 occurrence 11 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_11")
    @JsonProperty("JOB_LINES_11")
    private String jobLines11;

    /**
     * Original: JOB-LINES 1000 occurrence 12 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_12")
    @JsonProperty("JOB_LINES_12")
    private String jobLines12;

    /**
     * Original: JOB-LINES 1000 occurrence 13 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_13")
    @JsonProperty("JOB_LINES_13")
    private String jobLines13;

    /**
     * Original: JOB-LINES 1000 occurrence 14 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_14")
    @JsonProperty("JOB_LINES_14")
    private String jobLines14;

    /**
     * Original: JOB-LINES 1000 occurrence 15 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_15")
    @JsonProperty("JOB_LINES_15")
    private String jobLines15;

    /**
     * Original: JOB-LINES 1000 occurrence 16 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_16")
    @JsonProperty("JOB_LINES_16")
    private String jobLines16;

    /**
     * Original: JOB-LINES 1000 occurrence 17 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_17")
    @JsonProperty("JOB_LINES_17")
    private String jobLines17;

    /**
     * Original: JOB-LINES 1000 occurrence 18 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_18")
    @JsonProperty("JOB_LINES_18")
    private String jobLines18;

    /**
     * Original: JOB-LINES 1000 occurrence 19 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_19")
    @JsonProperty("JOB_LINES_19")
    private String jobLines19;

    /**
     * Original: JOB-LINES 1000 occurrence 20 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_20")
    @JsonProperty("JOB_LINES_20")
    private String jobLines20;

    /**
     * Original: JOB-LINES 1000 occurrence 21 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_21")
    @JsonProperty("JOB_LINES_21")
    private String jobLines21;

    /**
     * Original: JOB-LINES 1000 occurrence 22 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_22")
    @JsonProperty("JOB_LINES_22")
    private String jobLines22;

    /**
     * Original: JOB-LINES 1000 occurrence 23 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_23")
    @JsonProperty("JOB_LINES_23")
    private String jobLines23;

    /**
     * Original: JOB-LINES 1000 occurrence 24 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_24")
    @JsonProperty("JOB_LINES_24")
    private String jobLines24;

    /**
     * Original: JOB-LINES 1000 occurrence 25 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_25")
    @JsonProperty("JOB_LINES_25")
    private String jobLines25;

    /**
     * Original: JOB-LINES 1000 occurrence 26 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_26")
    @JsonProperty("JOB_LINES_26")
    private String jobLines26;

    /**
     * Original: JOB-LINES 1000 occurrence 27 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_27")
    @JsonProperty("JOB_LINES_27")
    private String jobLines27;

    /**
     * Original: JOB-LINES 1000 occurrence 28 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_28")
    @JsonProperty("JOB_LINES_28")
    private String jobLines28;

    /**
     * Original: JOB-LINES 1000 occurrence 29 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_29")
    @JsonProperty("JOB_LINES_29")
    private String jobLines29;

    /**
     * Original: JOB-LINES 1000 occurrence 30 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_30")
    @JsonProperty("JOB_LINES_30")
    private String jobLines30;

    /**
     * Original: JOB-LINES 1000 occurrence 31 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_31")
    @JsonProperty("JOB_LINES_31")
    private String jobLines31;

    /**
     * Original: JOB-LINES 1000 occurrence 32 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_32")
    @JsonProperty("JOB_LINES_32")
    private String jobLines32;

    /**
     * Original: JOB-LINES 1000 occurrence 33 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_33")
    @JsonProperty("JOB_LINES_33")
    private String jobLines33;

    /**
     * Original: JOB-LINES 1000 occurrence 34 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_34")
    @JsonProperty("JOB_LINES_34")
    private String jobLines34;

    /**
     * Original: JOB-LINES 1000 occurrence 35 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_35")
    @JsonProperty("JOB_LINES_35")
    private String jobLines35;

    /**
     * Original: JOB-LINES 1000 occurrence 36 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_36")
    @JsonProperty("JOB_LINES_36")
    private String jobLines36;

    /**
     * Original: JOB-LINES 1000 occurrence 37 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_37")
    @JsonProperty("JOB_LINES_37")
    private String jobLines37;

    /**
     * Original: JOB-LINES 1000 occurrence 38 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_38")
    @JsonProperty("JOB_LINES_38")
    private String jobLines38;

    /**
     * Original: JOB-LINES 1000 occurrence 39 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_39")
    @JsonProperty("JOB_LINES_39")
    private String jobLines39;

    /**
     * Original: JOB-LINES 1000 occurrence 40 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_40")
    @JsonProperty("JOB_LINES_40")
    private String jobLines40;

    /**
     * Original: JOB-LINES 1000 occurrence 41 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_41")
    @JsonProperty("JOB_LINES_41")
    private String jobLines41;

    /**
     * Original: JOB-LINES 1000 occurrence 42 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_42")
    @JsonProperty("JOB_LINES_42")
    private String jobLines42;

    /**
     * Original: JOB-LINES 1000 occurrence 43 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_43")
    @JsonProperty("JOB_LINES_43")
    private String jobLines43;

    /**
     * Original: JOB-LINES 1000 occurrence 44 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_44")
    @JsonProperty("JOB_LINES_44")
    private String jobLines44;

    /**
     * Original: JOB-LINES 1000 occurrence 45 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_45")
    @JsonProperty("JOB_LINES_45")
    private String jobLines45;

    /**
     * Original: JOB-LINES 1000 occurrence 46 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_46")
    @JsonProperty("JOB_LINES_46")
    private String jobLines46;

    /**
     * Original: JOB-LINES 1000 occurrence 47 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_47")
    @JsonProperty("JOB_LINES_47")
    private String jobLines47;

    /**
     * Original: JOB-LINES 1000 occurrence 48 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_48")
    @JsonProperty("JOB_LINES_48")
    private String jobLines48;

    /**
     * Original: JOB-LINES 1000 occurrence 49 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_49")
    @JsonProperty("JOB_LINES_49")
    private String jobLines49;

    /**
     * Original: JOB-LINES 1000 occurrence 50 (line 127)
     * PIC clause: 1000
     */
    @Column(name = "job_lines_50")
    @JsonProperty("JOB_LINES_50")
    private String jobLines50;

    /**
     * Original: CSUTLDTC-DATE X(10) (line 130)
     * PIC clause: X(10)
     */
    @Column(name = "csutldtc_date")
    @JsonProperty("CSUTLDTC_DATE")
    private String csutldtcDate;

    /**
     * Original: CSUTLDTC-DATE-FORMAT X(10) (line 131)
     * PIC clause: X(10)
     */
    @Column(name = "csutldtc_date_format")
    @JsonProperty("CSUTLDTC_DATE_FORMAT")
    private String csutldtcDateFormat;

    /**
     * Original: CSUTLDTC-RESULT-SEV-CD X(04) (line 133)
     * PIC clause: X(04)
     */
    @Column(name = "csutldtc_result_sev_cd")
    @JsonProperty("CSUTLDTC_RESULT_SEV_CD")
    private String csutldtcResultSevCd;

    /**
     * Original: CSUTLDTC-RESULT-MSG-NUM X(04) (line 135)
     * PIC clause: X(04)
     */
    @Column(name = "csutldtc_result_msg_num")
    @JsonProperty("CSUTLDTC_RESULT_MSG_NUM")
    private String csutldtcResultMsgNum;

    /**
     * Original: CSUTLDTC-RESULT-MSG X(61) (line 136)
     * PIC clause: X(61)
     */
    @Column(name = "csutldtc_result_msg")
    @JsonProperty("CSUTLDTC_RESULT_MSG")
    private String csutldtcResultMsg;

    /**
     * Original: LK-COMMAREA X(01) (line 156)
     * PIC clause: X(01)
     */
    @Column(name = "lk_commarea")
    @JsonProperty("LK_COMMAREA")
    private String lkCommarea;

}
