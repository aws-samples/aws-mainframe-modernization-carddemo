package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: CBPAUP0C
 * @citation cpy/CBPAUP0C.cpy
 * 32 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cbpaup0c")
public class Cbpaup0c implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: WS-PGMNAME X(08) (line 42)
     * PIC clause: X(08)
     */
    @Column(name = "ws_pgmname")
    @JsonProperty("WS_PGMNAME")
    private String wsPgmname;

    /**
     * Original: CURRENT-DATE 9(06) (line 43)
     * PIC clause: 9(06)
     */
    @Column(name = "current_date")
    @JsonProperty("CURRENT_DATE")
    private Integer currentDate;

    /**
     * Original: CURRENT-YYDDD 9(05) (line 44)
     * PIC clause: 9(05)
     */
    @Column(name = "current_yyddd")
    @JsonProperty("CURRENT_YYDDD")
    private Integer currentYyddd;

    /**
     * Original: WS-AUTH-DATE 9(05) (line 45)
     * PIC clause: 9(05)
     */
    @Column(name = "ws_auth_date")
    @JsonProperty("WS_AUTH_DATE")
    private Integer wsAuthDate;

    /**
     * Original: WS-EXPIRY-DAYS S9(4) (line 46)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_expiry_days")
    @JsonProperty("WS_EXPIRY_DAYS")
    private Integer wsExpiryDays;

    /**
     * Original: WS-DAY-DIFF S9(4) (line 47)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_day_diff")
    @JsonProperty("WS_DAY_DIFF")
    private Integer wsDayDiff;

    /**
     * Original: IDX S9(4) (line 48)
     * PIC clause: S9(4)
     */
    @Id
    @Column(name = "idx", nullable = false)
    @JsonProperty("IDX")
    private Integer idx;

    /**
     * Original: WS-CURR-APP-ID 9(11) (line 49)
     * PIC clause: 9(11)
     */
    @Column(name = "ws_curr_app_id")
    @JsonProperty("WS_CURR_APP_ID")
    private Long wsCurrAppId;

    /**
     * Original: WS-NO-CHKP 9(8) (line 51)
     * PIC clause: 9(8)
     */
    @Column(name = "ws_no_chkp")
    @JsonProperty("WS_NO_CHKP")
    private Integer wsNoChkp;

    /**
     * Original: WS-AUTH-SMRY-PROC-CNT 9(8) (line 52)
     * PIC clause: 9(8)
     */
    @Column(name = "ws_auth_smry_proc_cnt")
    @JsonProperty("WS_AUTH_SMRY_PROC_CNT")
    private Integer wsAuthSmryProcCnt;

    /**
     * Original: WS-TOT-REC-WRITTEN S9(8) (line 53)
     * PIC clause: S9(8)
     */
    @Column(name = "ws_tot_rec_written")
    @JsonProperty("WS_TOT_REC_WRITTEN")
    private Integer wsTotRecWritten;

    /**
     * Original: WS-NO-SUMRY-READ S9(8) (line 54)
     * PIC clause: S9(8)
     */
    @Column(name = "ws_no_sumry_read")
    @JsonProperty("WS_NO_SUMRY_READ")
    private Integer wsNoSumryRead;

    /**
     * Original: WS-NO-SUMRY-DELETED S9(8) (line 55)
     * PIC clause: S9(8)
     */
    @Column(name = "ws_no_sumry_deleted")
    @JsonProperty("WS_NO_SUMRY_DELETED")
    private Integer wsNoSumryDeleted;

    /**
     * Original: WS-NO-DTL-READ S9(8) (line 56)
     * PIC clause: S9(8)
     */
    @Column(name = "ws_no_dtl_read")
    @JsonProperty("WS_NO_DTL_READ")
    private Integer wsNoDtlRead;

    /**
     * Original: WS-NO-DTL-DELETED S9(8) (line 57)
     * PIC clause: S9(8)
     */
    @Column(name = "ws_no_dtl_deleted")
    @JsonProperty("WS_NO_DTL_DELETED")
    private Integer wsNoDtlDeleted;

    /**
     * Original: WS-ERR-FLG X(01) (line 59)
     * PIC clause: X(01)
     */
    @Column(name = "ws_err_flg")
    @JsonProperty("WS_ERR_FLG")
    private String wsErrFlg;

    /**
     * Original: WS-END-OF-AUTHDB-FLAG X(01) (line 62)
     * PIC clause: X(01)
     */
    @Column(name = "ws_end_of_authdb_flag")
    @JsonProperty("WS_END_OF_AUTHDB_FLAG")
    private String wsEndOfAuthdbFlag;

    /**
     * Original: WS-MORE-AUTHS-FLAG X(01) (line 65)
     * PIC clause: X(01)
     */
    @Column(name = "ws_more_auths_flag")
    @JsonProperty("WS_MORE_AUTHS_FLAG")
    private String wsMoreAuthsFlag;

    /**
     * Original: WS-QUALIFY-DELETE-FLAG X(01) (line 68)
     * PIC clause: X(01)
     */
    @Column(name = "ws_qualify_delete_flag")
    @JsonProperty("WS_QUALIFY_DELETE_FLAG")
    private String wsQualifyDeleteFlag;

    /**
     * Original: WS-INFILE-STATUS X(02) (line 71)
     * PIC clause: X(02)
     */
    @Column(name = "ws_infile_status")
    @JsonProperty("WS_INFILE_STATUS")
    private String wsInfileStatus;

    /**
     * Original: WS-CUSTID-STATUS X(02) (line 72)
     * PIC clause: X(02)
     */
    @Column(name = "ws_custid_status")
    @JsonProperty("WS_CUSTID_STATUS")
    private String wsCustidStatus;

    /**
     * Original: WK-CHKPT-ID-CTR 9(04) (line 77)
     * PIC clause: 9(04)
     */
    @Column(name = "wk_chkpt_id_ctr")
    @JsonProperty("WK_CHKPT_ID_CTR")
    private Integer wkChkptIdCtr;

    /**
     * Original: PSB-NAME X(8) (line 80)
     * PIC clause: X(8)
     */
    @Column(name = "psb_name")
    @JsonProperty("PSB_NAME")
    private String psbName;

    /**
     * Original: PAUT-PCB-NUM S9(4) (line 82)
     * PIC clause: S9(4)
     */
    @Column(name = "paut_pcb_num")
    @JsonProperty("PAUT_PCB_NUM")
    private Integer pautPcbNum;

    /**
     * Original: IMS-RETURN-CODE X(02) (line 83)
     * PIC clause: X(02)
     */
    @Column(name = "ims_return_code")
    @JsonProperty("IMS_RETURN_CODE")
    private String imsReturnCode;

    /**
     * Original: WS-IMS-PSB-SCHD-FLG X(1) (line 93)
     * PIC clause: X(1)
     */
    @Column(name = "ws_ims_psb_schd_flg")
    @JsonProperty("WS_IMS_PSB_SCHD_FLG")
    private String wsImsPsbSchdFlg;

    /**
     * Original: P-EXPIRY-DAYS 9(02) (line 99)
     * PIC clause: 9(02)
     */
    @Column(name = "p_expiry_days")
    @JsonProperty("P_EXPIRY_DAYS")
    private Integer pExpiryDays;

    /**
     * Original: P-CHKP-FREQ X(05) (line 101)
     * PIC clause: X(05)
     */
    @Column(name = "p_chkp_freq")
    @JsonProperty("P_CHKP_FREQ")
    private String pChkpFreq;

    /**
     * Original: P-CHKP-DIS-FREQ X(05) (line 103)
     * PIC clause: X(05)
     */
    @Column(name = "p_chkp_dis_freq")
    @JsonProperty("P_CHKP_DIS_FREQ")
    private String pChkpDisFreq;

    /**
     * Original: P-DEBUG-FLAG X(01) (line 105)
     * PIC clause: X(01)
     */
    @Column(name = "p_debug_flag")
    @JsonProperty("P_DEBUG_FLAG")
    private String pDebugFlag;

    /**
     * Original: IO-PCB-MASK X (line 128)
     * PIC clause: X
     */
    @Column(name = "io_pcb_mask")
    @JsonProperty("IO_PCB_MASK")
    private String ioPcbMask;

    /**
     * Original: PGM-PCB-MASK X (line 129)
     * PIC clause: X
     */
    @Column(name = "pgm_pcb_mask")
    @JsonProperty("PGM_PCB_MASK")
    private String pgmPcbMask;

}
