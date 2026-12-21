package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: PAUDBLOD
 * @citation cpy/PAUDBLOD.cpy
 * 41 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "paudblod")
public class Paudblod implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: INFIL1-REC X(100) (line 44)
     * PIC clause: X(100)
     */
    @Column(name = "infil1_rec")
    @JsonProperty("INFIL1_REC")
    private String infil1Rec;

    /**
     * Original: ROOT-SEG-KEY S9(11) (line 47)
     * PIC clause: S9(11)
     */
    @Id
    @Column(name = "root_seg_key", nullable = false)
    @JsonProperty("ROOT_SEG_KEY")
    private Long rootSegKey;

    /**
     * Original: CHILD-SEG-REC X(200) (line 48)
     * PIC clause: X(200)
     */
    @Column(name = "child_seg_rec")
    @JsonProperty("CHILD_SEG_REC")
    private String childSegRec;

    /**
     * Original: WS-PGMNAME X(08) (line 54)
     * PIC clause: X(08)
     */
    @Column(name = "ws_pgmname")
    @JsonProperty("WS_PGMNAME")
    private String wsPgmname;

    /**
     * Original: CURRENT-DATE 9(06) (line 55)
     * PIC clause: 9(06)
     */
    @Column(name = "current_date")
    @JsonProperty("CURRENT_DATE")
    private Integer currentDate;

    /**
     * Original: CURRENT-YYDDD 9(05) (line 56)
     * PIC clause: 9(05)
     */
    @Column(name = "current_yyddd")
    @JsonProperty("CURRENT_YYDDD")
    private Integer currentYyddd;

    /**
     * Original: WS-AUTH-DATE 9(05) (line 57)
     * PIC clause: 9(05)
     */
    @Column(name = "ws_auth_date")
    @JsonProperty("WS_AUTH_DATE")
    private Integer wsAuthDate;

    /**
     * Original: WS-EXPIRY-DAYS S9(4) (line 58)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_expiry_days")
    @JsonProperty("WS_EXPIRY_DAYS")
    private Integer wsExpiryDays;

    /**
     * Original: WS-DAY-DIFF S9(4) (line 59)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_day_diff")
    @JsonProperty("WS_DAY_DIFF")
    private Integer wsDayDiff;

    /**
     * Original: IDX S9(4) (line 60)
     * PIC clause: S9(4)
     */
    @Column(name = "idx")
    @JsonProperty("IDX")
    private Integer idx;

    /**
     * Original: WS-CURR-APP-ID 9(11) (line 61)
     * PIC clause: 9(11)
     */
    @Column(name = "ws_curr_app_id")
    @JsonProperty("WS_CURR_APP_ID")
    private Long wsCurrAppId;

    /**
     * Original: WS-NO-CHKP 9(8) (line 63)
     * PIC clause: 9(8)
     */
    @Column(name = "ws_no_chkp")
    @JsonProperty("WS_NO_CHKP")
    private Integer wsNoChkp;

    /**
     * Original: WS-AUTH-SMRY-PROC-CNT 9(8) (line 64)
     * PIC clause: 9(8)
     */
    @Column(name = "ws_auth_smry_proc_cnt")
    @JsonProperty("WS_AUTH_SMRY_PROC_CNT")
    private Integer wsAuthSmryProcCnt;

    /**
     * Original: WS-TOT-REC-WRITTEN S9(8) (line 65)
     * PIC clause: S9(8)
     */
    @Column(name = "ws_tot_rec_written")
    @JsonProperty("WS_TOT_REC_WRITTEN")
    private Integer wsTotRecWritten;

    /**
     * Original: WS-NO-SUMRY-READ S9(8) (line 66)
     * PIC clause: S9(8)
     */
    @Column(name = "ws_no_sumry_read")
    @JsonProperty("WS_NO_SUMRY_READ")
    private Integer wsNoSumryRead;

    /**
     * Original: WS-NO-SUMRY-DELETED S9(8) (line 67)
     * PIC clause: S9(8)
     */
    @Column(name = "ws_no_sumry_deleted")
    @JsonProperty("WS_NO_SUMRY_DELETED")
    private Integer wsNoSumryDeleted;

    /**
     * Original: WS-NO-DTL-READ S9(8) (line 68)
     * PIC clause: S9(8)
     */
    @Column(name = "ws_no_dtl_read")
    @JsonProperty("WS_NO_DTL_READ")
    private Integer wsNoDtlRead;

    /**
     * Original: WS-NO-DTL-DELETED S9(8) (line 69)
     * PIC clause: S9(8)
     */
    @Column(name = "ws_no_dtl_deleted")
    @JsonProperty("WS_NO_DTL_DELETED")
    private Integer wsNoDtlDeleted;

    /**
     * Original: WS-ERR-FLG X(01) (line 71)
     * PIC clause: X(01)
     */
    @Column(name = "ws_err_flg")
    @JsonProperty("WS_ERR_FLG")
    private String wsErrFlg;

    /**
     * Original: WS-END-OF-AUTHDB-FLAG X(01) (line 74)
     * PIC clause: X(01)
     */
    @Column(name = "ws_end_of_authdb_flag")
    @JsonProperty("WS_END_OF_AUTHDB_FLAG")
    private String wsEndOfAuthdbFlag;

    /**
     * Original: WS-MORE-AUTHS-FLAG X(01) (line 77)
     * PIC clause: X(01)
     */
    @Column(name = "ws_more_auths_flag")
    @JsonProperty("WS_MORE_AUTHS_FLAG")
    private String wsMoreAuthsFlag;

    /**
     * Original: WS-END-OF-INFILE1 X(01) (line 80)
     * PIC clause: X(01)
     */
    @Column(name = "ws_end_of_infile1")
    @JsonProperty("WS_END_OF_INFILE1")
    private String wsEndOfInfile1;

    /**
     * Original: WS-END-OF-INFILE2 X(01) (line 81)
     * PIC clause: X(01)
     */
    @Column(name = "ws_end_of_infile2")
    @JsonProperty("WS_END_OF_INFILE2")
    private String wsEndOfInfile2;

    /**
     * Original: WS-INFILE-STATUS X(02) (line 82)
     * PIC clause: X(02)
     */
    @Column(name = "ws_infile_status")
    @JsonProperty("WS_INFILE_STATUS")
    private String wsInfileStatus;

    /**
     * Original: WS-INFIL1-STATUS X(02) (line 83)
     * PIC clause: X(02)
     */
    @Column(name = "ws_infil1_status")
    @JsonProperty("WS_INFIL1_STATUS")
    private String wsInfil1Status;

    /**
     * Original: WS-INFIL2-STATUS X(02) (line 84)
     * PIC clause: X(02)
     */
    @Column(name = "ws_infil2_status")
    @JsonProperty("WS_INFIL2_STATUS")
    private String wsInfil2Status;

    /**
     * Original: END-ROOT-SEG-FILE X(01) (line 85)
     * PIC clause: X(01)
     */
    @Column(name = "end_root_seg_file")
    @JsonProperty("END_ROOT_SEG_FILE")
    private String endRootSegFile;

    /**
     * Original: END-CHILD-SEG-FILE X(01) (line 86)
     * PIC clause: X(01)
     */
    @Column(name = "end_child_seg_file")
    @JsonProperty("END_CHILD_SEG_FILE")
    private String endChildSegFile;

    /**
     * Original: WS-CUSTID-STATUS X(02) (line 87)
     * PIC clause: X(02)
     */
    @Column(name = "ws_custid_status")
    @JsonProperty("WS_CUSTID_STATUS")
    private String wsCustidStatus;

    /**
     * Original: WK-CHKPT-ID-CTR 9(04) (line 92)
     * PIC clause: 9(04)
     */
    @Column(name = "wk_chkpt_id_ctr")
    @JsonProperty("WK_CHKPT_ID_CTR")
    private Integer wkChkptIdCtr;

    /**
     * Original: IMS-RETURN-CODE X(02) (line 98)
     * PIC clause: X(02)
     */
    @Column(name = "ims_return_code")
    @JsonProperty("IMS_RETURN_CODE")
    private String imsReturnCode;

    /**
     * Original: WS-IMS-PSB-SCHD-FLG X(1) (line 108)
     * PIC clause: X(1)
     */
    @Column(name = "ws_ims_psb_schd_flg")
    @JsonProperty("WS_IMS_PSB_SCHD_FLG")
    private String wsImsPsbSchdFlg;

    /**
     * Original: QUAL-SSA-SEG-NAME X(08) (line 114)
     * PIC clause: X(08)
     */
    @Column(name = "qual_ssa_seg_name")
    @JsonProperty("QUAL_SSA_SEG_NAME")
    private String qualSsaSegName;

    /**
     * Original: QUAL-SSA-KEY-FIELD X(08) (line 116)
     * PIC clause: X(08)
     */
    @Column(name = "qual_ssa_key_field")
    @JsonProperty("QUAL_SSA_KEY_FIELD")
    private String qualSsaKeyField;

    /**
     * Original: QUAL-SSA-REL-OPER X(02) (line 117)
     * PIC clause: X(02)
     */
    @Column(name = "qual_ssa_rel_oper")
    @JsonProperty("QUAL_SSA_REL_OPER")
    private String qualSsaRelOper;

    /**
     * Original: QUAL-SSA-KEY-VALUE S9(11) (line 118)
     * PIC clause: S9(11)
     */
    @Column(name = "qual_ssa_key_value")
    @JsonProperty("QUAL_SSA_KEY_VALUE")
    private Long qualSsaKeyValue;

    /**
     * Original: P-EXPIRY-DAYS 9(02) (line 130)
     * PIC clause: 9(02)
     */
    @Column(name = "p_expiry_days")
    @JsonProperty("P_EXPIRY_DAYS")
    private Integer pExpiryDays;

    /**
     * Original: P-CHKP-FREQ X(05) (line 132)
     * PIC clause: X(05)
     */
    @Column(name = "p_chkp_freq")
    @JsonProperty("P_CHKP_FREQ")
    private String pChkpFreq;

    /**
     * Original: P-CHKP-DIS-FREQ X(05) (line 134)
     * PIC clause: X(05)
     */
    @Column(name = "p_chkp_dis_freq")
    @JsonProperty("P_CHKP_DIS_FREQ")
    private String pChkpDisFreq;

    /**
     * Original: P-DEBUG-FLAG X(01) (line 136)
     * PIC clause: X(01)
     */
    @Column(name = "p_debug_flag")
    @JsonProperty("P_DEBUG_FLAG")
    private String pDebugFlag;

    /**
     * Original: IO-PCB-MASK X(1) (line 160)
     * PIC clause: X(1)
     */
    @Column(name = "io_pcb_mask")
    @JsonProperty("IO_PCB_MASK")
    private String ioPcbMask;

}
