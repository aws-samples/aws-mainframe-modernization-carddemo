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
 * Modernized JPA Entity generated from Copybook: CBTRN02C
 * @citation cpy/CBTRN02C.cpy
 * 68 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cbtrn02c")
public class Cbtrn02c implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: FD-TRAN-ID X(16) (line 68)
     * PIC clause: X(16)
     */
    @Id
    @Column(name = "fd_tran_id", nullable = false)
    @JsonProperty("FD_TRAN_ID")
    private String fdTranId;

    /**
     * Original: FD-CUST-DATA X(334) (line 69)
     * PIC clause: X(334)
     */
    @Column(name = "fd_cust_data")
    @JsonProperty("FD_CUST_DATA")
    private String fdCustData;

    /**
     * Original: FD-TRANS-ID X(16) (line 73)
     * PIC clause: X(16)
     */
    @Column(name = "fd_trans_id")
    @JsonProperty("FD_TRANS_ID")
    private String fdTransId;

    /**
     * Original: FD-ACCT-DATA X(334) (line 74)
     * PIC clause: X(334)
     */
    @Column(name = "fd_acct_data")
    @JsonProperty("FD_ACCT_DATA")
    private String fdAcctData;

    /**
     * Original: FD-XREF-CARD-NUM X(16) (line 78)
     * PIC clause: X(16)
     */
    @Column(name = "fd_xref_card_num")
    @JsonProperty("FD_XREF_CARD_NUM")
    private String fdXrefCardNum;

    /**
     * Original: FD-XREF-DATA X(34) (line 79)
     * PIC clause: X(34)
     */
    @Column(name = "fd_xref_data")
    @JsonProperty("FD_XREF_DATA")
    private String fdXrefData;

    /**
     * Original: FD-REJECT-RECORD X(350) (line 83)
     * PIC clause: X(350)
     */
    @Column(name = "fd_reject_record")
    @JsonProperty("FD_REJECT_RECORD")
    private String fdRejectRecord;

    /**
     * Original: FD-VALIDATION-TRAILER X(80) (line 84)
     * PIC clause: X(80)
     */
    @Column(name = "fd_validation_trailer")
    @JsonProperty("FD_VALIDATION_TRAILER")
    private String fdValidationTrailer;

    /**
     * Original: FD-ACCT-ID 9(11) (line 88)
     * PIC clause: 9(11)
     */
    @Column(name = "fd_acct_id")
    @JsonProperty("FD_ACCT_ID")
    private Long fdAcctId;

    /**
     * Original: FD-ACCT-DATA X(289) (line 89)
     * PIC clause: X(289)
     */
    @Column(name = "fd_acct_data2")
    @JsonProperty("FD_ACCT_DATA2")
    private String fdAcctData2;

    /**
     * Original: FD-TRANCAT-ACCT-ID 9(11) (line 94)
     * PIC clause: 9(11)
     */
    @Column(name = "fd_trancat_acct_id")
    @JsonProperty("FD_TRANCAT_ACCT_ID")
    private Long fdTrancatAcctId;

    /**
     * Original: FD-TRANCAT-TYPE-CD X(02) (line 95)
     * PIC clause: X(02)
     */
    @Column(name = "fd_trancat_type_cd")
    @JsonProperty("FD_TRANCAT_TYPE_CD")
    private String fdTrancatTypeCd;

    /**
     * Original: FD-TRANCAT-CD 9(04) (line 96)
     * PIC clause: 9(04)
     */
    @Column(name = "fd_trancat_cd")
    @JsonProperty("FD_TRANCAT_CD")
    private Integer fdTrancatCd;

    /**
     * Original: FD-FD-TRAN-CAT-DATA X(33) (line 97)
     * PIC clause: X(33)
     */
    @Column(name = "fd_fd_tran_cat_data")
    @JsonProperty("FD_FD_TRAN_CAT_DATA")
    private String fdFdTranCatData;

    /**
     * Original: DALYTRAN-STAT1 X (line 104)
     * PIC clause: X
     */
    @Column(name = "dalytran_stat1")
    @JsonProperty("DALYTRAN_STAT1")
    private String dalytranStat1;

    /**
     * Original: DALYTRAN-STAT2 X (line 105)
     * PIC clause: X
     */
    @Column(name = "dalytran_stat2")
    @JsonProperty("DALYTRAN_STAT2")
    private String dalytranStat2;

    /**
     * Original: TRANFILE-STAT1 X (line 109)
     * PIC clause: X
     */
    @Column(name = "tranfile_stat1")
    @JsonProperty("TRANFILE_STAT1")
    private String tranfileStat1;

    /**
     * Original: TRANFILE-STAT2 X (line 110)
     * PIC clause: X
     */
    @Column(name = "tranfile_stat2")
    @JsonProperty("TRANFILE_STAT2")
    private String tranfileStat2;

    /**
     * Original: XREFFILE-STAT1 X (line 114)
     * PIC clause: X
     */
    @Column(name = "xreffile_stat1")
    @JsonProperty("XREFFILE_STAT1")
    private String xreffileStat1;

    /**
     * Original: XREFFILE-STAT2 X (line 115)
     * PIC clause: X
     */
    @Column(name = "xreffile_stat2")
    @JsonProperty("XREFFILE_STAT2")
    private String xreffileStat2;

    /**
     * Original: DALYREJS-STAT1 X (line 118)
     * PIC clause: X
     */
    @Column(name = "dalyrejs_stat1")
    @JsonProperty("DALYREJS_STAT1")
    private String dalyrejsStat1;

    /**
     * Original: DALYREJS-STAT2 X (line 119)
     * PIC clause: X
     */
    @Column(name = "dalyrejs_stat2")
    @JsonProperty("DALYREJS_STAT2")
    private String dalyrejsStat2;

    /**
     * Original: ACCTFILE-STAT1 X (line 123)
     * PIC clause: X
     */
    @Column(name = "acctfile_stat1")
    @JsonProperty("ACCTFILE_STAT1")
    private String acctfileStat1;

    /**
     * Original: ACCTFILE-STAT2 X (line 124)
     * PIC clause: X
     */
    @Column(name = "acctfile_stat2")
    @JsonProperty("ACCTFILE_STAT2")
    private String acctfileStat2;

    /**
     * Original: TCATBALF-STAT1 X (line 128)
     * PIC clause: X
     */
    @Column(name = "tcatbalf_stat1")
    @JsonProperty("TCATBALF_STAT1")
    private String tcatbalfStat1;

    /**
     * Original: TCATBALF-STAT2 X (line 129)
     * PIC clause: X
     */
    @Column(name = "tcatbalf_stat2")
    @JsonProperty("TCATBALF_STAT2")
    private String tcatbalfStat2;

    /**
     * Original: IO-STAT1 X (line 132)
     * PIC clause: X
     */
    @Column(name = "io_stat1")
    @JsonProperty("IO_STAT1")
    private String ioStat1;

    /**
     * Original: IO-STAT2 X (line 133)
     * PIC clause: X
     */
    @Column(name = "io_stat2")
    @JsonProperty("IO_STAT2")
    private String ioStat2;

    /**
     * Original: TWO-BYTES-BINARY 9(4) (line 134)
     * PIC clause: 9(4)
     */
    @Column(name = "two_bytes_binary")
    @JsonProperty("TWO_BYTES_BINARY")
    private Integer twoBytesBinary;

    /**
     * Original: TWO-BYTES-LEFT X (line 136)
     * PIC clause: X
     */
    @Column(name = "two_bytes_left")
    @JsonProperty("TWO_BYTES_LEFT")
    private String twoBytesLeft;

    /**
     * Original: TWO-BYTES-RIGHT X (line 137)
     * PIC clause: X
     */
    @Column(name = "two_bytes_right")
    @JsonProperty("TWO_BYTES_RIGHT")
    private String twoBytesRight;

    /**
     * Original: IO-STATUS-0401 9 (line 139)
     * PIC clause: 9
     */
    @Column(name = "io_status_0401")
    @JsonProperty("IO_STATUS_0401")
    private Integer ioStatus0401;

    /**
     * Original: IO-STATUS-0403 999 (line 140)
     * PIC clause: 999
     */
    @Column(name = "io_status_0403")
    @JsonProperty("IO_STATUS_0403")
    private Integer ioStatus0403;

    /**
     * Original: APPL-RESULT S9(9) (line 142)
     * PIC clause: S9(9)
     */
    @Column(name = "appl_result")
    @JsonProperty("APPL_RESULT")
    private Integer applResult;

    /**
     * Original: END-OF-FILE X(01) (line 146)
     * PIC clause: X(01)
     */
    @Column(name = "end_of_file")
    @JsonProperty("END_OF_FILE")
    private String endOfFile;

    /**
     * Original: ABCODE S9(9) (line 147)
     * PIC clause: S9(9)
     */
    @Column(name = "abcode")
    @JsonProperty("ABCODE")
    private Integer abcode;

    /**
     * Original: TIMING S9(9) (line 148)
     * PIC clause: S9(9)
     */
    @Column(name = "timing")
    @JsonProperty("TIMING")
    private Integer timing;

    /**
     * Original: COB-YYYY X(04) (line 151)
     * PIC clause: X(04)
     */
    @Column(name = "cob_yyyy")
    @JsonProperty("COB_YYYY")
    private String cobYyyy;

    /**
     * Original: COB-MM X(02) (line 152)
     * PIC clause: X(02)
     */
    @Column(name = "cob_mm")
    @JsonProperty("COB_MM")
    private String cobMm;

    /**
     * Original: COB-DD X(02) (line 153)
     * PIC clause: X(02)
     */
    @Column(name = "cob_dd")
    @JsonProperty("COB_DD")
    private String cobDd;

    /**
     * Original: COB-HH X(02) (line 154)
     * PIC clause: X(02)
     */
    @Column(name = "cob_hh")
    @JsonProperty("COB_HH")
    private String cobHh;

    /**
     * Original: COB-MIN X(02) (line 155)
     * PIC clause: X(02)
     */
    @Column(name = "cob_min")
    @JsonProperty("COB_MIN")
    private String cobMin;

    /**
     * Original: COB-SS X(02) (line 156)
     * PIC clause: X(02)
     */
    @Column(name = "cob_ss")
    @JsonProperty("COB_SS")
    private String cobSs;

    /**
     * Original: COB-MIL X(02) (line 157)
     * PIC clause: X(02)
     */
    @Column(name = "cob_mil")
    @JsonProperty("COB_MIL")
    private String cobMil;

    /**
     * Original: COB-REST X(05) (line 158)
     * PIC clause: X(05)
     */
    @Column(name = "cob_rest")
    @JsonProperty("COB_REST")
    private String cobRest;

    /**
     * Original: DB2-FORMAT-TS X(26) (line 159)
     * PIC clause: X(26)
     */
    @Column(name = "db2_format_ts")
    @JsonProperty("DB2_FORMAT_TS")
    private String db2FormatTs;

    /**
     * Original: DB2-YYYY X(004) (line 161)
     * PIC clause: X(004)
     */
    @Column(name = "db2_yyyy")
    @JsonProperty("DB2_YYYY")
    private String db2Yyyy;

    /**
     * Original: DB2-STREEP-1 X (line 162)
     * PIC clause: X
     */
    @Column(name = "db2_streep_1")
    @JsonProperty("DB2_STREEP_1")
    private String db2Streep1;

    /**
     * Original: DB2-MM X(002) (line 163)
     * PIC clause: X(002)
     */
    @Column(name = "db2_mm")
    @JsonProperty("DB2_MM")
    private String db2Mm;

    /**
     * Original: DB2-STREEP-2 X (line 164)
     * PIC clause: X
     */
    @Column(name = "db2_streep_2")
    @JsonProperty("DB2_STREEP_2")
    private String db2Streep2;

    /**
     * Original: DB2-DD X(002) (line 165)
     * PIC clause: X(002)
     */
    @Column(name = "db2_dd")
    @JsonProperty("DB2_DD")
    private String db2Dd;

    /**
     * Original: DB2-STREEP-3 X (line 166)
     * PIC clause: X
     */
    @Column(name = "db2_streep_3")
    @JsonProperty("DB2_STREEP_3")
    private String db2Streep3;

    /**
     * Original: DB2-HH X(002) (line 167)
     * PIC clause: X(002)
     */
    @Column(name = "db2_hh")
    @JsonProperty("DB2_HH")
    private String db2Hh;

    /**
     * Original: DB2-DOT-1 X (line 168)
     * PIC clause: X
     */
    @Column(name = "db2_dot_1")
    @JsonProperty("DB2_DOT_1")
    private String db2Dot1;

    /**
     * Original: DB2-MIN X(002) (line 169)
     * PIC clause: X(002)
     */
    @Column(name = "db2_min")
    @JsonProperty("DB2_MIN")
    private String db2Min;

    /**
     * Original: DB2-DOT-2 X (line 170)
     * PIC clause: X
     */
    @Column(name = "db2_dot_2")
    @JsonProperty("DB2_DOT_2")
    private String db2Dot2;

    /**
     * Original: DB2-SS X(002) (line 171)
     * PIC clause: X(002)
     */
    @Column(name = "db2_ss")
    @JsonProperty("DB2_SS")
    private String db2Ss;

    /**
     * Original: DB2-DOT-3 X (line 172)
     * PIC clause: X
     */
    @Column(name = "db2_dot_3")
    @JsonProperty("DB2_DOT_3")
    private String db2Dot3;

    /**
     * Original: DB2-MIL 9(002) (line 173)
     * PIC clause: 9(002)
     */
    @Column(name = "db2_mil")
    @JsonProperty("DB2_MIL")
    private Integer db2Mil;

    /**
     * Original: DB2-REST X(04) (line 174)
     * PIC clause: X(04)
     */
    @Column(name = "db2_rest")
    @JsonProperty("DB2_REST")
    private String db2Rest;

    /**
     * Original: REJECT-TRAN-DATA X(350) (line 177)
     * PIC clause: X(350)
     */
    @Column(name = "reject_tran_data")
    @JsonProperty("REJECT_TRAN_DATA")
    private String rejectTranData;

    /**
     * Original: VALIDATION-TRAILER X(80) (line 178)
     * PIC clause: X(80)
     */
    @Column(name = "validation_trailer")
    @JsonProperty("VALIDATION_TRAILER")
    private String validationTrailer;

    /**
     * Original: WS-VALIDATION-FAIL-REASON 9(04) (line 181)
     * PIC clause: 9(04)
     */
    @Column(name = "ws_validation_fail_reason")
    @JsonProperty("WS_VALIDATION_FAIL_REASON")
    private Integer wsValidationFailReason;

    /**
     * Original: WS-VALIDATION-FAIL-REASON-DESC X(76) (line 182)
     * PIC clause: X(76)
     */
    @Column(name = "ws_validation_fail_reason_desc")
    @JsonProperty("WS_VALIDATION_FAIL_REASON_DESC")
    private String wsValidationFailReasonDesc;

    /**
     * Original: WS-TRANSACTION-COUNT 9(09) (line 185)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_transaction_count")
    @JsonProperty("WS_TRANSACTION_COUNT")
    private Integer wsTransactionCount;

    /**
     * Original: WS-REJECT-COUNT 9(09) (line 186)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_reject_count")
    @JsonProperty("WS_REJECT_COUNT")
    private Integer wsRejectCount;

    /**
     * Original: WS-TEMP-BAL S9(09)V99 (line 187)
     * PIC clause: S9(09)V99
     */
    @Column(name = "ws_temp_bal")
    @JsonProperty("WS_TEMP_BAL")
    private BigDecimal wsTempBal;

    /**
     * Original: WS-CREATE-TRANCAT-REC X(01) (line 190)
     * PIC clause: X(01)
     */
    @Column(name = "ws_create_trancat_rec")
    @JsonProperty("WS_CREATE_TRANCAT_REC")
    private String wsCreateTrancatRec;

}
