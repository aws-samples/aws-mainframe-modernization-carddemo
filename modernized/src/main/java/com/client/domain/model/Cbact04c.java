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
 * Modernized JPA Entity generated from Copybook: CBACT04C
 * @citation cpy/CBACT04C.cpy
 * 68 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cbact04c")
public class Cbact04c implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: FD-TRANCAT-ACCT-ID 9(11) (line 64)
     * PIC clause: 9(11)
     */
    @Id
    @Column(name = "fd_trancat_acct_id", nullable = false)
    @JsonProperty("FD_TRANCAT_ACCT_ID")
    private Long fdTrancatAcctId;

    /**
     * Original: FD-TRANCAT-TYPE-CD X(02) (line 65)
     * PIC clause: X(02)
     */
    @Column(name = "fd_trancat_type_cd")
    @JsonProperty("FD_TRANCAT_TYPE_CD")
    private String fdTrancatTypeCd;

    /**
     * Original: FD-TRANCAT-CD 9(04) (line 66)
     * PIC clause: 9(04)
     */
    @Column(name = "fd_trancat_cd")
    @JsonProperty("FD_TRANCAT_CD")
    private Integer fdTrancatCd;

    /**
     * Original: FD-FD-TRAN-CAT-DATA X(33) (line 67)
     * PIC clause: X(33)
     */
    @Column(name = "fd_fd_tran_cat_data")
    @JsonProperty("FD_FD_TRAN_CAT_DATA")
    private String fdFdTranCatData;

    /**
     * Original: FD-XREF-CARD-NUM X(16) (line 71)
     * PIC clause: X(16)
     */
    @Column(name = "fd_xref_card_num")
    @JsonProperty("FD_XREF_CARD_NUM")
    private String fdXrefCardNum;

    /**
     * Original: FD-XREF-CUST-NUM 9(09) (line 72)
     * PIC clause: 9(09)
     */
    @Column(name = "fd_xref_cust_num")
    @JsonProperty("FD_XREF_CUST_NUM")
    private Integer fdXrefCustNum;

    /**
     * Original: FD-XREF-ACCT-ID 9(11) (line 73)
     * PIC clause: 9(11)
     */
    @Column(name = "fd_xref_acct_id")
    @JsonProperty("FD_XREF_ACCT_ID")
    private Long fdXrefAcctId;

    /**
     * Original: FD-XREF-FILLER X(14) (line 74)
     * PIC clause: X(14)
     */
    @Column(name = "fd_xref_filler")
    @JsonProperty("FD_XREF_FILLER")
    private String fdXrefFiller;

    /**
     * Original: FD-DIS-ACCT-GROUP-ID X(10) (line 79)
     * PIC clause: X(10)
     */
    @Column(name = "fd_dis_acct_group_id")
    @JsonProperty("FD_DIS_ACCT_GROUP_ID")
    private String fdDisAcctGroupId;

    /**
     * Original: FD-DIS-TRAN-TYPE-CD X(02) (line 80)
     * PIC clause: X(02)
     */
    @Column(name = "fd_dis_tran_type_cd")
    @JsonProperty("FD_DIS_TRAN_TYPE_CD")
    private String fdDisTranTypeCd;

    /**
     * Original: FD-DIS-TRAN-CAT-CD 9(04) (line 81)
     * PIC clause: 9(04)
     */
    @Column(name = "fd_dis_tran_cat_cd")
    @JsonProperty("FD_DIS_TRAN_CAT_CD")
    private Integer fdDisTranCatCd;

    /**
     * Original: FD-DISCGRP-DATA X(34) (line 82)
     * PIC clause: X(34)
     */
    @Column(name = "fd_discgrp_data")
    @JsonProperty("FD_DISCGRP_DATA")
    private String fdDiscgrpData;

    /**
     * Original: FD-ACCT-ID 9(11) (line 86)
     * PIC clause: 9(11)
     */
    @Column(name = "fd_acct_id")
    @JsonProperty("FD_ACCT_ID")
    private Long fdAcctId;

    /**
     * Original: FD-ACCT-DATA X(289) (line 87)
     * PIC clause: X(289)
     */
    @Column(name = "fd_acct_data")
    @JsonProperty("FD_ACCT_DATA")
    private String fdAcctData;

    /**
     * Original: FD-TRANS-ID X(16) (line 91)
     * PIC clause: X(16)
     */
    @Column(name = "fd_trans_id")
    @JsonProperty("FD_TRANS_ID")
    private String fdTransId;

    /**
     * Original: FD-ACCT-DATA X(334) (line 92)
     * PIC clause: X(334)
     */
    @Column(name = "fd_acct_data2")
    @JsonProperty("FD_ACCT_DATA2")
    private String fdAcctData2;

    /**
     * Original: TCATBALF-STAT1 X (line 99)
     * PIC clause: X
     */
    @Column(name = "tcatbalf_stat1")
    @JsonProperty("TCATBALF_STAT1")
    private String tcatbalfStat1;

    /**
     * Original: TCATBALF-STAT2 X (line 100)
     * PIC clause: X
     */
    @Column(name = "tcatbalf_stat2")
    @JsonProperty("TCATBALF_STAT2")
    private String tcatbalfStat2;

    /**
     * Original: XREFFILE-STAT1 X (line 104)
     * PIC clause: X
     */
    @Column(name = "xreffile_stat1")
    @JsonProperty("XREFFILE_STAT1")
    private String xreffileStat1;

    /**
     * Original: XREFFILE-STAT2 X (line 105)
     * PIC clause: X
     */
    @Column(name = "xreffile_stat2")
    @JsonProperty("XREFFILE_STAT2")
    private String xreffileStat2;

    /**
     * Original: DISCGRP-STAT1 X (line 109)
     * PIC clause: X
     */
    @Column(name = "discgrp_stat1")
    @JsonProperty("DISCGRP_STAT1")
    private String discgrpStat1;

    /**
     * Original: DISCGRP-STAT2 X (line 110)
     * PIC clause: X
     */
    @Column(name = "discgrp_stat2")
    @JsonProperty("DISCGRP_STAT2")
    private String discgrpStat2;

    /**
     * Original: ACCTFILE-STAT1 X (line 114)
     * PIC clause: X
     */
    @Column(name = "acctfile_stat1")
    @JsonProperty("ACCTFILE_STAT1")
    private String acctfileStat1;

    /**
     * Original: ACCTFILE-STAT2 X (line 115)
     * PIC clause: X
     */
    @Column(name = "acctfile_stat2")
    @JsonProperty("ACCTFILE_STAT2")
    private String acctfileStat2;

    /**
     * Original: TRANFILE-STAT1 X (line 119)
     * PIC clause: X
     */
    @Column(name = "tranfile_stat1")
    @JsonProperty("TRANFILE_STAT1")
    private String tranfileStat1;

    /**
     * Original: TRANFILE-STAT2 X (line 120)
     * PIC clause: X
     */
    @Column(name = "tranfile_stat2")
    @JsonProperty("TRANFILE_STAT2")
    private String tranfileStat2;

    /**
     * Original: IO-STAT1 X (line 123)
     * PIC clause: X
     */
    @Column(name = "io_stat1")
    @JsonProperty("IO_STAT1")
    private String ioStat1;

    /**
     * Original: IO-STAT2 X (line 124)
     * PIC clause: X
     */
    @Column(name = "io_stat2")
    @JsonProperty("IO_STAT2")
    private String ioStat2;

    /**
     * Original: TWO-BYTES-BINARY 9(4) (line 125)
     * PIC clause: 9(4)
     */
    @Column(name = "two_bytes_binary")
    @JsonProperty("TWO_BYTES_BINARY")
    private Integer twoBytesBinary;

    /**
     * Original: TWO-BYTES-LEFT X (line 127)
     * PIC clause: X
     */
    @Column(name = "two_bytes_left")
    @JsonProperty("TWO_BYTES_LEFT")
    private String twoBytesLeft;

    /**
     * Original: TWO-BYTES-RIGHT X (line 128)
     * PIC clause: X
     */
    @Column(name = "two_bytes_right")
    @JsonProperty("TWO_BYTES_RIGHT")
    private String twoBytesRight;

    /**
     * Original: IO-STATUS-0401 9 (line 130)
     * PIC clause: 9
     */
    @Column(name = "io_status_0401")
    @JsonProperty("IO_STATUS_0401")
    private Integer ioStatus0401;

    /**
     * Original: IO-STATUS-0403 999 (line 131)
     * PIC clause: 999
     */
    @Column(name = "io_status_0403")
    @JsonProperty("IO_STATUS_0403")
    private Integer ioStatus0403;

    /**
     * Original: APPL-RESULT S9(9) (line 133)
     * PIC clause: S9(9)
     */
    @Column(name = "appl_result")
    @JsonProperty("APPL_RESULT")
    private Integer applResult;

    /**
     * Original: END-OF-FILE X(01) (line 137)
     * PIC clause: X(01)
     */
    @Column(name = "end_of_file")
    @JsonProperty("END_OF_FILE")
    private String endOfFile;

    /**
     * Original: ABCODE S9(9) (line 138)
     * PIC clause: S9(9)
     */
    @Column(name = "abcode")
    @JsonProperty("ABCODE")
    private Integer abcode;

    /**
     * Original: TIMING S9(9) (line 139)
     * PIC clause: S9(9)
     */
    @Column(name = "timing")
    @JsonProperty("TIMING")
    private Integer timing;

    /**
     * Original: COB-YYYY X(04) (line 142)
     * PIC clause: X(04)
     */
    @Column(name = "cob_yyyy")
    @JsonProperty("COB_YYYY")
    private String cobYyyy;

    /**
     * Original: COB-MM X(02) (line 143)
     * PIC clause: X(02)
     */
    @Column(name = "cob_mm")
    @JsonProperty("COB_MM")
    private String cobMm;

    /**
     * Original: COB-DD X(02) (line 144)
     * PIC clause: X(02)
     */
    @Column(name = "cob_dd")
    @JsonProperty("COB_DD")
    private String cobDd;

    /**
     * Original: COB-HH X(02) (line 145)
     * PIC clause: X(02)
     */
    @Column(name = "cob_hh")
    @JsonProperty("COB_HH")
    private String cobHh;

    /**
     * Original: COB-MIN X(02) (line 146)
     * PIC clause: X(02)
     */
    @Column(name = "cob_min")
    @JsonProperty("COB_MIN")
    private String cobMin;

    /**
     * Original: COB-SS X(02) (line 147)
     * PIC clause: X(02)
     */
    @Column(name = "cob_ss")
    @JsonProperty("COB_SS")
    private String cobSs;

    /**
     * Original: COB-MIL X(02) (line 148)
     * PIC clause: X(02)
     */
    @Column(name = "cob_mil")
    @JsonProperty("COB_MIL")
    private String cobMil;

    /**
     * Original: COB-REST X(05) (line 149)
     * PIC clause: X(05)
     */
    @Column(name = "cob_rest")
    @JsonProperty("COB_REST")
    private String cobRest;

    /**
     * Original: DB2-FORMAT-TS X(26) (line 150)
     * PIC clause: X(26)
     */
    @Column(name = "db2_format_ts")
    @JsonProperty("DB2_FORMAT_TS")
    private String db2FormatTs;

    /**
     * Original: DB2-YYYY X(004) (line 152)
     * PIC clause: X(004)
     */
    @Column(name = "db2_yyyy")
    @JsonProperty("DB2_YYYY")
    private String db2Yyyy;

    /**
     * Original: DB2-STREEP-1 X (line 153)
     * PIC clause: X
     */
    @Column(name = "db2_streep_1")
    @JsonProperty("DB2_STREEP_1")
    private String db2Streep1;

    /**
     * Original: DB2-MM X(002) (line 154)
     * PIC clause: X(002)
     */
    @Column(name = "db2_mm")
    @JsonProperty("DB2_MM")
    private String db2Mm;

    /**
     * Original: DB2-STREEP-2 X (line 155)
     * PIC clause: X
     */
    @Column(name = "db2_streep_2")
    @JsonProperty("DB2_STREEP_2")
    private String db2Streep2;

    /**
     * Original: DB2-DD X(002) (line 156)
     * PIC clause: X(002)
     */
    @Column(name = "db2_dd")
    @JsonProperty("DB2_DD")
    private String db2Dd;

    /**
     * Original: DB2-STREEP-3 X (line 157)
     * PIC clause: X
     */
    @Column(name = "db2_streep_3")
    @JsonProperty("DB2_STREEP_3")
    private String db2Streep3;

    /**
     * Original: DB2-HH X(002) (line 158)
     * PIC clause: X(002)
     */
    @Column(name = "db2_hh")
    @JsonProperty("DB2_HH")
    private String db2Hh;

    /**
     * Original: DB2-DOT-1 X (line 159)
     * PIC clause: X
     */
    @Column(name = "db2_dot_1")
    @JsonProperty("DB2_DOT_1")
    private String db2Dot1;

    /**
     * Original: DB2-MIN X(002) (line 160)
     * PIC clause: X(002)
     */
    @Column(name = "db2_min")
    @JsonProperty("DB2_MIN")
    private String db2Min;

    /**
     * Original: DB2-DOT-2 X (line 161)
     * PIC clause: X
     */
    @Column(name = "db2_dot_2")
    @JsonProperty("DB2_DOT_2")
    private String db2Dot2;

    /**
     * Original: DB2-SS X(002) (line 162)
     * PIC clause: X(002)
     */
    @Column(name = "db2_ss")
    @JsonProperty("DB2_SS")
    private String db2Ss;

    /**
     * Original: DB2-DOT-3 X (line 163)
     * PIC clause: X
     */
    @Column(name = "db2_dot_3")
    @JsonProperty("DB2_DOT_3")
    private String db2Dot3;

    /**
     * Original: DB2-MIL 9(002) (line 164)
     * PIC clause: 9(002)
     */
    @Column(name = "db2_mil")
    @JsonProperty("DB2_MIL")
    private Integer db2Mil;

    /**
     * Original: DB2-REST X(04) (line 165)
     * PIC clause: X(04)
     */
    @Column(name = "db2_rest")
    @JsonProperty("DB2_REST")
    private String db2Rest;

    /**
     * Original: WS-LAST-ACCT-NUM X(11) (line 167)
     * PIC clause: X(11)
     */
    @Column(name = "ws_last_acct_num")
    @JsonProperty("WS_LAST_ACCT_NUM")
    private String wsLastAcctNum;

    /**
     * Original: WS-MONTHLY-INT S9(09)V99 (line 168)
     * PIC clause: S9(09)V99
     */
    @Column(name = "ws_monthly_int")
    @JsonProperty("WS_MONTHLY_INT")
    private BigDecimal wsMonthlyInt;

    /**
     * Original: WS-TOTAL-INT S9(09)V99 (line 169)
     * PIC clause: S9(09)V99
     */
    @Column(name = "ws_total_int")
    @JsonProperty("WS_TOTAL_INT")
    private BigDecimal wsTotalInt;

    /**
     * Original: WS-FIRST-TIME X(01) (line 170)
     * PIC clause: X(01)
     */
    @Column(name = "ws_first_time")
    @JsonProperty("WS_FIRST_TIME")
    private String wsFirstTime;

    /**
     * Original: WS-RECORD-COUNT 9(09) (line 172)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_record_count")
    @JsonProperty("WS_RECORD_COUNT")
    private Integer wsRecordCount;

    /**
     * Original: WS-TRANID-SUFFIX 9(06) (line 173)
     * PIC clause: 9(06)
     */
    @Column(name = "ws_tranid_suffix")
    @JsonProperty("WS_TRANID_SUFFIX")
    private Integer wsTranidSuffix;

    /**
     * Original: PARM-LENGTH S9(04) (line 177)
     * PIC clause: S9(04)
     */
    @Column(name = "parm_length")
    @JsonProperty("PARM_LENGTH")
    private Integer parmLength;

    /**
     * Original: PARM-DATE X(10) (line 178)
     * PIC clause: X(10)
     */
    @Column(name = "parm_date")
    @JsonProperty("PARM_DATE")
    private String parmDate;

}
