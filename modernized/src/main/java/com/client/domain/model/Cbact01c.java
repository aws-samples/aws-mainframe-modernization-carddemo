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
 * Modernized JPA Entity generated from Copybook: CBACT01C
 * @citation cpy/CBACT01C.cpy
 * 58 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cbact01c")
public class Cbact01c implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: FD-ACCT-ID 9(11) (line 54)
     * PIC clause: 9(11)
     */
    @Id
    @Column(name = "fd_acct_id", nullable = false)
    @JsonProperty("FD_ACCT_ID")
    private Long fdAcctId;

    /**
     * Original: FD-ACCT-DATA X(289) (line 55)
     * PIC clause: X(289)
     */
    @Column(name = "fd_acct_data")
    @JsonProperty("FD_ACCT_DATA")
    private String fdAcctData;

    /**
     * Original: OUT-ACCT-ID 9(11) (line 58)
     * PIC clause: 9(11)
     */
    @Column(name = "out_acct_id")
    @JsonProperty("OUT_ACCT_ID")
    private Long outAcctId;

    /**
     * Original: OUT-ACCT-ACTIVE-STATUS X(01) (line 59)
     * PIC clause: X(01)
     */
    @Column(name = "out_acct_active_status")
    @JsonProperty("OUT_ACCT_ACTIVE_STATUS")
    private String outAcctActiveStatus;

    /**
     * Original: OUT-ACCT-CURR-BAL S9(10)V99 (line 60)
     * PIC clause: S9(10)V99
     */
    @Column(name = "out_acct_curr_bal")
    @JsonProperty("OUT_ACCT_CURR_BAL")
    private BigDecimal outAcctCurrBal;

    /**
     * Original: OUT-ACCT-CREDIT-LIMIT S9(10)V99 (line 61)
     * PIC clause: S9(10)V99
     */
    @Column(name = "out_acct_credit_limit")
    @JsonProperty("OUT_ACCT_CREDIT_LIMIT")
    private BigDecimal outAcctCreditLimit;

    /**
     * Original: OUT-ACCT-CASH-CREDIT-LIMIT S9(10)V99 (line 62)
     * PIC clause: S9(10)V99
     */
    @Column(name = "out_acct_cash_credit_limit")
    @JsonProperty("OUT_ACCT_CASH_CREDIT_LIMIT")
    private BigDecimal outAcctCashCreditLimit;

    /**
     * Original: OUT-ACCT-OPEN-DATE X(10) (line 63)
     * PIC clause: X(10)
     */
    @Column(name = "out_acct_open_date")
    @JsonProperty("OUT_ACCT_OPEN_DATE")
    private String outAcctOpenDate;

    /**
     * Original: OUT-ACCT-EXPIRAION-DATE X(10) (line 64)
     * PIC clause: X(10)
     */
    @Column(name = "out_acct_expiraion_date")
    @JsonProperty("OUT_ACCT_EXPIRAION_DATE")
    private String outAcctExpiraionDate;

    /**
     * Original: OUT-ACCT-REISSUE-DATE X(10) (line 65)
     * PIC clause: X(10)
     */
    @Column(name = "out_acct_reissue_date")
    @JsonProperty("OUT_ACCT_REISSUE_DATE")
    private String outAcctReissueDate;

    /**
     * Original: OUT-ACCT-CURR-CYC-CREDIT S9(10)V99 (line 66)
     * PIC clause: S9(10)V99
     */
    @Column(name = "out_acct_curr_cyc_credit")
    @JsonProperty("OUT_ACCT_CURR_CYC_CREDIT")
    private BigDecimal outAcctCurrCycCredit;

    /**
     * Original: OUT-ACCT-CURR-CYC-DEBIT S9(10)V99 (line 67)
     * PIC clause: S9(10)V99
     */
    @Column(name = "out_acct_curr_cyc_debit")
    @JsonProperty("OUT_ACCT_CURR_CYC_DEBIT")
    private BigDecimal outAcctCurrCycDebit;

    /**
     * Original: OUT-ACCT-GROUP-ID X(10) (line 69)
     * PIC clause: X(10)
     */
    @Column(name = "out_acct_group_id")
    @JsonProperty("OUT_ACCT_GROUP_ID")
    private String outAcctGroupId;

    /**
     * Original: ARR-ACCT-ID 9(11) (line 73)
     * PIC clause: 9(11)
     */
    @Column(name = "arr_acct_id")
    @JsonProperty("ARR_ACCT_ID")
    private Long arrAcctId;

    /**
     * Original: ARR-ACCT-CURR-BAL S9(10)V99 (line 75)
     * PIC clause: S9(10)V99
     */
    @Column(name = "arr_acct_curr_bal")
    @JsonProperty("ARR_ACCT_CURR_BAL")
    private BigDecimal arrAcctCurrBal;

    /**
     * Original: ARR-ACCT-CURR-BAL S9(10)V99 occurrence 2 (line 75)
     * PIC clause: S9(10)V99
     */
    @Column(name = "arr_acct_curr_bal_2")
    @JsonProperty("ARR_ACCT_CURR_BAL_2")
    private BigDecimal arrAcctCurrBal2;

    /**
     * Original: ARR-ACCT-CURR-BAL S9(10)V99 occurrence 3 (line 75)
     * PIC clause: S9(10)V99
     */
    @Column(name = "arr_acct_curr_bal_3")
    @JsonProperty("ARR_ACCT_CURR_BAL_3")
    private BigDecimal arrAcctCurrBal3;

    /**
     * Original: ARR-ACCT-CURR-BAL S9(10)V99 occurrence 4 (line 75)
     * PIC clause: S9(10)V99
     */
    @Column(name = "arr_acct_curr_bal_4")
    @JsonProperty("ARR_ACCT_CURR_BAL_4")
    private BigDecimal arrAcctCurrBal4;

    /**
     * Original: ARR-ACCT-CURR-BAL S9(10)V99 occurrence 5 (line 75)
     * PIC clause: S9(10)V99
     */
    @Column(name = "arr_acct_curr_bal_5")
    @JsonProperty("ARR_ACCT_CURR_BAL_5")
    private BigDecimal arrAcctCurrBal5;

    /**
     * Original: ARR-ACCT-CURR-CYC-DEBIT S9(10)V99 (line 76)
     * PIC clause: S9(10)V99
     */
    @Column(name = "arr_acct_curr_cyc_debit")
    @JsonProperty("ARR_ACCT_CURR_CYC_DEBIT")
    private BigDecimal arrAcctCurrCycDebit;

    /**
     * Original: ARR-ACCT-CURR-CYC-DEBIT S9(10)V99 occurrence 2 (line 76)
     * PIC clause: S9(10)V99
     */
    @Column(name = "arr_acct_curr_cyc_debit_2")
    @JsonProperty("ARR_ACCT_CURR_CYC_DEBIT_2")
    private BigDecimal arrAcctCurrCycDebit2;

    /**
     * Original: ARR-ACCT-CURR-CYC-DEBIT S9(10)V99 occurrence 3 (line 76)
     * PIC clause: S9(10)V99
     */
    @Column(name = "arr_acct_curr_cyc_debit_3")
    @JsonProperty("ARR_ACCT_CURR_CYC_DEBIT_3")
    private BigDecimal arrAcctCurrCycDebit3;

    /**
     * Original: ARR-ACCT-CURR-CYC-DEBIT S9(10)V99 occurrence 4 (line 76)
     * PIC clause: S9(10)V99
     */
    @Column(name = "arr_acct_curr_cyc_debit_4")
    @JsonProperty("ARR_ACCT_CURR_CYC_DEBIT_4")
    private BigDecimal arrAcctCurrCycDebit4;

    /**
     * Original: ARR-ACCT-CURR-CYC-DEBIT S9(10)V99 occurrence 5 (line 76)
     * PIC clause: S9(10)V99
     */
    @Column(name = "arr_acct_curr_cyc_debit_5")
    @JsonProperty("ARR_ACCT_CURR_CYC_DEBIT_5")
    private BigDecimal arrAcctCurrCycDebit5;

    /**
     * Original: ARR-FILLER X(04) (line 78)
     * PIC clause: X(04)
     */
    @Column(name = "arr_filler")
    @JsonProperty("ARR_FILLER")
    private String arrFiller;

    /**
     * Original: VBR-REC X(80) (line 85)
     * PIC clause: X(80)
     */
    @Column(name = "vbr_rec")
    @JsonProperty("VBR_REC")
    private String vbrRec;

    /**
     * Original: ACCTFILE-STAT1 X (line 92)
     * PIC clause: X
     */
    @Column(name = "acctfile_stat1")
    @JsonProperty("ACCTFILE_STAT1")
    private String acctfileStat1;

    /**
     * Original: ACCTFILE-STAT2 X (line 93)
     * PIC clause: X
     */
    @Column(name = "acctfile_stat2")
    @JsonProperty("ACCTFILE_STAT2")
    private String acctfileStat2;

    /**
     * Original: OUTFILE-STAT1 X (line 95)
     * PIC clause: X
     */
    @Column(name = "outfile_stat1")
    @JsonProperty("OUTFILE_STAT1")
    private String outfileStat1;

    /**
     * Original: OUTFILE-STAT2 X (line 96)
     * PIC clause: X
     */
    @Column(name = "outfile_stat2")
    @JsonProperty("OUTFILE_STAT2")
    private String outfileStat2;

    /**
     * Original: ARRYFILE-STAT1 X (line 98)
     * PIC clause: X
     */
    @Column(name = "arryfile_stat1")
    @JsonProperty("ARRYFILE_STAT1")
    private String arryfileStat1;

    /**
     * Original: ARRYFILE-STAT2 X (line 99)
     * PIC clause: X
     */
    @Column(name = "arryfile_stat2")
    @JsonProperty("ARRYFILE_STAT2")
    private String arryfileStat2;

    /**
     * Original: VBRCFILE-STAT1 X (line 101)
     * PIC clause: X
     */
    @Column(name = "vbrcfile_stat1")
    @JsonProperty("VBRCFILE_STAT1")
    private String vbrcfileStat1;

    /**
     * Original: VBRCFILE-STAT2 X (line 102)
     * PIC clause: X
     */
    @Column(name = "vbrcfile_stat2")
    @JsonProperty("VBRCFILE_STAT2")
    private String vbrcfileStat2;

    /**
     * Original: IO-STAT1 X (line 105)
     * PIC clause: X
     */
    @Column(name = "io_stat1")
    @JsonProperty("IO_STAT1")
    private String ioStat1;

    /**
     * Original: IO-STAT2 X (line 106)
     * PIC clause: X
     */
    @Column(name = "io_stat2")
    @JsonProperty("IO_STAT2")
    private String ioStat2;

    /**
     * Original: TWO-BYTES-BINARY 9(4) (line 107)
     * PIC clause: 9(4)
     */
    @Column(name = "two_bytes_binary")
    @JsonProperty("TWO_BYTES_BINARY")
    private Integer twoBytesBinary;

    /**
     * Original: TWO-BYTES-LEFT X (line 109)
     * PIC clause: X
     */
    @Column(name = "two_bytes_left")
    @JsonProperty("TWO_BYTES_LEFT")
    private String twoBytesLeft;

    /**
     * Original: TWO-BYTES-RIGHT X (line 110)
     * PIC clause: X
     */
    @Column(name = "two_bytes_right")
    @JsonProperty("TWO_BYTES_RIGHT")
    private String twoBytesRight;

    /**
     * Original: IO-STATUS-0401 9 (line 112)
     * PIC clause: 9
     */
    @Column(name = "io_status_0401")
    @JsonProperty("IO_STATUS_0401")
    private Integer ioStatus0401;

    /**
     * Original: IO-STATUS-0403 999 (line 113)
     * PIC clause: 999
     */
    @Column(name = "io_status_0403")
    @JsonProperty("IO_STATUS_0403")
    private Integer ioStatus0403;

    /**
     * Original: APPL-RESULT S9(9) (line 115)
     * PIC clause: S9(9)
     */
    @Column(name = "appl_result")
    @JsonProperty("APPL_RESULT")
    private Integer applResult;

    /**
     * Original: END-OF-FILE X(01) (line 119)
     * PIC clause: X(01)
     */
    @Column(name = "end_of_file")
    @JsonProperty("END_OF_FILE")
    private String endOfFile;

    /**
     * Original: ABCODE S9(9) (line 120)
     * PIC clause: S9(9)
     */
    @Column(name = "abcode")
    @JsonProperty("ABCODE")
    private Integer abcode;

    /**
     * Original: TIMING S9(9) (line 121)
     * PIC clause: S9(9)
     */
    @Column(name = "timing")
    @JsonProperty("TIMING")
    private Integer timing;

    /**
     * Original: WS-RECD-LEN 9(04) (line 122)
     * PIC clause: 9(04)
     */
    @Column(name = "ws_recd_len")
    @JsonProperty("WS_RECD_LEN")
    private Integer wsRecdLen;

    /**
     * Original: VB1-ACCT-ID 9(11) (line 124)
     * PIC clause: 9(11)
     */
    @Column(name = "vb1_acct_id")
    @JsonProperty("VB1_ACCT_ID")
    private Long vb1AcctId;

    /**
     * Original: VB1-ACCT-ACTIVE-STATUS X(01) (line 125)
     * PIC clause: X(01)
     */
    @Column(name = "vb1_acct_active_status")
    @JsonProperty("VB1_ACCT_ACTIVE_STATUS")
    private String vb1AcctActiveStatus;

    /**
     * Original: VB2-ACCT-ID 9(11) (line 127)
     * PIC clause: 9(11)
     */
    @Column(name = "vb2_acct_id")
    @JsonProperty("VB2_ACCT_ID")
    private Long vb2AcctId;

    /**
     * Original: VB2-ACCT-CURR-BAL S9(10)V99 (line 128)
     * PIC clause: S9(10)V99
     */
    @Column(name = "vb2_acct_curr_bal")
    @JsonProperty("VB2_ACCT_CURR_BAL")
    private BigDecimal vb2AcctCurrBal;

    /**
     * Original: VB2-ACCT-CREDIT-LIMIT S9(10)V99 (line 129)
     * PIC clause: S9(10)V99
     */
    @Column(name = "vb2_acct_credit_limit")
    @JsonProperty("VB2_ACCT_CREDIT_LIMIT")
    private BigDecimal vb2AcctCreditLimit;

    /**
     * Original: VB2-ACCT-REISSUE-YYYY X(04) (line 130)
     * PIC clause: X(04)
     */
    @Column(name = "vb2_acct_reissue_yyyy")
    @JsonProperty("VB2_ACCT_REISSUE_YYYY")
    private String vb2AcctReissueYyyy;

    /**
     * Original: WS-ACCT-REISSUE-YYYY X(04) (line 132)
     * PIC clause: X(04)
     */
    @Column(name = "ws_acct_reissue_yyyy")
    @JsonProperty("WS_ACCT_REISSUE_YYYY")
    private String wsAcctReissueYyyy;

    /**
     * Original: WS-FILLER-1 X(01) (line 133)
     * PIC clause: X(01)
     */
    @Column(name = "ws_filler_1")
    @JsonProperty("WS_FILLER_1")
    private String wsFiller1;

    /**
     * Original: WS-ACCT-REISSUE-MM X(02) (line 134)
     * PIC clause: X(02)
     */
    @Column(name = "ws_acct_reissue_mm")
    @JsonProperty("WS_ACCT_REISSUE_MM")
    private String wsAcctReissueMm;

    /**
     * Original: WS-FILLER-2 X(01) (line 135)
     * PIC clause: X(01)
     */
    @Column(name = "ws_filler_2")
    @JsonProperty("WS_FILLER_2")
    private String wsFiller2;

    /**
     * Original: WS-ACCT-REISSUE-DD X(02) (line 136)
     * PIC clause: X(02)
     */
    @Column(name = "ws_acct_reissue_dd")
    @JsonProperty("WS_ACCT_REISSUE_DD")
    private String wsAcctReissueDd;

    /**
     * Original: WS-REISSUE-DATE X(10) (line 137)
     * PIC clause: X(10)
     */
    @Column(name = "ws_reissue_date")
    @JsonProperty("WS_REISSUE_DATE")
    private String wsReissueDate;

}
