package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: CBTRN01C
 * @citation cpy/CBTRN01C.cpy
 * 37 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cbtrn01c")
public class Cbtrn01c implements Serializable {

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
     * Original: FD-CUST-ID 9(09) (line 73)
     * PIC clause: 9(09)
     */
    @Column(name = "fd_cust_id")
    @JsonProperty("FD_CUST_ID")
    private Integer fdCustId;

    /**
     * Original: FD-CUST-DATA X(491) (line 74)
     * PIC clause: X(491)
     */
    @Column(name = "fd_cust_data2")
    @JsonProperty("FD_CUST_DATA2")
    private String fdCustData2;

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
     * Original: FD-CARD-NUM X(16) (line 83)
     * PIC clause: X(16)
     */
    @Column(name = "fd_card_num")
    @JsonProperty("FD_CARD_NUM")
    private String fdCardNum;

    /**
     * Original: FD-CARD-DATA X(134) (line 84)
     * PIC clause: X(134)
     */
    @Column(name = "fd_card_data")
    @JsonProperty("FD_CARD_DATA")
    private String fdCardData;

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
    @Column(name = "fd_acct_data")
    @JsonProperty("FD_ACCT_DATA")
    private String fdAcctData;

    /**
     * Original: FD-TRANS-ID X(16) (line 93)
     * PIC clause: X(16)
     */
    @Column(name = "fd_trans_id")
    @JsonProperty("FD_TRANS_ID")
    private String fdTransId;

    /**
     * Original: FD-ACCT-DATA X(334) (line 94)
     * PIC clause: X(334)
     */
    @Column(name = "fd_acct_data2")
    @JsonProperty("FD_ACCT_DATA2")
    private String fdAcctData2;

    /**
     * Original: DALYTRAN-STAT1 X (line 101)
     * PIC clause: X
     */
    @Column(name = "dalytran_stat1")
    @JsonProperty("DALYTRAN_STAT1")
    private String dalytranStat1;

    /**
     * Original: DALYTRAN-STAT2 X (line 102)
     * PIC clause: X
     */
    @Column(name = "dalytran_stat2")
    @JsonProperty("DALYTRAN_STAT2")
    private String dalytranStat2;

    /**
     * Original: CUSTFILE-STAT1 X (line 106)
     * PIC clause: X
     */
    @Column(name = "custfile_stat1")
    @JsonProperty("CUSTFILE_STAT1")
    private String custfileStat1;

    /**
     * Original: CUSTFILE-STAT2 X (line 107)
     * PIC clause: X
     */
    @Column(name = "custfile_stat2")
    @JsonProperty("CUSTFILE_STAT2")
    private String custfileStat2;

    /**
     * Original: XREFFILE-STAT1 X (line 111)
     * PIC clause: X
     */
    @Column(name = "xreffile_stat1")
    @JsonProperty("XREFFILE_STAT1")
    private String xreffileStat1;

    /**
     * Original: XREFFILE-STAT2 X (line 112)
     * PIC clause: X
     */
    @Column(name = "xreffile_stat2")
    @JsonProperty("XREFFILE_STAT2")
    private String xreffileStat2;

    /**
     * Original: CARDFILE-STAT1 X (line 116)
     * PIC clause: X
     */
    @Column(name = "cardfile_stat1")
    @JsonProperty("CARDFILE_STAT1")
    private String cardfileStat1;

    /**
     * Original: CARDFILE-STAT2 X (line 117)
     * PIC clause: X
     */
    @Column(name = "cardfile_stat2")
    @JsonProperty("CARDFILE_STAT2")
    private String cardfileStat2;

    /**
     * Original: ACCTFILE-STAT1 X (line 121)
     * PIC clause: X
     */
    @Column(name = "acctfile_stat1")
    @JsonProperty("ACCTFILE_STAT1")
    private String acctfileStat1;

    /**
     * Original: ACCTFILE-STAT2 X (line 122)
     * PIC clause: X
     */
    @Column(name = "acctfile_stat2")
    @JsonProperty("ACCTFILE_STAT2")
    private String acctfileStat2;

    /**
     * Original: TRANFILE-STAT1 X (line 126)
     * PIC clause: X
     */
    @Column(name = "tranfile_stat1")
    @JsonProperty("TRANFILE_STAT1")
    private String tranfileStat1;

    /**
     * Original: TRANFILE-STAT2 X (line 127)
     * PIC clause: X
     */
    @Column(name = "tranfile_stat2")
    @JsonProperty("TRANFILE_STAT2")
    private String tranfileStat2;

    /**
     * Original: IO-STAT1 X (line 130)
     * PIC clause: X
     */
    @Column(name = "io_stat1")
    @JsonProperty("IO_STAT1")
    private String ioStat1;

    /**
     * Original: IO-STAT2 X (line 131)
     * PIC clause: X
     */
    @Column(name = "io_stat2")
    @JsonProperty("IO_STAT2")
    private String ioStat2;

    /**
     * Original: TWO-BYTES-BINARY 9(4) (line 133)
     * PIC clause: 9(4)
     */
    @Column(name = "two_bytes_binary")
    @JsonProperty("TWO_BYTES_BINARY")
    private Integer twoBytesBinary;

    /**
     * Original: TWO-BYTES-LEFT X (line 135)
     * PIC clause: X
     */
    @Column(name = "two_bytes_left")
    @JsonProperty("TWO_BYTES_LEFT")
    private String twoBytesLeft;

    /**
     * Original: TWO-BYTES-RIGHT X (line 136)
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
     * Original: END-OF-DAILY-TRANS-FILE X(01) (line 146)
     * PIC clause: X(01)
     */
    @Column(name = "end_of_daily_trans_file")
    @JsonProperty("END_OF_DAILY_TRANS_FILE")
    private String endOfDailyTransFile;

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
     * Original: WS-XREF-READ-STATUS 9(04) (line 150)
     * PIC clause: 9(04)
     */
    @Column(name = "ws_xref_read_status")
    @JsonProperty("WS_XREF_READ_STATUS")
    private Integer wsXrefReadStatus;

    /**
     * Original: WS-ACCT-READ-STATUS 9(04) (line 151)
     * PIC clause: 9(04)
     */
    @Column(name = "ws_acct_read_status")
    @JsonProperty("WS_ACCT_READ_STATUS")
    private Integer wsAcctReadStatus;

}
