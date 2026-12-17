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
 * Modernized JPA Entity generated from Copybook: CBTRN03C
 * @citation cpy/CBTRN03C.cpy
 * 45 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cbtrn03c")
public class Cbtrn03c implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: FD-TRANS-DATA X(304) (line 63)
     * PIC clause: X(304)
     */
    @Column(name = "fd_trans_data")
    @JsonProperty("FD_TRANS_DATA")
    private String fdTransData;

    /**
     * Original: FD-TRAN-PROC-TS X(26) (line 64)
     * PIC clause: X(26)
     */
    @Column(name = "fd_tran_proc_ts")
    @JsonProperty("FD_TRAN_PROC_TS")
    private String fdTranProcTs;

    /**
     * Original: FD-FILLER X(20) (line 65)
     * PIC clause: X(20)
     */
    @Column(name = "fd_filler")
    @JsonProperty("FD_FILLER")
    private String fdFiller;

    /**
     * Original: FD-XREF-CARD-NUM X(16) (line 69)
     * PIC clause: X(16)
     */
    @Id
    @Column(name = "fd_xref_card_num", nullable = false)
    @JsonProperty("FD_XREF_CARD_NUM")
    private String fdXrefCardNum;

    /**
     * Original: FD-XREF-DATA X(34) (line 70)
     * PIC clause: X(34)
     */
    @Column(name = "fd_xref_data")
    @JsonProperty("FD_XREF_DATA")
    private String fdXrefData;

    /**
     * Original: FD-TRAN-TYPE X(02) (line 74)
     * PIC clause: X(02)
     */
    @Column(name = "fd_tran_type")
    @JsonProperty("FD_TRAN_TYPE")
    private String fdTranType;

    /**
     * Original: FD-TRAN-DATA X(58) (line 75)
     * PIC clause: X(58)
     */
    @Column(name = "fd_tran_data")
    @JsonProperty("FD_TRAN_DATA")
    private String fdTranData;

    /**
     * Original: FD-TRAN-TYPE-CD X(02) (line 80)
     * PIC clause: X(02)
     */
    @Column(name = "fd_tran_type_cd")
    @JsonProperty("FD_TRAN_TYPE_CD")
    private String fdTranTypeCd;

    /**
     * Original: FD-TRAN-CAT-CD 9(04) (line 81)
     * PIC clause: 9(04)
     */
    @Column(name = "fd_tran_cat_cd")
    @JsonProperty("FD_TRAN_CAT_CD")
    private Integer fdTranCatCd;

    /**
     * Original: FD-TRAN-CAT-DATA X(54) (line 82)
     * PIC clause: X(54)
     */
    @Column(name = "fd_tran_cat_data")
    @JsonProperty("FD_TRAN_CAT_DATA")
    private String fdTranCatData;

    /**
     * Original: FD-REPTFILE-REC X(133) (line 85)
     * PIC clause: X(133)
     */
    @Column(name = "fd_reptfile_rec")
    @JsonProperty("FD_REPTFILE_REC")
    private String fdReptfileRec;

    /**
     * Original: FD-DATEPARM-REC X(80) (line 88)
     * PIC clause: X(80)
     */
    @Column(name = "fd_dateparm_rec")
    @JsonProperty("FD_DATEPARM_REC")
    private String fdDateparmRec;

    /**
     * Original: TRANFILE-STAT1 X (line 95)
     * PIC clause: X
     */
    @Column(name = "tranfile_stat1")
    @JsonProperty("TRANFILE_STAT1")
    private String tranfileStat1;

    /**
     * Original: TRANFILE-STAT2 X (line 96)
     * PIC clause: X
     */
    @Column(name = "tranfile_stat2")
    @JsonProperty("TRANFILE_STAT2")
    private String tranfileStat2;

    /**
     * Original: CARDXREF-STAT1 X (line 100)
     * PIC clause: X
     */
    @Column(name = "cardxref_stat1")
    @JsonProperty("CARDXREF_STAT1")
    private String cardxrefStat1;

    /**
     * Original: CARDXREF-STAT2 X (line 101)
     * PIC clause: X
     */
    @Column(name = "cardxref_stat2")
    @JsonProperty("CARDXREF_STAT2")
    private String cardxrefStat2;

    /**
     * Original: TRANTYPE-STAT1 X (line 105)
     * PIC clause: X
     */
    @Column(name = "trantype_stat1")
    @JsonProperty("TRANTYPE_STAT1")
    private String trantypeStat1;

    /**
     * Original: TRANTYPE-STAT2 X (line 106)
     * PIC clause: X
     */
    @Column(name = "trantype_stat2")
    @JsonProperty("TRANTYPE_STAT2")
    private String trantypeStat2;

    /**
     * Original: TRANCATG-STAT1 X (line 110)
     * PIC clause: X
     */
    @Column(name = "trancatg_stat1")
    @JsonProperty("TRANCATG_STAT1")
    private String trancatgStat1;

    /**
     * Original: TRANCATG-STAT2 X (line 111)
     * PIC clause: X
     */
    @Column(name = "trancatg_stat2")
    @JsonProperty("TRANCATG_STAT2")
    private String trancatgStat2;

    /**
     * Original: REPTFILE-STAT1 X (line 115)
     * PIC clause: X
     */
    @Column(name = "reptfile_stat1")
    @JsonProperty("REPTFILE_STAT1")
    private String reptfileStat1;

    /**
     * Original: REPTFILE-STAT2 X (line 116)
     * PIC clause: X
     */
    @Column(name = "reptfile_stat2")
    @JsonProperty("REPTFILE_STAT2")
    private String reptfileStat2;

    /**
     * Original: DATEPARM-STAT1 X (line 119)
     * PIC clause: X
     */
    @Column(name = "dateparm_stat1")
    @JsonProperty("DATEPARM_STAT1")
    private String dateparmStat1;

    /**
     * Original: DATEPARM-STAT2 X (line 120)
     * PIC clause: X
     */
    @Column(name = "dateparm_stat2")
    @JsonProperty("DATEPARM_STAT2")
    private String dateparmStat2;

    /**
     * Original: WS-START-DATE X(10) (line 123)
     * PIC clause: X(10)
     */
    @Column(name = "ws_start_date")
    @JsonProperty("WS_START_DATE")
    private String wsStartDate;

    /**
     * Original: WS-END-DATE X(10) (line 125)
     * PIC clause: X(10)
     */
    @Column(name = "ws_end_date")
    @JsonProperty("WS_END_DATE")
    private String wsEndDate;

    /**
     * Original: WS-FIRST-TIME X (line 128)
     * PIC clause: X
     */
    @Column(name = "ws_first_time")
    @JsonProperty("WS_FIRST_TIME")
    private String wsFirstTime;

    /**
     * Original: WS-LINE-COUNTER 9(09) (line 129)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_line_counter")
    @JsonProperty("WS_LINE_COUNTER")
    private Integer wsLineCounter;

    /**
     * Original: WS-PAGE-SIZE 9(03) (line 131)
     * PIC clause: 9(03)
     */
    @Column(name = "ws_page_size")
    @JsonProperty("WS_PAGE_SIZE")
    private Integer wsPageSize;

    /**
     * Original: WS-BLANK-LINE X(133) (line 133)
     * PIC clause: X(133)
     */
    @Column(name = "ws_blank_line")
    @JsonProperty("WS_BLANK_LINE")
    private String wsBlankLine;

    /**
     * Original: WS-PAGE-TOTAL S9(09)V99 (line 134)
     * PIC clause: S9(09)V99
     */
    @Column(name = "ws_page_total")
    @JsonProperty("WS_PAGE_TOTAL")
    private BigDecimal wsPageTotal;

    /**
     * Original: WS-ACCOUNT-TOTAL S9(09)V99 (line 135)
     * PIC clause: S9(09)V99
     */
    @Column(name = "ws_account_total")
    @JsonProperty("WS_ACCOUNT_TOTAL")
    private BigDecimal wsAccountTotal;

    /**
     * Original: WS-GRAND-TOTAL S9(09)V99 (line 136)
     * PIC clause: S9(09)V99
     */
    @Column(name = "ws_grand_total")
    @JsonProperty("WS_GRAND_TOTAL")
    private BigDecimal wsGrandTotal;

    /**
     * Original: WS-CURR-CARD-NUM X(16) (line 137)
     * PIC clause: X(16)
     */
    @Column(name = "ws_curr_card_num")
    @JsonProperty("WS_CURR_CARD_NUM")
    private String wsCurrCardNum;

    /**
     * Original: IO-STAT1 X (line 140)
     * PIC clause: X
     */
    @Column(name = "io_stat1")
    @JsonProperty("IO_STAT1")
    private String ioStat1;

    /**
     * Original: IO-STAT2 X (line 141)
     * PIC clause: X
     */
    @Column(name = "io_stat2")
    @JsonProperty("IO_STAT2")
    private String ioStat2;

    /**
     * Original: TWO-BYTES-BINARY 9(4) (line 142)
     * PIC clause: 9(4)
     */
    @Column(name = "two_bytes_binary")
    @JsonProperty("TWO_BYTES_BINARY")
    private Integer twoBytesBinary;

    /**
     * Original: TWO-BYTES-LEFT X (line 144)
     * PIC clause: X
     */
    @Column(name = "two_bytes_left")
    @JsonProperty("TWO_BYTES_LEFT")
    private String twoBytesLeft;

    /**
     * Original: TWO-BYTES-RIGHT X (line 145)
     * PIC clause: X
     */
    @Column(name = "two_bytes_right")
    @JsonProperty("TWO_BYTES_RIGHT")
    private String twoBytesRight;

    /**
     * Original: IO-STATUS-0401 9 (line 147)
     * PIC clause: 9
     */
    @Column(name = "io_status_0401")
    @JsonProperty("IO_STATUS_0401")
    private Integer ioStatus0401;

    /**
     * Original: IO-STATUS-0403 999 (line 148)
     * PIC clause: 999
     */
    @Column(name = "io_status_0403")
    @JsonProperty("IO_STATUS_0403")
    private Integer ioStatus0403;

    /**
     * Original: APPL-RESULT S9(9) (line 150)
     * PIC clause: S9(9)
     */
    @Column(name = "appl_result")
    @JsonProperty("APPL_RESULT")
    private Integer applResult;

    /**
     * Original: END-OF-FILE X(01) (line 154)
     * PIC clause: X(01)
     */
    @Column(name = "end_of_file")
    @JsonProperty("END_OF_FILE")
    private String endOfFile;

    /**
     * Original: ABCODE S9(9) (line 155)
     * PIC clause: S9(9)
     */
    @Column(name = "abcode")
    @JsonProperty("ABCODE")
    private Integer abcode;

    /**
     * Original: TIMING S9(9) (line 156)
     * PIC clause: S9(9)
     */
    @Column(name = "timing")
    @JsonProperty("TIMING")
    private Integer timing;

}
