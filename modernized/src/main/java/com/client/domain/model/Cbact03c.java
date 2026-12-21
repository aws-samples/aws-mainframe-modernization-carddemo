package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: CBACT03C
 * @citation cpy/CBACT03C.cpy
 * 15 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cbact03c")
public class Cbact03c implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: FD-XREF-CARD-NUM X(16) (line 39)
     * PIC clause: X(16)
     */
    @Id
    @Column(name = "fd_xref_card_num", nullable = false)
    @JsonProperty("FD_XREF_CARD_NUM")
    private String fdXrefCardNum;

    /**
     * Original: FD-XREF-DATA X(34) (line 40)
     * PIC clause: X(34)
     */
    @Column(name = "fd_xref_data")
    @JsonProperty("FD_XREF_DATA")
    private String fdXrefData;

    /**
     * Original: XREFFILE-STAT1 X (line 47)
     * PIC clause: X
     */
    @Column(name = "xreffile_stat1")
    @JsonProperty("XREFFILE_STAT1")
    private String xreffileStat1;

    /**
     * Original: XREFFILE-STAT2 X (line 48)
     * PIC clause: X
     */
    @Column(name = "xreffile_stat2")
    @JsonProperty("XREFFILE_STAT2")
    private String xreffileStat2;

    /**
     * Original: IO-STAT1 X (line 51)
     * PIC clause: X
     */
    @Column(name = "io_stat1")
    @JsonProperty("IO_STAT1")
    private String ioStat1;

    /**
     * Original: IO-STAT2 X (line 52)
     * PIC clause: X
     */
    @Column(name = "io_stat2")
    @JsonProperty("IO_STAT2")
    private String ioStat2;

    /**
     * Original: TWO-BYTES-BINARY 9(4) (line 53)
     * PIC clause: 9(4)
     */
    @Column(name = "two_bytes_binary")
    @JsonProperty("TWO_BYTES_BINARY")
    private Integer twoBytesBinary;

    /**
     * Original: TWO-BYTES-LEFT X (line 55)
     * PIC clause: X
     */
    @Column(name = "two_bytes_left")
    @JsonProperty("TWO_BYTES_LEFT")
    private String twoBytesLeft;

    /**
     * Original: TWO-BYTES-RIGHT X (line 56)
     * PIC clause: X
     */
    @Column(name = "two_bytes_right")
    @JsonProperty("TWO_BYTES_RIGHT")
    private String twoBytesRight;

    /**
     * Original: IO-STATUS-0401 9 (line 58)
     * PIC clause: 9
     */
    @Column(name = "io_status_0401")
    @JsonProperty("IO_STATUS_0401")
    private Integer ioStatus0401;

    /**
     * Original: IO-STATUS-0403 999 (line 59)
     * PIC clause: 999
     */
    @Column(name = "io_status_0403")
    @JsonProperty("IO_STATUS_0403")
    private Integer ioStatus0403;

    /**
     * Original: APPL-RESULT S9(9) (line 61)
     * PIC clause: S9(9)
     */
    @Column(name = "appl_result")
    @JsonProperty("APPL_RESULT")
    private Integer applResult;

    /**
     * Original: END-OF-FILE X(01) (line 65)
     * PIC clause: X(01)
     */
    @Column(name = "end_of_file")
    @JsonProperty("END_OF_FILE")
    private String endOfFile;

    /**
     * Original: ABCODE S9(9) (line 66)
     * PIC clause: S9(9)
     */
    @Column(name = "abcode")
    @JsonProperty("ABCODE")
    private Integer abcode;

    /**
     * Original: TIMING S9(9) (line 67)
     * PIC clause: S9(9)
     */
    @Column(name = "timing")
    @JsonProperty("TIMING")
    private Integer timing;

}
