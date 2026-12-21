package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: CBCUS01C
 * @citation cpy/CBCUS01C.cpy
 * 15 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cbcus01c")
public class Cbcus01c implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: FD-CUST-ID 9(09) (line 39)
     * PIC clause: 9(09)
     */
    @Id
    @Column(name = "fd_cust_id", nullable = false)
    @JsonProperty("FD_CUST_ID")
    private Integer fdCustId;

    /**
     * Original: FD-CUST-DATA X(491) (line 40)
     * PIC clause: X(491)
     */
    @Column(name = "fd_cust_data")
    @JsonProperty("FD_CUST_DATA")
    private String fdCustData;

    /**
     * Original: CUSTFILE-STAT1 X (line 47)
     * PIC clause: X
     */
    @Column(name = "custfile_stat1")
    @JsonProperty("CUSTFILE_STAT1")
    private String custfileStat1;

    /**
     * Original: CUSTFILE-STAT2 X (line 48)
     * PIC clause: X
     */
    @Column(name = "custfile_stat2")
    @JsonProperty("CUSTFILE_STAT2")
    private String custfileStat2;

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
