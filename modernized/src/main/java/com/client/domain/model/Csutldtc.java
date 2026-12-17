package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: CSUTLDTC
 * @citation cpy/CSUTLDTC.cpy
 * 22 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "csutldtc")
public class Csutldtc implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: Vstring-length S9(4) (line 26)
     * PIC clause: S9(4)
     */
    @Column(name = "vstring_length")
    @JsonProperty("VSTRING_LENGTH")
    private Integer vstringLength;

    /**
     * Original: Vstring-char X (line 28)
     * PIC clause: X
     */
    @Column(name = "vstring_char")
    @JsonProperty("VSTRING_CHAR")
    private String vstringChar;

    /**
     * Original: Vstring-length S9(4) (line 34)
     * PIC clause: S9(4)
     */
    @Column(name = "vstring_length2")
    @JsonProperty("VSTRING_LENGTH2")
    private Integer vstringLength2;

    /**
     * Original: Vstring-char X (line 36)
     * PIC clause: X
     */
    @Column(name = "vstring_char2")
    @JsonProperty("VSTRING_CHAR2")
    private String vstringChar2;

    /**
     * Original: OUTPUT-LILLIAN S9(9) (line 41)
     * PIC clause: S9(9)
     */
    @Column(name = "output_lillian")
    @JsonProperty("OUTPUT_LILLIAN")
    private Integer outputLillian;

    /**
     * Original: WS-SEVERITY X(04) (line 43)
     * PIC clause: X(04)
     */
    @Column(name = "ws_severity")
    @JsonProperty("WS_SEVERITY")
    private String wsSeverity;

    /**
     * Original: WS-SEVERITY-N 9(4) (line 44)
     * PIC clause: 9(4)
     */
    @Column(name = "ws_severity_n")
    @JsonProperty("WS_SEVERITY_N")
    private Integer wsSeverityN;

    /**
     * Original: WS-MSG-NO X(04) (line 46)
     * PIC clause: X(04)
     */
    @Column(name = "ws_msg_no")
    @JsonProperty("WS_MSG_NO")
    private String wsMsgNo;

    /**
     * Original: WS-MSG-NO-N 9(4) (line 47)
     * PIC clause: 9(4)
     */
    @Column(name = "ws_msg_no_n")
    @JsonProperty("WS_MSG_NO_N")
    private Integer wsMsgNoN;

    /**
     * Original: WS-RESULT X(15) (line 49)
     * PIC clause: X(15)
     */
    @Column(name = "ws_result")
    @JsonProperty("WS_RESULT")
    private String wsResult;

    /**
     * Original: WS-DATE X(10) (line 52)
     * PIC clause: X(10)
     */
    @Column(name = "ws_date")
    @JsonProperty("WS_DATE")
    private String wsDate;

    /**
     * Original: WS-DATE-FMT X(10) (line 55)
     * PIC clause: X(10)
     */
    @Column(name = "ws_date_fmt")
    @JsonProperty("WS_DATE_FMT")
    private String wsDateFmt;

    /**
     * Original: SEVERITY S9(4) (line 72)
     * PIC clause: S9(4)
     */
    @Column(name = "severity")
    @JsonProperty("SEVERITY")
    private Integer severity;

    /**
     * Original: MSG-NO S9(4) (line 73)
     * PIC clause: S9(4)
     */
    @Column(name = "msg_no")
    @JsonProperty("MSG_NO")
    private Integer msgNo;

    /**
     * Original: CLASS-CODE S9(4) (line 76)
     * PIC clause: S9(4)
     */
    @Id
    @Column(name = "class_code", nullable = false)
    @JsonProperty("CLASS_CODE")
    private Integer classCode;

    /**
     * Original: CAUSE-CODE S9(4) (line 77)
     * PIC clause: S9(4)
     */
    @Column(name = "cause_code")
    @JsonProperty("CAUSE_CODE")
    private Integer causeCode;

    /**
     * Original: CASE-SEV-CTL X (line 78)
     * PIC clause: X
     */
    @Column(name = "case_sev_ctl")
    @JsonProperty("CASE_SEV_CTL")
    private String caseSevCtl;

    /**
     * Original: FACILITY-ID XXX (line 79)
     * PIC clause: XXX
     */
    @Column(name = "facility_id")
    @JsonProperty("FACILITY_ID")
    private String facilityId;

    /**
     * Original: I-S-INFO S9(9) (line 80)
     * PIC clause: S9(9)
     */
    @Column(name = "i_s_info")
    @JsonProperty("I_S_INFO")
    private Integer iSInfo;

    /**
     * Original: LS-DATE X(10) (line 84)
     * PIC clause: X(10)
     */
    @Column(name = "ls_date")
    @JsonProperty("LS_DATE")
    private String lsDate;

    /**
     * Original: LS-DATE-FORMAT X(10) (line 85)
     * PIC clause: X(10)
     */
    @Column(name = "ls_date_format")
    @JsonProperty("LS_DATE_FORMAT")
    private String lsDateFormat;

    /**
     * Original: LS-RESULT X(80) (line 86)
     * PIC clause: X(80)
     */
    @Column(name = "ls_result")
    @JsonProperty("LS_RESULT")
    private String lsResult;

}
