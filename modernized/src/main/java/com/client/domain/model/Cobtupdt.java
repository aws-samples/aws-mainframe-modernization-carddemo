package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: COBTUPDT
 * @citation cpy/COBTUPDT.cpy
 * 11 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cobtupdt")
public class Cobtupdt implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: INPUT-TYPE X(1) (line 41)
     * PIC clause: X(1)
     */
    @Column(name = "input_type")
    @JsonProperty("INPUT_TYPE")
    private String inputType;

    /**
     * Original: INPUT-TR-NUMBER X(2) (line 43)
     * PIC clause: X(2)
     */
    @Id
    @Column(name = "input_tr_number", nullable = false)
    @JsonProperty("INPUT_TR_NUMBER")
    private String inputTrNumber;

    /**
     * Original: INPUT-TR-DESC X(50) (line 45)
     * PIC clause: X(50)
     */
    @Column(name = "input_tr_desc")
    @JsonProperty("INPUT_TR_DESC")
    private String inputTrDesc;

    /**
     * Original: LASTREC X(1) (line 58)
     * PIC clause: X(1)
     */
    @Column(name = "lastrec")
    @JsonProperty("LASTREC")
    private String lastrec;

    /**
     * Original: WS-RETURN-MSG X(80) (line 61)
     * PIC clause: X(80)
     */
    @Column(name = "ws_return_msg")
    @JsonProperty("WS_RETURN_MSG")
    private String wsReturnMsg;

    /**
     * Original: WS-VAR-SQLCODE ----9 (line 65)
     * PIC clause: ----9
     */
    @Column(name = "ws_var_sqlcode")
    @JsonProperty("WS_VAR_SQLCODE")
    private String wsVarSqlcode;

    /**
     * Original: WS-INF-STAT1 X (line 68)
     * PIC clause: X
     */
    @Column(name = "ws_inf_stat1")
    @JsonProperty("WS_INF_STAT1")
    private String wsInfStat1;

    /**
     * Original: WS-INF-STAT2 X (line 69)
     * PIC clause: X
     */
    @Column(name = "ws_inf_stat2")
    @JsonProperty("WS_INF_STAT2")
    private String wsInfStat2;

    /**
     * Original: INPUT-REC-TYPE X(1) (line 72)
     * PIC clause: X(1)
     */
    @Column(name = "input_rec_type")
    @JsonProperty("INPUT_REC_TYPE")
    private String inputRecType;

    /**
     * Original: INPUT-REC-NUMBER X(2) (line 74)
     * PIC clause: X(2)
     */
    @Column(name = "input_rec_number")
    @JsonProperty("INPUT_REC_NUMBER")
    private String inputRecNumber;

    /**
     * Original: INPUT-REC-DESC X(50) (line 76)
     * PIC clause: X(50)
     */
    @Column(name = "input_rec_desc")
    @JsonProperty("INPUT_REC_DESC")
    private String inputRecDesc;

}
