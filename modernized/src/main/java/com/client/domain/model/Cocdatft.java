package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: COCDATFT
 * @citation cpy/COCDATFT.cpy
 * 7 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cocdatft")
public class Cocdatft implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * DB2 DCLGEN column COCDATFT DSECT
     * PIC clause: X(50)
     */
    @Id
    @Column(name = "cocdatft", nullable = false)
    @JsonProperty("COCDATFT")
    private String cocdatft;

    /**
     * DB2 DCLGEN column COREC EQU
     * PIC clause: X(50)
     */
    @Column(name = "corec")
    @JsonProperty("COREC")
    private String corec;

    /**
     * DB2 DCLGEN column COINTYPE DS
     * PIC clause: X(50)
     */
    @Column(name = "cointype")
    @JsonProperty("COINTYPE")
    private String cointype;

    /**
     * DB2 DCLGEN column COINPDT DS
     * PIC clause: X(50)
     */
    @Column(name = "coinpdt")
    @JsonProperty("COINPDT")
    private String coinpdt;

    /**
     * DB2 DCLGEN column COOUTYPE DS
     * PIC clause: X(50)
     */
    @Column(name = "cooutype")
    @JsonProperty("COOUTYPE")
    private String cooutype;

    /**
     * DB2 DCLGEN column COOUTDT DS
     * PIC clause: X(50)
     */
    @Column(name = "cooutdt")
    @JsonProperty("COOUTDT")
    private String cooutdt;

    /**
     * DB2 DCLGEN column COERMSG DS
     * PIC clause: X(50)
     */
    @Column(name = "coermsg")
    @JsonProperty("COERMSG")
    private String coermsg;

}
