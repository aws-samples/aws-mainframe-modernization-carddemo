package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: DISCGRP
 * @citation cpy/DISCGRP.cpy
 * 34 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "discgrp")
public class Discgrp implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * DB2 DCLGEN column DEFAULT 01000100150
     * PIC clause: X(50)
     */
    @Id
    @Column(name = "default", nullable = false)
    @JsonProperty("DEFAULT")
    private String defaultValue;

    /**
     * DB2 DCLGEN column DEFAULT 01000200250
     * PIC clause: X(50)
     */
    @Column(name = "default2")
    @JsonProperty("DEFAULT2")
    private String defaultValue2;

    /**
     * DB2 DCLGEN column DEFAULT 01000300250
     * PIC clause: X(50)
     */
    @Column(name = "default3")
    @JsonProperty("DEFAULT3")
    private String defaultValue3;

    /**
     * DB2 DCLGEN column DEFAULT 01000400250
     * PIC clause: X(50)
     */
    @Column(name = "default4")
    @JsonProperty("DEFAULT4")
    private String defaultValue4;

    /**
     * DB2 DCLGEN column DEFAULT 02000100000
     * PIC clause: X(50)
     */
    @Column(name = "default5")
    @JsonProperty("DEFAULT5")
    private String defaultValue5;

    /**
     * DB2 DCLGEN column DEFAULT 02000200000
     * PIC clause: X(50)
     */
    @Column(name = "default6")
    @JsonProperty("DEFAULT6")
    private String defaultValue6;

    /**
     * DB2 DCLGEN column DEFAULT 02000300000
     * PIC clause: X(50)
     */
    @Column(name = "default7")
    @JsonProperty("DEFAULT7")
    private String defaultValue7;

    /**
     * DB2 DCLGEN column DEFAULT 03000100000
     * PIC clause: X(50)
     */
    @Column(name = "default8")
    @JsonProperty("DEFAULT8")
    private String defaultValue8;

    /**
     * DB2 DCLGEN column DEFAULT 03000200000
     * PIC clause: X(50)
     */
    @Column(name = "default9")
    @JsonProperty("DEFAULT9")
    private String defaultValue9;

    /**
     * DB2 DCLGEN column DEFAULT 03000300000
     * PIC clause: X(50)
     */
    @Column(name = "default10")
    @JsonProperty("DEFAULT10")
    private String defaultValue10;

    /**
     * DB2 DCLGEN column DEFAULT 04000100150
     * PIC clause: X(50)
     */
    @Column(name = "default11")
    @JsonProperty("DEFAULT11")
    private String defaultValue11;

    /**
     * DB2 DCLGEN column DEFAULT 04000200150
     * PIC clause: X(50)
     */
    @Column(name = "default12")
    @JsonProperty("DEFAULT12")
    private String defaultValue12;

    /**
     * DB2 DCLGEN column DEFAULT 04000300150
     * PIC clause: X(50)
     */
    @Column(name = "default13")
    @JsonProperty("DEFAULT13")
    private String defaultValue13;

    /**
     * DB2 DCLGEN column DEFAULT 05000100150
     * PIC clause: X(50)
     */
    @Column(name = "default14")
    @JsonProperty("DEFAULT14")
    private String defaultValue14;

    /**
     * DB2 DCLGEN column DEFAULT 06000100150
     * PIC clause: X(50)
     */
    @Column(name = "default15")
    @JsonProperty("DEFAULT15")
    private String defaultValue15;

    /**
     * DB2 DCLGEN column DEFAULT 06000200150
     * PIC clause: X(50)
     */
    @Column(name = "default16")
    @JsonProperty("DEFAULT16")
    private String defaultValue16;

    /**
     * DB2 DCLGEN column DEFAULT 07000100000
     * PIC clause: X(50)
     */
    @Column(name = "default17")
    @JsonProperty("DEFAULT17")
    private String defaultValue17;

    /**
     * DB2 DCLGEN column ZEROAPR 01000100000
     * PIC clause: X(50)
     */
    @Column(name = "zeroapr")
    @JsonProperty("ZEROAPR")
    private String zeroapr;

    /**
     * DB2 DCLGEN column ZEROAPR 01000200000
     * PIC clause: X(50)
     */
    @Column(name = "zeroapr2")
    @JsonProperty("ZEROAPR2")
    private String zeroapr2;

    /**
     * DB2 DCLGEN column ZEROAPR 01000300000
     * PIC clause: X(50)
     */
    @Column(name = "zeroapr3")
    @JsonProperty("ZEROAPR3")
    private String zeroapr3;

    /**
     * DB2 DCLGEN column ZEROAPR 01000400000
     * PIC clause: X(50)
     */
    @Column(name = "zeroapr4")
    @JsonProperty("ZEROAPR4")
    private String zeroapr4;

    /**
     * DB2 DCLGEN column ZEROAPR 02000100000
     * PIC clause: X(50)
     */
    @Column(name = "zeroapr5")
    @JsonProperty("ZEROAPR5")
    private String zeroapr5;

    /**
     * DB2 DCLGEN column ZEROAPR 02000200000
     * PIC clause: X(50)
     */
    @Column(name = "zeroapr6")
    @JsonProperty("ZEROAPR6")
    private String zeroapr6;

    /**
     * DB2 DCLGEN column ZEROAPR 02000300000
     * PIC clause: X(50)
     */
    @Column(name = "zeroapr7")
    @JsonProperty("ZEROAPR7")
    private String zeroapr7;

    /**
     * DB2 DCLGEN column ZEROAPR 03000100000
     * PIC clause: X(50)
     */
    @Column(name = "zeroapr8")
    @JsonProperty("ZEROAPR8")
    private String zeroapr8;

    /**
     * DB2 DCLGEN column ZEROAPR 03000200000
     * PIC clause: X(50)
     */
    @Column(name = "zeroapr9")
    @JsonProperty("ZEROAPR9")
    private String zeroapr9;

    /**
     * DB2 DCLGEN column ZEROAPR 03000300000
     * PIC clause: X(50)
     */
    @Column(name = "zeroapr10")
    @JsonProperty("ZEROAPR10")
    private String zeroapr10;

    /**
     * DB2 DCLGEN column ZEROAPR 04000100000
     * PIC clause: X(50)
     */
    @Column(name = "zeroapr11")
    @JsonProperty("ZEROAPR11")
    private String zeroapr11;

    /**
     * DB2 DCLGEN column ZEROAPR 04000200000
     * PIC clause: X(50)
     */
    @Column(name = "zeroapr12")
    @JsonProperty("ZEROAPR12")
    private String zeroapr12;

    /**
     * DB2 DCLGEN column ZEROAPR 04000300000
     * PIC clause: X(50)
     */
    @Column(name = "zeroapr13")
    @JsonProperty("ZEROAPR13")
    private String zeroapr13;

    /**
     * DB2 DCLGEN column ZEROAPR 05000100000
     * PIC clause: X(50)
     */
    @Column(name = "zeroapr14")
    @JsonProperty("ZEROAPR14")
    private String zeroapr14;

    /**
     * DB2 DCLGEN column ZEROAPR 06000100000
     * PIC clause: X(50)
     */
    @Column(name = "zeroapr15")
    @JsonProperty("ZEROAPR15")
    private String zeroapr15;

    /**
     * DB2 DCLGEN column ZEROAPR 06000200000
     * PIC clause: X(50)
     */
    @Column(name = "zeroapr16")
    @JsonProperty("ZEROAPR16")
    private String zeroapr16;

    /**
     * DB2 DCLGEN column ZEROAPR 07000100000
     * PIC clause: X(50)
     */
    @Column(name = "zeroapr17")
    @JsonProperty("ZEROAPR17")
    private String zeroapr17;

}
