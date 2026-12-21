package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: LICENSE
 * @citation cpy/LICENSE.cpy
 * 103 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "license")
public class License implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * DB2 DCLGEN column APACHE LICENSE
     * PIC clause: X(50)
     */
    @Id
    @Column(name = "apache", nullable = false)
    @JsonProperty("APACHE")
    private String apache;

    /**
     * DB2 DCLGEN column VERSION 2
     * PIC clause: X(50)
     */
    @Column(name = "version")
    @JsonProperty("VERSION")
    private String version;

    /**
     * DB2 DCLGEN column TERMS AND
     * PIC clause: X(50)
     */
    @Column(name = "terms")
    @JsonProperty("TERMS")
    private String terms;

    /**
     * DB2 DCLGEN column AND DISTRIBUTION
     * PIC clause: X(50)
     */
    @Column(name = "and")
    @JsonProperty("AND")
    private String and;

    /**
     * DB2 DCLGEN column THE COPYRIGHT
     * PIC clause: X(50)
     */
    @Column(name = "the")
    @JsonProperty("THE")
    private String the;

    /**
     * DB2 DCLGEN column OTHER ENTITIES
     * PIC clause: X(50)
     */
    @Column(name = "other")
    @JsonProperty("OTHER")
    private String other;

    /**
     * DB2 DCLGEN column CONTROL WITH
     * PIC clause: X(50)
     */
    @Column(name = "control")
    @JsonProperty("CONTROL")
    private String control;

    /**
     * DB2 DCLGEN column DIRECTION OR
     * PIC clause: X(50)
     */
    @Column(name = "direction")
    @JsonProperty("DIRECTION")
    private String direction;

    /**
     * DB2 DCLGEN column OUTSTANDING SHARES
     * PIC clause: X(50)
     */
    @Column(name = "outstanding")
    @JsonProperty("OUTSTANDING")
    private String outstanding;

    /**
     * DB2 DCLGEN column EXERCISING PERMISSIONS
     * PIC clause: X(50)
     */
    @Column(name = "exercising")
    @JsonProperty("EXERCISING")
    private String exercising;

    /**
     * DB2 DCLGEN column INCLUDING BUT
     * PIC clause: X(50)
     */
    @Column(name = "including")
    @JsonProperty("INCLUDING")
    private String including;

    /**
     * DB2 DCLGEN column TRANSFORMATION OR
     * PIC clause: X(50)
     */
    @Column(name = "transformation")
    @JsonProperty("TRANSFORMATION")
    private String transformation;

    /**
     * DB2 DCLGEN column NOT LIMITED
     * PIC clause: X(50)
     */
    @Column(name = "not")
    @JsonProperty("NOT")
    private String not;

    /**
     * DB2 DCLGEN column AND CONVERSIONS
     * PIC clause: X(50)
     */
    @Column(name = "and2")
    @JsonProperty("AND2")
    private String and2;

    /**
     * DB2 DCLGEN column OBJECT FORM
     * PIC clause: X(50)
     */
    @Column(name = "object")
    @JsonProperty("OBJECT")
    private String object;

    /**
     * DB2 DCLGEN column COPYRIGHT NOTICE
     * PIC clause: X(50)
     */
    @Column(name = "copyright")
    @JsonProperty("COPYRIGHT")
    private String copyright;

    /**
     * DB2 DCLGEN column EDITORIAL REVISIONS
     * PIC clause: X(50)
     */
    @Column(name = "editorial")
    @JsonProperty("EDITORIAL")
    private String editorial;

    /**
     * DB2 DCLGEN column OF THIS
     * PIC clause: X(50)
     */
    @Column(name = "of")
    @JsonProperty("OF")
    private String of;

    /**
     * DB2 DCLGEN column SEPARABLE FROM
     * PIC clause: X(50)
     */
    @Column(name = "separable")
    @JsonProperty("SEPARABLE")
    private String separable;

    /**
     * DB2 DCLGEN column THE WORK
     * PIC clause: X(50)
     */
    @Column(name = "the2")
    @JsonProperty("THE2")
    private String the2;

    /**
     * DB2 DCLGEN column THE ORIGINAL
     * PIC clause: X(50)
     */
    @Column(name = "the3")
    @JsonProperty("THE3")
    private String the3;

    /**
     * DB2 DCLGEN column TO THAT
     * PIC clause: X(50)
     */
    @Column(name = "to")
    @JsonProperty("TO")
    private String to;

    /**
     * DB2 DCLGEN column SUBMITTED TO
     * PIC clause: X(50)
     */
    @Column(name = "submitted")
    @JsonProperty("SUBMITTED")
    private String submitted;

    /**
     * DB2 DCLGEN column OR BY
     * PIC clause: X(50)
     */
    @Column(name = "or")
    @JsonProperty("OR")
    private String or;

    /**
     * DB2 DCLGEN column THE COPYRIGHT
     * PIC clause: X(50)
     */
    @Column(name = "the4")
    @JsonProperty("THE4")
    private String the4;

    /**
     * DB2 DCLGEN column MEANS ANY
     * PIC clause: X(50)
     */
    @Column(name = "means")
    @JsonProperty("MEANS")
    private String means;

    /**
     * DB2 DCLGEN column TO THE
     * PIC clause: X(50)
     */
    @Column(name = "to2")
    @JsonProperty("TO2")
    private String to2;

    /**
     * DB2 DCLGEN column COMMUNICATION ON
     * PIC clause: X(50)
     */
    @Column(name = "communication")
    @JsonProperty("COMMUNICATION")
    private String communication;

    /**
     * DB2 DCLGEN column AND ISSUE
     * PIC clause: X(50)
     */
    @Column(name = "and3")
    @JsonProperty("AND3")
    private String and3;

    /**
     * DB2 DCLGEN column LICENSOR FOR
     * PIC clause: X(50)
     */
    @Column(name = "licensor")
    @JsonProperty("LICENSOR")
    private String licensor;

    /**
     * DB2 DCLGEN column EXCLUDING COMMUNICATION
     * PIC clause: X(50)
     */
    @Column(name = "excluding")
    @JsonProperty("EXCLUDING")
    private String excluding;

    /**
     * DB2 DCLGEN column DESIGNATED IN
     * PIC clause: X(50)
     */
    @Column(name = "designated")
    @JsonProperty("DESIGNATED")
    private String designated;

    /**
     * DB2 DCLGEN column ON BEHALF
     * PIC clause: X(50)
     */
    @Column(name = "on")
    @JsonProperty("ON")
    private String on;

    /**
     * DB2 DCLGEN column SUBSEQUENTLY INCORPORATED
     * PIC clause: X(50)
     */
    @Column(name = "subsequently")
    @JsonProperty("SUBSEQUENTLY")
    private String subsequently;

    /**
     * DB2 DCLGEN column THIS LICENSE
     * PIC clause: X(50)
     */
    @Column(name = "this")
    @JsonProperty("THIS")
    private String thisValue;

    /**
     * DB2 DCLGEN column COPYRIGHT LICENSE
     * PIC clause: X(50)
     */
    @Column(name = "copyright2")
    @JsonProperty("COPYRIGHT2")
    private String copyright2;

    /**
     * DB2 DCLGEN column PUBLICLY DISPLAY
     * PIC clause: X(50)
     */
    @Column(name = "publicly")
    @JsonProperty("PUBLICLY")
    private String publicly;

    /**
     * DB2 DCLGEN column WORK AND
     * PIC clause: X(50)
     */
    @Column(name = "work")
    @JsonProperty("WORK")
    private String work;

    /**
     * DB2 DCLGEN column THIS LICENSE
     * PIC clause: X(50)
     */
    @Column(name = "this2")
    @JsonProperty("THIS2")
    private String thisValue2;

    /**
     * DB2 DCLGEN column WHERE SUCH
     * PIC clause: X(50)
     */
    @Column(name = "where")
    @JsonProperty("WHERE")
    private String where;

    /**
     * DB2 DCLGEN column BY SUCH
     * PIC clause: X(50)
     */
    @Column(name = "by")
    @JsonProperty("BY")
    private String by;

    /**
     * DB2 DCLGEN column WITH THE
     * PIC clause: X(50)
     */
    @Column(name = "with")
    @JsonProperty("WITH")
    private String with;

    /**
     * DB2 DCLGEN column INSTITUTE PATENT
     * PIC clause: X(50)
     */
    @Column(name = "institute")
    @JsonProperty("INSTITUTE")
    private String institute;

    /**
     * DB2 DCLGEN column OR A
     * PIC clause: X(50)
     */
    @Column(name = "or2")
    @JsonProperty("OR2")
    private String or2;

    /**
     * DB2 DCLGEN column OR CONTRIBUTORY
     * PIC clause: X(50)
     */
    @Column(name = "or3")
    @JsonProperty("OR3")
    private String or3;

    /**
     * DB2 DCLGEN column GRANTED TO
     * PIC clause: X(50)
     */
    @Column(name = "granted")
    @JsonProperty("GRANTED")
    private String granted;

    /**
     * DB2 DCLGEN column AS OF
     * PIC clause: X(50)
     */
    @Column(name = "as")
    @JsonProperty("AS")
    private String as;

    /**
     * DB2 DCLGEN column WORK OR
     * PIC clause: X(50)
     */
    @Column(name = "work2")
    @JsonProperty("WORK2")
    private String work2;

    /**
     * DB2 DCLGEN column MEET THE
     * PIC clause: X(50)
     */
    @Column(name = "meet")
    @JsonProperty("MEET")
    private String meet;

    /**
     * DB2 DCLGEN column DERIVATIVE WORKS
     * PIC clause: X(50)
     */
    @Column(name = "derivative")
    @JsonProperty("DERIVATIVE")
    private String derivative;

    /**
     * DB2 DCLGEN column STATING THAT
     * PIC clause: X(50)
     */
    @Column(name = "stating")
    @JsonProperty("STATING")
    private String stating;

    /**
     * DB2 DCLGEN column THAT YOU
     * PIC clause: X(50)
     */
    @Column(name = "that")
    @JsonProperty("THAT")
    private String that;

    /**
     * DB2 DCLGEN column ATTRIBUTION NOTICES
     * PIC clause: X(50)
     */
    @Column(name = "attribution")
    @JsonProperty("ATTRIBUTION")
    private String attribution;

    /**
     * DB2 DCLGEN column EXCLUDING THOSE
     * PIC clause: X(50)
     */
    @Column(name = "excluding2")
    @JsonProperty("EXCLUDING2")
    private String excluding2;

    /**
     * DB2 DCLGEN column THE DERIVATIVE
     * PIC clause: X(50)
     */
    @Column(name = "the5")
    @JsonProperty("THE5")
    private String the5;

    /**
     * DB2 DCLGEN column INCLUDE A
     * PIC clause: X(50)
     */
    @Column(name = "include")
    @JsonProperty("INCLUDE")
    private String include;

    /**
     * DB2 DCLGEN column WITHIN SUCH
     * PIC clause: X(50)
     */
    @Column(name = "within")
    @JsonProperty("WITHIN")
    private String within;

    /**
     * DB2 DCLGEN column PERTAIN TO
     * PIC clause: X(50)
     */
    @Column(name = "pertain")
    @JsonProperty("PERTAIN")
    private String pertain;

    /**
     * DB2 DCLGEN column OF THE
     * PIC clause: X(50)
     */
    @Column(name = "of2")
    @JsonProperty("OF2")
    private String of2;

    /**
     * DB2 DCLGEN column AS PART
     * PIC clause: X(50)
     */
    @Column(name = "as2")
    @JsonProperty("AS2")
    private String as2;

    /**
     * DB2 DCLGEN column WITHIN A
     * PIC clause: X(50)
     */
    @Column(name = "within2")
    @JsonProperty("WITHIN2")
    private String within2;

    /**
     * DB2 DCLGEN column WHEREVER SUCH
     * PIC clause: X(50)
     */
    @Column(name = "wherever")
    @JsonProperty("WHEREVER")
    private String wherever;

    /**
     * DB2 DCLGEN column OF THE
     * PIC clause: X(50)
     */
    @Column(name = "of3")
    @JsonProperty("OF3")
    private String of3;

    /**
     * DB2 DCLGEN column DO NOT
     * PIC clause: X(50)
     */
    @Column(name = "do")
    @JsonProperty("DO")
    private String doValue;

    /**
     * DB2 DCLGEN column NOTICES WITHIN
     * PIC clause: X(50)
     */
    @Column(name = "notices")
    @JsonProperty("NOTICES")
    private String notices;

    /**
     * DB2 DCLGEN column OR AS
     * PIC clause: X(50)
     */
    @Column(name = "or4")
    @JsonProperty("OR4")
    private String or4;

    /**
     * DB2 DCLGEN column THAT SUCH
     * PIC clause: X(50)
     */
    @Column(name = "that2")
    @JsonProperty("THAT2")
    private String that2;

    /**
     * DB2 DCLGEN column AS MODIFYING
     * PIC clause: X(50)
     */
    @Column(name = "as3")
    @JsonProperty("AS3")
    private String as3;

    /**
     * DB2 DCLGEN column YOU MAY
     * PIC clause: X(50)
     */
    @Column(name = "you")
    @JsonProperty("YOU")
    private String you;

    /**
     * DB2 DCLGEN column MAY PROVIDE
     * PIC clause: X(50)
     */
    @Column(name = "may")
    @JsonProperty("MAY")
    private String may;

    /**
     * DB2 DCLGEN column FOR USE
     * PIC clause: X(50)
     */
    @Column(name = "for")
    @JsonProperty("FOR")
    private String forValue;

    /**
     * DB2 DCLGEN column FOR ANY
     * PIC clause: X(50)
     */
    @Column(name = "for2")
    @JsonProperty("FOR2")
    private String forValue2;

    /**
     * DB2 DCLGEN column THE CONDITIONS
     * PIC clause: X(50)
     */
    @Column(name = "the6")
    @JsonProperty("THE6")
    private String the6;

    /**
     * DB2 DCLGEN column ANY CONTRIBUTION
     * PIC clause: X(50)
     */
    @Column(name = "any")
    @JsonProperty("ANY")
    private String any;

    /**
     * DB2 DCLGEN column BY YOU
     * PIC clause: X(50)
     */
    @Column(name = "by2")
    @JsonProperty("BY2")
    private String by2;

    /**
     * DB2 DCLGEN column THIS LICENSE
     * PIC clause: X(50)
     */
    @Column(name = "this3")
    @JsonProperty("THIS3")
    private String thisValue3;

    /**
     * DB2 DCLGEN column NOTWITHSTANDING THE
     * PIC clause: X(50)
     */
    @Column(name = "notwithstanding")
    @JsonProperty("NOTWITHSTANDING")
    private String notwithstanding;

    /**
     * DB2 DCLGEN column THE TERMS
     * PIC clause: X(50)
     */
    @Column(name = "the7")
    @JsonProperty("THE7")
    private String the7;

    /**
     * DB2 DCLGEN column WITH LICENSOR
     * PIC clause: X(50)
     */
    @Column(name = "with2")
    @JsonProperty("WITH2")
    private String with2;

    /**
     * DB2 DCLGEN column EXCEPT AS
     * PIC clause: X(50)
     */
    @Column(name = "except")
    @JsonProperty("EXCEPT")
    private String except;

    /**
     * DB2 DCLGEN column ORIGIN OF
     * PIC clause: X(50)
     */
    @Column(name = "origin")
    @JsonProperty("ORIGIN")
    private String origin;

    /**
     * DB2 DCLGEN column AGREED TO
     * PIC clause: X(50)
     */
    @Column(name = "agreed")
    @JsonProperty("AGREED")
    private String agreed;

    /**
     * DB2 DCLGEN column CONTRIBUTOR PROVIDES
     * PIC clause: X(50)
     */
    @Column(name = "contributor")
    @JsonProperty("CONTRIBUTOR")
    private String contributor;

    /**
     * DB2 DCLGEN column WITHOUT WARRANTIES
     * PIC clause: X(50)
     */
    @Column(name = "without")
    @JsonProperty("WITHOUT")
    private String without;

    /**
     * DB2 DCLGEN column OF TITLE
     * PIC clause: X(50)
     */
    @Column(name = "of4")
    @JsonProperty("OF4")
    private String of4;

    /**
     * DB2 DCLGEN column PARTICULAR PURPOSE
     * PIC clause: X(50)
     */
    @Column(name = "particular")
    @JsonProperty("PARTICULAR")
    private String particular;

    /**
     * DB2 DCLGEN column APPROPRIATENESS OF
     * PIC clause: X(50)
     */
    @Column(name = "appropriateness")
    @JsonProperty("APPROPRIATENESS")
    private String appropriateness;

    /**
     * DB2 DCLGEN column RISKS ASSOCIATED
     * PIC clause: X(50)
     */
    @Column(name = "risks")
    @JsonProperty("RISKS")
    private String risks;

    /**
     * DB2 DCLGEN column WHETHER IN
     * PIC clause: X(50)
     */
    @Column(name = "whether")
    @JsonProperty("WHETHER")
    private String whether;

    /**
     * DB2 DCLGEN column UNLESS REQUIRED
     * PIC clause: X(50)
     */
    @Column(name = "unless")
    @JsonProperty("UNLESS")
    private String unless;

    /**
     * DB2 DCLGEN column NEGLIGENT ACTS
     * PIC clause: X(50)
     */
    @Column(name = "negligent")
    @JsonProperty("NEGLIGENT")
    private String negligent;

    /**
     * DB2 DCLGEN column LIABLE TO
     * PIC clause: X(50)
     */
    @Column(name = "liable")
    @JsonProperty("LIABLE")
    private String liable;

    /**
     * DB2 DCLGEN column RESULT OF
     * PIC clause: X(50)
     */
    @Column(name = "result")
    @JsonProperty("RESULT")
    private String result;

    /**
     * DB2 DCLGEN column WORK STOPPAGE
     * PIC clause: X(50)
     */
    @Column(name = "work3")
    @JsonProperty("WORK3")
    private String work3;

    /**
     * DB2 DCLGEN column OTHER COMMERCIAL
     * PIC clause: X(50)
     */
    @Column(name = "other2")
    @JsonProperty("OTHER2")
    private String other2;

    /**
     * DB2 DCLGEN column HAS BEEN
     * PIC clause: X(50)
     */
    @Column(name = "has")
    @JsonProperty("HAS")
    private String has;

    /**
     * DB2 DCLGEN column THE WORK
     * PIC clause: X(50)
     */
    @Column(name = "the8")
    @JsonProperty("THE8")
    private String the8;

    /**
     * DB2 DCLGEN column AND CHARGE
     * PIC clause: X(50)
     */
    @Column(name = "and4")
    @JsonProperty("AND4")
    private String and4;

    /**
     * DB2 DCLGEN column OR OTHER
     * PIC clause: X(50)
     */
    @Column(name = "or5")
    @JsonProperty("OR5")
    private String or5;

    /**
     * DB2 DCLGEN column ON YOUR
     * PIC clause: X(50)
     */
    @Column(name = "on2")
    @JsonProperty("ON2")
    private String on2;

    /**
     * DB2 DCLGEN column OF ANY
     * PIC clause: X(50)
     */
    @Column(name = "of5")
    @JsonProperty("OF5")
    private String of5;

    /**
     * DB2 DCLGEN column INCURRED BY
     * PIC clause: X(50)
     */
    @Column(name = "incurred")
    @JsonProperty("INCURRED")
    private String incurred;

    /**
     * DB2 DCLGEN column OF YOUR
     * PIC clause: X(50)
     */
    @Column(name = "of6")
    @JsonProperty("OF6")
    private String of6;

}
