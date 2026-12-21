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
 * Modernized JPA Entity generated from Copybook: TRANTYPE
 * @citation cpy/TRANTYPE.cpy
 * 7 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "trantype")
public class Trantype implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * DB2 DCLGEN column 01PURCHASE 00000000
     * PIC clause: X(50)
     */
    @Id
    @Column(name = "01purchase", nullable = false)
    @JsonProperty("01PURCHASE")
    private String m01purchase;

    /**
     * DB2 DCLGEN column 02PAYMENT 00000000
     * PIC clause: X(50)
     */
    @Column(name = "02payment")
    @JsonProperty("02PAYMENT")
    private String m02payment;

    /**
     * DB2 DCLGEN column 03CREDIT 00000000
     * PIC clause: X(50)
     */
    @Column(name = "03credit")
    @JsonProperty("03CREDIT")
    private String m03credit;

    /**
     * DB2 DCLGEN column 04AUTHORIZATION 00000000
     * PIC clause: X(50)
     */
    @Column(name = "04authorization")
    @JsonProperty("04AUTHORIZATION")
    private String m04authorization;

    /**
     * DB2 DCLGEN column 05REFUND 00000000
     * PIC clause: X(50)
     */
    @Column(name = "05refund")
    @JsonProperty("05REFUND")
    private String m05refund;

    /**
     * DB2 DCLGEN column 06REVERSAL 00000000
     * PIC clause: X(50)
     */
    @Column(name = "06reversal")
    @JsonProperty("06REVERSAL")
    private String m06reversal;

    /**
     * DB2 DCLGEN column 07ADJUSTMENT 00000000
     * PIC clause: X(50)
     */
    @Column(name = "07adjustment")
    @JsonProperty("07ADJUSTMENT")
    private String m07adjustment;

    /**
     * Unique Transaction Identifier
     * Note: Transaction posting attribute.
     */
    @Transient
    @JsonProperty("TRAN_ID")
    private String tranId;

    /**
     * Card PAN Used in Transaction
     * Note: Transaction posting attribute.
     */
    @Transient
    @JsonProperty("CARD_NUM")
    private String cardNum;

    /**
     * Authorized Transaction Amount
     * Note: Transaction posting attribute.
     */
    @Transient
    @JsonProperty("TRAN_AMT")
    private BigDecimal tranAmt;

    /**
     * Transaction Type Code
     * Note: Transaction posting attribute.
     */
    @Transient
    @JsonProperty("TRAN_TYPE_CD")
    private String tranTypeCd;

    /**
     * Original Transaction Timestamp
     * Note: Transaction posting attribute.
     */
    @Transient
    @JsonProperty("ORIG_TS")
    private String origTs;

}
