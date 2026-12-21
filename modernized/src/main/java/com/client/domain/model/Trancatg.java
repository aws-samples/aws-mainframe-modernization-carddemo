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
 * Modernized JPA Entity generated from Copybook: TRANCATG
 * @citation cpy/TRANCATG.cpy
 * 17 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "trancatg")
public class Trancatg implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * DB2 DCLGEN column 010001REGULAR SALES
     * PIC clause: X(50)
     */
    @Id
    @Column(name = "010001regular", nullable = false)
    @JsonProperty("010001REGULAR")
    private String m010001regular;

    /**
     * DB2 DCLGEN column 010002REGULAR CASH
     * PIC clause: X(50)
     */
    @Column(name = "010002regular")
    @JsonProperty("010002REGULAR")
    private String m010002regular;

    /**
     * DB2 DCLGEN column 010003CONVENIENCE CHECK
     * PIC clause: X(50)
     */
    @Column(name = "010003convenience")
    @JsonProperty("010003CONVENIENCE")
    private String m010003convenience;

    /**
     * DB2 DCLGEN column 010004ATM CASH
     * PIC clause: X(50)
     */
    @Column(name = "010004atm")
    @JsonProperty("010004ATM")
    private String m010004atm;

    /**
     * DB2 DCLGEN column 010005INTEREST AMOUNT
     * PIC clause: X(50)
     */
    @Column(name = "010005interest")
    @JsonProperty("010005INTEREST")
    private String m010005interest;

    /**
     * DB2 DCLGEN column 020001CASH PAYMENT
     * PIC clause: X(50)
     */
    @Column(name = "020001cash")
    @JsonProperty("020001CASH")
    private String m020001cash;

    /**
     * DB2 DCLGEN column 020002ELECTRONIC PAYMENT
     * PIC clause: X(50)
     */
    @Column(name = "020002electronic")
    @JsonProperty("020002ELECTRONIC")
    private String m020002electronic;

    /**
     * DB2 DCLGEN column 020003CHECK PAYMENT
     * PIC clause: X(50)
     */
    @Column(name = "020003check")
    @JsonProperty("020003CHECK")
    private String m020003check;

    /**
     * DB2 DCLGEN column 030001CREDIT TO
     * PIC clause: X(50)
     */
    @Column(name = "030001credit")
    @JsonProperty("030001CREDIT")
    private String m030001credit;

    /**
     * DB2 DCLGEN column 030002CREDIT TO
     * PIC clause: X(50)
     */
    @Column(name = "030002credit")
    @JsonProperty("030002CREDIT")
    private String m030002credit;

    /**
     * DB2 DCLGEN column 030003CREDIT TO
     * PIC clause: X(50)
     */
    @Column(name = "030003credit")
    @JsonProperty("030003CREDIT")
    private String m030003credit;

    /**
     * DB2 DCLGEN column 040001ZERO DOLLAR
     * PIC clause: X(50)
     */
    @Column(name = "040001zero")
    @JsonProperty("040001ZERO")
    private String m040001zero;

    /**
     * DB2 DCLGEN column 040002ONLINE PURCHASE
     * PIC clause: X(50)
     */
    @Column(name = "040002online")
    @JsonProperty("040002ONLINE")
    private String m040002online;

    /**
     * DB2 DCLGEN column 040003TRAVEL BOOKING
     * PIC clause: X(50)
     */
    @Column(name = "040003travel")
    @JsonProperty("040003TRAVEL")
    private String m040003travel;

    /**
     * DB2 DCLGEN column 050001REFUND CREDIT
     * PIC clause: X(50)
     */
    @Column(name = "050001refund")
    @JsonProperty("050001REFUND")
    private String m050001refund;

    /**
     * DB2 DCLGEN column 060001FRAUD REVERSAL
     * PIC clause: X(50)
     */
    @Column(name = "060001fraud")
    @JsonProperty("060001FRAUD")
    private String m060001fraud;

    /**
     * DB2 DCLGEN column 070001SALES DRAFT
     * PIC clause: X(50)
     */
    @Column(name = "070001sales")
    @JsonProperty("070001SALES")
    private String m070001sales;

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
