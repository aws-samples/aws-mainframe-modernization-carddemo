package com.client.core.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;
import java.math.BigDecimal;

/**
 * Modernized JPA Entity generated from Copybook: AUTHFRDS
 * @citation app/app-authorization-ims-db2-mq/ddl/AUTHFRDS.ddl
 * 25 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "authfrds")
public class Authfrds implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * DB2 DCLGEN column AUTH_TS TIMESTAMP
     * PIC clause: X(26)
     */
    @Column(name = "auth_ts")
    @JsonProperty("AUTH_TS")
    private String authTs;

    /**
     * DB2 DCLGEN column AUTH_TYPE CHAR(4)
     * PIC clause: X(4)
     */
    @Column(name = "auth_type")
    @JsonProperty("AUTH_TYPE")
    private String authType;

    /**
     * DB2 DCLGEN column CARD_EXPIRY_DATE CHAR(4)
     * PIC clause: X(4)
     */
    @Id
    @Column(name = "card_expiry_date", nullable = false)
    @JsonProperty("CARD_EXPIRY_DATE")
    private String cardExpiryDate;

    /**
     * DB2 DCLGEN column MESSAGE_TYPE CHAR(6)
     * PIC clause: X(6)
     */
    @Column(name = "message_type")
    @JsonProperty("MESSAGE_TYPE")
    private String messageType;

    /**
     * DB2 DCLGEN column MESSAGE_SOURCE CHAR(6)
     * PIC clause: X(6)
     */
    @Column(name = "message_source")
    @JsonProperty("MESSAGE_SOURCE")
    private String messageSource;

    /**
     * DB2 DCLGEN column AUTH_ID_CODE CHAR(6)
     * PIC clause: X(6)
     */
    @Column(name = "auth_id_code")
    @JsonProperty("AUTH_ID_CODE")
    private String authIdCode;

    /**
     * DB2 DCLGEN column AUTH_RESP_CODE CHAR(2)
     * PIC clause: X(2)
     */
    @Column(name = "auth_resp_code")
    @JsonProperty("AUTH_RESP_CODE")
    private String authRespCode;

    /**
     * DB2 DCLGEN column AUTH_RESP_REASON CHAR(4)
     * PIC clause: X(4)
     */
    @Column(name = "auth_resp_reason")
    @JsonProperty("AUTH_RESP_REASON")
    private String authRespReason;

    /**
     * DB2 DCLGEN column PROCESSING_CODE CHAR(6)
     * PIC clause: X(6)
     */
    @Column(name = "processing_code")
    @JsonProperty("PROCESSING_CODE")
    private String processingCode;

    /**
     * DB2 DCLGEN column TRANSACTION_AMT DECIMAL(12,2)
     * PIC clause: S9(9)V99 COMP-3
     */
    @Column(name = "transaction_amt")
    @JsonProperty("TRANSACTION_AMT")
    private BigDecimal transactionAmt;

    /**
     * DB2 DCLGEN column APPROVED_AMT DECIMAL(12,2)
     * PIC clause: S9(9)V99 COMP-3
     */
    @Column(name = "approved_amt")
    @JsonProperty("APPROVED_AMT")
    private BigDecimal approvedAmt;

    /**
     * DB2 DCLGEN column MERCHANT_CATAGORY_CODE CHAR(4)
     * PIC clause: X(4)
     */
    @Column(name = "merchant_catagory_code")
    @JsonProperty("MERCHANT_CATAGORY_CODE")
    private String merchantCatagoryCode;

    /**
     * DB2 DCLGEN column ACQR_COUNTRY_CODE CHAR(3)
     * PIC clause: X(3)
     */
    @Column(name = "acqr_country_code")
    @JsonProperty("ACQR_COUNTRY_CODE")
    private String acqrCountryCode;

    /**
     * DB2 DCLGEN column POS_ENTRY_MODE SMALLINT
     * PIC clause: S9(4) COMP
     */
    @Column(name = "pos_entry_mode")
    @JsonProperty("POS_ENTRY_MODE")
    private Integer posEntryMode;

    /**
     * DB2 DCLGEN column MERCHANT_ID CHAR(15)
     * PIC clause: X(15)
     */
    @Column(name = "merchant_id")
    @JsonProperty("MERCHANT_ID")
    private String merchantId;

    /**
     * DB2 DCLGEN column MERCHANT_NAME VARCHAR(22)
     * PIC clause: X(22)
     */
    @Column(name = "merchant_name")
    @JsonProperty("MERCHANT_NAME")
    private String merchantName;

    /**
     * DB2 DCLGEN column MERCHANT_CITY CHAR(13)
     * PIC clause: X(13)
     */
    @Column(name = "merchant_city")
    @JsonProperty("MERCHANT_CITY")
    private String merchantCity;

    /**
     * DB2 DCLGEN column MERCHANT_STATE CHAR(02)
     * PIC clause: X(02)
     */
    @Column(name = "merchant_state")
    @JsonProperty("MERCHANT_STATE")
    private String merchantState;

    /**
     * DB2 DCLGEN column MERCHANT_ZIP CHAR(09)
     * PIC clause: X(09)
     */
    @Column(name = "merchant_zip")
    @JsonProperty("MERCHANT_ZIP")
    private String merchantZip;

    /**
     * DB2 DCLGEN column TRANSACTION_ID CHAR(15)
     * PIC clause: X(15)
     */
    @Column(name = "transaction_id")
    @JsonProperty("TRANSACTION_ID")
    private String transactionId;

    /**
     * DB2 DCLGEN column MATCH_STATUS CHAR(1)
     * PIC clause: X(1)
     */
    @Column(name = "match_status")
    @JsonProperty("MATCH_STATUS")
    private String matchStatus;

    /**
     * DB2 DCLGEN column AUTH_FRAUD CHAR(1)
     * PIC clause: X(1)
     */
    @Column(name = "auth_fraud")
    @JsonProperty("AUTH_FRAUD")
    private String authFraud;

    /**
     * DB2 DCLGEN column FRAUD_RPT_DATE DATE
     * PIC clause: X(10)
     */
    @Column(name = "fraud_rpt_date")
    @JsonProperty("FRAUD_RPT_DATE")
    private String fraudRptDate;

    /**
     * DB2 DCLGEN column ACCT_ID DECIMAL(11)
     * PIC clause: S9(9)V99 COMP-3
     */
    @Column(name = "acct_id")
    @JsonProperty("ACCT_ID")
    private BigDecimal acctId;

    /**
     * DB2 DCLGEN column CUST_ID DECIMAL(9)
     * PIC clause: S9(9)V99 COMP-3
     */
    @Column(name = "cust_id")
    @JsonProperty("CUST_ID")
    private BigDecimal custId;

}
