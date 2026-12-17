package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: CBEXPORT
 * @citation cpy/CBEXPORT.cpy
 * 24 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cbexport")
public class Cbexport implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: EXPORT-OUTPUT-RECORD X(500) (line 92)
     * PIC clause: X(500)
     */
    @Column(name = "export_output_record")
    @JsonProperty("EXPORT_OUTPUT_RECORD")
    private String exportOutputRecord;

    /**
     * Original: WS-CUSTOMER-STATUS X(02) (line 100)
     * PIC clause: X(02)
     */
    @Column(name = "ws_customer_status")
    @JsonProperty("WS_CUSTOMER_STATUS")
    private String wsCustomerStatus;

    /**
     * Original: WS-ACCOUNT-STATUS X(02) (line 103)
     * PIC clause: X(02)
     */
    @Column(name = "ws_account_status")
    @JsonProperty("WS_ACCOUNT_STATUS")
    private String wsAccountStatus;

    /**
     * Original: WS-XREF-STATUS X(02) (line 106)
     * PIC clause: X(02)
     */
    @Column(name = "ws_xref_status")
    @JsonProperty("WS_XREF_STATUS")
    private String wsXrefStatus;

    /**
     * Original: WS-TRANSACTION-STATUS X(02) (line 109)
     * PIC clause: X(02)
     */
    @Column(name = "ws_transaction_status")
    @JsonProperty("WS_TRANSACTION_STATUS")
    private String wsTransactionStatus;

    /**
     * Original: WS-CARD-STATUS X(02) (line 112)
     * PIC clause: X(02)
     */
    @Id
    @Column(name = "ws_card_status", nullable = false)
    @JsonProperty("WS_CARD_STATUS")
    private String wsCardStatus;

    /**
     * Original: WS-EXPORT-STATUS X(02) (line 115)
     * PIC clause: X(02)
     */
    @Column(name = "ws_export_status")
    @JsonProperty("WS_EXPORT_STATUS")
    private String wsExportStatus;

    /**
     * Original: WS-EXPORT-DATE X(10) (line 120)
     * PIC clause: X(10)
     */
    @Column(name = "ws_export_date")
    @JsonProperty("WS_EXPORT_DATE")
    private String wsExportDate;

    /**
     * Original: WS-EXPORT-TIME X(08) (line 121)
     * PIC clause: X(08)
     */
    @Column(name = "ws_export_time")
    @JsonProperty("WS_EXPORT_TIME")
    private String wsExportTime;

    /**
     * Original: WS-FORMATTED-TIMESTAMP X(26) (line 122)
     * PIC clause: X(26)
     */
    @Column(name = "ws_formatted_timestamp")
    @JsonProperty("WS_FORMATTED_TIMESTAMP")
    private String wsFormattedTimestamp;

    /**
     * Original: WS-SEQUENCE-COUNTER 9(09) (line 123)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_sequence_counter")
    @JsonProperty("WS_SEQUENCE_COUNTER")
    private Integer wsSequenceCounter;

    /**
     * Original: WS-CURR-YEAR 9(04) (line 128)
     * PIC clause: 9(04)
     */
    @Column(name = "ws_curr_year")
    @JsonProperty("WS_CURR_YEAR")
    private Integer wsCurrYear;

    /**
     * Original: WS-CURR-MONTH 9(02) (line 129)
     * PIC clause: 9(02)
     */
    @Column(name = "ws_curr_month")
    @JsonProperty("WS_CURR_MONTH")
    private Integer wsCurrMonth;

    /**
     * Original: WS-CURR-DAY 9(02) (line 130)
     * PIC clause: 9(02)
     */
    @Column(name = "ws_curr_day")
    @JsonProperty("WS_CURR_DAY")
    private Integer wsCurrDay;

    /**
     * Original: WS-CURR-HOUR 9(02) (line 132)
     * PIC clause: 9(02)
     */
    @Column(name = "ws_curr_hour")
    @JsonProperty("WS_CURR_HOUR")
    private Integer wsCurrHour;

    /**
     * Original: WS-CURR-MINUTE 9(02) (line 133)
     * PIC clause: 9(02)
     */
    @Column(name = "ws_curr_minute")
    @JsonProperty("WS_CURR_MINUTE")
    private Integer wsCurrMinute;

    /**
     * Original: WS-CURR-SECOND 9(02) (line 134)
     * PIC clause: 9(02)
     */
    @Column(name = "ws_curr_second")
    @JsonProperty("WS_CURR_SECOND")
    private Integer wsCurrSecond;

    /**
     * Original: WS-CURR-HUNDREDTH 9(02) (line 135)
     * PIC clause: 9(02)
     */
    @Column(name = "ws_curr_hundredth")
    @JsonProperty("WS_CURR_HUNDREDTH")
    private Integer wsCurrHundredth;

    /**
     * Original: WS-CUSTOMER-RECORDS-EXPORTED 9(09) (line 139)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_customer_records_exported")
    @JsonProperty("WS_CUSTOMER_RECORDS_EXPORTED")
    private Integer wsCustomerRecordsExported;

    /**
     * Original: WS-ACCOUNT-RECORDS-EXPORTED 9(09) (line 140)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_account_records_exported")
    @JsonProperty("WS_ACCOUNT_RECORDS_EXPORTED")
    private Integer wsAccountRecordsExported;

    /**
     * Original: WS-XREF-RECORDS-EXPORTED 9(09) (line 141)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_xref_records_exported")
    @JsonProperty("WS_XREF_RECORDS_EXPORTED")
    private Integer wsXrefRecordsExported;

    /**
     * Original: WS-TRAN-RECORDS-EXPORTED 9(09) (line 142)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_tran_records_exported")
    @JsonProperty("WS_TRAN_RECORDS_EXPORTED")
    private Integer wsTranRecordsExported;

    /**
     * Original: WS-CARD-RECORDS-EXPORTED 9(09) (line 143)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_card_records_exported")
    @JsonProperty("WS_CARD_RECORDS_EXPORTED")
    private Integer wsCardRecordsExported;

    /**
     * Original: WS-TOTAL-RECORDS-EXPORTED 9(09) (line 144)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_total_records_exported")
    @JsonProperty("WS_TOTAL_RECORDS_EXPORTED")
    private Integer wsTotalRecordsExported;

}
