package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: CBIMPORT
 * @citation cpy/CBIMPORT.cpy
 * 23 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cbimport")
public class Cbimport implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: EXPORT-INPUT-RECORD X(500) (line 79)
     * PIC clause: X(500)
     */
    @Column(name = "export_input_record")
    @JsonProperty("EXPORT_INPUT_RECORD")
    private String exportInputRecord;

    /**
     * Original: ERROR-OUTPUT-RECORD X(132) (line 109)
     * PIC clause: X(132)
     */
    @Column(name = "error_output_record")
    @JsonProperty("ERROR_OUTPUT_RECORD")
    private String errorOutputRecord;

    /**
     * Original: WS-EXPORT-STATUS X(02) (line 117)
     * PIC clause: X(02)
     */
    @Column(name = "ws_export_status")
    @JsonProperty("WS_EXPORT_STATUS")
    private String wsExportStatus;

    /**
     * Original: WS-CUSTOMER-STATUS X(02) (line 120)
     * PIC clause: X(02)
     */
    @Column(name = "ws_customer_status")
    @JsonProperty("WS_CUSTOMER_STATUS")
    private String wsCustomerStatus;

    /**
     * Original: WS-ACCOUNT-STATUS X(02) (line 122)
     * PIC clause: X(02)
     */
    @Column(name = "ws_account_status")
    @JsonProperty("WS_ACCOUNT_STATUS")
    private String wsAccountStatus;

    /**
     * Original: WS-XREF-STATUS X(02) (line 124)
     * PIC clause: X(02)
     */
    @Column(name = "ws_xref_status")
    @JsonProperty("WS_XREF_STATUS")
    private String wsXrefStatus;

    /**
     * Original: WS-TRANSACTION-STATUS X(02) (line 126)
     * PIC clause: X(02)
     */
    @Column(name = "ws_transaction_status")
    @JsonProperty("WS_TRANSACTION_STATUS")
    private String wsTransactionStatus;

    /**
     * Original: WS-CARD-STATUS X(02) (line 128)
     * PIC clause: X(02)
     */
    @Id
    @Column(name = "ws_card_status", nullable = false)
    @JsonProperty("WS_CARD_STATUS")
    private String wsCardStatus;

    /**
     * Original: WS-ERROR-STATUS X(02) (line 130)
     * PIC clause: X(02)
     */
    @Column(name = "ws_error_status")
    @JsonProperty("WS_ERROR_STATUS")
    private String wsErrorStatus;

    /**
     * Original: WS-IMPORT-DATE X(10) (line 135)
     * PIC clause: X(10)
     */
    @Column(name = "ws_import_date")
    @JsonProperty("WS_IMPORT_DATE")
    private String wsImportDate;

    /**
     * Original: WS-IMPORT-TIME X(08) (line 136)
     * PIC clause: X(08)
     */
    @Column(name = "ws_import_time")
    @JsonProperty("WS_IMPORT_TIME")
    private String wsImportTime;

    /**
     * Original: WS-TOTAL-RECORDS-READ 9(09) (line 140)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_total_records_read")
    @JsonProperty("WS_TOTAL_RECORDS_READ")
    private Integer wsTotalRecordsRead;

    /**
     * Original: WS-CUSTOMER-RECORDS-IMPORTED 9(09) (line 141)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_customer_records_imported")
    @JsonProperty("WS_CUSTOMER_RECORDS_IMPORTED")
    private Integer wsCustomerRecordsImported;

    /**
     * Original: WS-ACCOUNT-RECORDS-IMPORTED 9(09) (line 142)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_account_records_imported")
    @JsonProperty("WS_ACCOUNT_RECORDS_IMPORTED")
    private Integer wsAccountRecordsImported;

    /**
     * Original: WS-XREF-RECORDS-IMPORTED 9(09) (line 143)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_xref_records_imported")
    @JsonProperty("WS_XREF_RECORDS_IMPORTED")
    private Integer wsXrefRecordsImported;

    /**
     * Original: WS-TRAN-RECORDS-IMPORTED 9(09) (line 144)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_tran_records_imported")
    @JsonProperty("WS_TRAN_RECORDS_IMPORTED")
    private Integer wsTranRecordsImported;

    /**
     * Original: WS-CARD-RECORDS-IMPORTED 9(09) (line 145)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_card_records_imported")
    @JsonProperty("WS_CARD_RECORDS_IMPORTED")
    private Integer wsCardRecordsImported;

    /**
     * Original: WS-ERROR-RECORDS-WRITTEN 9(09) (line 146)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_error_records_written")
    @JsonProperty("WS_ERROR_RECORDS_WRITTEN")
    private Integer wsErrorRecordsWritten;

    /**
     * Original: WS-UNKNOWN-RECORD-TYPE-COUNT 9(09) (line 147)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_unknown_record_type_count")
    @JsonProperty("WS_UNKNOWN_RECORD_TYPE_COUNT")
    private Integer wsUnknownRecordTypeCount;

    /**
     * Original: ERR-TIMESTAMP X(26) (line 153)
     * PIC clause: X(26)
     */
    @Column(name = "err_timestamp")
    @JsonProperty("ERR_TIMESTAMP")
    private String errTimestamp;

    /**
     * Original: ERR-RECORD-TYPE X(01) (line 155)
     * PIC clause: X(01)
     */
    @Column(name = "err_record_type")
    @JsonProperty("ERR_RECORD_TYPE")
    private String errRecordType;

    /**
     * Original: ERR-SEQUENCE 9(07) (line 157)
     * PIC clause: 9(07)
     */
    @Column(name = "err_sequence")
    @JsonProperty("ERR_SEQUENCE")
    private Integer errSequence;

    /**
     * Original: ERR-MESSAGE X(50) (line 159)
     * PIC clause: X(50)
     */
    @Column(name = "err_message")
    @JsonProperty("ERR_MESSAGE")
    private String errMessage;

}
