package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: CODATE01
 * @citation cpy/CODATE01.cpy
 * 50 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "codate01")
public class Codate01 implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: WS-MQ-MSG-FLAG X(01) (line 13)
     * PIC clause: X(01)
     */
    @Column(name = "ws_mq_msg_flag")
    @JsonProperty("WS_MQ_MSG_FLAG")
    private String wsMqMsgFlag;

    /**
     * Original: WS-RESP-QUEUE-STS X(01) (line 16)
     * PIC clause: X(01)
     */
    @Column(name = "ws_resp_queue_sts")
    @JsonProperty("WS_RESP_QUEUE_STS")
    private String wsRespQueueSts;

    /**
     * Original: WS-ERR-QUEUE-STS X(01) (line 19)
     * PIC clause: X(01)
     */
    @Column(name = "ws_err_queue_sts")
    @JsonProperty("WS_ERR_QUEUE_STS")
    private String wsErrQueueSts;

    /**
     * Original: WS-REPLY-QUEUE-STS X(01) (line 22)
     * PIC clause: X(01)
     */
    @Column(name = "ws_reply_queue_sts")
    @JsonProperty("WS_REPLY_QUEUE_STS")
    private String wsReplyQueueSts;

    /**
     * Original: WS-CICS-RESP1-CD S9(08) (line 27)
     * PIC clause: S9(08)
     */
    @Column(name = "ws_cics_resp1_cd")
    @JsonProperty("WS_CICS_RESP1_CD")
    private Integer wsCicsResp1Cd;

    /**
     * Original: WS-CICS-RESP2-CD S9(08) (line 28)
     * PIC clause: S9(08)
     */
    @Column(name = "ws_cics_resp2_cd")
    @JsonProperty("WS_CICS_RESP2_CD")
    private Integer wsCicsResp2Cd;

    /**
     * Original: WS-CICS-RESP1-CD-D 9(08) (line 29)
     * PIC clause: 9(08)
     */
    @Column(name = "ws_cics_resp1_cd_d")
    @JsonProperty("WS_CICS_RESP1_CD_D")
    private Integer wsCicsResp1CdD;

    /**
     * Original: WS-CICS-RESP2-CD-D 9(08) (line 30)
     * PIC clause: 9(08)
     */
    @Column(name = "ws_cics_resp2_cd_d")
    @JsonProperty("WS_CICS_RESP2_CD_D")
    private Integer wsCicsResp2CdD;

    /**
     * Original: WS-ABS-TIME S9(15) (line 36)
     * PIC clause: S9(15)
     */
    @Column(name = "ws_abs_time")
    @JsonProperty("WS_ABS_TIME")
    private Long wsAbsTime;

    /**
     * Original: WS-MMDDYYYY X(10) (line 37)
     * PIC clause: X(10)
     */
    @Column(name = "ws_mmddyyyy")
    @JsonProperty("WS_MMDDYYYY")
    private String wsMmddyyyy;

    /**
     * Original: WS-TIME X(8) (line 38)
     * PIC clause: X(8)
     */
    @Column(name = "ws_time")
    @JsonProperty("WS_TIME")
    private String wsTime;

    /**
     * Original: MQ-QUEUE X(48) (line 42)
     * PIC clause: X(48)
     */
    @Column(name = "mq_queue")
    @JsonProperty("MQ_QUEUE")
    private String mqQueue;

    /**
     * Original: MQ-QUEUE-REPLY X(48) (line 43)
     * PIC clause: X(48)
     */
    @Column(name = "mq_queue_reply")
    @JsonProperty("MQ_QUEUE_REPLY")
    private String mqQueueReply;

    /**
     * Original: MQ-HCONN S9(09) (line 44)
     * PIC clause: S9(09)
     */
    @Column(name = "mq_hconn")
    @JsonProperty("MQ_HCONN")
    private Integer mqHconn;

    /**
     * Original: MQ-CONDITION-CODE S9(09) (line 45)
     * PIC clause: S9(09)
     */
    @Id
    @Column(name = "mq_condition_code", nullable = false)
    @JsonProperty("MQ_CONDITION_CODE")
    private Integer mqConditionCode;

    /**
     * Original: MQ-REASON-CODE S9(09) (line 46)
     * PIC clause: S9(09)
     */
    @Column(name = "mq_reason_code")
    @JsonProperty("MQ_REASON_CODE")
    private Integer mqReasonCode;

    /**
     * Original: MQ-HOBJ S9(09) (line 47)
     * PIC clause: S9(09)
     */
    @Column(name = "mq_hobj")
    @JsonProperty("MQ_HOBJ")
    private Integer mqHobj;

    /**
     * Original: MQ-OPTIONS S9(09) (line 48)
     * PIC clause: S9(09)
     */
    @Column(name = "mq_options")
    @JsonProperty("MQ_OPTIONS")
    private Integer mqOptions;

    /**
     * Original: MQ-BUFFER-LENGTH S9(09) (line 49)
     * PIC clause: S9(09)
     */
    @Column(name = "mq_buffer_length")
    @JsonProperty("MQ_BUFFER_LENGTH")
    private Integer mqBufferLength;

    /**
     * Original: MQ-BUFFER X(1000) (line 50)
     * PIC clause: X(1000)
     */
    @Column(name = "mq_buffer")
    @JsonProperty("MQ_BUFFER")
    private String mqBuffer;

    /**
     * Original: MQ-DATA-LENGTH S9(09) (line 51)
     * PIC clause: S9(09)
     */
    @Column(name = "mq_data_length")
    @JsonProperty("MQ_DATA_LENGTH")
    private Integer mqDataLength;

    /**
     * Original: MQ-CORRELID X(24) (line 52)
     * PIC clause: X(24)
     */
    @Column(name = "mq_correlid")
    @JsonProperty("MQ_CORRELID")
    private String mqCorrelid;

    /**
     * Original: MQ-MSG-ID X(24) (line 53)
     * PIC clause: X(24)
     */
    @Column(name = "mq_msg_id")
    @JsonProperty("MQ_MSG_ID")
    private String mqMsgId;

    /**
     * Original: MQ-MSG-COUNT 9(09) (line 54)
     * PIC clause: 9(09)
     */
    @Column(name = "mq_msg_count")
    @JsonProperty("MQ_MSG_COUNT")
    private Integer mqMsgCount;

    /**
     * Original: SAVE-CORELID X(24) (line 55)
     * PIC clause: X(24)
     */
    @Column(name = "save_corelid")
    @JsonProperty("SAVE_CORELID")
    private String saveCorelid;

    /**
     * Original: SAVE-MSGID X(24) (line 56)
     * PIC clause: X(24)
     */
    @Column(name = "save_msgid")
    @JsonProperty("SAVE_MSGID")
    private String saveMsgid;

    /**
     * Original: SAVE-REPLY2Q X(48) (line 57)
     * PIC clause: X(48)
     */
    @Column(name = "save_reply2q")
    @JsonProperty("SAVE_REPLY2Q")
    private String saveReply2q;

    /**
     * Original: MQ-ERROR-PARA X(25) (line 59)
     * PIC clause: X(25)
     */
    @Column(name = "mq_error_para")
    @JsonProperty("MQ_ERROR_PARA")
    private String mqErrorPara;

    /**
     * Original: MQ-APPL-RETURN-MESSAGE X(25) (line 61)
     * PIC clause: X(25)
     */
    @Column(name = "mq_appl_return_message")
    @JsonProperty("MQ_APPL_RETURN_MESSAGE")
    private String mqApplReturnMessage;

    /**
     * Original: MQ-APPL-CONDITION-CODE 9(02) (line 63)
     * PIC clause: 9(02)
     */
    @Column(name = "mq_appl_condition_code")
    @JsonProperty("MQ_APPL_CONDITION_CODE")
    private Integer mqApplConditionCode;

    /**
     * Original: MQ-APPL-REASON-CODE 9(05) (line 65)
     * PIC clause: 9(05)
     */
    @Column(name = "mq_appl_reason_code")
    @JsonProperty("MQ_APPL_REASON_CODE")
    private Integer mqApplReasonCode;

    /**
     * Original: MQ-APPL-QUEUE-NAME X(48) (line 67)
     * PIC clause: X(48)
     */
    @Column(name = "mq_appl_queue_name")
    @JsonProperty("MQ_APPL_QUEUE_NAME")
    private String mqApplQueueName;

    /**
     * Original: QMGR-NAME X(48) (line 93)
     * PIC clause: X(48)
     */
    @Column(name = "qmgr_name")
    @JsonProperty("QMGR_NAME")
    private String qmgrName;

    /**
     * Original: INPUT-QUEUE-NAME X(48) (line 94)
     * PIC clause: X(48)
     */
    @Column(name = "input_queue_name")
    @JsonProperty("INPUT_QUEUE_NAME")
    private String inputQueueName;

    /**
     * Original: REPLY-QUEUE-NAME X(48) (line 95)
     * PIC clause: X(48)
     */
    @Column(name = "reply_queue_name")
    @JsonProperty("REPLY_QUEUE_NAME")
    private String replyQueueName;

    /**
     * Original: ERROR-QUEUE-NAME X(48) (line 96)
     * PIC clause: X(48)
     */
    @Column(name = "error_queue_name")
    @JsonProperty("ERROR_QUEUE_NAME")
    private String errorQueueName;

    /**
     * Original: INPUT-QUEUE-HANDLE S9(09) (line 98)
     * PIC clause: S9(09)
     */
    @Column(name = "input_queue_handle")
    @JsonProperty("INPUT_QUEUE_HANDLE")
    private Integer inputQueueHandle;

    /**
     * Original: OUTPUT-QUEUE-HANDLE S9(09) (line 100)
     * PIC clause: S9(09)
     */
    @Column(name = "output_queue_handle")
    @JsonProperty("OUTPUT_QUEUE_HANDLE")
    private Integer outputQueueHandle;

    /**
     * Original: ERROR-QUEUE-HANDLE S9(09) (line 102)
     * PIC clause: S9(09)
     */
    @Column(name = "error_queue_handle")
    @JsonProperty("ERROR_QUEUE_HANDLE")
    private Integer errorQueueHandle;

    /**
     * Original: QMGR-HANDLE-CONN S9(09) (line 104)
     * PIC clause: S9(09)
     */
    @Column(name = "qmgr_handle_conn")
    @JsonProperty("QMGR_HANDLE_CONN")
    private Integer qmgrHandleConn;

    /**
     * Original: QUEUE-MESSAGE X(1000) (line 105)
     * PIC clause: X(1000)
     */
    @Column(name = "queue_message")
    @JsonProperty("QUEUE_MESSAGE")
    private String queueMessage;

    /**
     * Original: REQUEST-MESSAGE X(1000) (line 106)
     * PIC clause: X(1000)
     */
    @Column(name = "request_message")
    @JsonProperty("REQUEST_MESSAGE")
    private String requestMessage;

    /**
     * Original: REPLY-MESSAGE X(1000) (line 107)
     * PIC clause: X(1000)
     */
    @Column(name = "reply_message")
    @JsonProperty("REPLY_MESSAGE")
    private String replyMessage;

    /**
     * Original: ERROR-MESSAGE X(1000) (line 108)
     * PIC clause: X(1000)
     */
    @Column(name = "error_message")
    @JsonProperty("ERROR_MESSAGE")
    private String errorMessage;

    /**
     * Original: WS-FUNC X(04) (line 110)
     * PIC clause: X(04)
     */
    @Column(name = "ws_func")
    @JsonProperty("WS_FUNC")
    private String wsFunc;

    /**
     * Original: WS-KEY 9(11) (line 111)
     * PIC clause: 9(11)
     */
    @Column(name = "ws_key")
    @JsonProperty("WS_KEY")
    private Long wsKey;

    /**
     * Original: WS-FILLER X(985) (line 112)
     * PIC clause: X(985)
     */
    @Column(name = "ws_filler")
    @JsonProperty("WS_FILLER")
    private String wsFiller;

    /**
     * Original: LIT-ACCTFILENAME X(8) (line 115)
     * PIC clause: X(8)
     */
    @Column(name = "lit_acctfilename")
    @JsonProperty("LIT_ACCTFILENAME")
    private String litAcctfilename;

    /**
     * Original: WS-RESP-CD S9(09) (line 117)
     * PIC clause: S9(09)
     */
    @Column(name = "ws_resp_cd")
    @JsonProperty("WS_RESP_CD")
    private Integer wsRespCd;

    /**
     * Original: WS-REAS-CD S9(09) (line 119)
     * PIC clause: S9(09)
     */
    @Column(name = "ws_reas_cd")
    @JsonProperty("WS_REAS_CD")
    private Integer wsReasCd;

}
