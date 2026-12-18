package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: COTRN00C
 * @citation cpy/COTRN00C.cpy
 * 21 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cotrn00c")
public class Cotrn00c implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: WS-PGMNAME X(08) (line 36)
     * PIC clause: X(08)
     */
    @Column(name = "ws_pgmname")
    @JsonProperty("WS_PGMNAME")
    private String wsPgmname;

    /**
     * Original: WS-TRANID X(04) (line 37)
     * PIC clause: X(04)
     */
    @Id
    @Column(name = "ws_tranid", nullable = false)
    @JsonProperty("WS_TRANID")
    private String wsTranid;

    /**
     * Original: WS-MESSAGE X(80) (line 38)
     * PIC clause: X(80)
     */
    @Column(name = "ws_message")
    @JsonProperty("WS_MESSAGE")
    private String wsMessage;

    /**
     * Original: WS-TRANSACT-FILE X(08) (line 39)
     * PIC clause: X(08)
     */
    @Column(name = "ws_transact_file")
    @JsonProperty("WS_TRANSACT_FILE")
    private String wsTransactFile;

    /**
     * Original: WS-ERR-FLG X(01) (line 40)
     * PIC clause: X(01)
     */
    @Column(name = "ws_err_flg")
    @JsonProperty("WS_ERR_FLG")
    private String wsErrFlg;

    /**
     * Original: WS-TRANSACT-EOF X(01) (line 43)
     * PIC clause: X(01)
     */
    @Column(name = "ws_transact_eof")
    @JsonProperty("WS_TRANSACT_EOF")
    private String wsTransactEof;

    /**
     * Original: WS-SEND-ERASE-FLG X(01) (line 46)
     * PIC clause: X(01)
     */
    @Column(name = "ws_send_erase_flg")
    @JsonProperty("WS_SEND_ERASE_FLG")
    private String wsSendEraseFlg;

    /**
     * Original: WS-RESP-CD S9(09) (line 50)
     * PIC clause: S9(09)
     */
    @Column(name = "ws_resp_cd")
    @JsonProperty("WS_RESP_CD")
    private Integer wsRespCd;

    /**
     * Original: WS-REAS-CD S9(09) (line 51)
     * PIC clause: S9(09)
     */
    @Column(name = "ws_reas_cd")
    @JsonProperty("WS_REAS_CD")
    private Integer wsReasCd;

    /**
     * Original: WS-REC-COUNT S9(04) (line 52)
     * PIC clause: S9(04)
     */
    @Column(name = "ws_rec_count")
    @JsonProperty("WS_REC_COUNT")
    private Integer wsRecCount;

    /**
     * Original: WS-IDX S9(04) (line 53)
     * PIC clause: S9(04)
     */
    @Column(name = "ws_idx")
    @JsonProperty("WS_IDX")
    private Integer wsIdx;

    /**
     * Original: WS-PAGE-NUM S9(04) (line 54)
     * PIC clause: S9(04)
     */
    @Column(name = "ws_page_num")
    @JsonProperty("WS_PAGE_NUM")
    private Integer wsPageNum;

    /**
     * Original: WS-TRAN-AMT +99999999 (line 56)
     * PIC clause: +99999999
     */
    @Column(name = "ws_tran_amt")
    @JsonProperty("WS_TRAN_AMT")
    private String wsTranAmt;

    /**
     * Original: WS-TRAN-DATE X(08) (line 57)
     * PIC clause: X(08)
     */
    @Column(name = "ws_tran_date")
    @JsonProperty("WS_TRAN_DATE")
    private String wsTranDate;

    /**
     * Original: CDEMO-CT00-TRNID-FIRST X(16) (line 63)
     * PIC clause: X(16)
     */
    @Column(name = "cdemo_ct00_trnid_first")
    @JsonProperty("CDEMO_CT00_TRNID_FIRST")
    private String cdemoCt00TrnidFirst;

    /**
     * Original: CDEMO-CT00-TRNID-LAST X(16) (line 64)
     * PIC clause: X(16)
     */
    @Column(name = "cdemo_ct00_trnid_last")
    @JsonProperty("CDEMO_CT00_TRNID_LAST")
    private String cdemoCt00TrnidLast;

    /**
     * Original: CDEMO-CT00-PAGE-NUM 9(08) (line 65)
     * PIC clause: 9(08)
     */
    @Column(name = "cdemo_ct00_page_num")
    @JsonProperty("CDEMO_CT00_PAGE_NUM")
    private Integer cdemoCt00PageNum;

    /**
     * Original: CDEMO-CT00-NEXT-PAGE-FLG X(01) (line 66)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_ct00_next_page_flg")
    @JsonProperty("CDEMO_CT00_NEXT_PAGE_FLG")
    private String cdemoCt00NextPageFlg;

    /**
     * Original: CDEMO-CT00-TRN-SEL-FLG X(01) (line 69)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_ct00_trn_sel_flg")
    @JsonProperty("CDEMO_CT00_TRN_SEL_FLG")
    private String cdemoCt00TrnSelFlg;

    /**
     * Original: CDEMO-CT00-TRN-SELECTED X(16) (line 70)
     * PIC clause: X(16)
     */
    @Column(name = "cdemo_ct00_trn_selected")
    @JsonProperty("CDEMO_CT00_TRN_SELECTED")
    private String cdemoCt00TrnSelected;

    /**
     * Original: LK-COMMAREA X(01) (line 88)
     * PIC clause: X(01)
     */
    @Column(name = "lk_commarea")
    @JsonProperty("LK_COMMAREA")
    private String lkCommarea;

}
