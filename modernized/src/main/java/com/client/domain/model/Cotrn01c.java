package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: COTRN01C
 * @citation cpy/COTRN01C.cpy
 * 17 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cotrn01c")
public class Cotrn01c implements Serializable {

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
     * Original: WS-RESP-CD S9(09) (line 43)
     * PIC clause: S9(09)
     */
    @Column(name = "ws_resp_cd")
    @JsonProperty("WS_RESP_CD")
    private Integer wsRespCd;

    /**
     * Original: WS-REAS-CD S9(09) (line 44)
     * PIC clause: S9(09)
     */
    @Column(name = "ws_reas_cd")
    @JsonProperty("WS_REAS_CD")
    private Integer wsReasCd;

    /**
     * Original: WS-USR-MODIFIED X(01) (line 45)
     * PIC clause: X(01)
     */
    @Column(name = "ws_usr_modified")
    @JsonProperty("WS_USR_MODIFIED")
    private String wsUsrModified;

    /**
     * Original: WS-TRAN-AMT +99999999 (line 49)
     * PIC clause: +99999999
     */
    @Column(name = "ws_tran_amt")
    @JsonProperty("WS_TRAN_AMT")
    private String wsTranAmt;

    /**
     * Original: WS-TRAN-DATE X(08) (line 50)
     * PIC clause: X(08)
     */
    @Column(name = "ws_tran_date")
    @JsonProperty("WS_TRAN_DATE")
    private String wsTranDate;

    /**
     * Original: CDEMO-CT01-TRNID-FIRST X(16) (line 54)
     * PIC clause: X(16)
     */
    @Column(name = "cdemo_ct01_trnid_first")
    @JsonProperty("CDEMO_CT01_TRNID_FIRST")
    private String cdemoCt01TrnidFirst;

    /**
     * Original: CDEMO-CT01-TRNID-LAST X(16) (line 55)
     * PIC clause: X(16)
     */
    @Column(name = "cdemo_ct01_trnid_last")
    @JsonProperty("CDEMO_CT01_TRNID_LAST")
    private String cdemoCt01TrnidLast;

    /**
     * Original: CDEMO-CT01-PAGE-NUM 9(08) (line 56)
     * PIC clause: 9(08)
     */
    @Column(name = "cdemo_ct01_page_num")
    @JsonProperty("CDEMO_CT01_PAGE_NUM")
    private Integer cdemoCt01PageNum;

    /**
     * Original: CDEMO-CT01-NEXT-PAGE-FLG X(01) (line 57)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_ct01_next_page_flg")
    @JsonProperty("CDEMO_CT01_NEXT_PAGE_FLG")
    private String cdemoCt01NextPageFlg;

    /**
     * Original: CDEMO-CT01-TRN-SEL-FLG X(01) (line 60)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_ct01_trn_sel_flg")
    @JsonProperty("CDEMO_CT01_TRN_SEL_FLG")
    private String cdemoCt01TrnSelFlg;

    /**
     * Original: CDEMO-CT01-TRN-SELECTED X(16) (line 61)
     * PIC clause: X(16)
     */
    @Column(name = "cdemo_ct01_trn_selected")
    @JsonProperty("CDEMO_CT01_TRN_SELECTED")
    private String cdemoCt01TrnSelected;

    /**
     * Original: LK-COMMAREA X(01) (line 79)
     * PIC clause: X(01)
     */
    @Column(name = "lk_commarea")
    @JsonProperty("LK_COMMAREA")
    private String lkCommarea;

}
