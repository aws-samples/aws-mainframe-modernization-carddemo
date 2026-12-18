package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: COUSR03C
 * @citation cpy/COUSR03C.cpy
 * 15 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cousr03c")
public class Cousr03c implements Serializable {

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
     * Original: WS-USRSEC-FILE X(08) (line 39)
     * PIC clause: X(08)
     */
    @Column(name = "ws_usrsec_file")
    @JsonProperty("WS_USRSEC_FILE")
    private String wsUsrsecFile;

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
     * Original: CDEMO-CU03-USRID-FIRST X(08) (line 51)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu03_usrid_first")
    @JsonProperty("CDEMO_CU03_USRID_FIRST")
    private String cdemoCu03UsridFirst;

    /**
     * Original: CDEMO-CU03-USRID-LAST X(08) (line 52)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu03_usrid_last")
    @JsonProperty("CDEMO_CU03_USRID_LAST")
    private String cdemoCu03UsridLast;

    /**
     * Original: CDEMO-CU03-PAGE-NUM 9(08) (line 53)
     * PIC clause: 9(08)
     */
    @Column(name = "cdemo_cu03_page_num")
    @JsonProperty("CDEMO_CU03_PAGE_NUM")
    private Integer cdemoCu03PageNum;

    /**
     * Original: CDEMO-CU03-NEXT-PAGE-FLG X(01) (line 54)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cu03_next_page_flg")
    @JsonProperty("CDEMO_CU03_NEXT_PAGE_FLG")
    private String cdemoCu03NextPageFlg;

    /**
     * Original: CDEMO-CU03-USR-SEL-FLG X(01) (line 57)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cu03_usr_sel_flg")
    @JsonProperty("CDEMO_CU03_USR_SEL_FLG")
    private String cdemoCu03UsrSelFlg;

    /**
     * Original: CDEMO-CU03-USR-SELECTED X(08) (line 58)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu03_usr_selected")
    @JsonProperty("CDEMO_CU03_USR_SELECTED")
    private String cdemoCu03UsrSelected;

    /**
     * Original: LK-COMMAREA X(01) (line 75)
     * PIC clause: X(01)
     */
    @Column(name = "lk_commarea")
    @JsonProperty("LK_COMMAREA")
    private String lkCommarea;

}
