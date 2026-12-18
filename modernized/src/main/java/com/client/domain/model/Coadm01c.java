package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: COADM01C
 * @citation cpy/COADM01C.cpy
 * 12 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "coadm01c")
public class Coadm01c implements Serializable {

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
     * Original: WS-OPTION-X X(02) (line 45)
     * PIC clause: X(02)
     */
    @Column(name = "ws_option_x")
    @JsonProperty("WS_OPTION_X")
    private String wsOptionX;

    /**
     * Original: WS-OPTION 9(02) (line 46)
     * PIC clause: 9(02)
     */
    @Column(name = "ws_option")
    @JsonProperty("WS_OPTION")
    private Integer wsOption;

    /**
     * Original: WS-IDX S9(04) (line 47)
     * PIC clause: S9(04)
     */
    @Column(name = "ws_idx")
    @JsonProperty("WS_IDX")
    private Integer wsIdx;

    /**
     * Original: WS-ADMIN-OPT-TXT X(40) (line 48)
     * PIC clause: X(40)
     */
    @Column(name = "ws_admin_opt_txt")
    @JsonProperty("WS_ADMIN_OPT_TXT")
    private String wsAdminOptTxt;

    /**
     * Original: LK-COMMAREA X(01) (line 68)
     * PIC clause: X(01)
     */
    @Column(name = "lk_commarea")
    @JsonProperty("LK_COMMAREA")
    private String lkCommarea;

}
