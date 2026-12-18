package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: COSGN00C
 * @citation cpy/COSGN00C.cpy
 * 10 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cosgn00c")
public class Cosgn00c implements Serializable {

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
     * Original: WS-USER-ID X(08) (line 45)
     * PIC clause: X(08)
     */
    @Column(name = "ws_user_id")
    @JsonProperty("WS_USER_ID")
    private String wsUserId;

    /**
     * Original: WS-USER-PWD X(08) (line 46)
     * PIC clause: X(08)
     */
    @Column(name = "ws_user_pwd")
    @JsonProperty("WS_USER_PWD")
    private String wsUserPwd;

    /**
     * Original: LK-COMMAREA X(01) (line 66)
     * PIC clause: X(01)
     */
    @Column(name = "lk_commarea")
    @JsonProperty("LK_COMMAREA")
    private String lkCommarea;

}
