package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: COPAUS2C
 * @citation cpy/COPAUS2C.cpy
 * 21 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "copaus2c")
public class Copaus2c implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: WS-PGMNAME X(08) (line 33)
     * PIC clause: X(08)
     */
    @Column(name = "ws_pgmname")
    @JsonProperty("WS_PGMNAME")
    private String wsPgmname;

    /**
     * Original: WS-LENGTH S9(4) (line 34)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_length")
    @JsonProperty("WS_LENGTH")
    private Integer wsLength;

    /**
     * Original: WS-AUTH-TIME 9(09) (line 35)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_auth_time")
    @JsonProperty("WS_AUTH_TIME")
    private Integer wsAuthTime;

    /**
     * Original: WS-AUTH-TIME-AN X(09) (line 36)
     * PIC clause: X(09)
     */
    @Column(name = "ws_auth_time_an")
    @JsonProperty("WS_AUTH_TIME_AN")
    private String wsAuthTimeAn;

    /**
     * Original: WS-AUTH-YY X(02) (line 39)
     * PIC clause: X(02)
     */
    @Column(name = "ws_auth_yy")
    @JsonProperty("WS_AUTH_YY")
    private String wsAuthYy;

    /**
     * Original: WS-AUTH-MM X(02) (line 41)
     * PIC clause: X(02)
     */
    @Column(name = "ws_auth_mm")
    @JsonProperty("WS_AUTH_MM")
    private String wsAuthMm;

    /**
     * Original: WS-AUTH-DD X(02) (line 43)
     * PIC clause: X(02)
     */
    @Column(name = "ws_auth_dd")
    @JsonProperty("WS_AUTH_DD")
    private String wsAuthDd;

    /**
     * Original: WS-AUTH-HH X(02) (line 45)
     * PIC clause: X(02)
     */
    @Column(name = "ws_auth_hh")
    @JsonProperty("WS_AUTH_HH")
    private String wsAuthHh;

    /**
     * Original: WS-AUTH-MI X(02) (line 47)
     * PIC clause: X(02)
     */
    @Column(name = "ws_auth_mi")
    @JsonProperty("WS_AUTH_MI")
    private String wsAuthMi;

    /**
     * Original: WS-AUTH-SS X(02) (line 49)
     * PIC clause: X(02)
     */
    @Column(name = "ws_auth_ss")
    @JsonProperty("WS_AUTH_SS")
    private String wsAuthSs;

    /**
     * Original: WS-AUTH-SSS X(03) (line 50)
     * PIC clause: X(03)
     */
    @Column(name = "ws_auth_sss")
    @JsonProperty("WS_AUTH_SSS")
    private String wsAuthSss;

    /**
     * Original: WS-ERR-FLG X(01) (line 52)
     * PIC clause: X(01)
     */
    @Column(name = "ws_err_flg")
    @JsonProperty("WS_ERR_FLG")
    private String wsErrFlg;

    /**
     * Original: WS-SQLCODE +9(06) (line 55)
     * PIC clause: +9(06)
     */
    @Id
    @Column(name = "ws_sqlcode", nullable = false)
    @JsonProperty("WS_SQLCODE")
    private String wsSqlcode;

    /**
     * Original: WS-SQLSTATE +9(09) (line 56)
     * PIC clause: +9(09)
     */
    @Column(name = "ws_sqlstate")
    @JsonProperty("WS_SQLSTATE")
    private String wsSqlstate;

    /**
     * Original: WS-ABS-TIME S9(15) (line 58)
     * PIC clause: S9(15)
     */
    @Column(name = "ws_abs_time")
    @JsonProperty("WS_ABS_TIME")
    private Long wsAbsTime;

    /**
     * Original: WS-CUR-DATE X(08) (line 59)
     * PIC clause: X(08)
     */
    @Column(name = "ws_cur_date")
    @JsonProperty("WS_CUR_DATE")
    private String wsCurDate;

    /**
     * Original: WS-ACCT-ID 9(11) (line 75)
     * PIC clause: 9(11)
     */
    @Column(name = "ws_acct_id")
    @JsonProperty("WS_ACCT_ID")
    private Long wsAcctId;

    /**
     * Original: WS-CUST-ID 9(9) (line 76)
     * PIC clause: 9(9)
     */
    @Column(name = "ws_cust_id")
    @JsonProperty("WS_CUST_ID")
    private Integer wsCustId;

    /**
     * Original: WS-FRD-ACTION X(01) (line 80)
     * PIC clause: X(01)
     */
    @Column(name = "ws_frd_action")
    @JsonProperty("WS_FRD_ACTION")
    private String wsFrdAction;

    /**
     * Original: WS-FRD-UPDATE-STATUS X(01) (line 83)
     * PIC clause: X(01)
     */
    @Column(name = "ws_frd_update_status")
    @JsonProperty("WS_FRD_UPDATE_STATUS")
    private String wsFrdUpdateStatus;

    /**
     * Original: WS-FRD-ACT-MSG X(50) (line 86)
     * PIC clause: X(50)
     */
    @Column(name = "ws_frd_act_msg")
    @JsonProperty("WS_FRD_ACT_MSG")
    private String wsFrdActMsg;

}
