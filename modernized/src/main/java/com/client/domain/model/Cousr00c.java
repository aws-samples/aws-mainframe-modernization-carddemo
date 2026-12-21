package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: COUSR00C
 * @citation cpy/COUSR00C.cpy
 * 113 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cousr00c")
public class Cousr00c implements Serializable {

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
     * Original: WS-USER-SEC-EOF X(01) (line 43)
     * PIC clause: X(01)
     */
    @Column(name = "ws_user_sec_eof")
    @JsonProperty("WS_USER_SEC_EOF")
    private String wsUserSecEof;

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
     * Original: USER-SEL X(01) (line 58)
     * PIC clause: X(01)
     */
    @Column(name = "user_sel")
    @JsonProperty("USER_SEL")
    private String userSel;

    /**
     * Original: USER-SEL X(01) occurrence 2 (line 58)
     * PIC clause: X(01)
     */
    @Column(name = "user_sel_2")
    @JsonProperty("USER_SEL_2")
    private String userSel2;

    /**
     * Original: USER-SEL X(01) occurrence 3 (line 58)
     * PIC clause: X(01)
     */
    @Column(name = "user_sel_3")
    @JsonProperty("USER_SEL_3")
    private String userSel3;

    /**
     * Original: USER-SEL X(01) occurrence 4 (line 58)
     * PIC clause: X(01)
     */
    @Column(name = "user_sel_4")
    @JsonProperty("USER_SEL_4")
    private String userSel4;

    /**
     * Original: USER-SEL X(01) occurrence 5 (line 58)
     * PIC clause: X(01)
     */
    @Column(name = "user_sel_5")
    @JsonProperty("USER_SEL_5")
    private String userSel5;

    /**
     * Original: USER-SEL X(01) occurrence 6 (line 58)
     * PIC clause: X(01)
     */
    @Column(name = "user_sel_6")
    @JsonProperty("USER_SEL_6")
    private String userSel6;

    /**
     * Original: USER-SEL X(01) occurrence 7 (line 58)
     * PIC clause: X(01)
     */
    @Column(name = "user_sel_7")
    @JsonProperty("USER_SEL_7")
    private String userSel7;

    /**
     * Original: USER-SEL X(01) occurrence 8 (line 58)
     * PIC clause: X(01)
     */
    @Column(name = "user_sel_8")
    @JsonProperty("USER_SEL_8")
    private String userSel8;

    /**
     * Original: USER-SEL X(01) occurrence 9 (line 58)
     * PIC clause: X(01)
     */
    @Column(name = "user_sel_9")
    @JsonProperty("USER_SEL_9")
    private String userSel9;

    /**
     * Original: USER-SEL X(01) occurrence 10 (line 58)
     * PIC clause: X(01)
     */
    @Column(name = "user_sel_10")
    @JsonProperty("USER_SEL_10")
    private String userSel10;

    /**
     * Original: USER-ID X(08) (line 60)
     * PIC clause: X(08)
     */
    @Column(name = "user_id")
    @JsonProperty("USER_ID")
    private String userId;

    /**
     * Original: USER-ID X(08) occurrence 2 (line 60)
     * PIC clause: X(08)
     */
    @Column(name = "user_id_2")
    @JsonProperty("USER_ID_2")
    private String userId2;

    /**
     * Original: USER-ID X(08) occurrence 3 (line 60)
     * PIC clause: X(08)
     */
    @Column(name = "user_id_3")
    @JsonProperty("USER_ID_3")
    private String userId3;

    /**
     * Original: USER-ID X(08) occurrence 4 (line 60)
     * PIC clause: X(08)
     */
    @Column(name = "user_id_4")
    @JsonProperty("USER_ID_4")
    private String userId4;

    /**
     * Original: USER-ID X(08) occurrence 5 (line 60)
     * PIC clause: X(08)
     */
    @Column(name = "user_id_5")
    @JsonProperty("USER_ID_5")
    private String userId5;

    /**
     * Original: USER-ID X(08) occurrence 6 (line 60)
     * PIC clause: X(08)
     */
    @Column(name = "user_id_6")
    @JsonProperty("USER_ID_6")
    private String userId6;

    /**
     * Original: USER-ID X(08) occurrence 7 (line 60)
     * PIC clause: X(08)
     */
    @Column(name = "user_id_7")
    @JsonProperty("USER_ID_7")
    private String userId7;

    /**
     * Original: USER-ID X(08) occurrence 8 (line 60)
     * PIC clause: X(08)
     */
    @Column(name = "user_id_8")
    @JsonProperty("USER_ID_8")
    private String userId8;

    /**
     * Original: USER-ID X(08) occurrence 9 (line 60)
     * PIC clause: X(08)
     */
    @Column(name = "user_id_9")
    @JsonProperty("USER_ID_9")
    private String userId9;

    /**
     * Original: USER-ID X(08) occurrence 10 (line 60)
     * PIC clause: X(08)
     */
    @Column(name = "user_id_10")
    @JsonProperty("USER_ID_10")
    private String userId10;

    /**
     * Original: USER-NAME X(25) (line 62)
     * PIC clause: X(25)
     */
    @Column(name = "user_name")
    @JsonProperty("USER_NAME")
    private String userName;

    /**
     * Original: USER-NAME X(25) occurrence 2 (line 62)
     * PIC clause: X(25)
     */
    @Column(name = "user_name_2")
    @JsonProperty("USER_NAME_2")
    private String userName2;

    /**
     * Original: USER-NAME X(25) occurrence 3 (line 62)
     * PIC clause: X(25)
     */
    @Column(name = "user_name_3")
    @JsonProperty("USER_NAME_3")
    private String userName3;

    /**
     * Original: USER-NAME X(25) occurrence 4 (line 62)
     * PIC clause: X(25)
     */
    @Column(name = "user_name_4")
    @JsonProperty("USER_NAME_4")
    private String userName4;

    /**
     * Original: USER-NAME X(25) occurrence 5 (line 62)
     * PIC clause: X(25)
     */
    @Column(name = "user_name_5")
    @JsonProperty("USER_NAME_5")
    private String userName5;

    /**
     * Original: USER-NAME X(25) occurrence 6 (line 62)
     * PIC clause: X(25)
     */
    @Column(name = "user_name_6")
    @JsonProperty("USER_NAME_6")
    private String userName6;

    /**
     * Original: USER-NAME X(25) occurrence 7 (line 62)
     * PIC clause: X(25)
     */
    @Column(name = "user_name_7")
    @JsonProperty("USER_NAME_7")
    private String userName7;

    /**
     * Original: USER-NAME X(25) occurrence 8 (line 62)
     * PIC clause: X(25)
     */
    @Column(name = "user_name_8")
    @JsonProperty("USER_NAME_8")
    private String userName8;

    /**
     * Original: USER-NAME X(25) occurrence 9 (line 62)
     * PIC clause: X(25)
     */
    @Column(name = "user_name_9")
    @JsonProperty("USER_NAME_9")
    private String userName9;

    /**
     * Original: USER-NAME X(25) occurrence 10 (line 62)
     * PIC clause: X(25)
     */
    @Column(name = "user_name_10")
    @JsonProperty("USER_NAME_10")
    private String userName10;

    /**
     * Original: USER-TYPE X(08) (line 64)
     * PIC clause: X(08)
     */
    @Column(name = "user_type")
    @JsonProperty("USER_TYPE")
    private String userType;

    /**
     * Original: USER-TYPE X(08) occurrence 2 (line 64)
     * PIC clause: X(08)
     */
    @Column(name = "user_type_2")
    @JsonProperty("USER_TYPE_2")
    private String userType2;

    /**
     * Original: USER-TYPE X(08) occurrence 3 (line 64)
     * PIC clause: X(08)
     */
    @Column(name = "user_type_3")
    @JsonProperty("USER_TYPE_3")
    private String userType3;

    /**
     * Original: USER-TYPE X(08) occurrence 4 (line 64)
     * PIC clause: X(08)
     */
    @Column(name = "user_type_4")
    @JsonProperty("USER_TYPE_4")
    private String userType4;

    /**
     * Original: USER-TYPE X(08) occurrence 5 (line 64)
     * PIC clause: X(08)
     */
    @Column(name = "user_type_5")
    @JsonProperty("USER_TYPE_5")
    private String userType5;

    /**
     * Original: USER-TYPE X(08) occurrence 6 (line 64)
     * PIC clause: X(08)
     */
    @Column(name = "user_type_6")
    @JsonProperty("USER_TYPE_6")
    private String userType6;

    /**
     * Original: USER-TYPE X(08) occurrence 7 (line 64)
     * PIC clause: X(08)
     */
    @Column(name = "user_type_7")
    @JsonProperty("USER_TYPE_7")
    private String userType7;

    /**
     * Original: USER-TYPE X(08) occurrence 8 (line 64)
     * PIC clause: X(08)
     */
    @Column(name = "user_type_8")
    @JsonProperty("USER_TYPE_8")
    private String userType8;

    /**
     * Original: USER-TYPE X(08) occurrence 9 (line 64)
     * PIC clause: X(08)
     */
    @Column(name = "user_type_9")
    @JsonProperty("USER_TYPE_9")
    private String userType9;

    /**
     * Original: USER-TYPE X(08) occurrence 10 (line 64)
     * PIC clause: X(08)
     */
    @Column(name = "user_type_10")
    @JsonProperty("USER_TYPE_10")
    private String userType10;

    /**
     * Original: CDEMO-CU00-USRID-FIRST X(08) (line 68)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usrid_first")
    @JsonProperty("CDEMO_CU00_USRID_FIRST")
    private String cdemoCu00UsridFirst;

    /**
     * Original: CDEMO-CU00-USRID-FIRST X(08) occurrence 2 (line 68)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usrid_first_2")
    @JsonProperty("CDEMO_CU00_USRID_FIRST_2")
    private String cdemoCu00UsridFirst2;

    /**
     * Original: CDEMO-CU00-USRID-FIRST X(08) occurrence 3 (line 68)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usrid_first_3")
    @JsonProperty("CDEMO_CU00_USRID_FIRST_3")
    private String cdemoCu00UsridFirst3;

    /**
     * Original: CDEMO-CU00-USRID-FIRST X(08) occurrence 4 (line 68)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usrid_first_4")
    @JsonProperty("CDEMO_CU00_USRID_FIRST_4")
    private String cdemoCu00UsridFirst4;

    /**
     * Original: CDEMO-CU00-USRID-FIRST X(08) occurrence 5 (line 68)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usrid_first_5")
    @JsonProperty("CDEMO_CU00_USRID_FIRST_5")
    private String cdemoCu00UsridFirst5;

    /**
     * Original: CDEMO-CU00-USRID-FIRST X(08) occurrence 6 (line 68)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usrid_first_6")
    @JsonProperty("CDEMO_CU00_USRID_FIRST_6")
    private String cdemoCu00UsridFirst6;

    /**
     * Original: CDEMO-CU00-USRID-FIRST X(08) occurrence 7 (line 68)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usrid_first_7")
    @JsonProperty("CDEMO_CU00_USRID_FIRST_7")
    private String cdemoCu00UsridFirst7;

    /**
     * Original: CDEMO-CU00-USRID-FIRST X(08) occurrence 8 (line 68)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usrid_first_8")
    @JsonProperty("CDEMO_CU00_USRID_FIRST_8")
    private String cdemoCu00UsridFirst8;

    /**
     * Original: CDEMO-CU00-USRID-FIRST X(08) occurrence 9 (line 68)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usrid_first_9")
    @JsonProperty("CDEMO_CU00_USRID_FIRST_9")
    private String cdemoCu00UsridFirst9;

    /**
     * Original: CDEMO-CU00-USRID-FIRST X(08) occurrence 10 (line 68)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usrid_first_10")
    @JsonProperty("CDEMO_CU00_USRID_FIRST_10")
    private String cdemoCu00UsridFirst10;

    /**
     * Original: CDEMO-CU00-USRID-LAST X(08) (line 69)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usrid_last")
    @JsonProperty("CDEMO_CU00_USRID_LAST")
    private String cdemoCu00UsridLast;

    /**
     * Original: CDEMO-CU00-USRID-LAST X(08) occurrence 2 (line 69)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usrid_last_2")
    @JsonProperty("CDEMO_CU00_USRID_LAST_2")
    private String cdemoCu00UsridLast2;

    /**
     * Original: CDEMO-CU00-USRID-LAST X(08) occurrence 3 (line 69)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usrid_last_3")
    @JsonProperty("CDEMO_CU00_USRID_LAST_3")
    private String cdemoCu00UsridLast3;

    /**
     * Original: CDEMO-CU00-USRID-LAST X(08) occurrence 4 (line 69)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usrid_last_4")
    @JsonProperty("CDEMO_CU00_USRID_LAST_4")
    private String cdemoCu00UsridLast4;

    /**
     * Original: CDEMO-CU00-USRID-LAST X(08) occurrence 5 (line 69)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usrid_last_5")
    @JsonProperty("CDEMO_CU00_USRID_LAST_5")
    private String cdemoCu00UsridLast5;

    /**
     * Original: CDEMO-CU00-USRID-LAST X(08) occurrence 6 (line 69)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usrid_last_6")
    @JsonProperty("CDEMO_CU00_USRID_LAST_6")
    private String cdemoCu00UsridLast6;

    /**
     * Original: CDEMO-CU00-USRID-LAST X(08) occurrence 7 (line 69)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usrid_last_7")
    @JsonProperty("CDEMO_CU00_USRID_LAST_7")
    private String cdemoCu00UsridLast7;

    /**
     * Original: CDEMO-CU00-USRID-LAST X(08) occurrence 8 (line 69)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usrid_last_8")
    @JsonProperty("CDEMO_CU00_USRID_LAST_8")
    private String cdemoCu00UsridLast8;

    /**
     * Original: CDEMO-CU00-USRID-LAST X(08) occurrence 9 (line 69)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usrid_last_9")
    @JsonProperty("CDEMO_CU00_USRID_LAST_9")
    private String cdemoCu00UsridLast9;

    /**
     * Original: CDEMO-CU00-USRID-LAST X(08) occurrence 10 (line 69)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usrid_last_10")
    @JsonProperty("CDEMO_CU00_USRID_LAST_10")
    private String cdemoCu00UsridLast10;

    /**
     * Original: CDEMO-CU00-PAGE-NUM 9(08) (line 70)
     * PIC clause: 9(08)
     */
    @Column(name = "cdemo_cu00_page_num")
    @JsonProperty("CDEMO_CU00_PAGE_NUM")
    private Integer cdemoCu00PageNum;

    /**
     * Original: CDEMO-CU00-PAGE-NUM 9(08) occurrence 2 (line 70)
     * PIC clause: 9(08)
     */
    @Column(name = "cdemo_cu00_page_num_2")
    @JsonProperty("CDEMO_CU00_PAGE_NUM_2")
    private Integer cdemoCu00PageNum2;

    /**
     * Original: CDEMO-CU00-PAGE-NUM 9(08) occurrence 3 (line 70)
     * PIC clause: 9(08)
     */
    @Column(name = "cdemo_cu00_page_num_3")
    @JsonProperty("CDEMO_CU00_PAGE_NUM_3")
    private Integer cdemoCu00PageNum3;

    /**
     * Original: CDEMO-CU00-PAGE-NUM 9(08) occurrence 4 (line 70)
     * PIC clause: 9(08)
     */
    @Column(name = "cdemo_cu00_page_num_4")
    @JsonProperty("CDEMO_CU00_PAGE_NUM_4")
    private Integer cdemoCu00PageNum4;

    /**
     * Original: CDEMO-CU00-PAGE-NUM 9(08) occurrence 5 (line 70)
     * PIC clause: 9(08)
     */
    @Column(name = "cdemo_cu00_page_num_5")
    @JsonProperty("CDEMO_CU00_PAGE_NUM_5")
    private Integer cdemoCu00PageNum5;

    /**
     * Original: CDEMO-CU00-PAGE-NUM 9(08) occurrence 6 (line 70)
     * PIC clause: 9(08)
     */
    @Column(name = "cdemo_cu00_page_num_6")
    @JsonProperty("CDEMO_CU00_PAGE_NUM_6")
    private Integer cdemoCu00PageNum6;

    /**
     * Original: CDEMO-CU00-PAGE-NUM 9(08) occurrence 7 (line 70)
     * PIC clause: 9(08)
     */
    @Column(name = "cdemo_cu00_page_num_7")
    @JsonProperty("CDEMO_CU00_PAGE_NUM_7")
    private Integer cdemoCu00PageNum7;

    /**
     * Original: CDEMO-CU00-PAGE-NUM 9(08) occurrence 8 (line 70)
     * PIC clause: 9(08)
     */
    @Column(name = "cdemo_cu00_page_num_8")
    @JsonProperty("CDEMO_CU00_PAGE_NUM_8")
    private Integer cdemoCu00PageNum8;

    /**
     * Original: CDEMO-CU00-PAGE-NUM 9(08) occurrence 9 (line 70)
     * PIC clause: 9(08)
     */
    @Column(name = "cdemo_cu00_page_num_9")
    @JsonProperty("CDEMO_CU00_PAGE_NUM_9")
    private Integer cdemoCu00PageNum9;

    /**
     * Original: CDEMO-CU00-PAGE-NUM 9(08) occurrence 10 (line 70)
     * PIC clause: 9(08)
     */
    @Column(name = "cdemo_cu00_page_num_10")
    @JsonProperty("CDEMO_CU00_PAGE_NUM_10")
    private Integer cdemoCu00PageNum10;

    /**
     * Original: CDEMO-CU00-NEXT-PAGE-FLG X(01) (line 71)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cu00_next_page_flg")
    @JsonProperty("CDEMO_CU00_NEXT_PAGE_FLG")
    private String cdemoCu00NextPageFlg;

    /**
     * Original: CDEMO-CU00-NEXT-PAGE-FLG X(01) occurrence 2 (line 71)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cu00_next_page_flg_2")
    @JsonProperty("CDEMO_CU00_NEXT_PAGE_FLG_2")
    private String cdemoCu00NextPageFlg2;

    /**
     * Original: CDEMO-CU00-NEXT-PAGE-FLG X(01) occurrence 3 (line 71)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cu00_next_page_flg_3")
    @JsonProperty("CDEMO_CU00_NEXT_PAGE_FLG_3")
    private String cdemoCu00NextPageFlg3;

    /**
     * Original: CDEMO-CU00-NEXT-PAGE-FLG X(01) occurrence 4 (line 71)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cu00_next_page_flg_4")
    @JsonProperty("CDEMO_CU00_NEXT_PAGE_FLG_4")
    private String cdemoCu00NextPageFlg4;

    /**
     * Original: CDEMO-CU00-NEXT-PAGE-FLG X(01) occurrence 5 (line 71)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cu00_next_page_flg_5")
    @JsonProperty("CDEMO_CU00_NEXT_PAGE_FLG_5")
    private String cdemoCu00NextPageFlg5;

    /**
     * Original: CDEMO-CU00-NEXT-PAGE-FLG X(01) occurrence 6 (line 71)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cu00_next_page_flg_6")
    @JsonProperty("CDEMO_CU00_NEXT_PAGE_FLG_6")
    private String cdemoCu00NextPageFlg6;

    /**
     * Original: CDEMO-CU00-NEXT-PAGE-FLG X(01) occurrence 7 (line 71)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cu00_next_page_flg_7")
    @JsonProperty("CDEMO_CU00_NEXT_PAGE_FLG_7")
    private String cdemoCu00NextPageFlg7;

    /**
     * Original: CDEMO-CU00-NEXT-PAGE-FLG X(01) occurrence 8 (line 71)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cu00_next_page_flg_8")
    @JsonProperty("CDEMO_CU00_NEXT_PAGE_FLG_8")
    private String cdemoCu00NextPageFlg8;

    /**
     * Original: CDEMO-CU00-NEXT-PAGE-FLG X(01) occurrence 9 (line 71)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cu00_next_page_flg_9")
    @JsonProperty("CDEMO_CU00_NEXT_PAGE_FLG_9")
    private String cdemoCu00NextPageFlg9;

    /**
     * Original: CDEMO-CU00-NEXT-PAGE-FLG X(01) occurrence 10 (line 71)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cu00_next_page_flg_10")
    @JsonProperty("CDEMO_CU00_NEXT_PAGE_FLG_10")
    private String cdemoCu00NextPageFlg10;

    /**
     * Original: CDEMO-CU00-USR-SEL-FLG X(01) (line 74)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cu00_usr_sel_flg")
    @JsonProperty("CDEMO_CU00_USR_SEL_FLG")
    private String cdemoCu00UsrSelFlg;

    /**
     * Original: CDEMO-CU00-USR-SEL-FLG X(01) occurrence 2 (line 74)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cu00_usr_sel_flg_2")
    @JsonProperty("CDEMO_CU00_USR_SEL_FLG_2")
    private String cdemoCu00UsrSelFlg2;

    /**
     * Original: CDEMO-CU00-USR-SEL-FLG X(01) occurrence 3 (line 74)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cu00_usr_sel_flg_3")
    @JsonProperty("CDEMO_CU00_USR_SEL_FLG_3")
    private String cdemoCu00UsrSelFlg3;

    /**
     * Original: CDEMO-CU00-USR-SEL-FLG X(01) occurrence 4 (line 74)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cu00_usr_sel_flg_4")
    @JsonProperty("CDEMO_CU00_USR_SEL_FLG_4")
    private String cdemoCu00UsrSelFlg4;

    /**
     * Original: CDEMO-CU00-USR-SEL-FLG X(01) occurrence 5 (line 74)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cu00_usr_sel_flg_5")
    @JsonProperty("CDEMO_CU00_USR_SEL_FLG_5")
    private String cdemoCu00UsrSelFlg5;

    /**
     * Original: CDEMO-CU00-USR-SEL-FLG X(01) occurrence 6 (line 74)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cu00_usr_sel_flg_6")
    @JsonProperty("CDEMO_CU00_USR_SEL_FLG_6")
    private String cdemoCu00UsrSelFlg6;

    /**
     * Original: CDEMO-CU00-USR-SEL-FLG X(01) occurrence 7 (line 74)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cu00_usr_sel_flg_7")
    @JsonProperty("CDEMO_CU00_USR_SEL_FLG_7")
    private String cdemoCu00UsrSelFlg7;

    /**
     * Original: CDEMO-CU00-USR-SEL-FLG X(01) occurrence 8 (line 74)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cu00_usr_sel_flg_8")
    @JsonProperty("CDEMO_CU00_USR_SEL_FLG_8")
    private String cdemoCu00UsrSelFlg8;

    /**
     * Original: CDEMO-CU00-USR-SEL-FLG X(01) occurrence 9 (line 74)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cu00_usr_sel_flg_9")
    @JsonProperty("CDEMO_CU00_USR_SEL_FLG_9")
    private String cdemoCu00UsrSelFlg9;

    /**
     * Original: CDEMO-CU00-USR-SEL-FLG X(01) occurrence 10 (line 74)
     * PIC clause: X(01)
     */
    @Column(name = "cdemo_cu00_usr_sel_flg_10")
    @JsonProperty("CDEMO_CU00_USR_SEL_FLG_10")
    private String cdemoCu00UsrSelFlg10;

    /**
     * Original: CDEMO-CU00-USR-SELECTED X(08) (line 75)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usr_selected")
    @JsonProperty("CDEMO_CU00_USR_SELECTED")
    private String cdemoCu00UsrSelected;

    /**
     * Original: CDEMO-CU00-USR-SELECTED X(08) occurrence 2 (line 75)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usr_selected_2")
    @JsonProperty("CDEMO_CU00_USR_SELECTED_2")
    private String cdemoCu00UsrSelected2;

    /**
     * Original: CDEMO-CU00-USR-SELECTED X(08) occurrence 3 (line 75)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usr_selected_3")
    @JsonProperty("CDEMO_CU00_USR_SELECTED_3")
    private String cdemoCu00UsrSelected3;

    /**
     * Original: CDEMO-CU00-USR-SELECTED X(08) occurrence 4 (line 75)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usr_selected_4")
    @JsonProperty("CDEMO_CU00_USR_SELECTED_4")
    private String cdemoCu00UsrSelected4;

    /**
     * Original: CDEMO-CU00-USR-SELECTED X(08) occurrence 5 (line 75)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usr_selected_5")
    @JsonProperty("CDEMO_CU00_USR_SELECTED_5")
    private String cdemoCu00UsrSelected5;

    /**
     * Original: CDEMO-CU00-USR-SELECTED X(08) occurrence 6 (line 75)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usr_selected_6")
    @JsonProperty("CDEMO_CU00_USR_SELECTED_6")
    private String cdemoCu00UsrSelected6;

    /**
     * Original: CDEMO-CU00-USR-SELECTED X(08) occurrence 7 (line 75)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usr_selected_7")
    @JsonProperty("CDEMO_CU00_USR_SELECTED_7")
    private String cdemoCu00UsrSelected7;

    /**
     * Original: CDEMO-CU00-USR-SELECTED X(08) occurrence 8 (line 75)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usr_selected_8")
    @JsonProperty("CDEMO_CU00_USR_SELECTED_8")
    private String cdemoCu00UsrSelected8;

    /**
     * Original: CDEMO-CU00-USR-SELECTED X(08) occurrence 9 (line 75)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usr_selected_9")
    @JsonProperty("CDEMO_CU00_USR_SELECTED_9")
    private String cdemoCu00UsrSelected9;

    /**
     * Original: CDEMO-CU00-USR-SELECTED X(08) occurrence 10 (line 75)
     * PIC clause: X(08)
     */
    @Column(name = "cdemo_cu00_usr_selected_10")
    @JsonProperty("CDEMO_CU00_USR_SELECTED_10")
    private String cdemoCu00UsrSelected10;

    /**
     * Original: LK-COMMAREA X(01) (line 91)
     * PIC clause: X(01)
     */
    @Column(name = "lk_commarea")
    @JsonProperty("LK_COMMAREA")
    private String lkCommarea;

}
