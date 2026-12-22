package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: COTRTUPC
 * @citation cpy/COTRTUPC.cpy
 * 59 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cotrtupc")
public class Cotrtupc implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: WS-RESP-CD S9(09) (line 40)
     * PIC clause: S9(09)
     */
    @Column(name = "ws_resp_cd")
    @JsonProperty("WS_RESP_CD")
    private Integer wsRespCd;

    /**
     * Original: WS-REAS-CD S9(09) (line 42)
     * PIC clause: S9(09)
     */
    @Column(name = "ws_reas_cd")
    @JsonProperty("WS_REAS_CD")
    private Integer wsReasCd;

    /**
     * Original: WS-TRANID X(4) (line 44)
     * PIC clause: X(4)
     */
    @Id
    @Column(name = "ws_tranid", nullable = false)
    @JsonProperty("WS_TRANID")
    private String wsTranid;

    /**
     * Original: WS-UCTRANS X(4) (line 46)
     * PIC clause: X(4)
     */
    @Column(name = "ws_uctrans")
    @JsonProperty("WS_UCTRANS")
    private String wsUctrans;

    /**
     * Original: WS-EDIT-VARIABLE-NAME X(25) (line 53)
     * PIC clause: X(25)
     */
    @Column(name = "ws_edit_variable_name")
    @JsonProperty("WS_EDIT_VARIABLE_NAME")
    private String wsEditVariableName;

    /**
     * Original: WS-EDIT-ALPHANUM-ONLY X(256) (line 55)
     * PIC clause: X(256)
     */
    @Column(name = "ws_edit_alphanum_only")
    @JsonProperty("WS_EDIT_ALPHANUM_ONLY")
    private String wsEditAlphanumOnly;

    /**
     * Original: WS-EDIT-ALPHANUM-LENGTH S9(4) (line 56)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_edit_alphanum_length")
    @JsonProperty("WS_EDIT_ALPHANUM_LENGTH")
    private Integer wsEditAlphanumLength;

    /**
     * Original: WS-EDIT-ALPHANUM-ONLY-FLAGS X(1) (line 58)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_alphanum_only_flags")
    @JsonProperty("WS_EDIT_ALPHANUM_ONLY_FLAGS")
    private String wsEditAlphanumOnlyFlags;

    /**
     * Original: WS-DISP-SQLCODE ----9 (line 68)
     * PIC clause: ----9
     */
    @Column(name = "ws_disp_sqlcode")
    @JsonProperty("WS_DISP_SQLCODE")
    private String wsDispSqlcode;

    /**
     * Original: WS-STRING-MID 9(3) (line 69)
     * PIC clause: 9(3)
     */
    @Column(name = "ws_string_mid")
    @JsonProperty("WS_STRING_MID")
    private Integer wsStringMid;

    /**
     * Original: WS-STRING-LEN 9(3) (line 70)
     * PIC clause: 9(3)
     */
    @Column(name = "ws_string_len")
    @JsonProperty("WS_STRING_LEN")
    private Integer wsStringLen;

    /**
     * Original: WS-STRING-OUT X(40) (line 71)
     * PIC clause: X(40)
     */
    @Column(name = "ws_string_out")
    @JsonProperty("WS_STRING_OUT")
    private String wsStringOut;

    /**
     * Original: WS-DATACHANGED-FLAG X(1) (line 78)
     * PIC clause: X(1)
     */
    @Column(name = "ws_datachanged_flag")
    @JsonProperty("WS_DATACHANGED_FLAG")
    private String wsDatachangedFlag;

    /**
     * Original: WS-INPUT-FLAG X(1) (line 81)
     * PIC clause: X(1)
     */
    @Column(name = "ws_input_flag")
    @JsonProperty("WS_INPUT_FLAG")
    private String wsInputFlag;

    /**
     * Original: WS-RETURN-FLAG X(1) (line 85)
     * PIC clause: X(1)
     */
    @Column(name = "ws_return_flag")
    @JsonProperty("WS_RETURN_FLAG")
    private String wsReturnFlag;

    /**
     * Original: WS-PFK-FLAG X(1) (line 88)
     * PIC clause: X(1)
     */
    @Column(name = "ws_pfk_flag")
    @JsonProperty("WS_PFK_FLAG")
    private String wsPfkFlag;

    /**
     * Original: WS-EDIT-TTYP-FLAG X(1) (line 94)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_ttyp_flag")
    @JsonProperty("WS_EDIT_TTYP_FLAG")
    private String wsEditTtypFlag;

    /**
     * Original: WS-EDIT-DESC-FLAGS X(1) (line 100)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_desc_flags")
    @JsonProperty("WS_EDIT_DESC_FLAGS")
    private String wsEditDescFlags;

    /**
     * Original: WS-EDIT-DATE-X X(10) (line 108)
     * PIC clause: X(10)
     */
    @Column(name = "ws_edit_date_x")
    @JsonProperty("WS_EDIT_DATE_X")
    private String wsEditDateX;

    /**
     * Original: WS-EDIT-DATE-X-YEAR X(4) (line 110)
     * PIC clause: X(4)
     */
    @Column(name = "ws_edit_date_x_year")
    @JsonProperty("WS_EDIT_DATE_X_YEAR")
    private String wsEditDateXYear;

    /**
     * Original: WS-EDIT-DATE-MONTH X(2) (line 112)
     * PIC clause: X(2)
     */
    @Column(name = "ws_edit_date_month")
    @JsonProperty("WS_EDIT_DATE_MONTH")
    private String wsEditDateMonth;

    /**
     * Original: WS-EDIT-DATE-DAY X(2) (line 114)
     * PIC clause: X(2)
     */
    @Column(name = "ws_edit_date_day")
    @JsonProperty("WS_EDIT_DATE_DAY")
    private String wsEditDateDay;

    /**
     * Original: WS-EDIT-DATE-X 9(10) (line 115)
     * PIC clause: 9(10)
     */
    @Column(name = "ws_edit_date_x2")
    @JsonProperty("WS_EDIT_DATE_X2")
    private Long wsEditDateX2;

    /**
     * Original: WS-EDIT-CURRENCY-9-2 X(15) (line 117)
     * PIC clause: X(15)
     */
    @Column(name = "ws_edit_currency_9_2")
    @JsonProperty("WS_EDIT_CURRENCY_9_2")
    private String wsEditCurrency92;

    /**
     * Original: WS-EDIT-CURRENCY-9-2-F +ZZZ,ZZZ,ZZZ (line 118)
     * PIC clause: +ZZZ,ZZZ,ZZZ
     */
    @Column(name = "ws_edit_currency_9_2_f")
    @JsonProperty("WS_EDIT_CURRENCY_9_2_F")
    private String wsEditCurrency92F;

    /**
     * Original: WS-EDIT-NUMERIC-2 9(02) (line 119)
     * PIC clause: 9(02)
     */
    @Column(name = "ws_edit_numeric_2")
    @JsonProperty("WS_EDIT_NUMERIC_2")
    private Integer wsEditNumeric2;

    /**
     * Original: WS-EDIT-ALPHANUMERIC-2 X(02) (line 120)
     * PIC clause: X(02)
     */
    @Column(name = "ws_edit_alphanumeric_2")
    @JsonProperty("WS_EDIT_ALPHANUMERIC_2")
    private String wsEditAlphanumeric2;

    /**
     * Original: WS-TRANTYPE-MASTER-READ-FLAG X(1) (line 126)
     * PIC clause: X(1)
     */
    @Column(name = "ws_trantype_master_read_flag")
    @JsonProperty("WS_TRANTYPE_MASTER_READ_FLAG")
    private String wsTrantypeMasterReadFlag;

    /**
     * Original: TTUP-UPDATE-TTYP-TYPE X(02) (line 134)
     * PIC clause: X(02)
     */
    @Column(name = "ttup_update_ttyp_type")
    @JsonProperty("TTUP_UPDATE_TTYP_TYPE")
    private String ttupUpdateTtypType;

    /**
     * Original: TTUP-UPDATE-TTYP-TYPE-DESC X(50) (line 135)
     * PIC clause: X(50)
     */
    @Column(name = "ttup_update_ttyp_type_desc")
    @JsonProperty("TTUP_UPDATE_TTYP_TYPE_DESC")
    private String ttupUpdateTtypTypeDesc;

    /**
     * Original: WS-INFO-MSG X(40) (line 142)
     * PIC clause: X(40)
     */
    @Column(name = "ws_info_msg")
    @JsonProperty("WS_INFO_MSG")
    private String wsInfoMsg;

    /**
     * Original: WS-RETURN-MSG X(75) (line 167)
     * PIC clause: X(75)
     */
    @Column(name = "ws_return_msg")
    @JsonProperty("WS_RETURN_MSG")
    private String wsReturnMsg;

    /**
     * Original: LIT-THISPGM X(8) (line 201)
     * PIC clause: X(8)
     */
    @Column(name = "lit_thispgm")
    @JsonProperty("LIT_THISPGM")
    private String litThispgm;

    /**
     * Original: LIT-THISTRANID X(4) (line 203)
     * PIC clause: X(4)
     */
    @Column(name = "lit_thistranid")
    @JsonProperty("LIT_THISTRANID")
    private String litThistranid;

    /**
     * Original: LIT-THISMAPSET X(8) (line 205)
     * PIC clause: X(8)
     */
    @Column(name = "lit_thismapset")
    @JsonProperty("LIT_THISMAPSET")
    private String litThismapset;

    /**
     * Original: LIT-THISMAP X(7) (line 207)
     * PIC clause: X(7)
     */
    @Column(name = "lit_thismap")
    @JsonProperty("LIT_THISMAP")
    private String litThismap;

    /**
     * Original: LIT-ADMINPGM X(8) (line 209)
     * PIC clause: X(8)
     */
    @Column(name = "lit_adminpgm")
    @JsonProperty("LIT_ADMINPGM")
    private String litAdminpgm;

    /**
     * Original: LIT-ADMINTRANID X(4) (line 211)
     * PIC clause: X(4)
     */
    @Column(name = "lit_admintranid")
    @JsonProperty("LIT_ADMINTRANID")
    private String litAdmintranid;

    /**
     * Original: LIT-ADMINMAPSET X(7) (line 213)
     * PIC clause: X(7)
     */
    @Column(name = "lit_adminmapset")
    @JsonProperty("LIT_ADMINMAPSET")
    private String litAdminmapset;

    /**
     * Original: LIT-ADMINMAP X(7) (line 215)
     * PIC clause: X(7)
     */
    @Column(name = "lit_adminmap")
    @JsonProperty("LIT_ADMINMAP")
    private String litAdminmap;

    /**
     * Original: LIT-LISTTPGM X(8) (line 217)
     * PIC clause: X(8)
     */
    @Column(name = "lit_listtpgm")
    @JsonProperty("LIT_LISTTPGM")
    private String litListtpgm;

    /**
     * Original: LIT-LISTTTRANID X(4) (line 219)
     * PIC clause: X(4)
     */
    @Column(name = "lit_listttranid")
    @JsonProperty("LIT_LISTTTRANID")
    private String litListttranid;

    /**
     * Original: LIT-LISTTMAPSET X(7) (line 221)
     * PIC clause: X(7)
     */
    @Column(name = "lit_listtmapset")
    @JsonProperty("LIT_LISTTMAPSET")
    private String litListtmapset;

    /**
     * Original: LIT-LISTTMAP X(7) (line 223)
     * PIC clause: X(7)
     */
    @Column(name = "lit_listtmap")
    @JsonProperty("LIT_LISTTMAP")
    private String litListtmap;

    /**
     * Original: LIT-UPPER X(26) (line 232)
     * PIC clause: X(26)
     */
    @Column(name = "lit_upper")
    @JsonProperty("LIT_UPPER")
    private String litUpper;

    /**
     * Original: LIT-LOWER X(26) (line 234)
     * PIC clause: X(26)
     */
    @Column(name = "lit_lower")
    @JsonProperty("LIT_LOWER")
    private String litLower;

    /**
     * Original: LIT-NUMBERS X(10) (line 236)
     * PIC clause: X(10)
     */
    @Column(name = "lit_numbers")
    @JsonProperty("LIT_NUMBERS")
    private String litNumbers;

    /**
     * Original: LIT-ALL-ALPHA-FROM X(52) (line 249)
     * PIC clause: X(52)
     */
    @Column(name = "lit_all_alpha_from")
    @JsonProperty("LIT_ALL_ALPHA_FROM")
    private String litAllAlphaFrom;

    /**
     * Original: LIT-ALL-ALPHANUM-FROM X(62) (line 250)
     * PIC clause: X(62)
     */
    @Column(name = "lit_all_alphanum_from")
    @JsonProperty("LIT_ALL_ALPHANUM_FROM")
    private String litAllAlphanumFrom;

    /**
     * Original: LIT-ALL-NUM-FROM X(10) (line 251)
     * PIC clause: X(10)
     */
    @Column(name = "lit_all_num_from")
    @JsonProperty("LIT_ALL_NUM_FROM")
    private String litAllNumFrom;

    /**
     * Original: LIT-ALPHA-SPACES-TO X(52) (line 252)
     * PIC clause: X(52)
     */
    @Column(name = "lit_alpha_spaces_to")
    @JsonProperty("LIT_ALPHA_SPACES_TO")
    private String litAlphaSpacesTo;

    /**
     * Original: LIT-ALPHANUM-SPACES-TO X(62) (line 253)
     * PIC clause: X(62)
     */
    @Column(name = "lit_alphanum_spaces_to")
    @JsonProperty("LIT_ALPHANUM_SPACES_TO")
    private String litAlphanumSpacesTo;

    /**
     * Original: LIT-NUM-SPACES-TO X(10) (line 254)
     * PIC clause: X(10)
     */
    @Column(name = "lit_num_spaces_to")
    @JsonProperty("LIT_NUM_SPACES_TO")
    private String litNumSpacesTo;

    /**
     * Original: TTUP-CHANGE-ACTION X(1) (line 296)
     * PIC clause: X(1)
     */
    @Column(name = "ttup_change_action")
    @JsonProperty("TTUP_CHANGE_ACTION")
    private String ttupChangeAction;

    /**
     * Original: TTUP-OLD-TTYP-TYPE X(02) (line 330)
     * PIC clause: X(02)
     */
    @Column(name = "ttup_old_ttyp_type")
    @JsonProperty("TTUP_OLD_TTYP_TYPE")
    private String ttupOldTtypType;

    /**
     * Original: TTUP-OLD-TTYP-TYPE-DESC X(50) (line 331)
     * PIC clause: X(50)
     */
    @Column(name = "ttup_old_ttyp_type_desc")
    @JsonProperty("TTUP_OLD_TTYP_TYPE_DESC")
    private String ttupOldTtypTypeDesc;

    /**
     * Original: TTUP-NEW-TTYP-TYPE X(02) (line 334)
     * PIC clause: X(02)
     */
    @Column(name = "ttup_new_ttyp_type")
    @JsonProperty("TTUP_NEW_TTYP_TYPE")
    private String ttupNewTtypType;

    /**
     * Original: TTUP-NEW-TTYP-TYPE-DESC X(50) (line 335)
     * PIC clause: X(50)
     */
    @Column(name = "ttup_new_ttyp_type_desc")
    @JsonProperty("TTUP_NEW_TTYP_TYPE_DESC")
    private String ttupNewTtypTypeDesc;

    /**
     * Original: WS-COMMAREA X(2000) (line 336)
     * PIC clause: X(2000)
     */
    @Column(name = "ws_commarea")
    @JsonProperty("WS_COMMAREA")
    private String wsCommarea;

}
