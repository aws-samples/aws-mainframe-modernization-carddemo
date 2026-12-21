package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;
import java.math.BigDecimal;

/**
 * Modernized JPA Entity generated from Copybook: CBSTM03A
 * @citation cpy/CBSTM03A.cpy
 * 161 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cbstm03a")
public class Cbstm03a implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: FD-STMTFILE-REC X(80) (line 45)
     * PIC clause: X(80)
     */
    @Column(name = "fd_stmtfile_rec")
    @JsonProperty("FD_STMTFILE_REC")
    private String fdStmtfileRec;

    /**
     * Original: FD-HTMLFILE-REC X(100) (line 47)
     * PIC clause: X(100)
     */
    @Column(name = "fd_htmlfile_rec")
    @JsonProperty("FD_HTMLFILE_REC")
    private String fdHtmlfileRec;

    /**
     * Original: CR-CNT S9(4) (line 60)
     * PIC clause: S9(4)
     */
    @Column(name = "cr_cnt")
    @JsonProperty("CR_CNT")
    private Integer crCnt;

    /**
     * Original: TR-CNT S9(4) (line 61)
     * PIC clause: S9(4)
     */
    @Column(name = "tr_cnt")
    @JsonProperty("TR_CNT")
    private Integer trCnt;

    /**
     * Original: CR-JMP S9(4) (line 62)
     * PIC clause: S9(4)
     */
    @Column(name = "cr_jmp")
    @JsonProperty("CR_JMP")
    private Integer crJmp;

    /**
     * Original: TR-JMP S9(4) (line 63)
     * PIC clause: S9(4)
     */
    @Column(name = "tr_jmp")
    @JsonProperty("TR_JMP")
    private Integer trJmp;

    /**
     * Original: WS-TOTAL-AMT S9(9)V99 (line 65)
     * PIC clause: S9(9)V99
     */
    @Column(name = "ws_total_amt")
    @JsonProperty("WS_TOTAL_AMT")
    private BigDecimal wsTotalAmt;

    /**
     * Original: WS-FL-DD X(8) (line 67)
     * PIC clause: X(8)
     */
    @Column(name = "ws_fl_dd")
    @JsonProperty("WS_FL_DD")
    private String wsFlDd;

    /**
     * Original: WS-TRN-AMT S9(9)V99 (line 68)
     * PIC clause: S9(9)V99
     */
    @Column(name = "ws_trn_amt")
    @JsonProperty("WS_TRN_AMT")
    private BigDecimal wsTrnAmt;

    /**
     * Original: END-OF-FILE X(01) (line 70)
     * PIC clause: X(01)
     */
    @Column(name = "end_of_file")
    @JsonProperty("END_OF_FILE")
    private String endOfFile;

    /**
     * Original: WS-M03B-DD X(08) (line 72)
     * PIC clause: X(08)
     */
    @Column(name = "ws_m03b_dd")
    @JsonProperty("WS_M03B_DD")
    private String wsM03bDd;

    /**
     * Original: WS-M03B-OPER X(01) (line 73)
     * PIC clause: X(01)
     */
    @Column(name = "ws_m03b_oper")
    @JsonProperty("WS_M03B_OPER")
    private String wsM03bOper;

    /**
     * Original: WS-M03B-RC X(02) (line 80)
     * PIC clause: X(02)
     */
    @Column(name = "ws_m03b_rc")
    @JsonProperty("WS_M03B_RC")
    private String wsM03bRc;

    /**
     * Original: WS-M03B-KEY X(25) (line 81)
     * PIC clause: X(25)
     */
    @Id
    @Column(name = "ws_m03b_key", nullable = false)
    @JsonProperty("WS_M03B_KEY")
    private String wsM03bKey;

    /**
     * Original: WS-M03B-KEY-LN S9(4) (line 82)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_m03b_key_ln")
    @JsonProperty("WS_M03B_KEY_LN")
    private Integer wsM03bKeyLn;

    /**
     * Original: WS-M03B-FLDT X(1000) (line 83)
     * PIC clause: X(1000)
     */
    @Column(name = "ws_m03b_fldt")
    @JsonProperty("WS_M03B_FLDT")
    private String wsM03bFldt;

    /**
     * Original: ST-NAME X(75) (line 91)
     * PIC clause: X(75)
     */
    @Column(name = "st_name")
    @JsonProperty("ST_NAME")
    private String stName;

    /**
     * Original: ST-ADD1 X(50) (line 94)
     * PIC clause: X(50)
     */
    @Column(name = "st_add1")
    @JsonProperty("ST_ADD1")
    private String stAdd1;

    /**
     * Original: ST-ADD2 X(50) (line 97)
     * PIC clause: X(50)
     */
    @Column(name = "st_add2")
    @JsonProperty("ST_ADD2")
    private String stAdd2;

    /**
     * Original: ST-ADD3 X(80) (line 100)
     * PIC clause: X(80)
     */
    @Column(name = "st_add3")
    @JsonProperty("ST_ADD3")
    private String stAdd3;

    /**
     * Original: ST-ACCT-ID X(20) (line 109)
     * PIC clause: X(20)
     */
    @Column(name = "st_acct_id")
    @JsonProperty("ST_ACCT_ID")
    private String stAcctId;

    /**
     * Original: ST-CURR-BAL 9(9) (line 113)
     * PIC clause: 9(9)
     */
    @Column(name = "st_curr_bal")
    @JsonProperty("ST_CURR_BAL")
    private Integer stCurrBal;

    /**
     * Original: ST-FICO-SCORE X(20) (line 118)
     * PIC clause: X(20)
     */
    @Column(name = "st_fico_score")
    @JsonProperty("ST_FICO_SCORE")
    private String stFicoScore;

    /**
     * Original: ST-TRANID X(16) (line 133)
     * PIC clause: X(16)
     */
    @Column(name = "st_tranid")
    @JsonProperty("ST_TRANID")
    private String stTranid;

    /**
     * Original: ST-TRANDT X(49) (line 135)
     * PIC clause: X(49)
     */
    @Column(name = "st_trandt")
    @JsonProperty("ST_TRANDT")
    private String stTrandt;

    /**
     * Original: ST-TRANAMT Z(9) (line 137)
     * PIC clause: Z(9)
     */
    @Column(name = "st_tranamt")
    @JsonProperty("ST_TRANAMT")
    private String stTranamt;

    /**
     * Original: ST-TOTAL-TRAMT Z(9) (line 142)
     * PIC clause: Z(9)
     */
    @Column(name = "st_total_tramt")
    @JsonProperty("ST_TOTAL_TRAMT")
    private String stTotalTramt;

    /**
     * Original: HTML-FIXED-LN X(100) (line 149)
     * PIC clause: X(100)
     */
    @Column(name = "html_fixed_ln")
    @JsonProperty("HTML_FIXED_LN")
    private String htmlFixedLn;

    /**
     * Original: L11-ACCT X(20) (line 215)
     * PIC clause: X(20)
     */
    @Column(name = "l11_acct")
    @JsonProperty("L11_ACCT")
    private String l11Acct;

    /**
     * Original: L23-NAME X(50) (line 220)
     * PIC clause: X(50)
     */
    @Column(name = "l23_name")
    @JsonProperty("L23_NAME")
    private String l23Name;

    /**
     * Original: HTML-ADDR-LN X(100) (line 221)
     * PIC clause: X(100)
     */
    @Column(name = "html_addr_ln")
    @JsonProperty("HTML_ADDR_LN")
    private String htmlAddrLn;

    /**
     * Original: HTML-BSIC-LN X(100) (line 222)
     * PIC clause: X(100)
     */
    @Column(name = "html_bsic_ln")
    @JsonProperty("HTML_BSIC_LN")
    private String htmlBsicLn;

    /**
     * Original: HTML-TRAN-LN X(100) (line 223)
     * PIC clause: X(100)
     */
    @Column(name = "html_tran_ln")
    @JsonProperty("HTML_TRAN_LN")
    private String htmlTranLn;

    /**
     * Original: WS-CARD-NUM X(16) (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num")
    @JsonProperty("WS_CARD_NUM")
    private String wsCardNum;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 2 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_2")
    @JsonProperty("WS_CARD_NUM_2")
    private String wsCardNum2;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 3 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_3")
    @JsonProperty("WS_CARD_NUM_3")
    private String wsCardNum3;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 4 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_4")
    @JsonProperty("WS_CARD_NUM_4")
    private String wsCardNum4;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 5 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_5")
    @JsonProperty("WS_CARD_NUM_5")
    private String wsCardNum5;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 6 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_6")
    @JsonProperty("WS_CARD_NUM_6")
    private String wsCardNum6;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 7 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_7")
    @JsonProperty("WS_CARD_NUM_7")
    private String wsCardNum7;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 8 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_8")
    @JsonProperty("WS_CARD_NUM_8")
    private String wsCardNum8;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 9 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_9")
    @JsonProperty("WS_CARD_NUM_9")
    private String wsCardNum9;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 10 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_10")
    @JsonProperty("WS_CARD_NUM_10")
    private String wsCardNum10;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 11 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_11")
    @JsonProperty("WS_CARD_NUM_11")
    private String wsCardNum11;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 12 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_12")
    @JsonProperty("WS_CARD_NUM_12")
    private String wsCardNum12;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 13 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_13")
    @JsonProperty("WS_CARD_NUM_13")
    private String wsCardNum13;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 14 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_14")
    @JsonProperty("WS_CARD_NUM_14")
    private String wsCardNum14;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 15 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_15")
    @JsonProperty("WS_CARD_NUM_15")
    private String wsCardNum15;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 16 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_16")
    @JsonProperty("WS_CARD_NUM_16")
    private String wsCardNum16;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 17 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_17")
    @JsonProperty("WS_CARD_NUM_17")
    private String wsCardNum17;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 18 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_18")
    @JsonProperty("WS_CARD_NUM_18")
    private String wsCardNum18;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 19 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_19")
    @JsonProperty("WS_CARD_NUM_19")
    private String wsCardNum19;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 20 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_20")
    @JsonProperty("WS_CARD_NUM_20")
    private String wsCardNum20;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 21 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_21")
    @JsonProperty("WS_CARD_NUM_21")
    private String wsCardNum21;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 22 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_22")
    @JsonProperty("WS_CARD_NUM_22")
    private String wsCardNum22;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 23 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_23")
    @JsonProperty("WS_CARD_NUM_23")
    private String wsCardNum23;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 24 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_24")
    @JsonProperty("WS_CARD_NUM_24")
    private String wsCardNum24;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 25 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_25")
    @JsonProperty("WS_CARD_NUM_25")
    private String wsCardNum25;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 26 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_26")
    @JsonProperty("WS_CARD_NUM_26")
    private String wsCardNum26;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 27 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_27")
    @JsonProperty("WS_CARD_NUM_27")
    private String wsCardNum27;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 28 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_28")
    @JsonProperty("WS_CARD_NUM_28")
    private String wsCardNum28;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 29 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_29")
    @JsonProperty("WS_CARD_NUM_29")
    private String wsCardNum29;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 30 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_30")
    @JsonProperty("WS_CARD_NUM_30")
    private String wsCardNum30;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 31 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_31")
    @JsonProperty("WS_CARD_NUM_31")
    private String wsCardNum31;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 32 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_32")
    @JsonProperty("WS_CARD_NUM_32")
    private String wsCardNum32;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 33 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_33")
    @JsonProperty("WS_CARD_NUM_33")
    private String wsCardNum33;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 34 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_34")
    @JsonProperty("WS_CARD_NUM_34")
    private String wsCardNum34;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 35 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_35")
    @JsonProperty("WS_CARD_NUM_35")
    private String wsCardNum35;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 36 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_36")
    @JsonProperty("WS_CARD_NUM_36")
    private String wsCardNum36;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 37 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_37")
    @JsonProperty("WS_CARD_NUM_37")
    private String wsCardNum37;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 38 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_38")
    @JsonProperty("WS_CARD_NUM_38")
    private String wsCardNum38;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 39 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_39")
    @JsonProperty("WS_CARD_NUM_39")
    private String wsCardNum39;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 40 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_40")
    @JsonProperty("WS_CARD_NUM_40")
    private String wsCardNum40;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 41 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_41")
    @JsonProperty("WS_CARD_NUM_41")
    private String wsCardNum41;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 42 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_42")
    @JsonProperty("WS_CARD_NUM_42")
    private String wsCardNum42;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 43 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_43")
    @JsonProperty("WS_CARD_NUM_43")
    private String wsCardNum43;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 44 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_44")
    @JsonProperty("WS_CARD_NUM_44")
    private String wsCardNum44;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 45 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_45")
    @JsonProperty("WS_CARD_NUM_45")
    private String wsCardNum45;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 46 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_46")
    @JsonProperty("WS_CARD_NUM_46")
    private String wsCardNum46;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 47 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_47")
    @JsonProperty("WS_CARD_NUM_47")
    private String wsCardNum47;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 48 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_48")
    @JsonProperty("WS_CARD_NUM_48")
    private String wsCardNum48;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 49 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_49")
    @JsonProperty("WS_CARD_NUM_49")
    private String wsCardNum49;

    /**
     * Original: WS-CARD-NUM X(16) occurrence 50 (line 227)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_num_50")
    @JsonProperty("WS_CARD_NUM_50")
    private String wsCardNum50;

    /**
     * Original: WS-TRAN-NUM X(16) (line 229)
     * PIC clause: X(16)
     */
    @Column(name = "ws_tran_num")
    @JsonProperty("WS_TRAN_NUM")
    private String wsTranNum;

    /**
     * Original: WS-TRAN-NUM X(16) occurrence 2 (line 229)
     * PIC clause: X(16)
     */
    @Column(name = "ws_tran_num_2")
    @JsonProperty("WS_TRAN_NUM_2")
    private String wsTranNum2;

    /**
     * Original: WS-TRAN-NUM X(16) occurrence 3 (line 229)
     * PIC clause: X(16)
     */
    @Column(name = "ws_tran_num_3")
    @JsonProperty("WS_TRAN_NUM_3")
    private String wsTranNum3;

    /**
     * Original: WS-TRAN-NUM X(16) occurrence 4 (line 229)
     * PIC clause: X(16)
     */
    @Column(name = "ws_tran_num_4")
    @JsonProperty("WS_TRAN_NUM_4")
    private String wsTranNum4;

    /**
     * Original: WS-TRAN-NUM X(16) occurrence 5 (line 229)
     * PIC clause: X(16)
     */
    @Column(name = "ws_tran_num_5")
    @JsonProperty("WS_TRAN_NUM_5")
    private String wsTranNum5;

    /**
     * Original: WS-TRAN-NUM X(16) occurrence 6 (line 229)
     * PIC clause: X(16)
     */
    @Column(name = "ws_tran_num_6")
    @JsonProperty("WS_TRAN_NUM_6")
    private String wsTranNum6;

    /**
     * Original: WS-TRAN-NUM X(16) occurrence 7 (line 229)
     * PIC clause: X(16)
     */
    @Column(name = "ws_tran_num_7")
    @JsonProperty("WS_TRAN_NUM_7")
    private String wsTranNum7;

    /**
     * Original: WS-TRAN-NUM X(16) occurrence 8 (line 229)
     * PIC clause: X(16)
     */
    @Column(name = "ws_tran_num_8")
    @JsonProperty("WS_TRAN_NUM_8")
    private String wsTranNum8;

    /**
     * Original: WS-TRAN-NUM X(16) occurrence 9 (line 229)
     * PIC clause: X(16)
     */
    @Column(name = "ws_tran_num_9")
    @JsonProperty("WS_TRAN_NUM_9")
    private String wsTranNum9;

    /**
     * Original: WS-TRAN-NUM X(16) occurrence 10 (line 229)
     * PIC clause: X(16)
     */
    @Column(name = "ws_tran_num_10")
    @JsonProperty("WS_TRAN_NUM_10")
    private String wsTranNum10;

    /**
     * Original: WS-TRAN-REST X(318) (line 230)
     * PIC clause: X(318)
     */
    @Column(name = "ws_tran_rest")
    @JsonProperty("WS_TRAN_REST")
    private String wsTranRest;

    /**
     * Original: WS-TRAN-REST X(318) occurrence 2 (line 230)
     * PIC clause: X(318)
     */
    @Column(name = "ws_tran_rest_2")
    @JsonProperty("WS_TRAN_REST_2")
    private String wsTranRest2;

    /**
     * Original: WS-TRAN-REST X(318) occurrence 3 (line 230)
     * PIC clause: X(318)
     */
    @Column(name = "ws_tran_rest_3")
    @JsonProperty("WS_TRAN_REST_3")
    private String wsTranRest3;

    /**
     * Original: WS-TRAN-REST X(318) occurrence 4 (line 230)
     * PIC clause: X(318)
     */
    @Column(name = "ws_tran_rest_4")
    @JsonProperty("WS_TRAN_REST_4")
    private String wsTranRest4;

    /**
     * Original: WS-TRAN-REST X(318) occurrence 5 (line 230)
     * PIC clause: X(318)
     */
    @Column(name = "ws_tran_rest_5")
    @JsonProperty("WS_TRAN_REST_5")
    private String wsTranRest5;

    /**
     * Original: WS-TRAN-REST X(318) occurrence 6 (line 230)
     * PIC clause: X(318)
     */
    @Column(name = "ws_tran_rest_6")
    @JsonProperty("WS_TRAN_REST_6")
    private String wsTranRest6;

    /**
     * Original: WS-TRAN-REST X(318) occurrence 7 (line 230)
     * PIC clause: X(318)
     */
    @Column(name = "ws_tran_rest_7")
    @JsonProperty("WS_TRAN_REST_7")
    private String wsTranRest7;

    /**
     * Original: WS-TRAN-REST X(318) occurrence 8 (line 230)
     * PIC clause: X(318)
     */
    @Column(name = "ws_tran_rest_8")
    @JsonProperty("WS_TRAN_REST_8")
    private String wsTranRest8;

    /**
     * Original: WS-TRAN-REST X(318) occurrence 9 (line 230)
     * PIC clause: X(318)
     */
    @Column(name = "ws_tran_rest_9")
    @JsonProperty("WS_TRAN_REST_9")
    private String wsTranRest9;

    /**
     * Original: WS-TRAN-REST X(318) occurrence 10 (line 230)
     * PIC clause: X(318)
     */
    @Column(name = "ws_tran_rest_10")
    @JsonProperty("WS_TRAN_REST_10")
    private String wsTranRest10;

    /**
     * Original: WS-TRCT S9(4) (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct")
    @JsonProperty("WS_TRCT")
    private Integer wsTrct;

    /**
     * Original: WS-TRCT S9(4) occurrence 2 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_2")
    @JsonProperty("WS_TRCT_2")
    private Integer wsTrct2;

    /**
     * Original: WS-TRCT S9(4) occurrence 3 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_3")
    @JsonProperty("WS_TRCT_3")
    private Integer wsTrct3;

    /**
     * Original: WS-TRCT S9(4) occurrence 4 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_4")
    @JsonProperty("WS_TRCT_4")
    private Integer wsTrct4;

    /**
     * Original: WS-TRCT S9(4) occurrence 5 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_5")
    @JsonProperty("WS_TRCT_5")
    private Integer wsTrct5;

    /**
     * Original: WS-TRCT S9(4) occurrence 6 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_6")
    @JsonProperty("WS_TRCT_6")
    private Integer wsTrct6;

    /**
     * Original: WS-TRCT S9(4) occurrence 7 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_7")
    @JsonProperty("WS_TRCT_7")
    private Integer wsTrct7;

    /**
     * Original: WS-TRCT S9(4) occurrence 8 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_8")
    @JsonProperty("WS_TRCT_8")
    private Integer wsTrct8;

    /**
     * Original: WS-TRCT S9(4) occurrence 9 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_9")
    @JsonProperty("WS_TRCT_9")
    private Integer wsTrct9;

    /**
     * Original: WS-TRCT S9(4) occurrence 10 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_10")
    @JsonProperty("WS_TRCT_10")
    private Integer wsTrct10;

    /**
     * Original: WS-TRCT S9(4) occurrence 11 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_11")
    @JsonProperty("WS_TRCT_11")
    private Integer wsTrct11;

    /**
     * Original: WS-TRCT S9(4) occurrence 12 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_12")
    @JsonProperty("WS_TRCT_12")
    private Integer wsTrct12;

    /**
     * Original: WS-TRCT S9(4) occurrence 13 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_13")
    @JsonProperty("WS_TRCT_13")
    private Integer wsTrct13;

    /**
     * Original: WS-TRCT S9(4) occurrence 14 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_14")
    @JsonProperty("WS_TRCT_14")
    private Integer wsTrct14;

    /**
     * Original: WS-TRCT S9(4) occurrence 15 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_15")
    @JsonProperty("WS_TRCT_15")
    private Integer wsTrct15;

    /**
     * Original: WS-TRCT S9(4) occurrence 16 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_16")
    @JsonProperty("WS_TRCT_16")
    private Integer wsTrct16;

    /**
     * Original: WS-TRCT S9(4) occurrence 17 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_17")
    @JsonProperty("WS_TRCT_17")
    private Integer wsTrct17;

    /**
     * Original: WS-TRCT S9(4) occurrence 18 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_18")
    @JsonProperty("WS_TRCT_18")
    private Integer wsTrct18;

    /**
     * Original: WS-TRCT S9(4) occurrence 19 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_19")
    @JsonProperty("WS_TRCT_19")
    private Integer wsTrct19;

    /**
     * Original: WS-TRCT S9(4) occurrence 20 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_20")
    @JsonProperty("WS_TRCT_20")
    private Integer wsTrct20;

    /**
     * Original: WS-TRCT S9(4) occurrence 21 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_21")
    @JsonProperty("WS_TRCT_21")
    private Integer wsTrct21;

    /**
     * Original: WS-TRCT S9(4) occurrence 22 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_22")
    @JsonProperty("WS_TRCT_22")
    private Integer wsTrct22;

    /**
     * Original: WS-TRCT S9(4) occurrence 23 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_23")
    @JsonProperty("WS_TRCT_23")
    private Integer wsTrct23;

    /**
     * Original: WS-TRCT S9(4) occurrence 24 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_24")
    @JsonProperty("WS_TRCT_24")
    private Integer wsTrct24;

    /**
     * Original: WS-TRCT S9(4) occurrence 25 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_25")
    @JsonProperty("WS_TRCT_25")
    private Integer wsTrct25;

    /**
     * Original: WS-TRCT S9(4) occurrence 26 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_26")
    @JsonProperty("WS_TRCT_26")
    private Integer wsTrct26;

    /**
     * Original: WS-TRCT S9(4) occurrence 27 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_27")
    @JsonProperty("WS_TRCT_27")
    private Integer wsTrct27;

    /**
     * Original: WS-TRCT S9(4) occurrence 28 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_28")
    @JsonProperty("WS_TRCT_28")
    private Integer wsTrct28;

    /**
     * Original: WS-TRCT S9(4) occurrence 29 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_29")
    @JsonProperty("WS_TRCT_29")
    private Integer wsTrct29;

    /**
     * Original: WS-TRCT S9(4) occurrence 30 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_30")
    @JsonProperty("WS_TRCT_30")
    private Integer wsTrct30;

    /**
     * Original: WS-TRCT S9(4) occurrence 31 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_31")
    @JsonProperty("WS_TRCT_31")
    private Integer wsTrct31;

    /**
     * Original: WS-TRCT S9(4) occurrence 32 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_32")
    @JsonProperty("WS_TRCT_32")
    private Integer wsTrct32;

    /**
     * Original: WS-TRCT S9(4) occurrence 33 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_33")
    @JsonProperty("WS_TRCT_33")
    private Integer wsTrct33;

    /**
     * Original: WS-TRCT S9(4) occurrence 34 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_34")
    @JsonProperty("WS_TRCT_34")
    private Integer wsTrct34;

    /**
     * Original: WS-TRCT S9(4) occurrence 35 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_35")
    @JsonProperty("WS_TRCT_35")
    private Integer wsTrct35;

    /**
     * Original: WS-TRCT S9(4) occurrence 36 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_36")
    @JsonProperty("WS_TRCT_36")
    private Integer wsTrct36;

    /**
     * Original: WS-TRCT S9(4) occurrence 37 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_37")
    @JsonProperty("WS_TRCT_37")
    private Integer wsTrct37;

    /**
     * Original: WS-TRCT S9(4) occurrence 38 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_38")
    @JsonProperty("WS_TRCT_38")
    private Integer wsTrct38;

    /**
     * Original: WS-TRCT S9(4) occurrence 39 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_39")
    @JsonProperty("WS_TRCT_39")
    private Integer wsTrct39;

    /**
     * Original: WS-TRCT S9(4) occurrence 40 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_40")
    @JsonProperty("WS_TRCT_40")
    private Integer wsTrct40;

    /**
     * Original: WS-TRCT S9(4) occurrence 41 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_41")
    @JsonProperty("WS_TRCT_41")
    private Integer wsTrct41;

    /**
     * Original: WS-TRCT S9(4) occurrence 42 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_42")
    @JsonProperty("WS_TRCT_42")
    private Integer wsTrct42;

    /**
     * Original: WS-TRCT S9(4) occurrence 43 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_43")
    @JsonProperty("WS_TRCT_43")
    private Integer wsTrct43;

    /**
     * Original: WS-TRCT S9(4) occurrence 44 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_44")
    @JsonProperty("WS_TRCT_44")
    private Integer wsTrct44;

    /**
     * Original: WS-TRCT S9(4) occurrence 45 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_45")
    @JsonProperty("WS_TRCT_45")
    private Integer wsTrct45;

    /**
     * Original: WS-TRCT S9(4) occurrence 46 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_46")
    @JsonProperty("WS_TRCT_46")
    private Integer wsTrct46;

    /**
     * Original: WS-TRCT S9(4) occurrence 47 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_47")
    @JsonProperty("WS_TRCT_47")
    private Integer wsTrct47;

    /**
     * Original: WS-TRCT S9(4) occurrence 48 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_48")
    @JsonProperty("WS_TRCT_48")
    private Integer wsTrct48;

    /**
     * Original: WS-TRCT S9(4) occurrence 49 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_49")
    @JsonProperty("WS_TRCT_49")
    private Integer wsTrct49;

    /**
     * Original: WS-TRCT S9(4) occurrence 50 (line 233)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_trct_50")
    @JsonProperty("WS_TRCT_50")
    private Integer wsTrct50;

    /**
     * Original: BUMP-TIOT S9(08) (line 236)
     * PIC clause: S9(08)
     */
    @Column(name = "bump_tiot")
    @JsonProperty("BUMP_TIOT")
    private Integer bumpTiot;

    /**
     * Original: ALIGN-PSA 9(16) (line 240)
     * PIC clause: 9(16)
     */
    @Column(name = "align_psa")
    @JsonProperty("ALIGN_PSA")
    private Long alignPsa;

    /**
     * Original: TIOTNJOB X(08) (line 248)
     * PIC clause: X(08)
     */
    @Column(name = "tiotnjob")
    @JsonProperty("TIOTNJOB")
    private String tiotnjob;

    /**
     * Original: TIOTJSTP X(08) (line 249)
     * PIC clause: X(08)
     */
    @Column(name = "tiotjstp")
    @JsonProperty("TIOTJSTP")
    private String tiotjstp;

    /**
     * Original: TIOTPSTP X(08) (line 250)
     * PIC clause: X(08)
     */
    @Column(name = "tiotpstp")
    @JsonProperty("TIOTPSTP")
    private String tiotpstp;

    /**
     * Original: TIO-LEN X(01) (line 253)
     * PIC clause: X(01)
     */
    @Column(name = "tio_len")
    @JsonProperty("TIO_LEN")
    private String tioLen;

    /**
     * Original: TIOCDDNM X(08) (line 255)
     * PIC clause: X(08)
     */
    @Column(name = "tiocddnm")
    @JsonProperty("TIOCDDNM")
    private String tiocddnm;

    /**
     * Original: UCB-ADDR X(03) (line 257)
     * PIC clause: X(03)
     */
    @Column(name = "ucb_addr")
    @JsonProperty("UCB_ADDR")
    private String ucbAddr;

}
