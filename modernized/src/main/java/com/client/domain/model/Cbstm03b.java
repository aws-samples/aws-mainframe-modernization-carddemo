package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: CBSTM03B
 * @citation cpy/CBSTM03B.cpy
 * 23 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cbstm03b")
public class Cbstm03b implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: FD-TRNX-CARD X(16) (line 61)
     * PIC clause: X(16)
     */
    @Id
    @Column(name = "fd_trnx_card", nullable = false)
    @JsonProperty("FD_TRNX_CARD")
    private String fdTrnxCard;

    /**
     * Original: FD-TRNX-ID X(16) (line 62)
     * PIC clause: X(16)
     */
    @Column(name = "fd_trnx_id")
    @JsonProperty("FD_TRNX_ID")
    private String fdTrnxId;

    /**
     * Original: FD-ACCT-DATA X(318) (line 63)
     * PIC clause: X(318)
     */
    @Column(name = "fd_acct_data")
    @JsonProperty("FD_ACCT_DATA")
    private String fdAcctData;

    /**
     * Original: FD-XREF-CARD-NUM X(16) (line 67)
     * PIC clause: X(16)
     */
    @Column(name = "fd_xref_card_num")
    @JsonProperty("FD_XREF_CARD_NUM")
    private String fdXrefCardNum;

    /**
     * Original: FD-XREF-DATA X(34) (line 68)
     * PIC clause: X(34)
     */
    @Column(name = "fd_xref_data")
    @JsonProperty("FD_XREF_DATA")
    private String fdXrefData;

    /**
     * Original: FD-CUST-ID X(09) (line 72)
     * PIC clause: X(09)
     */
    @Column(name = "fd_cust_id")
    @JsonProperty("FD_CUST_ID")
    private String fdCustId;

    /**
     * Original: FD-CUST-DATA X(491) (line 73)
     * PIC clause: X(491)
     */
    @Column(name = "fd_cust_data")
    @JsonProperty("FD_CUST_DATA")
    private String fdCustData;

    /**
     * Original: FD-ACCT-ID 9(11) (line 77)
     * PIC clause: 9(11)
     */
    @Column(name = "fd_acct_id")
    @JsonProperty("FD_ACCT_ID")
    private Long fdAcctId;

    /**
     * Original: FD-ACCT-DATA X(289) (line 78)
     * PIC clause: X(289)
     */
    @Column(name = "fd_acct_data2")
    @JsonProperty("FD_ACCT_DATA2")
    private String fdAcctData2;

    /**
     * Original: TRNXFILE-STAT1 X (line 84)
     * PIC clause: X
     */
    @Column(name = "trnxfile_stat1")
    @JsonProperty("TRNXFILE_STAT1")
    private String trnxfileStat1;

    /**
     * Original: TRNXFILE-STAT2 X (line 85)
     * PIC clause: X
     */
    @Column(name = "trnxfile_stat2")
    @JsonProperty("TRNXFILE_STAT2")
    private String trnxfileStat2;

    /**
     * Original: XREFFILE-STAT1 X (line 88)
     * PIC clause: X
     */
    @Column(name = "xreffile_stat1")
    @JsonProperty("XREFFILE_STAT1")
    private String xreffileStat1;

    /**
     * Original: XREFFILE-STAT2 X (line 89)
     * PIC clause: X
     */
    @Column(name = "xreffile_stat2")
    @JsonProperty("XREFFILE_STAT2")
    private String xreffileStat2;

    /**
     * Original: CUSTFILE-STAT1 X (line 92)
     * PIC clause: X
     */
    @Column(name = "custfile_stat1")
    @JsonProperty("CUSTFILE_STAT1")
    private String custfileStat1;

    /**
     * Original: CUSTFILE-STAT2 X (line 93)
     * PIC clause: X
     */
    @Column(name = "custfile_stat2")
    @JsonProperty("CUSTFILE_STAT2")
    private String custfileStat2;

    /**
     * Original: ACCTFILE-STAT1 X (line 96)
     * PIC clause: X
     */
    @Column(name = "acctfile_stat1")
    @JsonProperty("ACCTFILE_STAT1")
    private String acctfileStat1;

    /**
     * Original: ACCTFILE-STAT2 X (line 97)
     * PIC clause: X
     */
    @Column(name = "acctfile_stat2")
    @JsonProperty("ACCTFILE_STAT2")
    private String acctfileStat2;

    /**
     * Original: LK-M03B-DD X(08) (line 101)
     * PIC clause: X(08)
     */
    @Column(name = "lk_m03b_dd")
    @JsonProperty("LK_M03B_DD")
    private String lkM03bDd;

    /**
     * Original: LK-M03B-OPER X(01) (line 102)
     * PIC clause: X(01)
     */
    @Column(name = "lk_m03b_oper")
    @JsonProperty("LK_M03B_OPER")
    private String lkM03bOper;

    /**
     * Original: LK-M03B-RC X(02) (line 109)
     * PIC clause: X(02)
     */
    @Column(name = "lk_m03b_rc")
    @JsonProperty("LK_M03B_RC")
    private String lkM03bRc;

    /**
     * Original: LK-M03B-KEY X(25) (line 110)
     * PIC clause: X(25)
     */
    @Column(name = "lk_m03b_key")
    @JsonProperty("LK_M03B_KEY")
    private String lkM03bKey;

    /**
     * Original: LK-M03B-KEY-LN S9(4) (line 111)
     * PIC clause: S9(4)
     */
    @Column(name = "lk_m03b_key_ln")
    @JsonProperty("LK_M03B_KEY_LN")
    private Integer lkM03bKeyLn;

    /**
     * Original: LK-M03B-FLDT X(1000) (line 112)
     * PIC clause: X(1000)
     */
    @Column(name = "lk_m03b_fldt")
    @JsonProperty("LK_M03B_FLDT")
    private String lkM03bFldt;

}
