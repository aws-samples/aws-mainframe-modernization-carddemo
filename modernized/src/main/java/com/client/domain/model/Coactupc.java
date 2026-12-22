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
 * Modernized JPA Entity generated from Copybook: COACTUPC
 * @citation cpy/COACTUPC.cpy
 * 286 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "coactupc")
public class Coactupc implements Serializable {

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
     * Original: WS-EDIT-SIGNED-NUMBER-9V2-X X(15) (line 55)
     * PIC clause: X(15)
     */
    @Column(name = "ws_edit_signed_number_9v2_x")
    @JsonProperty("WS_EDIT_SIGNED_NUMBER_9V2_X")
    private String wsEditSignedNumber9v2X;

    /**
     * Original: WS-FLG-SIGNED-NUMBER-EDIT X(1) (line 56)
     * PIC clause: X(1)
     */
    @Column(name = "ws_flg_signed_number_edit")
    @JsonProperty("WS_FLG_SIGNED_NUMBER_EDIT")
    private String wsFlgSignedNumberEdit;

    /**
     * Original: WS-EDIT-ALPHANUM-ONLY X(256) (line 61)
     * PIC clause: X(256)
     */
    @Column(name = "ws_edit_alphanum_only")
    @JsonProperty("WS_EDIT_ALPHANUM_ONLY")
    private String wsEditAlphanumOnly;

    /**
     * Original: WS-EDIT-ALPHANUM-LENGTH S9(4) (line 62)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_edit_alphanum_length")
    @JsonProperty("WS_EDIT_ALPHANUM_LENGTH")
    private Integer wsEditAlphanumLength;

    /**
     * Original: WS-EDIT-ALPHA-ONLY-FLAGS X(1) (line 64)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_alpha_only_flags")
    @JsonProperty("WS_EDIT_ALPHA_ONLY_FLAGS")
    private String wsEditAlphaOnlyFlags;

    /**
     * Original: WS-EDIT-ALPHANUM-ONLY-FLAGS X(1) (line 68)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_alphanum_only_flags")
    @JsonProperty("WS_EDIT_ALPHANUM_ONLY_FLAGS")
    private String wsEditAlphanumOnlyFlags;

    /**
     * Original: WS-EDIT-MANDATORY-FLAGS X(1) (line 72)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_mandatory_flags")
    @JsonProperty("WS_EDIT_MANDATORY_FLAGS")
    private String wsEditMandatoryFlags;

    /**
     * Original: WS-EDIT-YES-NO X(1) (line 76)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_yes_no")
    @JsonProperty("WS_EDIT_YES_NO")
    private String wsEditYesNo;

    /**
     * Original: WS-EDIT-US-PHONE-NUM X(15) (line 82)
     * PIC clause: X(15)
     */
    @Column(name = "ws_edit_us_phone_num")
    @JsonProperty("WS_EDIT_US_PHONE_NUM")
    private String wsEditUsPhoneNum;

    /**
     * Original: WS-EDIT-US-PHONE-NUMA X(3) (line 87)
     * PIC clause: X(3)
     */
    @Column(name = "ws_edit_us_phone_numa")
    @JsonProperty("WS_EDIT_US_PHONE_NUMA")
    private String wsEditUsPhoneNuma;

    /**
     * Original: WS-EDIT-US-PHONE-NUMA-N 9(3) (line 88)
     * PIC clause: 9(3)
     */
    @Column(name = "ws_edit_us_phone_numa_n")
    @JsonProperty("WS_EDIT_US_PHONE_NUMA_N")
    private Integer wsEditUsPhoneNumaN;

    /**
     * Original: WS-EDIT-US-PHONE-NUMB X(3) (line 92)
     * PIC clause: X(3)
     */
    @Column(name = "ws_edit_us_phone_numb")
    @JsonProperty("WS_EDIT_US_PHONE_NUMB")
    private String wsEditUsPhoneNumb;

    /**
     * Original: WS-EDIT-US-PHONE-NUMB-N 9(3) (line 93)
     * PIC clause: 9(3)
     */
    @Column(name = "ws_edit_us_phone_numb_n")
    @JsonProperty("WS_EDIT_US_PHONE_NUMB_N")
    private Integer wsEditUsPhoneNumbN;

    /**
     * Original: WS-EDIT-US-PHONE-NUMC X(4) (line 97)
     * PIC clause: X(4)
     */
    @Column(name = "ws_edit_us_phone_numc")
    @JsonProperty("WS_EDIT_US_PHONE_NUMC")
    private String wsEditUsPhoneNumc;

    /**
     * Original: WS-EDIT-US-PHONE-NUMC-N 9(4) (line 98)
     * PIC clause: 9(4)
     */
    @Column(name = "ws_edit_us_phone_numc_n")
    @JsonProperty("WS_EDIT_US_PHONE_NUMC_N")
    private Integer wsEditUsPhoneNumcN;

    /**
     * Original: WS-EDIT-US-PHONEA-FLG X(01) (line 104)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_us_phonea_flg")
    @JsonProperty("WS_EDIT_US_PHONEA_FLG")
    private String wsEditUsPhoneaFlg;

    /**
     * Original: WS-EDIT-EDIT-US-PHONEB X(01) (line 108)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_edit_us_phoneb")
    @JsonProperty("WS_EDIT_EDIT_US_PHONEB")
    private String wsEditEditUsPhoneb;

    /**
     * Original: WS-EDIT-EDIT-PHONEC X(01) (line 112)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_edit_phonec")
    @JsonProperty("WS_EDIT_EDIT_PHONEC")
    private String wsEditEditPhonec;

    /**
     * Original: WS-EDIT-US-SSN-PART1 X(3) (line 118)
     * PIC clause: X(3)
     */
    @Column(name = "ws_edit_us_ssn_part1")
    @JsonProperty("WS_EDIT_US_SSN_PART1")
    private String wsEditUsSsnPart1;

    /**
     * Original: WS-EDIT-US-SSN-PART1-N 9(3) (line 119)
     * PIC clause: 9(3)
     */
    @Column(name = "ws_edit_us_ssn_part1_n")
    @JsonProperty("WS_EDIT_US_SSN_PART1_N")
    private Integer wsEditUsSsnPart1N;

    /**
     * Original: WS-EDIT-US-SSN-PART2 X(2) (line 124)
     * PIC clause: X(2)
     */
    @Column(name = "ws_edit_us_ssn_part2")
    @JsonProperty("WS_EDIT_US_SSN_PART2")
    private String wsEditUsSsnPart2;

    /**
     * Original: WS-EDIT-US-SSN-PART2-N 9(2) (line 125)
     * PIC clause: 9(2)
     */
    @Column(name = "ws_edit_us_ssn_part2_n")
    @JsonProperty("WS_EDIT_US_SSN_PART2_N")
    private Integer wsEditUsSsnPart2N;

    /**
     * Original: WS-EDIT-US-SSN-PART3 X(4) (line 127)
     * PIC clause: X(4)
     */
    @Column(name = "ws_edit_us_ssn_part3")
    @JsonProperty("WS_EDIT_US_SSN_PART3")
    private String wsEditUsSsnPart3;

    /**
     * Original: WS-EDIT-US-SSN-PART3-N 9(4) (line 128)
     * PIC clause: 9(4)
     */
    @Column(name = "ws_edit_us_ssn_part3_n")
    @JsonProperty("WS_EDIT_US_SSN_PART3_N")
    private Integer wsEditUsSsnPart3N;

    /**
     * Original: WS-EDIT-US-SSN-N 9(09) (line 130)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_edit_us_ssn_n")
    @JsonProperty("WS_EDIT_US_SSN_N")
    private Integer wsEditUsSsnN;

    /**
     * Original: WS-EDIT-US-SSN-PART1-FLGS X(01) (line 135)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_us_ssn_part1_flgs")
    @JsonProperty("WS_EDIT_US_SSN_PART1_FLGS")
    private String wsEditUsSsnPart1Flgs;

    /**
     * Original: WS-EDIT-US-SSN-PART2-FLGS X(01) (line 139)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_us_ssn_part2_flgs")
    @JsonProperty("WS_EDIT_US_SSN_PART2_FLGS")
    private String wsEditUsSsnPart2Flgs;

    /**
     * Original: WS-EDIT-US-SSN-PART3-FLGS X(01) (line 143)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_us_ssn_part3_flgs")
    @JsonProperty("WS_EDIT_US_SSN_PART3_FLGS")
    private String wsEditUsSsnPart3Flgs;

    /**
     * Original: WS-DIV-BY S9(4) (line 152)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_div_by")
    @JsonProperty("WS_DIV_BY")
    private Integer wsDivBy;

    /**
     * Original: WS-DIVIDEND S9(4) (line 154)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_dividend")
    @JsonProperty("WS_DIVIDEND")
    private Integer wsDividend;

    /**
     * Original: WS-REMAINDER S9(4) (line 157)
     * PIC clause: S9(4)
     */
    @Column(name = "ws_remainder")
    @JsonProperty("WS_REMAINDER")
    private Integer wsRemainder;

    /**
     * Original: WS-CURR-DATE X(21) (line 159)
     * PIC clause: X(21)
     */
    @Column(name = "ws_curr_date")
    @JsonProperty("WS_CURR_DATE")
    private String wsCurrDate;

    /**
     * Original: WS-DATACHANGED-FLAG X(1) (line 168)
     * PIC clause: X(1)
     */
    @Column(name = "ws_datachanged_flag")
    @JsonProperty("WS_DATACHANGED_FLAG")
    private String wsDatachangedFlag;

    /**
     * Original: WS-INPUT-FLAG X(1) (line 171)
     * PIC clause: X(1)
     */
    @Column(name = "ws_input_flag")
    @JsonProperty("WS_INPUT_FLAG")
    private String wsInputFlag;

    /**
     * Original: WS-RETURN-FLAG X(1) (line 175)
     * PIC clause: X(1)
     */
    @Column(name = "ws_return_flag")
    @JsonProperty("WS_RETURN_FLAG")
    private String wsReturnFlag;

    /**
     * Original: WS-PFK-FLAG X(1) (line 178)
     * PIC clause: X(1)
     */
    @Column(name = "ws_pfk_flag")
    @JsonProperty("WS_PFK_FLAG")
    private String wsPfkFlag;

    /**
     * Original: WS-EDIT-ACCT-FLAG X(1) (line 183)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_acct_flag")
    @JsonProperty("WS_EDIT_ACCT_FLAG")
    private String wsEditAcctFlag;

    /**
     * Original: WS-EDIT-CUST-FLAG X(1) (line 187)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_cust_flag")
    @JsonProperty("WS_EDIT_CUST_FLAG")
    private String wsEditCustFlag;

    /**
     * Original: WS-EDIT-ACCT-STATUS X(1) (line 192)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_acct_status")
    @JsonProperty("WS_EDIT_ACCT_STATUS")
    private String wsEditAcctStatus;

    /**
     * Original: WS-EDIT-CREDIT-LIMIT X(1) (line 196)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_credit_limit")
    @JsonProperty("WS_EDIT_CREDIT_LIMIT")
    private String wsEditCreditLimit;

    /**
     * Original: WS-EDIT-CASH-CREDIT-LIMIT X(1) (line 200)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_cash_credit_limit")
    @JsonProperty("WS_EDIT_CASH_CREDIT_LIMIT")
    private String wsEditCashCreditLimit;

    /**
     * Original: WS-EDIT-CURR-BAL X(1) (line 204)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_curr_bal")
    @JsonProperty("WS_EDIT_CURR_BAL")
    private String wsEditCurrBal;

    /**
     * Original: WS-EDIT-CURR-CYC-CREDIT X(1) (line 208)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_curr_cyc_credit")
    @JsonProperty("WS_EDIT_CURR_CYC_CREDIT")
    private String wsEditCurrCycCredit;

    /**
     * Original: WS-EDIT-CURR-CYC-DEBIT X(1) (line 212)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_curr_cyc_debit")
    @JsonProperty("WS_EDIT_CURR_CYC_DEBIT")
    private String wsEditCurrCycDebit;

    /**
     * Original: WS-EDIT-DT-OF-BIRTH-YEAR-FLG X(01) (line 219)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_dt_of_birth_year_flg")
    @JsonProperty("WS_EDIT_DT_OF_BIRTH_YEAR_FLG")
    private String wsEditDtOfBirthYearFlg;

    /**
     * Original: WS-EDIT-DT-OF-BIRTH-MONTH X(01) (line 223)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_dt_of_birth_month")
    @JsonProperty("WS_EDIT_DT_OF_BIRTH_MONTH")
    private String wsEditDtOfBirthMonth;

    /**
     * Original: WS-EDIT-DT-OF-BIRTH-DAY X(01) (line 227)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_dt_of_birth_day")
    @JsonProperty("WS_EDIT_DT_OF_BIRTH_DAY")
    private String wsEditDtOfBirthDay;

    /**
     * Original: WS-EDIT-FICO-SCORE-FLGS X(1) (line 231)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_fico_score_flgs")
    @JsonProperty("WS_EDIT_FICO_SCORE_FLGS")
    private String wsEditFicoScoreFlgs;

    /**
     * Original: WS-EDIT-OPEN-YEAR-FLG X(01) (line 237)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_open_year_flg")
    @JsonProperty("WS_EDIT_OPEN_YEAR_FLG")
    private String wsEditOpenYearFlg;

    /**
     * Original: WS-EDIT-OPEN-MONTH X(01) (line 241)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_open_month")
    @JsonProperty("WS_EDIT_OPEN_MONTH")
    private String wsEditOpenMonth;

    /**
     * Original: WS-EDIT-OPEN-DAY X(01) (line 245)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_open_day")
    @JsonProperty("WS_EDIT_OPEN_DAY")
    private String wsEditOpenDay;

    /**
     * Original: WS-EDIT-EXPIRY-YEAR-FLG X(01) (line 251)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_expiry_year_flg")
    @JsonProperty("WS_EDIT_EXPIRY_YEAR_FLG")
    private String wsEditExpiryYearFlg;

    /**
     * Original: WS-EDIT-EXPIRY-MONTH X(01) (line 255)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_expiry_month")
    @JsonProperty("WS_EDIT_EXPIRY_MONTH")
    private String wsEditExpiryMonth;

    /**
     * Original: WS-EDIT-EXPIRY-DAY X(01) (line 259)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_expiry_day")
    @JsonProperty("WS_EDIT_EXPIRY_DAY")
    private String wsEditExpiryDay;

    /**
     * Original: WS-EDIT-REISSUE-YEAR-FLG X(01) (line 265)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_reissue_year_flg")
    @JsonProperty("WS_EDIT_REISSUE_YEAR_FLG")
    private String wsEditReissueYearFlg;

    /**
     * Original: WS-EDIT-REISSUE-MONTH X(01) (line 269)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_reissue_month")
    @JsonProperty("WS_EDIT_REISSUE_MONTH")
    private String wsEditReissueMonth;

    /**
     * Original: WS-EDIT-REISSUE-DAY X(01) (line 273)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_reissue_day")
    @JsonProperty("WS_EDIT_REISSUE_DAY")
    private String wsEditReissueDay;

    /**
     * Original: WS-EDIT-FIRST-NAME-FLGS X(01) (line 278)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_first_name_flgs")
    @JsonProperty("WS_EDIT_FIRST_NAME_FLGS")
    private String wsEditFirstNameFlgs;

    /**
     * Original: WS-EDIT-MIDDLE-NAME-FLGS X(01) (line 282)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_middle_name_flgs")
    @JsonProperty("WS_EDIT_MIDDLE_NAME_FLGS")
    private String wsEditMiddleNameFlgs;

    /**
     * Original: WS-EDIT-LAST-NAME-FLGS X(01) (line 286)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_last_name_flgs")
    @JsonProperty("WS_EDIT_LAST_NAME_FLGS")
    private String wsEditLastNameFlgs;

    /**
     * Original: WS-EDIT-ADDRESS-LINE-1-FLGS X(01) (line 291)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_address_line_1_flgs")
    @JsonProperty("WS_EDIT_ADDRESS_LINE_1_FLGS")
    private String wsEditAddressLine1Flgs;

    /**
     * Original: WS-EDIT-ADDRESS-LINE-2-FLGS X(01) (line 295)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_address_line_2_flgs")
    @JsonProperty("WS_EDIT_ADDRESS_LINE_2_FLGS")
    private String wsEditAddressLine2Flgs;

    /**
     * Original: WS-EDIT-CITY-FLGS X(01) (line 299)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_city_flgs")
    @JsonProperty("WS_EDIT_CITY_FLGS")
    private String wsEditCityFlgs;

    /**
     * Original: WS-EDIT-STATE-FLGS X(01) (line 303)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_state_flgs")
    @JsonProperty("WS_EDIT_STATE_FLGS")
    private String wsEditStateFlgs;

    /**
     * Original: WS-EDIT-ZIPCODE-FLGS X(01) (line 307)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_zipcode_flgs")
    @JsonProperty("WS_EDIT_ZIPCODE_FLGS")
    private String wsEditZipcodeFlgs;

    /**
     * Original: WS-EDIT-COUNTRY-FLGS X(01) (line 311)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_country_flgs")
    @JsonProperty("WS_EDIT_COUNTRY_FLGS")
    private String wsEditCountryFlgs;

    /**
     * Original: WS-EDIT-PHONE-NUM-1A-FLG X(01) (line 318)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_phone_num_1a_flg")
    @JsonProperty("WS_EDIT_PHONE_NUM_1A_FLG")
    private String wsEditPhoneNum1aFlg;

    /**
     * Original: WS-EDIT-PHONE-NUM-1B X(01) (line 322)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_phone_num_1b")
    @JsonProperty("WS_EDIT_PHONE_NUM_1B")
    private String wsEditPhoneNum1b;

    /**
     * Original: WS-EDIT-PHONE-NUM-1C X(01) (line 326)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_phone_num_1c")
    @JsonProperty("WS_EDIT_PHONE_NUM_1C")
    private String wsEditPhoneNum1c;

    /**
     * Original: WS-EDIT-PHONE-NUM-2A-FLG X(01) (line 333)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_phone_num_2a_flg")
    @JsonProperty("WS_EDIT_PHONE_NUM_2A_FLG")
    private String wsEditPhoneNum2aFlg;

    /**
     * Original: WS-EDIT-PHONE-NUM-2B X(01) (line 337)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_phone_num_2b")
    @JsonProperty("WS_EDIT_PHONE_NUM_2B")
    private String wsEditPhoneNum2b;

    /**
     * Original: WS-EDIT-PHONE-NUM-2C X(01) (line 341)
     * PIC clause: X(01)
     */
    @Column(name = "ws_edit_phone_num_2c")
    @JsonProperty("WS_EDIT_PHONE_NUM_2C")
    private String wsEditPhoneNum2c;

    /**
     * Original: WS-EFT-ACCOUNT-ID-FLGS X(01) (line 345)
     * PIC clause: X(01)
     */
    @Column(name = "ws_eft_account_id_flgs")
    @JsonProperty("WS_EFT_ACCOUNT_ID_FLGS")
    private String wsEftAccountIdFlgs;

    /**
     * Original: WS-EDIT-PRI-CARDHOLDER X(1) (line 349)
     * PIC clause: X(1)
     */
    @Column(name = "ws_edit_pri_cardholder")
    @JsonProperty("WS_EDIT_PRI_CARDHOLDER")
    private String wsEditPriCardholder;

    /**
     * Original: CUST-ACCT-ID-X X(11) (line 358)
     * PIC clause: X(11)
     */
    @Column(name = "cust_acct_id_x")
    @JsonProperty("CUST_ACCT_ID_X")
    private String custAcctIdX;

    /**
     * Original: CUST-ACCT-ID-N 9(11) (line 359)
     * PIC clause: 9(11)
     */
    @Column(name = "cust_acct_id_n")
    @JsonProperty("CUST_ACCT_ID_N")
    private Long custAcctIdN;

    /**
     * Original: WS-EDIT-DATE-X X(10) (line 361)
     * PIC clause: X(10)
     */
    @Column(name = "ws_edit_date_x")
    @JsonProperty("WS_EDIT_DATE_X")
    private String wsEditDateX;

    /**
     * Original: WS-EDIT-DATE-X-YEAR X(4) (line 363)
     * PIC clause: X(4)
     */
    @Column(name = "ws_edit_date_x_year")
    @JsonProperty("WS_EDIT_DATE_X_YEAR")
    private String wsEditDateXYear;

    /**
     * Original: WS-EDIT-DATE-MONTH X(2) (line 365)
     * PIC clause: X(2)
     */
    @Column(name = "ws_edit_date_month")
    @JsonProperty("WS_EDIT_DATE_MONTH")
    private String wsEditDateMonth;

    /**
     * Original: WS-EDIT-DATE-DAY X(2) (line 367)
     * PIC clause: X(2)
     */
    @Column(name = "ws_edit_date_day")
    @JsonProperty("WS_EDIT_DATE_DAY")
    private String wsEditDateDay;

    /**
     * Original: WS-EDIT-DATE-X 9(10) (line 368)
     * PIC clause: 9(10)
     */
    @Column(name = "ws_edit_date_x2")
    @JsonProperty("WS_EDIT_DATE_X2")
    private Long wsEditDateX2;

    /**
     * Original: WS-EDIT-CURRENCY-9-2 X(15) (line 370)
     * PIC clause: X(15)
     */
    @Column(name = "ws_edit_currency_9_2")
    @JsonProperty("WS_EDIT_CURRENCY_9_2")
    private String wsEditCurrency92;

    /**
     * Original: WS-EDIT-CURRENCY-9-2-F +ZZZ,ZZZ,ZZZ (line 371)
     * PIC clause: +ZZZ,ZZZ,ZZZ
     */
    @Column(name = "ws_edit_currency_9_2_f")
    @JsonProperty("WS_EDIT_CURRENCY_9_2_F")
    private String wsEditCurrency92F;

    /**
     * Original: WS-CARD-RID-CARDNUM X(16) (line 377)
     * PIC clause: X(16)
     */
    @Column(name = "ws_card_rid_cardnum")
    @JsonProperty("WS_CARD_RID_CARDNUM")
    private String wsCardRidCardnum;

    /**
     * Original: WS-CARD-RID-CUST-ID 9(09) (line 378)
     * PIC clause: 9(09)
     */
    @Column(name = "ws_card_rid_cust_id")
    @JsonProperty("WS_CARD_RID_CUST_ID")
    private Integer wsCardRidCustId;

    /**
     * Original: WS-CARD-RID-CUST-ID-X X(09) (line 379)
     * PIC clause: X(09)
     */
    @Column(name = "ws_card_rid_cust_id_x")
    @JsonProperty("WS_CARD_RID_CUST_ID_X")
    private String wsCardRidCustIdX;

    /**
     * Original: WS-CARD-RID-ACCT-ID 9(11) (line 381)
     * PIC clause: 9(11)
     */
    @Column(name = "ws_card_rid_acct_id")
    @JsonProperty("WS_CARD_RID_ACCT_ID")
    private Long wsCardRidAcctId;

    /**
     * Original: WS-CARD-RID-ACCT-ID-X X(11) (line 382)
     * PIC clause: X(11)
     */
    @Column(name = "ws_card_rid_acct_id_x")
    @JsonProperty("WS_CARD_RID_ACCT_ID_X")
    private String wsCardRidAcctIdX;

    /**
     * Original: WS-ACCOUNT-MASTER-READ-FLAG X(1) (line 385)
     * PIC clause: X(1)
     */
    @Column(name = "ws_account_master_read_flag")
    @JsonProperty("WS_ACCOUNT_MASTER_READ_FLAG")
    private String wsAccountMasterReadFlag;

    /**
     * Original: WS-CUST-MASTER-READ-FLAG X(1) (line 387)
     * PIC clause: X(1)
     */
    @Column(name = "ws_cust_master_read_flag")
    @JsonProperty("WS_CUST_MASTER_READ_FLAG")
    private String wsCustMasterReadFlag;

    /**
     * Original: ERROR-OPNAME X(8) (line 392)
     * PIC clause: X(8)
     */
    @Column(name = "error_opname")
    @JsonProperty("ERROR_OPNAME")
    private String errorOpname;

    /**
     * Original: ERROR-FILE X(9) (line 396)
     * PIC clause: X(9)
     */
    @Column(name = "error_file")
    @JsonProperty("ERROR_FILE")
    private String errorFile;

    /**
     * Original: ERROR-RESP X(10) (line 401)
     * PIC clause: X(10)
     */
    @Column(name = "error_resp")
    @JsonProperty("ERROR_RESP")
    private String errorResp;

    /**
     * Original: ERROR-RESP2 X(10) (line 405)
     * PIC clause: X(10)
     */
    @Column(name = "error_resp2")
    @JsonProperty("ERROR_RESP2")
    private String errorResp2;

    /**
     * Original: ACUP-NEW-CREDIT-LIMIT-X X(15) (line 412)
     * PIC clause: X(15)
     */
    @Column(name = "acup_new_credit_limit_x")
    @JsonProperty("ACUP_NEW_CREDIT_LIMIT_X")
    private String acupNewCreditLimitX;

    /**
     * Original: ACUP-NEW-CASH-CREDIT-LIMIT-X X(15) (line 413)
     * PIC clause: X(15)
     */
    @Column(name = "acup_new_cash_credit_limit_x")
    @JsonProperty("ACUP_NEW_CASH_CREDIT_LIMIT_X")
    private String acupNewCashCreditLimitX;

    /**
     * Original: ACUP-NEW-CURR-BAL-X X(15) (line 414)
     * PIC clause: X(15)
     */
    @Column(name = "acup_new_curr_bal_x")
    @JsonProperty("ACUP_NEW_CURR_BAL_X")
    private String acupNewCurrBalX;

    /**
     * Original: ACUP-NEW-CURR-CYC-CREDIT-X X(15) (line 415)
     * PIC clause: X(15)
     */
    @Column(name = "acup_new_curr_cyc_credit_x")
    @JsonProperty("ACUP_NEW_CURR_CYC_CREDIT_X")
    private String acupNewCurrCycCreditX;

    /**
     * Original: ACUP-NEW-CURR-CYC-DEBIT-X X(15) (line 416)
     * PIC clause: X(15)
     */
    @Column(name = "acup_new_curr_cyc_debit_x")
    @JsonProperty("ACUP_NEW_CURR_CYC_DEBIT_X")
    private String acupNewCurrCycDebitX;

    /**
     * Original: ACCT-UPDATE-ID 9(11) (line 422)
     * PIC clause: 9(11)
     */
    @Column(name = "acct_update_id")
    @JsonProperty("ACCT_UPDATE_ID")
    private Long acctUpdateId;

    /**
     * Original: ACCT-UPDATE-ACTIVE-STATUS X(01) (line 423)
     * PIC clause: X(01)
     */
    @Column(name = "acct_update_active_status")
    @JsonProperty("ACCT_UPDATE_ACTIVE_STATUS")
    private String acctUpdateActiveStatus;

    /**
     * Original: ACCT-UPDATE-CURR-BAL S9(10)V99 (line 424)
     * PIC clause: S9(10)V99
     */
    @Column(name = "acct_update_curr_bal")
    @JsonProperty("ACCT_UPDATE_CURR_BAL")
    private BigDecimal acctUpdateCurrBal;

    /**
     * Original: ACCT-UPDATE-CREDIT-LIMIT S9(10)V99 (line 425)
     * PIC clause: S9(10)V99
     */
    @Column(name = "acct_update_credit_limit")
    @JsonProperty("ACCT_UPDATE_CREDIT_LIMIT")
    private BigDecimal acctUpdateCreditLimit;

    /**
     * Original: ACCT-UPDATE-CASH-CREDIT-LIMIT S9(10)V99 (line 426)
     * PIC clause: S9(10)V99
     */
    @Column(name = "acct_update_cash_credit_limit")
    @JsonProperty("ACCT_UPDATE_CASH_CREDIT_LIMIT")
    private BigDecimal acctUpdateCashCreditLimit;

    /**
     * Original: ACCT-UPDATE-OPEN-DATE X(10) (line 427)
     * PIC clause: X(10)
     */
    @Column(name = "acct_update_open_date")
    @JsonProperty("ACCT_UPDATE_OPEN_DATE")
    private String acctUpdateOpenDate;

    /**
     * Original: ACCT-UPDATE-EXPIRAION-DATE X(10) (line 428)
     * PIC clause: X(10)
     */
    @Column(name = "acct_update_expiraion_date")
    @JsonProperty("ACCT_UPDATE_EXPIRAION_DATE")
    private String acctUpdateExpiraionDate;

    /**
     * Original: ACCT-UPDATE-REISSUE-DATE X(10) (line 429)
     * PIC clause: X(10)
     */
    @Column(name = "acct_update_reissue_date")
    @JsonProperty("ACCT_UPDATE_REISSUE_DATE")
    private String acctUpdateReissueDate;

    /**
     * Original: ACCT-UPDATE-CURR-CYC-CREDIT S9(10)V99 (line 430)
     * PIC clause: S9(10)V99
     */
    @Column(name = "acct_update_curr_cyc_credit")
    @JsonProperty("ACCT_UPDATE_CURR_CYC_CREDIT")
    private BigDecimal acctUpdateCurrCycCredit;

    /**
     * Original: ACCT-UPDATE-CURR-CYC-DEBIT S9(10)V99 (line 431)
     * PIC clause: S9(10)V99
     */
    @Column(name = "acct_update_curr_cyc_debit")
    @JsonProperty("ACCT_UPDATE_CURR_CYC_DEBIT")
    private BigDecimal acctUpdateCurrCycDebit;

    /**
     * Original: ACCT-UPDATE-GROUP-ID X(10) (line 432)
     * PIC clause: X(10)
     */
    @Column(name = "acct_update_group_id")
    @JsonProperty("ACCT_UPDATE_GROUP_ID")
    private String acctUpdateGroupId;

    /**
     * Original: CUST-UPDATE-ID 9(09) (line 438)
     * PIC clause: 9(09)
     */
    @Column(name = "cust_update_id")
    @JsonProperty("CUST_UPDATE_ID")
    private Integer custUpdateId;

    /**
     * Original: CUST-UPDATE-FIRST-NAME X(25) (line 439)
     * PIC clause: X(25)
     */
    @Column(name = "cust_update_first_name")
    @JsonProperty("CUST_UPDATE_FIRST_NAME")
    private String custUpdateFirstName;

    /**
     * Original: CUST-UPDATE-MIDDLE-NAME X(25) (line 440)
     * PIC clause: X(25)
     */
    @Column(name = "cust_update_middle_name")
    @JsonProperty("CUST_UPDATE_MIDDLE_NAME")
    private String custUpdateMiddleName;

    /**
     * Original: CUST-UPDATE-LAST-NAME X(25) (line 441)
     * PIC clause: X(25)
     */
    @Column(name = "cust_update_last_name")
    @JsonProperty("CUST_UPDATE_LAST_NAME")
    private String custUpdateLastName;

    /**
     * Original: CUST-UPDATE-ADDR-LINE-1 X(50) (line 442)
     * PIC clause: X(50)
     */
    @Column(name = "cust_update_addr_line_1")
    @JsonProperty("CUST_UPDATE_ADDR_LINE_1")
    private String custUpdateAddrLine1;

    /**
     * Original: CUST-UPDATE-ADDR-LINE-2 X(50) (line 443)
     * PIC clause: X(50)
     */
    @Column(name = "cust_update_addr_line_2")
    @JsonProperty("CUST_UPDATE_ADDR_LINE_2")
    private String custUpdateAddrLine2;

    /**
     * Original: CUST-UPDATE-ADDR-LINE-3 X(50) (line 444)
     * PIC clause: X(50)
     */
    @Column(name = "cust_update_addr_line_3")
    @JsonProperty("CUST_UPDATE_ADDR_LINE_3")
    private String custUpdateAddrLine3;

    /**
     * Original: CUST-UPDATE-ADDR-STATE-CD X(02) (line 445)
     * PIC clause: X(02)
     */
    @Column(name = "cust_update_addr_state_cd")
    @JsonProperty("CUST_UPDATE_ADDR_STATE_CD")
    private String custUpdateAddrStateCd;

    /**
     * Original: CUST-UPDATE-ADDR-COUNTRY-CD X(03) (line 446)
     * PIC clause: X(03)
     */
    @Column(name = "cust_update_addr_country_cd")
    @JsonProperty("CUST_UPDATE_ADDR_COUNTRY_CD")
    private String custUpdateAddrCountryCd;

    /**
     * Original: CUST-UPDATE-ADDR-ZIP X(10) (line 447)
     * PIC clause: X(10)
     */
    @Column(name = "cust_update_addr_zip")
    @JsonProperty("CUST_UPDATE_ADDR_ZIP")
    private String custUpdateAddrZip;

    /**
     * Original: CUST-UPDATE-PHONE-NUM-1 X(15) (line 448)
     * PIC clause: X(15)
     */
    @Column(name = "cust_update_phone_num_1")
    @JsonProperty("CUST_UPDATE_PHONE_NUM_1")
    private String custUpdatePhoneNum1;

    /**
     * Original: CUST-UPDATE-PHONE-NUM-2 X(15) (line 449)
     * PIC clause: X(15)
     */
    @Column(name = "cust_update_phone_num_2")
    @JsonProperty("CUST_UPDATE_PHONE_NUM_2")
    private String custUpdatePhoneNum2;

    /**
     * Original: CUST-UPDATE-SSN 9(09) (line 450)
     * PIC clause: 9(09)
     */
    @Column(name = "cust_update_ssn")
    @JsonProperty("CUST_UPDATE_SSN")
    private Integer custUpdateSsn;

    /**
     * Original: CUST-UPDATE-GOVT-ISSUED-ID X(20) (line 451)
     * PIC clause: X(20)
     */
    @Column(name = "cust_update_govt_issued_id")
    @JsonProperty("CUST_UPDATE_GOVT_ISSUED_ID")
    private String custUpdateGovtIssuedId;

    /**
     * Original: CUST-UPDATE-DOB-YYYY-MM-DD X(10) (line 452)
     * PIC clause: X(10)
     */
    @Column(name = "cust_update_dob_yyyy_mm_dd")
    @JsonProperty("CUST_UPDATE_DOB_YYYY_MM_DD")
    private String custUpdateDobYyyyMmDd;

    /**
     * Original: CUST-UPDATE-EFT-ACCOUNT-ID X(10) (line 453)
     * PIC clause: X(10)
     */
    @Column(name = "cust_update_eft_account_id")
    @JsonProperty("CUST_UPDATE_EFT_ACCOUNT_ID")
    private String custUpdateEftAccountId;

    /**
     * Original: CUST-UPDATE-PRI-CARD-IND X(01) (line 454)
     * PIC clause: X(01)
     */
    @Column(name = "cust_update_pri_card_ind")
    @JsonProperty("CUST_UPDATE_PRI_CARD_IND")
    private String custUpdatePriCardInd;

    /**
     * Original: CUST-UPDATE-FICO-CREDIT-SCORE 9(03) (line 455)
     * PIC clause: 9(03)
     */
    @Column(name = "cust_update_fico_credit_score")
    @JsonProperty("CUST_UPDATE_FICO_CREDIT_SCORE")
    private Integer custUpdateFicoCreditScore;

    /**
     * Original: WS-LONG-MSG X(500) (line 462)
     * PIC clause: X(500)
     */
    @Column(name = "ws_long_msg")
    @JsonProperty("WS_LONG_MSG")
    private String wsLongMsg;

    /**
     * Original: WS-INFO-MSG X(40) (line 463)
     * PIC clause: X(40)
     */
    @Column(name = "ws_info_msg")
    @JsonProperty("WS_INFO_MSG")
    private String wsInfoMsg;

    /**
     * Original: WS-RETURN-MSG X(75) (line 479)
     * PIC clause: X(75)
     */
    @Column(name = "ws_return_msg")
    @JsonProperty("WS_RETURN_MSG")
    private String wsReturnMsg;

    /**
     * Original: LIT-THISPGM X(8) (line 533)
     * PIC clause: X(8)
     */
    @Column(name = "lit_thispgm")
    @JsonProperty("LIT_THISPGM")
    private String litThispgm;

    /**
     * Original: LIT-THISTRANID X(4) (line 535)
     * PIC clause: X(4)
     */
    @Column(name = "lit_thistranid")
    @JsonProperty("LIT_THISTRANID")
    private String litThistranid;

    /**
     * Original: LIT-THISMAPSET X(8) (line 537)
     * PIC clause: X(8)
     */
    @Column(name = "lit_thismapset")
    @JsonProperty("LIT_THISMAPSET")
    private String litThismapset;

    /**
     * Original: LIT-THISMAP X(7) (line 539)
     * PIC clause: X(7)
     */
    @Column(name = "lit_thismap")
    @JsonProperty("LIT_THISMAP")
    private String litThismap;

    /**
     * Original: LIT-CARDUPDATE-PGM X(8) (line 541)
     * PIC clause: X(8)
     */
    @Column(name = "lit_cardupdate_pgm")
    @JsonProperty("LIT_CARDUPDATE_PGM")
    private String litCardupdatePgm;

    /**
     * Original: LIT-CARDUPDATE-TRANID X(4) (line 543)
     * PIC clause: X(4)
     */
    @Column(name = "lit_cardupdate_tranid")
    @JsonProperty("LIT_CARDUPDATE_TRANID")
    private String litCardupdateTranid;

    /**
     * Original: LIT-CARDUPDATE-MAPSET X(8) (line 545)
     * PIC clause: X(8)
     */
    @Column(name = "lit_cardupdate_mapset")
    @JsonProperty("LIT_CARDUPDATE_MAPSET")
    private String litCardupdateMapset;

    /**
     * Original: LIT-CARDUPDATE-MAP X(7) (line 547)
     * PIC clause: X(7)
     */
    @Column(name = "lit_cardupdate_map")
    @JsonProperty("LIT_CARDUPDATE_MAP")
    private String litCardupdateMap;

    /**
     * Original: LIT-CCLISTPGM X(8) (line 549)
     * PIC clause: X(8)
     */
    @Column(name = "lit_cclistpgm")
    @JsonProperty("LIT_CCLISTPGM")
    private String litCclistpgm;

    /**
     * Original: LIT-CCLISTTRANID X(4) (line 551)
     * PIC clause: X(4)
     */
    @Column(name = "lit_cclisttranid")
    @JsonProperty("LIT_CCLISTTRANID")
    private String litCclisttranid;

    /**
     * Original: LIT-CCLISTMAPSET X(7) (line 553)
     * PIC clause: X(7)
     */
    @Column(name = "lit_cclistmapset")
    @JsonProperty("LIT_CCLISTMAPSET")
    private String litCclistmapset;

    /**
     * Original: LIT-CCLISTMAP X(7) (line 555)
     * PIC clause: X(7)
     */
    @Column(name = "lit_cclistmap")
    @JsonProperty("LIT_CCLISTMAP")
    private String litCclistmap;

    /**
     * Original: LIT-MENUPGM X(8) (line 557)
     * PIC clause: X(8)
     */
    @Column(name = "lit_menupgm")
    @JsonProperty("LIT_MENUPGM")
    private String litMenupgm;

    /**
     * Original: LIT-MENUTRANID X(4) (line 559)
     * PIC clause: X(4)
     */
    @Column(name = "lit_menutranid")
    @JsonProperty("LIT_MENUTRANID")
    private String litMenutranid;

    /**
     * Original: LIT-MENUMAPSET X(7) (line 561)
     * PIC clause: X(7)
     */
    @Column(name = "lit_menumapset")
    @JsonProperty("LIT_MENUMAPSET")
    private String litMenumapset;

    /**
     * Original: LIT-MENUMAP X(7) (line 563)
     * PIC clause: X(7)
     */
    @Column(name = "lit_menumap")
    @JsonProperty("LIT_MENUMAP")
    private String litMenumap;

    /**
     * Original: LIT-CARDDTLPGM X(8) (line 565)
     * PIC clause: X(8)
     */
    @Column(name = "lit_carddtlpgm")
    @JsonProperty("LIT_CARDDTLPGM")
    private String litCarddtlpgm;

    /**
     * Original: LIT-CARDDTLTRANID X(4) (line 567)
     * PIC clause: X(4)
     */
    @Column(name = "lit_carddtltranid")
    @JsonProperty("LIT_CARDDTLTRANID")
    private String litCarddtltranid;

    /**
     * Original: LIT-CARDDTLMAPSET X(7) (line 569)
     * PIC clause: X(7)
     */
    @Column(name = "lit_carddtlmapset")
    @JsonProperty("LIT_CARDDTLMAPSET")
    private String litCarddtlmapset;

    /**
     * Original: LIT-CARDDTLMAP X(7) (line 571)
     * PIC clause: X(7)
     */
    @Column(name = "lit_carddtlmap")
    @JsonProperty("LIT_CARDDTLMAP")
    private String litCarddtlmap;

    /**
     * Original: LIT-ACCTFILENAME X(8) (line 573)
     * PIC clause: X(8)
     */
    @Column(name = "lit_acctfilename")
    @JsonProperty("LIT_ACCTFILENAME")
    private String litAcctfilename;

    /**
     * Original: LIT-CUSTFILENAME X(8) (line 575)
     * PIC clause: X(8)
     */
    @Column(name = "lit_custfilename")
    @JsonProperty("LIT_CUSTFILENAME")
    private String litCustfilename;

    /**
     * Original: LIT-CARDFILENAME X(8) (line 577)
     * PIC clause: X(8)
     */
    @Column(name = "lit_cardfilename")
    @JsonProperty("LIT_CARDFILENAME")
    private String litCardfilename;

    /**
     * Original: LIT-CARDFILENAME-ACCT-PATH X(8) (line 579)
     * PIC clause: X(8)
     */
    @Column(name = "lit_cardfilename_acct_path")
    @JsonProperty("LIT_CARDFILENAME_ACCT_PATH")
    private String litCardfilenameAcctPath;

    /**
     * Original: LIT-CARDXREFNAME-ACCT-PATH X(8) (line 581)
     * PIC clause: X(8)
     */
    @Column(name = "lit_cardxrefname_acct_path")
    @JsonProperty("LIT_CARDXREFNAME_ACCT_PATH")
    private String litCardxrefnameAcctPath;

    /**
     * Original: LIT-UPPER X(26) (line 588)
     * PIC clause: X(26)
     */
    @Column(name = "lit_upper")
    @JsonProperty("LIT_UPPER")
    private String litUpper;

    /**
     * Original: LIT-LOWER X(26) (line 590)
     * PIC clause: X(26)
     */
    @Column(name = "lit_lower")
    @JsonProperty("LIT_LOWER")
    private String litLower;

    /**
     * Original: LIT-NUMBERS X(10) (line 592)
     * PIC clause: X(10)
     */
    @Column(name = "lit_numbers")
    @JsonProperty("LIT_NUMBERS")
    private String litNumbers;

    /**
     * Original: LIT-ALL-ALPHA-FROM X(52) (line 607)
     * PIC clause: X(52)
     */
    @Column(name = "lit_all_alpha_from")
    @JsonProperty("LIT_ALL_ALPHA_FROM")
    private String litAllAlphaFrom;

    /**
     * Original: LIT-ALL-ALPHANUM-FROM X(62) (line 608)
     * PIC clause: X(62)
     */
    @Column(name = "lit_all_alphanum_from")
    @JsonProperty("LIT_ALL_ALPHANUM_FROM")
    private String litAllAlphanumFrom;

    /**
     * Original: LIT-ALL-NUM-FROM X(10) (line 609)
     * PIC clause: X(10)
     */
    @Column(name = "lit_all_num_from")
    @JsonProperty("LIT_ALL_NUM_FROM")
    private String litAllNumFrom;

    /**
     * Original: LIT-ALPHA-SPACES-TO X(52) (line 610)
     * PIC clause: X(52)
     */
    @Column(name = "lit_alpha_spaces_to")
    @JsonProperty("LIT_ALPHA_SPACES_TO")
    private String litAlphaSpacesTo;

    /**
     * Original: LIT-ALPHANUM-SPACES-TO X(62) (line 611)
     * PIC clause: X(62)
     */
    @Column(name = "lit_alphanum_spaces_to")
    @JsonProperty("LIT_ALPHANUM_SPACES_TO")
    private String litAlphanumSpacesTo;

    /**
     * Original: LIT-NUM-SPACES-TO X(10) (line 612)
     * PIC clause: X(10)
     */
    @Column(name = "lit_num_spaces_to")
    @JsonProperty("LIT_NUM_SPACES_TO")
    private String litNumSpacesTo;

    /**
     * Original: ACUP-CHANGE-ACTION X(1) (line 654)
     * PIC clause: X(1)
     */
    @Column(name = "acup_change_action")
    @JsonProperty("ACUP_CHANGE_ACTION")
    private String acupChangeAction;

    /**
     * Original: ACUP-OLD-ACCT-ID-X X(11) (line 671)
     * PIC clause: X(11)
     */
    @Column(name = "acup_old_acct_id_x")
    @JsonProperty("ACUP_OLD_ACCT_ID_X")
    private String acupOldAcctIdX;

    /**
     * Original: ACUP-OLD-ACCT-ID 9(11) (line 672)
     * PIC clause: 9(11)
     */
    @Column(name = "acup_old_acct_id")
    @JsonProperty("ACUP_OLD_ACCT_ID")
    private Long acupOldAcctId;

    /**
     * Original: ACUP-OLD-ACTIVE-STATUS X(01) (line 674)
     * PIC clause: X(01)
     */
    @Column(name = "acup_old_active_status")
    @JsonProperty("ACUP_OLD_ACTIVE_STATUS")
    private String acupOldActiveStatus;

    /**
     * Original: ACUP-OLD-CURR-BAL X(12) (line 675)
     * PIC clause: X(12)
     */
    @Column(name = "acup_old_curr_bal")
    @JsonProperty("ACUP_OLD_CURR_BAL")
    private String acupOldCurrBal;

    /**
     * Original: ACUP-OLD-CURR-BAL-N S9(10)V99 (line 676)
     * PIC clause: S9(10)V99
     */
    @Column(name = "acup_old_curr_bal_n")
    @JsonProperty("ACUP_OLD_CURR_BAL_N")
    private BigDecimal acupOldCurrBalN;

    /**
     * Original: ACUP-OLD-CREDIT-LIMIT X(12) (line 678)
     * PIC clause: X(12)
     */
    @Column(name = "acup_old_credit_limit")
    @JsonProperty("ACUP_OLD_CREDIT_LIMIT")
    private String acupOldCreditLimit;

    /**
     * Original: ACUP-OLD-CREDIT-LIMIT-N S9(10)V99 (line 679)
     * PIC clause: S9(10)V99
     */
    @Column(name = "acup_old_credit_limit_n")
    @JsonProperty("ACUP_OLD_CREDIT_LIMIT_N")
    private BigDecimal acupOldCreditLimitN;

    /**
     * Original: ACUP-OLD-CASH-CREDIT-LIMIT X(12) (line 681)
     * PIC clause: X(12)
     */
    @Column(name = "acup_old_cash_credit_limit")
    @JsonProperty("ACUP_OLD_CASH_CREDIT_LIMIT")
    private String acupOldCashCreditLimit;

    /**
     * Original: ACUP-OLD-CASH-CREDIT-LIMIT-N S9(10)V99 (line 682)
     * PIC clause: S9(10)V99
     */
    @Column(name = "acup_old_cash_credit_limit_n")
    @JsonProperty("ACUP_OLD_CASH_CREDIT_LIMIT_N")
    private BigDecimal acupOldCashCreditLimitN;

    /**
     * Original: ACUP-OLD-OPEN-DATE X(08) (line 684)
     * PIC clause: X(08)
     */
    @Column(name = "acup_old_open_date")
    @JsonProperty("ACUP_OLD_OPEN_DATE")
    private String acupOldOpenDate;

    /**
     * Original: ACUP-OLD-OPEN-YEAR X(4) (line 687)
     * PIC clause: X(4)
     */
    @Column(name = "acup_old_open_year")
    @JsonProperty("ACUP_OLD_OPEN_YEAR")
    private String acupOldOpenYear;

    /**
     * Original: ACUP-OLD-OPEN-MON X(2) (line 688)
     * PIC clause: X(2)
     */
    @Column(name = "acup_old_open_mon")
    @JsonProperty("ACUP_OLD_OPEN_MON")
    private String acupOldOpenMon;

    /**
     * Original: ACUP-OLD-OPEN-DAY X(2) (line 689)
     * PIC clause: X(2)
     */
    @Column(name = "acup_old_open_day")
    @JsonProperty("ACUP_OLD_OPEN_DAY")
    private String acupOldOpenDay;

    /**
     * Original: ACUP-OLD-EXPIRAION-DATE X(08) (line 690)
     * PIC clause: X(08)
     */
    @Column(name = "acup_old_expiraion_date")
    @JsonProperty("ACUP_OLD_EXPIRAION_DATE")
    private String acupOldExpiraionDate;

    /**
     * Original: ACUP-OLD-EXP-YEAR X(4) (line 693)
     * PIC clause: X(4)
     */
    @Column(name = "acup_old_exp_year")
    @JsonProperty("ACUP_OLD_EXP_YEAR")
    private String acupOldExpYear;

    /**
     * Original: ACUP-OLD-EXP-MON X(2) (line 694)
     * PIC clause: X(2)
     */
    @Column(name = "acup_old_exp_mon")
    @JsonProperty("ACUP_OLD_EXP_MON")
    private String acupOldExpMon;

    /**
     * Original: ACUP-OLD-EXP-DAY X(2) (line 695)
     * PIC clause: X(2)
     */
    @Column(name = "acup_old_exp_day")
    @JsonProperty("ACUP_OLD_EXP_DAY")
    private String acupOldExpDay;

    /**
     * Original: ACUP-OLD-REISSUE-DATE X(08) (line 696)
     * PIC clause: X(08)
     */
    @Column(name = "acup_old_reissue_date")
    @JsonProperty("ACUP_OLD_REISSUE_DATE")
    private String acupOldReissueDate;

    /**
     * Original: ACUP-OLD-REISSUE-YEAR X(4) (line 699)
     * PIC clause: X(4)
     */
    @Column(name = "acup_old_reissue_year")
    @JsonProperty("ACUP_OLD_REISSUE_YEAR")
    private String acupOldReissueYear;

    /**
     * Original: ACUP-OLD-REISSUE-MON X(2) (line 700)
     * PIC clause: X(2)
     */
    @Column(name = "acup_old_reissue_mon")
    @JsonProperty("ACUP_OLD_REISSUE_MON")
    private String acupOldReissueMon;

    /**
     * Original: ACUP-OLD-REISSUE-DAY X(2) (line 701)
     * PIC clause: X(2)
     */
    @Column(name = "acup_old_reissue_day")
    @JsonProperty("ACUP_OLD_REISSUE_DAY")
    private String acupOldReissueDay;

    /**
     * Original: ACUP-OLD-CURR-CYC-CREDIT X(12) (line 702)
     * PIC clause: X(12)
     */
    @Column(name = "acup_old_curr_cyc_credit")
    @JsonProperty("ACUP_OLD_CURR_CYC_CREDIT")
    private String acupOldCurrCycCredit;

    /**
     * Original: ACUP-OLD-CURR-CYC-CREDIT-N S9(10)V99 (line 703)
     * PIC clause: S9(10)V99
     */
    @Column(name = "acup_old_curr_cyc_credit_n")
    @JsonProperty("ACUP_OLD_CURR_CYC_CREDIT_N")
    private BigDecimal acupOldCurrCycCreditN;

    /**
     * Original: ACUP-OLD-CURR-CYC-DEBIT X(12) (line 705)
     * PIC clause: X(12)
     */
    @Column(name = "acup_old_curr_cyc_debit")
    @JsonProperty("ACUP_OLD_CURR_CYC_DEBIT")
    private String acupOldCurrCycDebit;

    /**
     * Original: ACUP-OLD-CURR-CYC-DEBIT-N S9(10)V99 (line 706)
     * PIC clause: S9(10)V99
     */
    @Column(name = "acup_old_curr_cyc_debit_n")
    @JsonProperty("ACUP_OLD_CURR_CYC_DEBIT_N")
    private BigDecimal acupOldCurrCycDebitN;

    /**
     * Original: ACUP-OLD-GROUP-ID X(10) (line 708)
     * PIC clause: X(10)
     */
    @Column(name = "acup_old_group_id")
    @JsonProperty("ACUP_OLD_GROUP_ID")
    private String acupOldGroupId;

    /**
     * Original: ACUP-OLD-CUST-ID-X X(09) (line 710)
     * PIC clause: X(09)
     */
    @Column(name = "acup_old_cust_id_x")
    @JsonProperty("ACUP_OLD_CUST_ID_X")
    private String acupOldCustIdX;

    /**
     * Original: ACUP-OLD-CUST-ID 9(09) (line 711)
     * PIC clause: 9(09)
     */
    @Column(name = "acup_old_cust_id")
    @JsonProperty("ACUP_OLD_CUST_ID")
    private Integer acupOldCustId;

    /**
     * Original: ACUP-OLD-CUST-FIRST-NAME X(25) (line 713)
     * PIC clause: X(25)
     */
    @Column(name = "acup_old_cust_first_name")
    @JsonProperty("ACUP_OLD_CUST_FIRST_NAME")
    private String acupOldCustFirstName;

    /**
     * Original: ACUP-OLD-CUST-MIDDLE-NAME X(25) (line 714)
     * PIC clause: X(25)
     */
    @Column(name = "acup_old_cust_middle_name")
    @JsonProperty("ACUP_OLD_CUST_MIDDLE_NAME")
    private String acupOldCustMiddleName;

    /**
     * Original: ACUP-OLD-CUST-LAST-NAME X(25) (line 715)
     * PIC clause: X(25)
     */
    @Column(name = "acup_old_cust_last_name")
    @JsonProperty("ACUP_OLD_CUST_LAST_NAME")
    private String acupOldCustLastName;

    /**
     * Original: ACUP-OLD-CUST-ADDR-LINE-1 X(50) (line 716)
     * PIC clause: X(50)
     */
    @Column(name = "acup_old_cust_addr_line_1")
    @JsonProperty("ACUP_OLD_CUST_ADDR_LINE_1")
    private String acupOldCustAddrLine1;

    /**
     * Original: ACUP-OLD-CUST-ADDR-LINE-2 X(50) (line 717)
     * PIC clause: X(50)
     */
    @Column(name = "acup_old_cust_addr_line_2")
    @JsonProperty("ACUP_OLD_CUST_ADDR_LINE_2")
    private String acupOldCustAddrLine2;

    /**
     * Original: ACUP-OLD-CUST-ADDR-LINE-3 X(50) (line 718)
     * PIC clause: X(50)
     */
    @Column(name = "acup_old_cust_addr_line_3")
    @JsonProperty("ACUP_OLD_CUST_ADDR_LINE_3")
    private String acupOldCustAddrLine3;

    /**
     * Original: ACUP-OLD-CUST-ADDR-STATE-CD X(02) (line 719)
     * PIC clause: X(02)
     */
    @Column(name = "acup_old_cust_addr_state_cd")
    @JsonProperty("ACUP_OLD_CUST_ADDR_STATE_CD")
    private String acupOldCustAddrStateCd;

    /**
     * Original: ACUP-OLD-CUST-ADDR-COUNTRY-CD X(03) (line 720)
     * PIC clause: X(03)
     */
    @Column(name = "acup_old_cust_addr_country_cd")
    @JsonProperty("ACUP_OLD_CUST_ADDR_COUNTRY_CD")
    private String acupOldCustAddrCountryCd;

    /**
     * Original: ACUP-OLD-CUST-ADDR-ZIP X(10) (line 721)
     * PIC clause: X(10)
     */
    @Column(name = "acup_old_cust_addr_zip")
    @JsonProperty("ACUP_OLD_CUST_ADDR_ZIP")
    private String acupOldCustAddrZip;

    /**
     * Original: ACUP-OLD-CUST-PHONE-NUM-1 X(15) (line 722)
     * PIC clause: X(15)
     */
    @Column(name = "acup_old_cust_phone_num_1")
    @JsonProperty("ACUP_OLD_CUST_PHONE_NUM_1")
    private String acupOldCustPhoneNum1;

    /**
     * Original: ACUP-OLD-CUST-PHONE-NUM-1A X(3) (line 726)
     * PIC clause: X(3)
     */
    @Column(name = "acup_old_cust_phone_num_1a")
    @JsonProperty("ACUP_OLD_CUST_PHONE_NUM_1A")
    private String acupOldCustPhoneNum1a;

    /**
     * Original: ACUP-OLD-CUST-PHONE-NUM-1B X(3) (line 728)
     * PIC clause: X(3)
     */
    @Column(name = "acup_old_cust_phone_num_1b")
    @JsonProperty("ACUP_OLD_CUST_PHONE_NUM_1B")
    private String acupOldCustPhoneNum1b;

    /**
     * Original: ACUP-OLD-CUST-PHONE-NUM-1C X(4) (line 730)
     * PIC clause: X(4)
     */
    @Column(name = "acup_old_cust_phone_num_1c")
    @JsonProperty("ACUP_OLD_CUST_PHONE_NUM_1C")
    private String acupOldCustPhoneNum1c;

    /**
     * Original: ACUP-OLD-CUST-PHONE-NUM-2 X(15) (line 732)
     * PIC clause: X(15)
     */
    @Column(name = "acup_old_cust_phone_num_2")
    @JsonProperty("ACUP_OLD_CUST_PHONE_NUM_2")
    private String acupOldCustPhoneNum2;

    /**
     * Original: ACUP-OLD-CUST-PHONE-NUM-2A X(3) (line 736)
     * PIC clause: X(3)
     */
    @Column(name = "acup_old_cust_phone_num_2a")
    @JsonProperty("ACUP_OLD_CUST_PHONE_NUM_2A")
    private String acupOldCustPhoneNum2a;

    /**
     * Original: ACUP-OLD-CUST-PHONE-NUM-2B X(3) (line 738)
     * PIC clause: X(3)
     */
    @Column(name = "acup_old_cust_phone_num_2b")
    @JsonProperty("ACUP_OLD_CUST_PHONE_NUM_2B")
    private String acupOldCustPhoneNum2b;

    /**
     * Original: ACUP-OLD-CUST-PHONE-NUM-2C X(4) (line 740)
     * PIC clause: X(4)
     */
    @Column(name = "acup_old_cust_phone_num_2c")
    @JsonProperty("ACUP_OLD_CUST_PHONE_NUM_2C")
    private String acupOldCustPhoneNum2c;

    /**
     * Original: ACUP-OLD-CUST-SSN-X X(09) (line 742)
     * PIC clause: X(09)
     */
    @Column(name = "acup_old_cust_ssn_x")
    @JsonProperty("ACUP_OLD_CUST_SSN_X")
    private String acupOldCustSsnX;

    /**
     * Original: ACUP-OLD-CUST-SSN 9(09) (line 743)
     * PIC clause: 9(09)
     */
    @Column(name = "acup_old_cust_ssn")
    @JsonProperty("ACUP_OLD_CUST_SSN")
    private Integer acupOldCustSsn;

    /**
     * Original: ACUP-OLD-CUST-GOVT-ISSUED-ID X(20) (line 745)
     * PIC clause: X(20)
     */
    @Column(name = "acup_old_cust_govt_issued_id")
    @JsonProperty("ACUP_OLD_CUST_GOVT_ISSUED_ID")
    private String acupOldCustGovtIssuedId;

    /**
     * Original: ACUP-OLD-CUST-DOB-YYYY-MM-DD X(08) (line 746)
     * PIC clause: X(08)
     */
    @Column(name = "acup_old_cust_dob_yyyy_mm_dd")
    @JsonProperty("ACUP_OLD_CUST_DOB_YYYY_MM_DD")
    private String acupOldCustDobYyyyMmDd;

    /**
     * Original: ACUP-OLD-CUST-DOB-YEAR X(4) (line 749)
     * PIC clause: X(4)
     */
    @Column(name = "acup_old_cust_dob_year")
    @JsonProperty("ACUP_OLD_CUST_DOB_YEAR")
    private String acupOldCustDobYear;

    /**
     * Original: ACUP-OLD-CUST-DOB-MON X(2) (line 750)
     * PIC clause: X(2)
     */
    @Column(name = "acup_old_cust_dob_mon")
    @JsonProperty("ACUP_OLD_CUST_DOB_MON")
    private String acupOldCustDobMon;

    /**
     * Original: ACUP-OLD-CUST-DOB-DAY X(2) (line 751)
     * PIC clause: X(2)
     */
    @Column(name = "acup_old_cust_dob_day")
    @JsonProperty("ACUP_OLD_CUST_DOB_DAY")
    private String acupOldCustDobDay;

    /**
     * Original: ACUP-OLD-CUST-EFT-ACCOUNT-ID X(10) (line 752)
     * PIC clause: X(10)
     */
    @Column(name = "acup_old_cust_eft_account_id")
    @JsonProperty("ACUP_OLD_CUST_EFT_ACCOUNT_ID")
    private String acupOldCustEftAccountId;

    /**
     * Original: ACUP-OLD-CUST-PRI-HOLDER-IND X(01) (line 753)
     * PIC clause: X(01)
     */
    @Column(name = "acup_old_cust_pri_holder_ind")
    @JsonProperty("ACUP_OLD_CUST_PRI_HOLDER_IND")
    private String acupOldCustPriHolderInd;

    /**
     * Original: ACUP-OLD-CUST-FICO-SCORE-X X(03) (line 754)
     * PIC clause: X(03)
     */
    @Column(name = "acup_old_cust_fico_score_x")
    @JsonProperty("ACUP_OLD_CUST_FICO_SCORE_X")
    private String acupOldCustFicoScoreX;

    /**
     * Original: ACUP-OLD-CUST-FICO-SCORE 9(03) (line 755)
     * PIC clause: 9(03)
     */
    @Column(name = "acup_old_cust_fico_score")
    @JsonProperty("ACUP_OLD_CUST_FICO_SCORE")
    private Integer acupOldCustFicoScore;

    /**
     * Original: ACUP-NEW-ACCT-ID-X X(11) (line 759)
     * PIC clause: X(11)
     */
    @Column(name = "acup_new_acct_id_x")
    @JsonProperty("ACUP_NEW_ACCT_ID_X")
    private String acupNewAcctIdX;

    /**
     * Original: ACUP-NEW-ACCT-ID 9(11) (line 760)
     * PIC clause: 9(11)
     */
    @Column(name = "acup_new_acct_id")
    @JsonProperty("ACUP_NEW_ACCT_ID")
    private Long acupNewAcctId;

    /**
     * Original: ACUP-NEW-ACTIVE-STATUS X(01) (line 762)
     * PIC clause: X(01)
     */
    @Column(name = "acup_new_active_status")
    @JsonProperty("ACUP_NEW_ACTIVE_STATUS")
    private String acupNewActiveStatus;

    /**
     * Original: ACUP-NEW-CURR-BAL X(12) (line 763)
     * PIC clause: X(12)
     */
    @Column(name = "acup_new_curr_bal")
    @JsonProperty("ACUP_NEW_CURR_BAL")
    private String acupNewCurrBal;

    /**
     * Original: ACUP-NEW-CURR-BAL-N S9(10)V99 (line 764)
     * PIC clause: S9(10)V99
     */
    @Column(name = "acup_new_curr_bal_n")
    @JsonProperty("ACUP_NEW_CURR_BAL_N")
    private BigDecimal acupNewCurrBalN;

    /**
     * Original: ACUP-NEW-CREDIT-LIMIT X(12) (line 766)
     * PIC clause: X(12)
     */
    @Column(name = "acup_new_credit_limit")
    @JsonProperty("ACUP_NEW_CREDIT_LIMIT")
    private String acupNewCreditLimit;

    /**
     * Original: ACUP-NEW-CREDIT-LIMIT-N S9(10)V99 (line 767)
     * PIC clause: S9(10)V99
     */
    @Column(name = "acup_new_credit_limit_n")
    @JsonProperty("ACUP_NEW_CREDIT_LIMIT_N")
    private BigDecimal acupNewCreditLimitN;

    /**
     * Original: ACUP-NEW-CASH-CREDIT-LIMIT X(12) (line 769)
     * PIC clause: X(12)
     */
    @Column(name = "acup_new_cash_credit_limit")
    @JsonProperty("ACUP_NEW_CASH_CREDIT_LIMIT")
    private String acupNewCashCreditLimit;

    /**
     * Original: ACUP-NEW-CASH-CREDIT-LIMIT-N S9(10)V99 (line 770)
     * PIC clause: S9(10)V99
     */
    @Column(name = "acup_new_cash_credit_limit_n")
    @JsonProperty("ACUP_NEW_CASH_CREDIT_LIMIT_N")
    private BigDecimal acupNewCashCreditLimitN;

    /**
     * Original: ACUP-NEW-OPEN-DATE X(08) (line 772)
     * PIC clause: X(08)
     */
    @Column(name = "acup_new_open_date")
    @JsonProperty("ACUP_NEW_OPEN_DATE")
    private String acupNewOpenDate;

    /**
     * Original: ACUP-NEW-OPEN-YEAR X(4) (line 775)
     * PIC clause: X(4)
     */
    @Column(name = "acup_new_open_year")
    @JsonProperty("ACUP_NEW_OPEN_YEAR")
    private String acupNewOpenYear;

    /**
     * Original: ACUP-NEW-OPEN-MON X(2) (line 776)
     * PIC clause: X(2)
     */
    @Column(name = "acup_new_open_mon")
    @JsonProperty("ACUP_NEW_OPEN_MON")
    private String acupNewOpenMon;

    /**
     * Original: ACUP-NEW-OPEN-DAY X(2) (line 777)
     * PIC clause: X(2)
     */
    @Column(name = "acup_new_open_day")
    @JsonProperty("ACUP_NEW_OPEN_DAY")
    private String acupNewOpenDay;

    /**
     * Original: ACUP-NEW-EXPIRAION-DATE X(08) (line 778)
     * PIC clause: X(08)
     */
    @Column(name = "acup_new_expiraion_date")
    @JsonProperty("ACUP_NEW_EXPIRAION_DATE")
    private String acupNewExpiraionDate;

    /**
     * Original: ACUP-NEW-EXP-YEAR X(4) (line 781)
     * PIC clause: X(4)
     */
    @Column(name = "acup_new_exp_year")
    @JsonProperty("ACUP_NEW_EXP_YEAR")
    private String acupNewExpYear;

    /**
     * Original: ACUP-NEW-EXP-MON X(2) (line 782)
     * PIC clause: X(2)
     */
    @Column(name = "acup_new_exp_mon")
    @JsonProperty("ACUP_NEW_EXP_MON")
    private String acupNewExpMon;

    /**
     * Original: ACUP-NEW-EXP-DAY X(2) (line 783)
     * PIC clause: X(2)
     */
    @Column(name = "acup_new_exp_day")
    @JsonProperty("ACUP_NEW_EXP_DAY")
    private String acupNewExpDay;

    /**
     * Original: ACUP-NEW-REISSUE-DATE X(08) (line 784)
     * PIC clause: X(08)
     */
    @Column(name = "acup_new_reissue_date")
    @JsonProperty("ACUP_NEW_REISSUE_DATE")
    private String acupNewReissueDate;

    /**
     * Original: ACUP-NEW-REISSUE-YEAR X(4) (line 787)
     * PIC clause: X(4)
     */
    @Column(name = "acup_new_reissue_year")
    @JsonProperty("ACUP_NEW_REISSUE_YEAR")
    private String acupNewReissueYear;

    /**
     * Original: ACUP-NEW-REISSUE-MON X(2) (line 788)
     * PIC clause: X(2)
     */
    @Column(name = "acup_new_reissue_mon")
    @JsonProperty("ACUP_NEW_REISSUE_MON")
    private String acupNewReissueMon;

    /**
     * Original: ACUP-NEW-REISSUE-DAY X(2) (line 789)
     * PIC clause: X(2)
     */
    @Column(name = "acup_new_reissue_day")
    @JsonProperty("ACUP_NEW_REISSUE_DAY")
    private String acupNewReissueDay;

    /**
     * Original: ACUP-NEW-CURR-CYC-CREDIT X(12) (line 790)
     * PIC clause: X(12)
     */
    @Column(name = "acup_new_curr_cyc_credit")
    @JsonProperty("ACUP_NEW_CURR_CYC_CREDIT")
    private String acupNewCurrCycCredit;

    /**
     * Original: ACUP-NEW-CURR-CYC-CREDIT-N S9(10)V99 (line 791)
     * PIC clause: S9(10)V99
     */
    @Column(name = "acup_new_curr_cyc_credit_n")
    @JsonProperty("ACUP_NEW_CURR_CYC_CREDIT_N")
    private BigDecimal acupNewCurrCycCreditN;

    /**
     * Original: ACUP-NEW-CURR-CYC-DEBIT X(12) (line 793)
     * PIC clause: X(12)
     */
    @Column(name = "acup_new_curr_cyc_debit")
    @JsonProperty("ACUP_NEW_CURR_CYC_DEBIT")
    private String acupNewCurrCycDebit;

    /**
     * Original: ACUP-NEW-CURR-CYC-DEBIT-N S9(10)V99 (line 794)
     * PIC clause: S9(10)V99
     */
    @Column(name = "acup_new_curr_cyc_debit_n")
    @JsonProperty("ACUP_NEW_CURR_CYC_DEBIT_N")
    private BigDecimal acupNewCurrCycDebitN;

    /**
     * Original: ACUP-NEW-GROUP-ID X(10) (line 796)
     * PIC clause: X(10)
     */
    @Column(name = "acup_new_group_id")
    @JsonProperty("ACUP_NEW_GROUP_ID")
    private String acupNewGroupId;

    /**
     * Original: ACUP-NEW-CUST-ID-X X(09) (line 798)
     * PIC clause: X(09)
     */
    @Column(name = "acup_new_cust_id_x")
    @JsonProperty("ACUP_NEW_CUST_ID_X")
    private String acupNewCustIdX;

    /**
     * Original: ACUP-NEW-CUST-ID 9(09) (line 799)
     * PIC clause: 9(09)
     */
    @Column(name = "acup_new_cust_id")
    @JsonProperty("ACUP_NEW_CUST_ID")
    private Integer acupNewCustId;

    /**
     * Original: ACUP-NEW-CUST-FIRST-NAME X(25) (line 801)
     * PIC clause: X(25)
     */
    @Column(name = "acup_new_cust_first_name")
    @JsonProperty("ACUP_NEW_CUST_FIRST_NAME")
    private String acupNewCustFirstName;

    /**
     * Original: ACUP-NEW-CUST-MIDDLE-NAME X(25) (line 802)
     * PIC clause: X(25)
     */
    @Column(name = "acup_new_cust_middle_name")
    @JsonProperty("ACUP_NEW_CUST_MIDDLE_NAME")
    private String acupNewCustMiddleName;

    /**
     * Original: ACUP-NEW-CUST-LAST-NAME X(25) (line 803)
     * PIC clause: X(25)
     */
    @Column(name = "acup_new_cust_last_name")
    @JsonProperty("ACUP_NEW_CUST_LAST_NAME")
    private String acupNewCustLastName;

    /**
     * Original: ACUP-NEW-CUST-ADDR-LINE-1 X(50) (line 804)
     * PIC clause: X(50)
     */
    @Column(name = "acup_new_cust_addr_line_1")
    @JsonProperty("ACUP_NEW_CUST_ADDR_LINE_1")
    private String acupNewCustAddrLine1;

    /**
     * Original: ACUP-NEW-CUST-ADDR-LINE-2 X(50) (line 805)
     * PIC clause: X(50)
     */
    @Column(name = "acup_new_cust_addr_line_2")
    @JsonProperty("ACUP_NEW_CUST_ADDR_LINE_2")
    private String acupNewCustAddrLine2;

    /**
     * Original: ACUP-NEW-CUST-ADDR-LINE-3 X(50) (line 806)
     * PIC clause: X(50)
     */
    @Column(name = "acup_new_cust_addr_line_3")
    @JsonProperty("ACUP_NEW_CUST_ADDR_LINE_3")
    private String acupNewCustAddrLine3;

    /**
     * Original: ACUP-NEW-CUST-ADDR-STATE-CD X(02) (line 807)
     * PIC clause: X(02)
     */
    @Column(name = "acup_new_cust_addr_state_cd")
    @JsonProperty("ACUP_NEW_CUST_ADDR_STATE_CD")
    private String acupNewCustAddrStateCd;

    /**
     * Original: ACUP-NEW-CUST-ADDR-COUNTRY-CD X(03) (line 808)
     * PIC clause: X(03)
     */
    @Column(name = "acup_new_cust_addr_country_cd")
    @JsonProperty("ACUP_NEW_CUST_ADDR_COUNTRY_CD")
    private String acupNewCustAddrCountryCd;

    /**
     * Original: ACUP-NEW-CUST-ADDR-ZIP X(10) (line 809)
     * PIC clause: X(10)
     */
    @Column(name = "acup_new_cust_addr_zip")
    @JsonProperty("ACUP_NEW_CUST_ADDR_ZIP")
    private String acupNewCustAddrZip;

    /**
     * Original: ACUP-NEW-CUST-PHONE-NUM-1 X(15) (line 810)
     * PIC clause: X(15)
     */
    @Column(name = "acup_new_cust_phone_num_1")
    @JsonProperty("ACUP_NEW_CUST_PHONE_NUM_1")
    private String acupNewCustPhoneNum1;

    /**
     * Original: ACUP-NEW-CUST-PHONE-NUM-1A X(3) (line 814)
     * PIC clause: X(3)
     */
    @Column(name = "acup_new_cust_phone_num_1a")
    @JsonProperty("ACUP_NEW_CUST_PHONE_NUM_1A")
    private String acupNewCustPhoneNum1a;

    /**
     * Original: ACUP-NEW-CUST-PHONE-NUM-1B X(3) (line 816)
     * PIC clause: X(3)
     */
    @Column(name = "acup_new_cust_phone_num_1b")
    @JsonProperty("ACUP_NEW_CUST_PHONE_NUM_1B")
    private String acupNewCustPhoneNum1b;

    /**
     * Original: ACUP-NEW-CUST-PHONE-NUM-1C X(4) (line 818)
     * PIC clause: X(4)
     */
    @Column(name = "acup_new_cust_phone_num_1c")
    @JsonProperty("ACUP_NEW_CUST_PHONE_NUM_1C")
    private String acupNewCustPhoneNum1c;

    /**
     * Original: ACUP-NEW-CUST-PHONE-NUM-2 X(15) (line 820)
     * PIC clause: X(15)
     */
    @Column(name = "acup_new_cust_phone_num_2")
    @JsonProperty("ACUP_NEW_CUST_PHONE_NUM_2")
    private String acupNewCustPhoneNum2;

    /**
     * Original: ACUP-NEW-CUST-PHONE-NUM-2A X(3) (line 824)
     * PIC clause: X(3)
     */
    @Column(name = "acup_new_cust_phone_num_2a")
    @JsonProperty("ACUP_NEW_CUST_PHONE_NUM_2A")
    private String acupNewCustPhoneNum2a;

    /**
     * Original: ACUP-NEW-CUST-PHONE-NUM-2B X(3) (line 826)
     * PIC clause: X(3)
     */
    @Column(name = "acup_new_cust_phone_num_2b")
    @JsonProperty("ACUP_NEW_CUST_PHONE_NUM_2B")
    private String acupNewCustPhoneNum2b;

    /**
     * Original: ACUP-NEW-CUST-PHONE-NUM-2C X(4) (line 828)
     * PIC clause: X(4)
     */
    @Column(name = "acup_new_cust_phone_num_2c")
    @JsonProperty("ACUP_NEW_CUST_PHONE_NUM_2C")
    private String acupNewCustPhoneNum2c;

    /**
     * Original: ACUP-NEW-CUST-SSN-1 X(03) (line 831)
     * PIC clause: X(03)
     */
    @Column(name = "acup_new_cust_ssn_1")
    @JsonProperty("ACUP_NEW_CUST_SSN_1")
    private String acupNewCustSsn1;

    /**
     * Original: ACUP-NEW-CUST-SSN-2 X(02) (line 832)
     * PIC clause: X(02)
     */
    @Column(name = "acup_new_cust_ssn_2")
    @JsonProperty("ACUP_NEW_CUST_SSN_2")
    private String acupNewCustSsn2;

    /**
     * Original: ACUP-NEW-CUST-SSN-3 X(04) (line 833)
     * PIC clause: X(04)
     */
    @Column(name = "acup_new_cust_ssn_3")
    @JsonProperty("ACUP_NEW_CUST_SSN_3")
    private String acupNewCustSsn3;

    /**
     * Original: ACUP-NEW-CUST-SSN 9(09) (line 834)
     * PIC clause: 9(09)
     */
    @Column(name = "acup_new_cust_ssn")
    @JsonProperty("ACUP_NEW_CUST_SSN")
    private Integer acupNewCustSsn;

    /**
     * Original: ACUP-NEW-CUST-GOVT-ISSUED-ID X(20) (line 836)
     * PIC clause: X(20)
     */
    @Column(name = "acup_new_cust_govt_issued_id")
    @JsonProperty("ACUP_NEW_CUST_GOVT_ISSUED_ID")
    private String acupNewCustGovtIssuedId;

    /**
     * Original: ACUP-NEW-CUST-DOB-YYYY-MM-DD X(08) (line 837)
     * PIC clause: X(08)
     */
    @Column(name = "acup_new_cust_dob_yyyy_mm_dd")
    @JsonProperty("ACUP_NEW_CUST_DOB_YYYY_MM_DD")
    private String acupNewCustDobYyyyMmDd;

    /**
     * Original: ACUP-NEW-CUST-DOB-YEAR X(4) (line 840)
     * PIC clause: X(4)
     */
    @Column(name = "acup_new_cust_dob_year")
    @JsonProperty("ACUP_NEW_CUST_DOB_YEAR")
    private String acupNewCustDobYear;

    /**
     * Original: ACUP-NEW-CUST-DOB-MON X(2) (line 841)
     * PIC clause: X(2)
     */
    @Column(name = "acup_new_cust_dob_mon")
    @JsonProperty("ACUP_NEW_CUST_DOB_MON")
    private String acupNewCustDobMon;

    /**
     * Original: ACUP-NEW-CUST-DOB-DAY X(2) (line 842)
     * PIC clause: X(2)
     */
    @Column(name = "acup_new_cust_dob_day")
    @JsonProperty("ACUP_NEW_CUST_DOB_DAY")
    private String acupNewCustDobDay;

    /**
     * Original: ACUP-NEW-CUST-EFT-ACCOUNT-ID X(10) (line 843)
     * PIC clause: X(10)
     */
    @Column(name = "acup_new_cust_eft_account_id")
    @JsonProperty("ACUP_NEW_CUST_EFT_ACCOUNT_ID")
    private String acupNewCustEftAccountId;

    /**
     * Original: ACUP-NEW-CUST-PRI-HOLDER-IND X(01) (line 844)
     * PIC clause: X(01)
     */
    @Column(name = "acup_new_cust_pri_holder_ind")
    @JsonProperty("ACUP_NEW_CUST_PRI_HOLDER_IND")
    private String acupNewCustPriHolderInd;

    /**
     * Original: ACUP-NEW-CUST-FICO-SCORE-X X(03) (line 845)
     * PIC clause: X(03)
     */
    @Column(name = "acup_new_cust_fico_score_x")
    @JsonProperty("ACUP_NEW_CUST_FICO_SCORE_X")
    private String acupNewCustFicoScoreX;

    /**
     * Original: ACUP-NEW-CUST-FICO-SCORE 9(03) (line 846)
     * PIC clause: 9(03)
     */
    @Column(name = "acup_new_cust_fico_score")
    @JsonProperty("ACUP_NEW_CUST_FICO_SCORE")
    private Integer acupNewCustFicoScore;

    /**
     * Original: WS-COMMAREA X(2000) (line 850)
     * PIC clause: X(2000)
     */
    @Column(name = "ws_commarea")
    @JsonProperty("WS_COMMAREA")
    private String wsCommarea;

}
