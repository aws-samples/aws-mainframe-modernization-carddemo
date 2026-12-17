package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: LISTCAT
 * @citation cpy/LISTCAT.cpy
 * 385 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "listcat")
public class Listcat implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Id
    @Column(name = "1idcams", nullable = false)
    @JsonProperty("1IDCAMS")
    private String m1idcams;

    /**
     * DB2 DCLGEN column LISTCAT LEVEL(AWS.M2.CARDDEMO)
     * PIC clause: X(50)
     */
    @Column(name = "listcat")
    @JsonProperty("LISTCAT")
    private String listcat;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams2")
    @JsonProperty("1IDCAMS2")
    private String m1idcams2;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data")
    @JsonProperty("DATA")
    private String data;

    /**
     * DB2 DCLGEN column BWO STATUS
     * PIC clause: X(50)
     */
    @Column(name = "bwo")
    @JsonProperty("BWO")
    private String bwo;

    /**
     * DB2 DCLGEN column VSAM QUIESCED
     * PIC clause: X(50)
     */
    @Column(name = "vsam")
    @JsonProperty("VSAM")
    private String vsam;

    /**
     * DB2 DCLGEN column 0 LOGSTREAMID
     * PIC clause: X(50)
     */
    @Column(name = "0")
    @JsonProperty("0")
    private String m0;

    /**
     * DB2 DCLGEN column RECOVERY TIMESTAMP
     * PIC clause: X(26)
     */
    @Column(name = "recovery")
    @JsonProperty("RECOVERY")
    private String recovery;

    /**
     * DB2 DCLGEN column RECOVERY TIMESTAMP
     * PIC clause: X(26)
     */
    @Column(name = "recovery2")
    @JsonProperty("RECOVERY2")
    private String recovery2;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data2")
    @JsonProperty("DATA2")
    private String data2;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams3")
    @JsonProperty("1IDCAMS3")
    private String m1idcams3;

    /**
     * DB2 DCLGEN column 0 ACCOUNT
     * PIC clause: X(50)
     */
    @Column(name = "02")
    @JsonProperty("02")
    private String m02;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams4")
    @JsonProperty("1IDCAMS4")
    private String m1idcams4;

    /**
     * DB2 DCLGEN column 0 SPACE
     * PIC clause: X(50)
     */
    @Column(name = "03")
    @JsonProperty("03")
    private String m03;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data3")
    @JsonProperty("DATA3")
    private String data3;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data4")
    @JsonProperty("DATA4")
    private String data4;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data5")
    @JsonProperty("DATA5")
    private String data5;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams5")
    @JsonProperty("1IDCAMS5")
    private String m1idcams5;

    /**
     * DB2 DCLGEN column BWO STATUS
     * PIC clause: X(50)
     */
    @Column(name = "bwo2")
    @JsonProperty("BWO2")
    private String bwo2;

    /**
     * DB2 DCLGEN column VSAM QUIESCED
     * PIC clause: X(50)
     */
    @Column(name = "vsam2")
    @JsonProperty("VSAM2")
    private String vsam2;

    /**
     * DB2 DCLGEN column 0 LOGSTREAMID
     * PIC clause: X(50)
     */
    @Column(name = "04")
    @JsonProperty("04")
    private String m04;

    /**
     * DB2 DCLGEN column RECOVERY TIMESTAMP
     * PIC clause: X(26)
     */
    @Column(name = "recovery3")
    @JsonProperty("RECOVERY3")
    private String recovery3;

    /**
     * DB2 DCLGEN column RECOVERY TIMESTAMP
     * PIC clause: X(26)
     */
    @Column(name = "recovery4")
    @JsonProperty("RECOVERY4")
    private String recovery4;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data6")
    @JsonProperty("DATA6")
    private String data6;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams6")
    @JsonProperty("1IDCAMS6")
    private String m1idcams6;

    /**
     * DB2 DCLGEN column 0 ACCOUNT
     * PIC clause: X(50)
     */
    @Column(name = "05")
    @JsonProperty("05")
    private String m05;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams7")
    @JsonProperty("1IDCAMS7")
    private String m1idcams7;

    /**
     * DB2 DCLGEN column 0 SPACE
     * PIC clause: X(50)
     */
    @Column(name = "06")
    @JsonProperty("06")
    private String m06;

    /**
     * DB2 DCLGEN column SMS MANAGED
     * PIC clause: X(50)
     */
    @Column(name = "sms")
    @JsonProperty("SMS")
    private String sms;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data7")
    @JsonProperty("DATA7")
    private String data7;

    /**
     * DB2 DCLGEN column SPANNED NONUNIQKEY
     * PIC clause: X(50)
     */
    @Column(name = "spanned")
    @JsonProperty("SPANNED")
    private String spanned;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams8")
    @JsonProperty("1IDCAMS8")
    private String m1idcams8;

    /**
     * DB2 DCLGEN column 0 ALLOCATION
     * PIC clause: X(50)
     */
    @Column(name = "07")
    @JsonProperty("07")
    private String m07;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams9")
    @JsonProperty("1IDCAMS9")
    private String m1idcams9;

    /**
     * DB2 DCLGEN column 0 SMSDATA
     * PIC clause: X(50)
     */
    @Column(name = "08")
    @JsonProperty("08")
    private String m08;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data8")
    @JsonProperty("DATA8")
    private String data8;

    /**
     * DB2 DCLGEN column BWO STATUS
     * PIC clause: X(50)
     */
    @Column(name = "bwo3")
    @JsonProperty("BWO3")
    private String bwo3;

    /**
     * DB2 DCLGEN column VSAM QUIESCED
     * PIC clause: X(50)
     */
    @Column(name = "vsam3")
    @JsonProperty("VSAM3")
    private String vsam3;

    /**
     * DB2 DCLGEN column 0 LOGSTREAMID
     * PIC clause: X(50)
     */
    @Column(name = "09")
    @JsonProperty("09")
    private String m09;

    /**
     * DB2 DCLGEN column RECOVERY TIMESTAMP
     * PIC clause: X(26)
     */
    @Column(name = "recovery5")
    @JsonProperty("RECOVERY5")
    private String recovery5;

    /**
     * DB2 DCLGEN column RECOVERY TIMESTAMP
     * PIC clause: X(26)
     */
    @Column(name = "recovery6")
    @JsonProperty("RECOVERY6")
    private String recovery6;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data9")
    @JsonProperty("DATA9")
    private String data9;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams10")
    @JsonProperty("1IDCAMS10")
    private String m1idcams10;

    /**
     * DB2 DCLGEN column 0 ASSOCIATIONS
     * PIC clause: X(50)
     */
    @Column(name = "010")
    @JsonProperty("010")
    private String m010;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams11")
    @JsonProperty("1IDCAMS11")
    private String m1idcams11;

    /**
     * DB2 DCLGEN column 0 SHROPTNS(2,3)
     * PIC clause: X(50)
     */
    @Column(name = "011")
    @JsonProperty("011")
    private String m011;

    /**
     * DB2 DCLGEN column SMS MANAGED
     * PIC clause: X(50)
     */
    @Column(name = "sms2")
    @JsonProperty("SMS2")
    private String sms2;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data10")
    @JsonProperty("DATA10")
    private String data10;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams12")
    @JsonProperty("1IDCAMS12")
    private String m1idcams12;

    /**
     * DB2 DCLGEN column 0 RKP
     * PIC clause: X(50)
     */
    @Column(name = "012")
    @JsonProperty("012")
    private String m012;

    /**
     * DB2 DCLGEN column SPANNED NONUNIQKEY
     * PIC clause: X(50)
     */
    @Column(name = "spanned2")
    @JsonProperty("SPANNED2")
    private String spanned2;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams13")
    @JsonProperty("1IDCAMS13")
    private String m1idcams13;

    /**
     * DB2 DCLGEN column 0 EXTENTS
     * PIC clause: X(50)
     */
    @Column(name = "013")
    @JsonProperty("013")
    private String m013;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data11")
    @JsonProperty("DATA11")
    private String data11;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data12")
    @JsonProperty("DATA12")
    private String data12;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data13")
    @JsonProperty("DATA13")
    private String data13;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams14")
    @JsonProperty("1IDCAMS14")
    private String m1idcams14;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data14")
    @JsonProperty("DATA14")
    private String data14;

    /**
     * DB2 DCLGEN column BWO STATUS
     * PIC clause: X(50)
     */
    @Column(name = "bwo4")
    @JsonProperty("BWO4")
    private String bwo4;

    /**
     * DB2 DCLGEN column VSAM QUIESCED
     * PIC clause: X(50)
     */
    @Column(name = "vsam4")
    @JsonProperty("VSAM4")
    private String vsam4;

    /**
     * DB2 DCLGEN column 0 LOGSTREAMID
     * PIC clause: X(50)
     */
    @Column(name = "014")
    @JsonProperty("014")
    private String m014;

    /**
     * DB2 DCLGEN column RECOVERY TIMESTAMP
     * PIC clause: X(26)
     */
    @Column(name = "recovery7")
    @JsonProperty("RECOVERY7")
    private String recovery7;

    /**
     * DB2 DCLGEN column RECOVERY TIMESTAMP
     * PIC clause: X(26)
     */
    @Column(name = "recovery8")
    @JsonProperty("RECOVERY8")
    private String recovery8;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data15")
    @JsonProperty("DATA15")
    private String data15;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams15")
    @JsonProperty("1IDCAMS15")
    private String m1idcams15;

    /**
     * DB2 DCLGEN column 0 ACCOUNT
     * PIC clause: X(50)
     */
    @Column(name = "015")
    @JsonProperty("015")
    private String m015;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams16")
    @JsonProperty("1IDCAMS16")
    private String m1idcams16;

    /**
     * DB2 DCLGEN column 0 SPACE
     * PIC clause: X(50)
     */
    @Column(name = "016")
    @JsonProperty("016")
    private String m016;

    /**
     * DB2 DCLGEN column 0GDG BASE
     * PIC clause: X(50)
     */
    @Column(name = "0gdg")
    @JsonProperty("0GDG")
    private String m0gdg;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data16")
    @JsonProperty("DATA16")
    private String data16;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams17")
    @JsonProperty("1IDCAMS17")
    private String m1idcams17;

    /**
     * DB2 DCLGEN column 0 SMSDATA
     * PIC clause: X(50)
     */
    @Column(name = "017")
    @JsonProperty("017")
    private String m017;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data17")
    @JsonProperty("DATA17")
    private String data17;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data18")
    @JsonProperty("DATA18")
    private String data18;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data19")
    @JsonProperty("DATA19")
    private String data19;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams18")
    @JsonProperty("1IDCAMS18")
    private String m1idcams18;

    /**
     * DB2 DCLGEN column 0 IN
     * PIC clause: X(50)
     */
    @Column(name = "018")
    @JsonProperty("018")
    private String m018;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data20")
    @JsonProperty("DATA20")
    private String data20;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data21")
    @JsonProperty("DATA21")
    private String data21;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data22")
    @JsonProperty("DATA22")
    private String data22;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams19")
    @JsonProperty("1IDCAMS19")
    private String m1idcams19;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data23")
    @JsonProperty("DATA23")
    private String data23;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data24")
    @JsonProperty("DATA24")
    private String data24;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data25")
    @JsonProperty("DATA25")
    private String data25;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams20")
    @JsonProperty("1IDCAMS20")
    private String m1idcams20;

    /**
     * DB2 DCLGEN column 0 RELEASE
     * PIC clause: X(50)
     */
    @Column(name = "019")
    @JsonProperty("019")
    private String m019;

    /**
     * DB2 DCLGEN column BWO STATUS
     * PIC clause: X(50)
     */
    @Column(name = "bwo5")
    @JsonProperty("BWO5")
    private String bwo5;

    /**
     * DB2 DCLGEN column VSAM QUIESCED
     * PIC clause: X(50)
     */
    @Column(name = "vsam5")
    @JsonProperty("VSAM5")
    private String vsam5;

    /**
     * DB2 DCLGEN column 0 LOGSTREAMID
     * PIC clause: X(50)
     */
    @Column(name = "020")
    @JsonProperty("020")
    private String m020;

    /**
     * DB2 DCLGEN column RECOVERY TIMESTAMP
     * PIC clause: X(26)
     */
    @Column(name = "recovery9")
    @JsonProperty("RECOVERY9")
    private String recovery9;

    /**
     * DB2 DCLGEN column RECOVERY TIMESTAMP
     * PIC clause: X(26)
     */
    @Column(name = "recovery10")
    @JsonProperty("RECOVERY10")
    private String recovery10;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data26")
    @JsonProperty("DATA26")
    private String data26;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams21")
    @JsonProperty("1IDCAMS21")
    private String m1idcams21;

    /**
     * DB2 DCLGEN column 0 VOLSER
     * PIC clause: X(50)
     */
    @Column(name = "021")
    @JsonProperty("021")
    private String m021;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data27")
    @JsonProperty("DATA27")
    private String data27;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams22")
    @JsonProperty("1IDCAMS22")
    private String m1idcams22;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data28")
    @JsonProperty("DATA28")
    private String data28;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data29")
    @JsonProperty("DATA29")
    private String data29;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data30")
    @JsonProperty("DATA30")
    private String data30;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams23")
    @JsonProperty("1IDCAMS23")
    private String m1idcams23;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data31")
    @JsonProperty("DATA31")
    private String data31;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data32")
    @JsonProperty("DATA32")
    private String data32;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data33")
    @JsonProperty("DATA33")
    private String data33;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams24")
    @JsonProperty("1IDCAMS24")
    private String m1idcams24;

    /**
     * DB2 DCLGEN column 0 DATASET
     * PIC clause: X(50)
     */
    @Column(name = "022")
    @JsonProperty("022")
    private String m022;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data34")
    @JsonProperty("DATA34")
    private String data34;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data35")
    @JsonProperty("DATA35")
    private String data35;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data36")
    @JsonProperty("DATA36")
    private String data36;

    /**
     * DB2 DCLGEN column 0GDG BASE
     * PIC clause: X(50)
     */
    @Column(name = "0gdg2")
    @JsonProperty("0GDG2")
    private String m0gdg2;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams25")
    @JsonProperty("1IDCAMS25")
    private String m1idcams25;

    /**
     * DB2 DCLGEN column 0 DATASET
     * PIC clause: X(50)
     */
    @Column(name = "023")
    @JsonProperty("023")
    private String m023;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data37")
    @JsonProperty("DATA37")
    private String data37;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data38")
    @JsonProperty("DATA38")
    private String data38;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams26")
    @JsonProperty("1IDCAMS26")
    private String m1idcams26;

    /**
     * DB2 DCLGEN column 0 IN
     * PIC clause: X(50)
     */
    @Column(name = "024")
    @JsonProperty("024")
    private String m024;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data39")
    @JsonProperty("DATA39")
    private String data39;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data40")
    @JsonProperty("DATA40")
    private String data40;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data41")
    @JsonProperty("DATA41")
    private String data41;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams27")
    @JsonProperty("1IDCAMS27")
    private String m1idcams27;

    /**
     * DB2 DCLGEN column 0 VOLSER
     * PIC clause: X(50)
     */
    @Column(name = "025")
    @JsonProperty("025")
    private String m025;

    /**
     * DB2 DCLGEN column 0GDG BASE
     * PIC clause: X(50)
     */
    @Column(name = "0gdg3")
    @JsonProperty("0GDG3")
    private String m0gdg3;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data42")
    @JsonProperty("DATA42")
    private String data42;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams28")
    @JsonProperty("1IDCAMS28")
    private String m1idcams28;

    /**
     * DB2 DCLGEN column 0 DATA
     * PIC clause: X(50)
     */
    @Column(name = "026")
    @JsonProperty("026")
    private String m026;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data43")
    @JsonProperty("DATA43")
    private String data43;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data44")
    @JsonProperty("DATA44")
    private String data44;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams29")
    @JsonProperty("1IDCAMS29")
    private String m1idcams29;

    /**
     * DB2 DCLGEN column 0 ACCOUNT
     * PIC clause: X(50)
     */
    @Column(name = "027")
    @JsonProperty("027")
    private String m027;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data45")
    @JsonProperty("DATA45")
    private String data45;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data46")
    @JsonProperty("DATA46")
    private String data46;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data47")
    @JsonProperty("DATA47")
    private String data47;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams30")
    @JsonProperty("1IDCAMS30")
    private String m1idcams30;

    /**
     * DB2 DCLGEN column 0 DATASET
     * PIC clause: X(50)
     */
    @Column(name = "028")
    @JsonProperty("028")
    private String m028;

    /**
     * DB2 DCLGEN column BWO STATUS
     * PIC clause: X(50)
     */
    @Column(name = "bwo6")
    @JsonProperty("BWO6")
    private String bwo6;

    /**
     * DB2 DCLGEN column VSAM QUIESCED
     * PIC clause: X(50)
     */
    @Column(name = "vsam6")
    @JsonProperty("VSAM6")
    private String vsam6;

    /**
     * DB2 DCLGEN column 0 LOGSTREAMID
     * PIC clause: X(50)
     */
    @Column(name = "029")
    @JsonProperty("029")
    private String m029;

    /**
     * DB2 DCLGEN column RECOVERY TIMESTAMP
     * PIC clause: X(26)
     */
    @Column(name = "recovery11")
    @JsonProperty("RECOVERY11")
    private String recovery11;

    /**
     * DB2 DCLGEN column RECOVERY TIMESTAMP
     * PIC clause: X(26)
     */
    @Column(name = "recovery12")
    @JsonProperty("RECOVERY12")
    private String recovery12;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data48")
    @JsonProperty("DATA48")
    private String data48;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams31")
    @JsonProperty("1IDCAMS31")
    private String m1idcams31;

    /**
     * DB2 DCLGEN column 0 VOLUME
     * PIC clause: X(50)
     */
    @Column(name = "030")
    @JsonProperty("030")
    private String m030;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams32")
    @JsonProperty("1IDCAMS32")
    private String m1idcams32;

    /**
     * DB2 DCLGEN column 0 DATA
     * PIC clause: X(50)
     */
    @Column(name = "031")
    @JsonProperty("031")
    private String m031;

    /**
     * DB2 DCLGEN column BWO STATUS
     * PIC clause: X(50)
     */
    @Column(name = "bwo7")
    @JsonProperty("BWO7")
    private String bwo7;

    /**
     * DB2 DCLGEN column VSAM QUIESCED
     * PIC clause: X(50)
     */
    @Column(name = "vsam7")
    @JsonProperty("VSAM7")
    private String vsam7;

    /**
     * DB2 DCLGEN column 0 LOGSTREAMID
     * PIC clause: X(50)
     */
    @Column(name = "032")
    @JsonProperty("032")
    private String m032;

    /**
     * DB2 DCLGEN column RECOVERY TIMESTAMP
     * PIC clause: X(26)
     */
    @Column(name = "recovery13")
    @JsonProperty("RECOVERY13")
    private String recovery13;

    /**
     * DB2 DCLGEN column RECOVERY TIMESTAMP
     * PIC clause: X(26)
     */
    @Column(name = "recovery14")
    @JsonProperty("RECOVERY14")
    private String recovery14;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data49")
    @JsonProperty("DATA49")
    private String data49;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams33")
    @JsonProperty("1IDCAMS33")
    private String m1idcams33;

    /**
     * DB2 DCLGEN column 0 REC
     * PIC clause: X(50)
     */
    @Column(name = "033")
    @JsonProperty("033")
    private String m033;

    /**
     * DB2 DCLGEN column 0GDG BASE
     * PIC clause: X(50)
     */
    @Column(name = "0gdg4")
    @JsonProperty("0GDG4")
    private String m0gdg4;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams34")
    @JsonProperty("1IDCAMS34")
    private String m1idcams34;

    /**
     * DB2 DCLGEN column 0 IN
     * PIC clause: X(50)
     */
    @Column(name = "034")
    @JsonProperty("034")
    private String m034;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data50")
    @JsonProperty("DATA50")
    private String data50;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data51")
    @JsonProperty("DATA51")
    private String data51;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams35")
    @JsonProperty("1IDCAMS35")
    private String m1idcams35;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data52")
    @JsonProperty("DATA52")
    private String data52;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data53")
    @JsonProperty("DATA53")
    private String data53;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data54")
    @JsonProperty("DATA54")
    private String data54;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams36")
    @JsonProperty("1IDCAMS36")
    private String m1idcams36;

    /**
     * DB2 DCLGEN column 0 VOLUMES
     * PIC clause: X(50)
     */
    @Column(name = "035")
    @JsonProperty("035")
    private String m035;

    /**
     * DB2 DCLGEN column 0GDG BASE
     * PIC clause: X(50)
     */
    @Column(name = "0gdg5")
    @JsonProperty("0GDG5")
    private String m0gdg5;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data55")
    @JsonProperty("DATA55")
    private String data55;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams37")
    @JsonProperty("1IDCAMS37")
    private String m1idcams37;

    /**
     * DB2 DCLGEN column 0 ENCRYPTIONDATA
     * PIC clause: X(50)
     */
    @Column(name = "036")
    @JsonProperty("036")
    private String m036;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data56")
    @JsonProperty("DATA56")
    private String data56;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data57")
    @JsonProperty("DATA57")
    private String data57;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data58")
    @JsonProperty("DATA58")
    private String data58;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams38")
    @JsonProperty("1IDCAMS38")
    private String m1idcams38;

    /**
     * DB2 DCLGEN column 0 RELEASE
     * PIC clause: X(50)
     */
    @Column(name = "037")
    @JsonProperty("037")
    private String m037;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data59")
    @JsonProperty("DATA59")
    private String data59;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data60")
    @JsonProperty("DATA60")
    private String data60;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data61")
    @JsonProperty("DATA61")
    private String data61;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams39")
    @JsonProperty("1IDCAMS39")
    private String m1idcams39;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data62")
    @JsonProperty("DATA62")
    private String data62;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data63")
    @JsonProperty("DATA63")
    private String data63;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data64")
    @JsonProperty("DATA64")
    private String data64;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams40")
    @JsonProperty("1IDCAMS40")
    private String m1idcams40;

    /**
     * DB2 DCLGEN column 0 ASSOCIATIONS
     * PIC clause: X(50)
     */
    @Column(name = "038")
    @JsonProperty("038")
    private String m038;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data65")
    @JsonProperty("DATA65")
    private String data65;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data66")
    @JsonProperty("DATA66")
    private String data66;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams41")
    @JsonProperty("1IDCAMS41")
    private String m1idcams41;

    /**
     * DB2 DCLGEN column 0 DATA
     * PIC clause: X(50)
     */
    @Column(name = "039")
    @JsonProperty("039")
    private String m039;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data67")
    @JsonProperty("DATA67")
    private String data67;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data68")
    @JsonProperty("DATA68")
    private String data68;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams42")
    @JsonProperty("1IDCAMS42")
    private String m1idcams42;

    /**
     * DB2 DCLGEN column 0 STORAGECLASS
     * PIC clause: X(50)
     */
    @Column(name = "040")
    @JsonProperty("040")
    private String m040;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data69")
    @JsonProperty("DATA69")
    private String data69;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data70")
    @JsonProperty("DATA70")
    private String data70;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data71")
    @JsonProperty("DATA71")
    private String data71;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams43")
    @JsonProperty("1IDCAMS43")
    private String m1idcams43;

    /**
     * DB2 DCLGEN column 0 ACCOUNT
     * PIC clause: X(50)
     */
    @Column(name = "041")
    @JsonProperty("041")
    private String m041;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data72")
    @JsonProperty("DATA72")
    private String data72;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data73")
    @JsonProperty("DATA73")
    private String data73;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data74")
    @JsonProperty("DATA74")
    private String data74;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams44")
    @JsonProperty("1IDCAMS44")
    private String m1idcams44;

    /**
     * DB2 DCLGEN column 0 HISTORY
     * PIC clause: X(50)
     */
    @Column(name = "042")
    @JsonProperty("042")
    private String m042;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data75")
    @JsonProperty("DATA75")
    private String data75;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data76")
    @JsonProperty("DATA76")
    private String data76;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data77")
    @JsonProperty("DATA77")
    private String data77;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams45")
    @JsonProperty("1IDCAMS45")
    private String m1idcams45;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data78")
    @JsonProperty("DATA78")
    private String data78;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data79")
    @JsonProperty("DATA79")
    private String data79;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data80")
    @JsonProperty("DATA80")
    private String data80;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams46")
    @JsonProperty("1IDCAMS46")
    private String m1idcams46;

    /**
     * DB2 DCLGEN column 0 ASSOCIATIONS
     * PIC clause: X(50)
     */
    @Column(name = "043")
    @JsonProperty("043")
    private String m043;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data81")
    @JsonProperty("DATA81")
    private String data81;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data82")
    @JsonProperty("DATA82")
    private String data82;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams47")
    @JsonProperty("1IDCAMS47")
    private String m1idcams47;

    /**
     * DB2 DCLGEN column 0 DATA
     * PIC clause: X(50)
     */
    @Column(name = "044")
    @JsonProperty("044")
    private String m044;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data83")
    @JsonProperty("DATA83")
    private String data83;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data84")
    @JsonProperty("DATA84")
    private String data84;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams48")
    @JsonProperty("1IDCAMS48")
    private String m1idcams48;

    /**
     * DB2 DCLGEN column 0 STORAGECLASS
     * PIC clause: X(50)
     */
    @Column(name = "045")
    @JsonProperty("045")
    private String m045;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data85")
    @JsonProperty("DATA85")
    private String data85;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data86")
    @JsonProperty("DATA86")
    private String data86;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data87")
    @JsonProperty("DATA87")
    private String data87;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams49")
    @JsonProperty("1IDCAMS49")
    private String m1idcams49;

    /**
     * DB2 DCLGEN column 0 ACCOUNT
     * PIC clause: X(50)
     */
    @Column(name = "046")
    @JsonProperty("046")
    private String m046;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data88")
    @JsonProperty("DATA88")
    private String data88;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data89")
    @JsonProperty("DATA89")
    private String data89;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data90")
    @JsonProperty("DATA90")
    private String data90;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams50")
    @JsonProperty("1IDCAMS50")
    private String m1idcams50;

    /**
     * DB2 DCLGEN column 0 HISTORY
     * PIC clause: X(50)
     */
    @Column(name = "047")
    @JsonProperty("047")
    private String m047;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data91")
    @JsonProperty("DATA91")
    private String data91;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data92")
    @JsonProperty("DATA92")
    private String data92;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data93")
    @JsonProperty("DATA93")
    private String data93;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams51")
    @JsonProperty("1IDCAMS51")
    private String m1idcams51;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data94")
    @JsonProperty("DATA94")
    private String data94;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data95")
    @JsonProperty("DATA95")
    private String data95;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data96")
    @JsonProperty("DATA96")
    private String data96;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams52")
    @JsonProperty("1IDCAMS52")
    private String m1idcams52;

    /**
     * DB2 DCLGEN column 0 ASSOCIATIONS
     * PIC clause: X(50)
     */
    @Column(name = "048")
    @JsonProperty("048")
    private String m048;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data97")
    @JsonProperty("DATA97")
    private String data97;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data98")
    @JsonProperty("DATA98")
    private String data98;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams53")
    @JsonProperty("1IDCAMS53")
    private String m1idcams53;

    /**
     * DB2 DCLGEN column 0 DATA
     * PIC clause: X(50)
     */
    @Column(name = "049")
    @JsonProperty("049")
    private String m049;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data99")
    @JsonProperty("DATA99")
    private String data99;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data100")
    @JsonProperty("DATA100")
    private String data100;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams54")
    @JsonProperty("1IDCAMS54")
    private String m1idcams54;

    /**
     * DB2 DCLGEN column 0 STORAGECLASS
     * PIC clause: X(50)
     */
    @Column(name = "050")
    @JsonProperty("050")
    private String m050;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data101")
    @JsonProperty("DATA101")
    private String data101;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data102")
    @JsonProperty("DATA102")
    private String data102;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data103")
    @JsonProperty("DATA103")
    private String data103;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams55")
    @JsonProperty("1IDCAMS55")
    private String m1idcams55;

    /**
     * DB2 DCLGEN column 0 ACCOUNT
     * PIC clause: X(50)
     */
    @Column(name = "051")
    @JsonProperty("051")
    private String m051;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data104")
    @JsonProperty("DATA104")
    private String data104;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data105")
    @JsonProperty("DATA105")
    private String data105;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data106")
    @JsonProperty("DATA106")
    private String data106;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams56")
    @JsonProperty("1IDCAMS56")
    private String m1idcams56;

    /**
     * DB2 DCLGEN column 0 HISTORY
     * PIC clause: X(50)
     */
    @Column(name = "052")
    @JsonProperty("052")
    private String m052;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data107")
    @JsonProperty("DATA107")
    private String data107;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data108")
    @JsonProperty("DATA108")
    private String data108;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data109")
    @JsonProperty("DATA109")
    private String data109;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams57")
    @JsonProperty("1IDCAMS57")
    private String m1idcams57;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data110")
    @JsonProperty("DATA110")
    private String data110;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data111")
    @JsonProperty("DATA111")
    private String data111;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data112")
    @JsonProperty("DATA112")
    private String data112;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams58")
    @JsonProperty("1IDCAMS58")
    private String m1idcams58;

    /**
     * DB2 DCLGEN column 0 ASSOCIATIONS
     * PIC clause: X(50)
     */
    @Column(name = "053")
    @JsonProperty("053")
    private String m053;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data113")
    @JsonProperty("DATA113")
    private String data113;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data114")
    @JsonProperty("DATA114")
    private String data114;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams59")
    @JsonProperty("1IDCAMS59")
    private String m1idcams59;

    /**
     * DB2 DCLGEN column 0 DATA
     * PIC clause: X(50)
     */
    @Column(name = "054")
    @JsonProperty("054")
    private String m054;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data115")
    @JsonProperty("DATA115")
    private String data115;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data116")
    @JsonProperty("DATA116")
    private String data116;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams60")
    @JsonProperty("1IDCAMS60")
    private String m1idcams60;

    /**
     * DB2 DCLGEN column 0 STORAGECLASS
     * PIC clause: X(50)
     */
    @Column(name = "055")
    @JsonProperty("055")
    private String m055;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data117")
    @JsonProperty("DATA117")
    private String data117;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data118")
    @JsonProperty("DATA118")
    private String data118;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data119")
    @JsonProperty("DATA119")
    private String data119;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams61")
    @JsonProperty("1IDCAMS61")
    private String m1idcams61;

    /**
     * DB2 DCLGEN column 0 ACCOUNT
     * PIC clause: X(50)
     */
    @Column(name = "056")
    @JsonProperty("056")
    private String m056;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data120")
    @JsonProperty("DATA120")
    private String data120;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data121")
    @JsonProperty("DATA121")
    private String data121;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data122")
    @JsonProperty("DATA122")
    private String data122;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams62")
    @JsonProperty("1IDCAMS62")
    private String m1idcams62;

    /**
     * DB2 DCLGEN column 0 HISTORY
     * PIC clause: X(50)
     */
    @Column(name = "057")
    @JsonProperty("057")
    private String m057;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data123")
    @JsonProperty("DATA123")
    private String data123;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data124")
    @JsonProperty("DATA124")
    private String data124;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data125")
    @JsonProperty("DATA125")
    private String data125;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams63")
    @JsonProperty("1IDCAMS63")
    private String m1idcams63;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data126")
    @JsonProperty("DATA126")
    private String data126;

    /**
     * DB2 DCLGEN column 0GDG BASE
     * PIC clause: X(50)
     */
    @Column(name = "0gdg6")
    @JsonProperty("0GDG6")
    private String m0gdg6;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data127")
    @JsonProperty("DATA127")
    private String data127;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams64")
    @JsonProperty("1IDCAMS64")
    private String m1idcams64;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data128")
    @JsonProperty("DATA128")
    private String data128;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data129")
    @JsonProperty("DATA129")
    private String data129;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data130")
    @JsonProperty("DATA130")
    private String data130;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams65")
    @JsonProperty("1IDCAMS65")
    private String m1idcams65;

    /**
     * DB2 DCLGEN column 0 VOLUMES
     * PIC clause: X(50)
     */
    @Column(name = "058")
    @JsonProperty("058")
    private String m058;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data131")
    @JsonProperty("DATA131")
    private String data131;

    /**
     * DB2 DCLGEN column 0GDG BASE
     * PIC clause: X(50)
     */
    @Column(name = "0gdg7")
    @JsonProperty("0GDG7")
    private String m0gdg7;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams66")
    @JsonProperty("1IDCAMS66")
    private String m1idcams66;

    /**
     * DB2 DCLGEN column 0 ENCRYPTIONDATA
     * PIC clause: X(50)
     */
    @Column(name = "059")
    @JsonProperty("059")
    private String m059;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data132")
    @JsonProperty("DATA132")
    private String data132;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data133")
    @JsonProperty("DATA133")
    private String data133;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data134")
    @JsonProperty("DATA134")
    private String data134;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams67")
    @JsonProperty("1IDCAMS67")
    private String m1idcams67;

    /**
     * DB2 DCLGEN column 0 RELEASE
     * PIC clause: X(50)
     */
    @Column(name = "060")
    @JsonProperty("060")
    private String m060;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data135")
    @JsonProperty("DATA135")
    private String data135;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data136")
    @JsonProperty("DATA136")
    private String data136;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data137")
    @JsonProperty("DATA137")
    private String data137;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams68")
    @JsonProperty("1IDCAMS68")
    private String m1idcams68;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data138")
    @JsonProperty("DATA138")
    private String data138;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data139")
    @JsonProperty("DATA139")
    private String data139;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data140")
    @JsonProperty("DATA140")
    private String data140;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams69")
    @JsonProperty("1IDCAMS69")
    private String m1idcams69;

    /**
     * DB2 DCLGEN column 0 ASSOCIATIONS
     * PIC clause: X(50)
     */
    @Column(name = "061")
    @JsonProperty("061")
    private String m061;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data141")
    @JsonProperty("DATA141")
    private String data141;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data142")
    @JsonProperty("DATA142")
    private String data142;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams70")
    @JsonProperty("1IDCAMS70")
    private String m1idcams70;

    /**
     * DB2 DCLGEN column 0 DATA
     * PIC clause: X(50)
     */
    @Column(name = "062")
    @JsonProperty("062")
    private String m062;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data143")
    @JsonProperty("DATA143")
    private String data143;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data144")
    @JsonProperty("DATA144")
    private String data144;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams71")
    @JsonProperty("1IDCAMS71")
    private String m1idcams71;

    /**
     * DB2 DCLGEN column 0 STORAGECLASS
     * PIC clause: X(50)
     */
    @Column(name = "063")
    @JsonProperty("063")
    private String m063;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data145")
    @JsonProperty("DATA145")
    private String data145;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data146")
    @JsonProperty("DATA146")
    private String data146;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data147")
    @JsonProperty("DATA147")
    private String data147;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams72")
    @JsonProperty("1IDCAMS72")
    private String m1idcams72;

    /**
     * DB2 DCLGEN column 0 ACCOUNT
     * PIC clause: X(50)
     */
    @Column(name = "064")
    @JsonProperty("064")
    private String m064;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data148")
    @JsonProperty("DATA148")
    private String data148;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data149")
    @JsonProperty("DATA149")
    private String data149;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data150")
    @JsonProperty("DATA150")
    private String data150;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams73")
    @JsonProperty("1IDCAMS73")
    private String m1idcams73;

    /**
     * DB2 DCLGEN column 0 HISTORY
     * PIC clause: X(50)
     */
    @Column(name = "065")
    @JsonProperty("065")
    private String m065;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data151")
    @JsonProperty("DATA151")
    private String data151;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data152")
    @JsonProperty("DATA152")
    private String data152;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data153")
    @JsonProperty("DATA153")
    private String data153;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams74")
    @JsonProperty("1IDCAMS74")
    private String m1idcams74;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data154")
    @JsonProperty("DATA154")
    private String data154;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data155")
    @JsonProperty("DATA155")
    private String data155;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data156")
    @JsonProperty("DATA156")
    private String data156;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams75")
    @JsonProperty("1IDCAMS75")
    private String m1idcams75;

    /**
     * DB2 DCLGEN column 0 ASSOCIATIONS
     * PIC clause: X(50)
     */
    @Column(name = "066")
    @JsonProperty("066")
    private String m066;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data157")
    @JsonProperty("DATA157")
    private String data157;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data158")
    @JsonProperty("DATA158")
    private String data158;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams76")
    @JsonProperty("1IDCAMS76")
    private String m1idcams76;

    /**
     * DB2 DCLGEN column 0 DATA
     * PIC clause: X(50)
     */
    @Column(name = "067")
    @JsonProperty("067")
    private String m067;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data159")
    @JsonProperty("DATA159")
    private String data159;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams77")
    @JsonProperty("1IDCAMS77")
    private String m1idcams77;

    /**
     * DB2 DCLGEN column 0 BWO
     * PIC clause: X(50)
     */
    @Column(name = "068")
    @JsonProperty("068")
    private String m068;

    /**
     * DB2 DCLGEN column VSAM QUIESCED
     * PIC clause: X(50)
     */
    @Column(name = "vsam8")
    @JsonProperty("VSAM8")
    private String vsam8;

    /**
     * DB2 DCLGEN column 0 LOGSTREAMID
     * PIC clause: X(50)
     */
    @Column(name = "069")
    @JsonProperty("069")
    private String m069;

    /**
     * DB2 DCLGEN column RECOVERY TIMESTAMP
     * PIC clause: X(26)
     */
    @Column(name = "recovery15")
    @JsonProperty("RECOVERY15")
    private String recovery15;

    /**
     * DB2 DCLGEN column RECOVERY TIMESTAMP
     * PIC clause: X(26)
     */
    @Column(name = "recovery16")
    @JsonProperty("RECOVERY16")
    private String recovery16;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data160")
    @JsonProperty("DATA160")
    private String data160;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams78")
    @JsonProperty("1IDCAMS78")
    private String m1idcams78;

    /**
     * DB2 DCLGEN column 0 HIGH
     * PIC clause: X(50)
     */
    @Column(name = "070")
    @JsonProperty("070")
    private String m070;

    /**
     * DB2 DCLGEN column SMS MANAGED
     * PIC clause: X(50)
     */
    @Column(name = "sms3")
    @JsonProperty("SMS3")
    private String sms3;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data161")
    @JsonProperty("DATA161")
    private String data161;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams79")
    @JsonProperty("1IDCAMS79")
    private String m1idcams79;

    /**
     * DB2 DCLGEN column 0 PATH
     * PIC clause: X(50)
     */
    @Column(name = "071")
    @JsonProperty("071")
    private String m071;

    /**
     * DB2 DCLGEN column SPANNED NONUNIQKEY
     * PIC clause: X(50)
     */
    @Column(name = "spanned3")
    @JsonProperty("SPANNED3")
    private String spanned3;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams80")
    @JsonProperty("1IDCAMS80")
    private String m1idcams80;

    /**
     * DB2 DCLGEN column 0 REC
     * PIC clause: X(50)
     */
    @Column(name = "072")
    @JsonProperty("072")
    private String m072;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data162")
    @JsonProperty("DATA162")
    private String data162;

    /**
     * DB2 DCLGEN column BWO STATUS
     * PIC clause: X(50)
     */
    @Column(name = "bwo8")
    @JsonProperty("BWO8")
    private String bwo8;

    /**
     * DB2 DCLGEN column VSAM QUIESCED
     * PIC clause: X(50)
     */
    @Column(name = "vsam9")
    @JsonProperty("VSAM9")
    private String vsam9;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams81")
    @JsonProperty("1IDCAMS81")
    private String m1idcams81;

    /**
     * DB2 DCLGEN column 0 LOGSTREAMID
     * PIC clause: X(50)
     */
    @Column(name = "073")
    @JsonProperty("073")
    private String m073;

    /**
     * DB2 DCLGEN column RECOVERY TIMESTAMP
     * PIC clause: X(26)
     */
    @Column(name = "recovery17")
    @JsonProperty("RECOVERY17")
    private String recovery17;

    /**
     * DB2 DCLGEN column RECOVERY TIMESTAMP
     * PIC clause: X(26)
     */
    @Column(name = "recovery18")
    @JsonProperty("RECOVERY18")
    private String recovery18;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data163")
    @JsonProperty("DATA163")
    private String data163;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams82")
    @JsonProperty("1IDCAMS82")
    private String m1idcams82;

    /**
     * DB2 DCLGEN column 0 PROTECTION
     * PIC clause: X(50)
     */
    @Column(name = "074")
    @JsonProperty("074")
    private String m074;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data164")
    @JsonProperty("DATA164")
    private String data164;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams83")
    @JsonProperty("1IDCAMS83")
    private String m1idcams83;

    /**
     * DB2 DCLGEN column 0 DATACLASS
     * PIC clause: X(50)
     */
    @Column(name = "075")
    @JsonProperty("075")
    private String m075;

    /**
     * DB2 DCLGEN column BWO STATUS
     * PIC clause: X(50)
     */
    @Column(name = "bwo9")
    @JsonProperty("BWO9")
    private String bwo9;

    /**
     * DB2 DCLGEN column VSAM QUIESCED
     * PIC clause: X(50)
     */
    @Column(name = "vsam10")
    @JsonProperty("VSAM10")
    private String vsam10;

    /**
     * DB2 DCLGEN column 0 LOGSTREAMID
     * PIC clause: X(50)
     */
    @Column(name = "076")
    @JsonProperty("076")
    private String m076;

    /**
     * DB2 DCLGEN column RECOVERY TIMESTAMP
     * PIC clause: X(26)
     */
    @Column(name = "recovery19")
    @JsonProperty("RECOVERY19")
    private String recovery19;

    /**
     * DB2 DCLGEN column RECOVERY TIMESTAMP
     * PIC clause: X(26)
     */
    @Column(name = "recovery20")
    @JsonProperty("RECOVERY20")
    private String recovery20;

    /**
     * DB2 DCLGEN column DATA SET
     * PIC clause: X(50)
     */
    @Column(name = "data165")
    @JsonProperty("DATA165")
    private String data165;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams84")
    @JsonProperty("1IDCAMS84")
    private String m1idcams84;

    /**
     * DB2 DCLGEN column 0 EXTENTS
     * PIC clause: X(50)
     */
    @Column(name = "077")
    @JsonProperty("077")
    private String m077;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams85")
    @JsonProperty("1IDCAMS85")
    private String m1idcams85;

    /**
     * DB2 DCLGEN column 0 THE
     * PIC clause: X(50)
     */
    @Column(name = "078")
    @JsonProperty("078")
    private String m078;

    /**
     * DB2 DCLGEN column 0 THE
     * PIC clause: X(50)
     */
    @Column(name = "079")
    @JsonProperty("079")
    private String m079;

    /**
     * DB2 DCLGEN column 0IDC0001I FUNCTION
     * PIC clause: X(50)
     */
    @Column(name = "0idc0001i")
    @JsonProperty("0IDC0001I")
    private String m0idc0001i;

    /**
     * DB2 DCLGEN column 1IDCAMS SYSTEM
     * PIC clause: X(50)
     */
    @Column(name = "1idcams86")
    @JsonProperty("1IDCAMS86")
    private String m1idcams86;

    /**
     * DB2 DCLGEN column 0IDC0002I IDCAMS
     * PIC clause: X(50)
     */
    @Column(name = "0idc0002i")
    @JsonProperty("0IDC0002I")
    private String m0idc0002i;

}
