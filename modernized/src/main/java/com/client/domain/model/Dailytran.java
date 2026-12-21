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
 * Modernized JPA Entity generated from Copybook: DAILYTRAN
 * @citation cpy/DAILYTRAN.cpy
 * 300 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "dailytran")
public class Dailytran implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * DB2 DCLGEN column 0000000000683580010001POS TERM
     * PIC clause: X(50)
     */
    @Id
    @Column(name = "0000000000683580010001pos", nullable = false)
    @JsonProperty("0000000000683580010001POS")
    private String m0000000000683580010001pos;

    /**
     * DB2 DCLGEN column 0000000001774260030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000001774260030001operator")
    @JsonProperty("0000000001774260030001OPERATOR")
    private String m0000000001774260030001operator;

    /**
     * DB2 DCLGEN column 0000000006292564010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000006292564010001pos")
    @JsonProperty("0000000006292564010001POS")
    private String m0000000006292564010001pos;

    /**
     * DB2 DCLGEN column 0000000009101861010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000009101861010001pos")
    @JsonProperty("0000000009101861010001POS")
    private String m0000000009101861010001pos;

    /**
     * DB2 DCLGEN column 0000000010142252010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000010142252010001pos")
    @JsonProperty("0000000010142252010001POS")
    private String m0000000010142252010001pos;

    /**
     * DB2 DCLGEN column 0000000010229018010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000010229018010001pos")
    @JsonProperty("0000000010229018010001POS")
    private String m0000000010229018010001pos;

    /**
     * DB2 DCLGEN column 0000000016259484030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000016259484030001operator")
    @JsonProperty("0000000016259484030001OPERATOR")
    private String m0000000016259484030001operator;

    /**
     * DB2 DCLGEN column 0000000017874199010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000017874199010001pos")
    @JsonProperty("0000000017874199010001POS")
    private String m0000000017874199010001pos;

    /**
     * DB2 DCLGEN column 0000000019065428030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000019065428030001operator")
    @JsonProperty("0000000019065428030001OPERATOR")
    private String m0000000019065428030001operator;

    /**
     * DB2 DCLGEN column 0000000021711604010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000021711604010001pos")
    @JsonProperty("0000000021711604010001POS")
    private String m0000000021711604010001pos;

    /**
     * DB2 DCLGEN column 0000000025430891010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000025430891010001pos")
    @JsonProperty("0000000025430891010001POS")
    private String m0000000025430891010001pos;

    /**
     * DB2 DCLGEN column 0000000028097268010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000028097268010001pos")
    @JsonProperty("0000000028097268010001POS")
    private String m0000000028097268010001pos;

    /**
     * DB2 DCLGEN column 0000000030755266010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000030755266010001pos")
    @JsonProperty("0000000030755266010001POS")
    private String m0000000030755266010001pos;

    /**
     * DB2 DCLGEN column 0000000032979555010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000032979555010001pos")
    @JsonProperty("0000000032979555010001POS")
    private String m0000000032979555010001pos;

    /**
     * DB2 DCLGEN column 0000000033688127010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000033688127010001pos")
    @JsonProperty("0000000033688127010001POS")
    private String m0000000033688127010001pos;

    /**
     * DB2 DCLGEN column 0000000040455859010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000040455859010001pos")
    @JsonProperty("0000000040455859010001POS")
    private String m0000000040455859010001pos;

    /**
     * DB2 DCLGEN column 0000000043636099030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000043636099030001operator")
    @JsonProperty("0000000043636099030001OPERATOR")
    private String m0000000043636099030001operator;

    /**
     * DB2 DCLGEN column 0000000051205286010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000051205286010001pos")
    @JsonProperty("0000000051205286010001POS")
    private String m0000000051205286010001pos;

    /**
     * DB2 DCLGEN column 0000000054288996010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000054288996010001pos")
    @JsonProperty("0000000054288996010001POS")
    private String m0000000054288996010001pos;

    /**
     * DB2 DCLGEN column 0000000054727064010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000054727064010001pos")
    @JsonProperty("0000000054727064010001POS")
    private String m0000000054727064010001pos;

    /**
     * DB2 DCLGEN column 0000000058866561010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000058866561010001pos")
    @JsonProperty("0000000058866561010001POS")
    private String m0000000058866561010001pos;

    /**
     * DB2 DCLGEN column 0000000060921254010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000060921254010001pos")
    @JsonProperty("0000000060921254010001POS")
    private String m0000000060921254010001pos;

    /**
     * DB2 DCLGEN column 0000000061394789030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000061394789030001operator")
    @JsonProperty("0000000061394789030001OPERATOR")
    private String m0000000061394789030001operator;

    /**
     * DB2 DCLGEN column 0000000070754800010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000070754800010001pos")
    @JsonProperty("0000000070754800010001POS")
    private String m0000000070754800010001pos;

    /**
     * DB2 DCLGEN column 0000000072220498010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000072220498010001pos")
    @JsonProperty("0000000072220498010001POS")
    private String m0000000072220498010001pos;

    /**
     * DB2 DCLGEN column 0000000084515950010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000084515950010001pos")
    @JsonProperty("0000000084515950010001POS")
    private String m0000000084515950010001pos;

    /**
     * DB2 DCLGEN column 0000000085824369010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000085824369010001pos")
    @JsonProperty("0000000085824369010001POS")
    private String m0000000085824369010001pos;

    /**
     * DB2 DCLGEN column 0000000095706092010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000095706092010001pos")
    @JsonProperty("0000000095706092010001POS")
    private String m0000000095706092010001pos;

    /**
     * DB2 DCLGEN column 0000000099965527010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000099965527010001pos")
    @JsonProperty("0000000099965527010001POS")
    private String m0000000099965527010001pos;

    /**
     * DB2 DCLGEN column 0000000100915314010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000100915314010001pos")
    @JsonProperty("0000000100915314010001POS")
    private String m0000000100915314010001pos;

    /**
     * DB2 DCLGEN column 0000000107748365010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000107748365010001pos")
    @JsonProperty("0000000107748365010001POS")
    private String m0000000107748365010001pos;

    /**
     * DB2 DCLGEN column 0000000108402349010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000108402349010001pos")
    @JsonProperty("0000000108402349010001POS")
    private String m0000000108402349010001pos;

    /**
     * DB2 DCLGEN column 0000000109340521010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000109340521010001pos")
    @JsonProperty("0000000109340521010001POS")
    private String m0000000109340521010001pos;

    /**
     * DB2 DCLGEN column 0000000109506921010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000109506921010001pos")
    @JsonProperty("0000000109506921010001POS")
    private String m0000000109506921010001pos;

    /**
     * DB2 DCLGEN column 0000000111054243010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000111054243010001pos")
    @JsonProperty("0000000111054243010001POS")
    private String m0000000111054243010001pos;

    /**
     * DB2 DCLGEN column 0000000115716061010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000115716061010001pos")
    @JsonProperty("0000000115716061010001POS")
    private String m0000000115716061010001pos;

    /**
     * DB2 DCLGEN column 0000000130111733010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000130111733010001pos")
    @JsonProperty("0000000130111733010001POS")
    private String m0000000130111733010001pos;

    /**
     * DB2 DCLGEN column 0000000132831571030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000132831571030001operator")
    @JsonProperty("0000000132831571030001OPERATOR")
    private String m0000000132831571030001operator;

    /**
     * DB2 DCLGEN column 0000000137879630010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000137879630010001pos")
    @JsonProperty("0000000137879630010001POS")
    private String m0000000137879630010001pos;

    /**
     * DB2 DCLGEN column 0000000139910093010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000139910093010001pos")
    @JsonProperty("0000000139910093010001POS")
    private String m0000000139910093010001pos;

    /**
     * DB2 DCLGEN column 0000000142315472010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000142315472010001pos")
    @JsonProperty("0000000142315472010001POS")
    private String m0000000142315472010001pos;

    /**
     * DB2 DCLGEN column 0000000143386237010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000143386237010001pos")
    @JsonProperty("0000000143386237010001POS")
    private String m0000000143386237010001pos;

    /**
     * DB2 DCLGEN column 0000000148803688010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000148803688010001pos")
    @JsonProperty("0000000148803688010001POS")
    private String m0000000148803688010001pos;

    /**
     * DB2 DCLGEN column 0000000152467982010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000152467982010001pos")
    @JsonProperty("0000000152467982010001POS")
    private String m0000000152467982010001pos;

    /**
     * DB2 DCLGEN column 0000000160469204010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000160469204010001pos")
    @JsonProperty("0000000160469204010001POS")
    private String m0000000160469204010001pos;

    /**
     * DB2 DCLGEN column 0000000166444519010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000166444519010001pos")
    @JsonProperty("0000000166444519010001POS")
    private String m0000000166444519010001pos;

    /**
     * DB2 DCLGEN column 0000000169879332010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000169879332010001pos")
    @JsonProperty("0000000169879332010001POS")
    private String m0000000169879332010001pos;

    /**
     * DB2 DCLGEN column 0000000173069364010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000173069364010001pos")
    @JsonProperty("0000000173069364010001POS")
    private String m0000000173069364010001pos;

    /**
     * DB2 DCLGEN column 0000000174748684010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000174748684010001pos")
    @JsonProperty("0000000174748684010001POS")
    private String m0000000174748684010001pos;

    /**
     * DB2 DCLGEN column 0000000183226769010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000183226769010001pos")
    @JsonProperty("0000000183226769010001POS")
    private String m0000000183226769010001pos;

    /**
     * DB2 DCLGEN column 0000000184933166010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000184933166010001pos")
    @JsonProperty("0000000184933166010001POS")
    private String m0000000184933166010001pos;

    /**
     * DB2 DCLGEN column 0000000187573156010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000187573156010001pos")
    @JsonProperty("0000000187573156010001POS")
    private String m0000000187573156010001pos;

    /**
     * DB2 DCLGEN column 0000000189414937030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000189414937030001operator")
    @JsonProperty("0000000189414937030001OPERATOR")
    private String m0000000189414937030001operator;

    /**
     * DB2 DCLGEN column 0000000191360674010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000191360674010001pos")
    @JsonProperty("0000000191360674010001POS")
    private String m0000000191360674010001pos;

    /**
     * DB2 DCLGEN column 0000000192039153030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000192039153030001operator")
    @JsonProperty("0000000192039153030001OPERATOR")
    private String m0000000192039153030001operator;

    /**
     * DB2 DCLGEN column 0000000194189303010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000194189303010001pos")
    @JsonProperty("0000000194189303010001POS")
    private String m0000000194189303010001pos;

    /**
     * DB2 DCLGEN column 0000000196728331030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000196728331030001operator")
    @JsonProperty("0000000196728331030001OPERATOR")
    private String m0000000196728331030001operator;

    /**
     * DB2 DCLGEN column 0000000198494663010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000198494663010001pos")
    @JsonProperty("0000000198494663010001POS")
    private String m0000000198494663010001pos;

    /**
     * DB2 DCLGEN column 0000000201032783010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000201032783010001pos")
    @JsonProperty("0000000201032783010001POS")
    private String m0000000201032783010001pos;

    /**
     * DB2 DCLGEN column 0000000202217428010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000202217428010001pos")
    @JsonProperty("0000000202217428010001POS")
    private String m0000000202217428010001pos;

    /**
     * DB2 DCLGEN column 0000000202886897010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000202886897010001pos")
    @JsonProperty("0000000202886897010001POS")
    private String m0000000202886897010001pos;

    /**
     * DB2 DCLGEN column 0000000203305494010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000203305494010001pos")
    @JsonProperty("0000000203305494010001POS")
    private String m0000000203305494010001pos;

    /**
     * DB2 DCLGEN column 0000000204143988010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000204143988010001pos")
    @JsonProperty("0000000204143988010001POS")
    private String m0000000204143988010001pos;

    /**
     * DB2 DCLGEN column 0000000211219588010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000211219588010001pos")
    @JsonProperty("0000000211219588010001POS")
    private String m0000000211219588010001pos;

    /**
     * DB2 DCLGEN column 0000000218186931030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000218186931030001operator")
    @JsonProperty("0000000218186931030001OPERATOR")
    private String m0000000218186931030001operator;

    /**
     * DB2 DCLGEN column 0000000220001505010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000220001505010001pos")
    @JsonProperty("0000000220001505010001POS")
    private String m0000000220001505010001pos;

    /**
     * DB2 DCLGEN column 0000000220745261010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000220745261010001pos")
    @JsonProperty("0000000220745261010001POS")
    private String m0000000220745261010001pos;

    /**
     * DB2 DCLGEN column 0000000223138231010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000223138231010001pos")
    @JsonProperty("0000000223138231010001POS")
    private String m0000000223138231010001pos;

    /**
     * DB2 DCLGEN column 0000000224060323010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000224060323010001pos")
    @JsonProperty("0000000224060323010001POS")
    private String m0000000224060323010001pos;

    /**
     * DB2 DCLGEN column 0000000226849749030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000226849749030001operator")
    @JsonProperty("0000000226849749030001OPERATOR")
    private String m0000000226849749030001operator;

    /**
     * DB2 DCLGEN column 0000000232640164010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000232640164010001pos")
    @JsonProperty("0000000232640164010001POS")
    private String m0000000232640164010001pos;

    /**
     * DB2 DCLGEN column 0000000238329981030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000238329981030001operator")
    @JsonProperty("0000000238329981030001OPERATOR")
    private String m0000000238329981030001operator;

    /**
     * DB2 DCLGEN column 0000000241121967030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000241121967030001operator")
    @JsonProperty("0000000241121967030001OPERATOR")
    private String m0000000241121967030001operator;

    /**
     * DB2 DCLGEN column 0000000246307558010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000246307558010001pos")
    @JsonProperty("0000000246307558010001POS")
    private String m0000000246307558010001pos;

    /**
     * DB2 DCLGEN column 0000000246312084010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000246312084010001pos")
    @JsonProperty("0000000246312084010001POS")
    private String m0000000246312084010001pos;

    /**
     * DB2 DCLGEN column 0000000246549911010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000246549911010001pos")
    @JsonProperty("0000000246549911010001POS")
    private String m0000000246549911010001pos;

    /**
     * DB2 DCLGEN column 0000000248557079010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000248557079010001pos")
    @JsonProperty("0000000248557079010001POS")
    private String m0000000248557079010001pos;

    /**
     * DB2 DCLGEN column 0000000250062442010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000250062442010001pos")
    @JsonProperty("0000000250062442010001POS")
    private String m0000000250062442010001pos;

    /**
     * DB2 DCLGEN column 0000000252891459010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000252891459010001pos")
    @JsonProperty("0000000252891459010001POS")
    private String m0000000252891459010001pos;

    /**
     * DB2 DCLGEN column 0000000253579636010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000253579636010001pos")
    @JsonProperty("0000000253579636010001POS")
    private String m0000000253579636010001pos;

    /**
     * DB2 DCLGEN column 0000000253685514010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000253685514010001pos")
    @JsonProperty("0000000253685514010001POS")
    private String m0000000253685514010001pos;

    /**
     * DB2 DCLGEN column 0000000263663553010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000263663553010001pos")
    @JsonProperty("0000000263663553010001POS")
    private String m0000000263663553010001pos;

    /**
     * DB2 DCLGEN column 0000000263926805010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000263926805010001pos")
    @JsonProperty("0000000263926805010001POS")
    private String m0000000263926805010001pos;

    /**
     * DB2 DCLGEN column 0000000265935610010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000265935610010001pos")
    @JsonProperty("0000000265935610010001POS")
    private String m0000000265935610010001pos;

    /**
     * DB2 DCLGEN column 0000000272698228010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000272698228010001pos")
    @JsonProperty("0000000272698228010001POS")
    private String m0000000272698228010001pos;

    /**
     * DB2 DCLGEN column 0000000273137276010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000273137276010001pos")
    @JsonProperty("0000000273137276010001POS")
    private String m0000000273137276010001pos;

    /**
     * DB2 DCLGEN column 0000000274427056030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000274427056030001operator")
    @JsonProperty("0000000274427056030001OPERATOR")
    private String m0000000274427056030001operator;

    /**
     * DB2 DCLGEN column 0000000274596018010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000274596018010001pos")
    @JsonProperty("0000000274596018010001POS")
    private String m0000000274596018010001pos;

    /**
     * DB2 DCLGEN column 0000000277916619010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000277916619010001pos")
    @JsonProperty("0000000277916619010001POS")
    private String m0000000277916619010001pos;

    /**
     * DB2 DCLGEN column 0000000283702177010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000283702177010001pos")
    @JsonProperty("0000000283702177010001POS")
    private String m0000000283702177010001pos;

    /**
     * DB2 DCLGEN column 0000000292939458010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000292939458010001pos")
    @JsonProperty("0000000292939458010001POS")
    private String m0000000292939458010001pos;

    /**
     * DB2 DCLGEN column 0000000298764221010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000298764221010001pos")
    @JsonProperty("0000000298764221010001POS")
    private String m0000000298764221010001pos;

    /**
     * DB2 DCLGEN column 0000000298806396010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000298806396010001pos")
    @JsonProperty("0000000298806396010001POS")
    private String m0000000298806396010001pos;

    /**
     * DB2 DCLGEN column 0000000307523903030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000307523903030001operator")
    @JsonProperty("0000000307523903030001OPERATOR")
    private String m0000000307523903030001operator;

    /**
     * DB2 DCLGEN column 0000000312054308010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000312054308010001pos")
    @JsonProperty("0000000312054308010001POS")
    private String m0000000312054308010001pos;

    /**
     * DB2 DCLGEN column 0000000312439873010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000312439873010001pos")
    @JsonProperty("0000000312439873010001POS")
    private String m0000000312439873010001pos;

    /**
     * DB2 DCLGEN column 0000000312675172010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000312675172010001pos")
    @JsonProperty("0000000312675172010001POS")
    private String m0000000312675172010001pos;

    /**
     * DB2 DCLGEN column 0000000313527007010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000313527007010001pos")
    @JsonProperty("0000000313527007010001POS")
    private String m0000000313527007010001pos;

    /**
     * DB2 DCLGEN column 0000000325686503010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000325686503010001pos")
    @JsonProperty("0000000325686503010001POS")
    private String m0000000325686503010001pos;

    /**
     * DB2 DCLGEN column 0000000328781772010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000328781772010001pos")
    @JsonProperty("0000000328781772010001POS")
    private String m0000000328781772010001pos;

    /**
     * DB2 DCLGEN column 0000000329446511010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000329446511010001pos")
    @JsonProperty("0000000329446511010001POS")
    private String m0000000329446511010001pos;

    /**
     * DB2 DCLGEN column 0000000329724245010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000329724245010001pos")
    @JsonProperty("0000000329724245010001POS")
    private String m0000000329724245010001pos;

    /**
     * DB2 DCLGEN column 0000000338128146030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000338128146030001operator")
    @JsonProperty("0000000338128146030001OPERATOR")
    private String m0000000338128146030001operator;

    /**
     * DB2 DCLGEN column 0000000341155503010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000341155503010001pos")
    @JsonProperty("0000000341155503010001POS")
    private String m0000000341155503010001pos;

    /**
     * DB2 DCLGEN column 0000000341634875010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000341634875010001pos")
    @JsonProperty("0000000341634875010001POS")
    private String m0000000341634875010001pos;

    /**
     * DB2 DCLGEN column 0000000357518499030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000357518499030001operator")
    @JsonProperty("0000000357518499030001OPERATOR")
    private String m0000000357518499030001operator;

    /**
     * DB2 DCLGEN column 0000000358543876010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000358543876010001pos")
    @JsonProperty("0000000358543876010001POS")
    private String m0000000358543876010001pos;

    /**
     * DB2 DCLGEN column 0000000361866674010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000361866674010001pos")
    @JsonProperty("0000000361866674010001POS")
    private String m0000000361866674010001pos;

    /**
     * DB2 DCLGEN column 0000000366513257010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000366513257010001pos")
    @JsonProperty("0000000366513257010001POS")
    private String m0000000366513257010001pos;

    /**
     * DB2 DCLGEN column 0000000373973344010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000373973344010001pos")
    @JsonProperty("0000000373973344010001POS")
    private String m0000000373973344010001pos;

    /**
     * DB2 DCLGEN column 0000000375247552010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000375247552010001pos")
    @JsonProperty("0000000375247552010001POS")
    private String m0000000375247552010001pos;

    /**
     * DB2 DCLGEN column 0000000378710702030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000378710702030001operator")
    @JsonProperty("0000000378710702030001OPERATOR")
    private String m0000000378710702030001operator;

    /**
     * DB2 DCLGEN column 0000000379084859030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000379084859030001operator")
    @JsonProperty("0000000379084859030001OPERATOR")
    private String m0000000379084859030001operator;

    /**
     * DB2 DCLGEN column 0000000380632461010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000380632461010001pos")
    @JsonProperty("0000000380632461010001POS")
    private String m0000000380632461010001pos;

    /**
     * DB2 DCLGEN column 0000000382018782010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000382018782010001pos")
    @JsonProperty("0000000382018782010001POS")
    private String m0000000382018782010001pos;

    /**
     * DB2 DCLGEN column 0000000382291356010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000382291356010001pos")
    @JsonProperty("0000000382291356010001POS")
    private String m0000000382291356010001pos;

    /**
     * DB2 DCLGEN column 0000000392772234010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000392772234010001pos")
    @JsonProperty("0000000392772234010001POS")
    private String m0000000392772234010001pos;

    /**
     * DB2 DCLGEN column 0000000397282953030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000397282953030001operator")
    @JsonProperty("0000000397282953030001OPERATOR")
    private String m0000000397282953030001operator;

    /**
     * DB2 DCLGEN column 0000000399296572010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000399296572010001pos")
    @JsonProperty("0000000399296572010001POS")
    private String m0000000399296572010001pos;

    /**
     * DB2 DCLGEN column 0000000400022505010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000400022505010001pos")
    @JsonProperty("0000000400022505010001POS")
    private String m0000000400022505010001pos;

    /**
     * DB2 DCLGEN column 0000000400762013010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000400762013010001pos")
    @JsonProperty("0000000400762013010001POS")
    private String m0000000400762013010001pos;

    /**
     * DB2 DCLGEN column 0000000402032668030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000402032668030001operator")
    @JsonProperty("0000000402032668030001OPERATOR")
    private String m0000000402032668030001operator;

    /**
     * DB2 DCLGEN column 0000000407178785010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000407178785010001pos")
    @JsonProperty("0000000407178785010001POS")
    private String m0000000407178785010001pos;

    /**
     * DB2 DCLGEN column 0000000407637739030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000407637739030001operator")
    @JsonProperty("0000000407637739030001OPERATOR")
    private String m0000000407637739030001operator;

    /**
     * DB2 DCLGEN column 0000000412515011010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000412515011010001pos")
    @JsonProperty("0000000412515011010001POS")
    private String m0000000412515011010001pos;

    /**
     * DB2 DCLGEN column 0000000415671623010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000415671623010001pos")
    @JsonProperty("0000000415671623010001POS")
    private String m0000000415671623010001pos;

    /**
     * DB2 DCLGEN column 0000000416848414010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000416848414010001pos")
    @JsonProperty("0000000416848414010001POS")
    private String m0000000416848414010001pos;

    /**
     * DB2 DCLGEN column 0000000420768809010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000420768809010001pos")
    @JsonProperty("0000000420768809010001POS")
    private String m0000000420768809010001pos;

    /**
     * DB2 DCLGEN column 0000000424689871010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000424689871010001pos")
    @JsonProperty("0000000424689871010001POS")
    private String m0000000424689871010001pos;

    /**
     * DB2 DCLGEN column 0000000429557611010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000429557611010001pos")
    @JsonProperty("0000000429557611010001POS")
    private String m0000000429557611010001pos;

    /**
     * DB2 DCLGEN column 0000000432231260030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000432231260030001operator")
    @JsonProperty("0000000432231260030001OPERATOR")
    private String m0000000432231260030001operator;

    /**
     * DB2 DCLGEN column 0000000433607101010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000433607101010001pos")
    @JsonProperty("0000000433607101010001POS")
    private String m0000000433607101010001pos;

    /**
     * DB2 DCLGEN column 0000000434343718010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000434343718010001pos")
    @JsonProperty("0000000434343718010001POS")
    private String m0000000434343718010001pos;

    /**
     * DB2 DCLGEN column 0000000435144487010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000435144487010001pos")
    @JsonProperty("0000000435144487010001POS")
    private String m0000000435144487010001pos;

    /**
     * DB2 DCLGEN column 0000000445507761010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000445507761010001pos")
    @JsonProperty("0000000445507761010001POS")
    private String m0000000445507761010001pos;

    /**
     * DB2 DCLGEN column 0000000446945803010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000446945803010001pos")
    @JsonProperty("0000000446945803010001POS")
    private String m0000000446945803010001pos;

    /**
     * DB2 DCLGEN column 0000000450622695010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000450622695010001pos")
    @JsonProperty("0000000450622695010001POS")
    private String m0000000450622695010001pos;

    /**
     * DB2 DCLGEN column 0000000458331136010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000458331136010001pos")
    @JsonProperty("0000000458331136010001POS")
    private String m0000000458331136010001pos;

    /**
     * DB2 DCLGEN column 0000000462765346010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000462765346010001pos")
    @JsonProperty("0000000462765346010001POS")
    private String m0000000462765346010001pos;

    /**
     * DB2 DCLGEN column 0000000474475283010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000474475283010001pos")
    @JsonProperty("0000000474475283010001POS")
    private String m0000000474475283010001pos;

    /**
     * DB2 DCLGEN column 0000000475609951010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000475609951010001pos")
    @JsonProperty("0000000475609951010001POS")
    private String m0000000475609951010001pos;

    /**
     * DB2 DCLGEN column 0000000475746885010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000475746885010001pos")
    @JsonProperty("0000000475746885010001POS")
    private String m0000000475746885010001pos;

    /**
     * DB2 DCLGEN column 0000000482016448010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000482016448010001pos")
    @JsonProperty("0000000482016448010001POS")
    private String m0000000482016448010001pos;

    /**
     * DB2 DCLGEN column 0000000482116790010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000482116790010001pos")
    @JsonProperty("0000000482116790010001POS")
    private String m0000000482116790010001pos;

    /**
     * DB2 DCLGEN column 0000000486159054010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000486159054010001pos")
    @JsonProperty("0000000486159054010001POS")
    private String m0000000486159054010001pos;

    /**
     * DB2 DCLGEN column 0000000490043047010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000490043047010001pos")
    @JsonProperty("0000000490043047010001POS")
    private String m0000000490043047010001pos;

    /**
     * DB2 DCLGEN column 0000000496711357010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000496711357010001pos")
    @JsonProperty("0000000496711357010001POS")
    private String m0000000496711357010001pos;

    /**
     * DB2 DCLGEN column 0000000497995808010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000497995808010001pos")
    @JsonProperty("0000000497995808010001POS")
    private String m0000000497995808010001pos;

    /**
     * DB2 DCLGEN column 0000000498548061010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000498548061010001pos")
    @JsonProperty("0000000498548061010001POS")
    private String m0000000498548061010001pos;

    /**
     * DB2 DCLGEN column 0000000498615524030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000498615524030001operator")
    @JsonProperty("0000000498615524030001OPERATOR")
    private String m0000000498615524030001operator;

    /**
     * DB2 DCLGEN column 0000000498857207010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000498857207010001pos")
    @JsonProperty("0000000498857207010001POS")
    private String m0000000498857207010001pos;

    /**
     * DB2 DCLGEN column 0000000499424514010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000499424514010001pos")
    @JsonProperty("0000000499424514010001POS")
    private String m0000000499424514010001pos;

    /**
     * DB2 DCLGEN column 0000000500479019010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000500479019010001pos")
    @JsonProperty("0000000500479019010001POS")
    private String m0000000500479019010001pos;

    /**
     * DB2 DCLGEN column 0000000500885895030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000500885895030001operator")
    @JsonProperty("0000000500885895030001OPERATOR")
    private String m0000000500885895030001operator;

    /**
     * DB2 DCLGEN column 0000000502617711010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000502617711010001pos")
    @JsonProperty("0000000502617711010001POS")
    private String m0000000502617711010001pos;

    /**
     * DB2 DCLGEN column 0000000503557384010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000503557384010001pos")
    @JsonProperty("0000000503557384010001POS")
    private String m0000000503557384010001pos;

    /**
     * DB2 DCLGEN column 0000000504099546010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000504099546010001pos")
    @JsonProperty("0000000504099546010001POS")
    private String m0000000504099546010001pos;

    /**
     * DB2 DCLGEN column 0000000508429766010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000508429766010001pos")
    @JsonProperty("0000000508429766010001POS")
    private String m0000000508429766010001pos;

    /**
     * DB2 DCLGEN column 0000000519771423010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000519771423010001pos")
    @JsonProperty("0000000519771423010001POS")
    private String m0000000519771423010001pos;

    /**
     * DB2 DCLGEN column 0000000519935575010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000519935575010001pos")
    @JsonProperty("0000000519935575010001POS")
    private String m0000000519935575010001pos;

    /**
     * DB2 DCLGEN column 0000000522130011010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000522130011010001pos")
    @JsonProperty("0000000522130011010001POS")
    private String m0000000522130011010001pos;

    /**
     * DB2 DCLGEN column 0000000523110055010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000523110055010001pos")
    @JsonProperty("0000000523110055010001POS")
    private String m0000000523110055010001pos;

    /**
     * DB2 DCLGEN column 0000000528007115030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000528007115030001operator")
    @JsonProperty("0000000528007115030001OPERATOR")
    private String m0000000528007115030001operator;

    /**
     * DB2 DCLGEN column 0000000532120892030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000532120892030001operator")
    @JsonProperty("0000000532120892030001OPERATOR")
    private String m0000000532120892030001operator;

    /**
     * DB2 DCLGEN column 0000000539225404030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000539225404030001operator")
    @JsonProperty("0000000539225404030001OPERATOR")
    private String m0000000539225404030001operator;

    /**
     * DB2 DCLGEN column 0000000540034453010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000540034453010001pos")
    @JsonProperty("0000000540034453010001POS")
    private String m0000000540034453010001pos;

    /**
     * DB2 DCLGEN column 0000000540260014030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000540260014030001operator")
    @JsonProperty("0000000540260014030001OPERATOR")
    private String m0000000540260014030001operator;

    /**
     * DB2 DCLGEN column 0000000544248006010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000544248006010001pos")
    @JsonProperty("0000000544248006010001POS")
    private String m0000000544248006010001pos;

    /**
     * DB2 DCLGEN column 0000000547488622010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000547488622010001pos")
    @JsonProperty("0000000547488622010001POS")
    private String m0000000547488622010001pos;

    /**
     * DB2 DCLGEN column 0000000549364593010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000549364593010001pos")
    @JsonProperty("0000000549364593010001POS")
    private String m0000000549364593010001pos;

    /**
     * DB2 DCLGEN column 0000000550089732030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000550089732030001operator")
    @JsonProperty("0000000550089732030001OPERATOR")
    private String m0000000550089732030001operator;

    /**
     * DB2 DCLGEN column 0000000550860982010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000550860982010001pos")
    @JsonProperty("0000000550860982010001POS")
    private String m0000000550860982010001pos;

    /**
     * DB2 DCLGEN column 0000000554096178010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000554096178010001pos")
    @JsonProperty("0000000554096178010001POS")
    private String m0000000554096178010001pos;

    /**
     * DB2 DCLGEN column 0000000555363230010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000555363230010001pos")
    @JsonProperty("0000000555363230010001POS")
    private String m0000000555363230010001pos;

    /**
     * DB2 DCLGEN column 0000000561673599010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000561673599010001pos")
    @JsonProperty("0000000561673599010001POS")
    private String m0000000561673599010001pos;

    /**
     * DB2 DCLGEN column 0000000564257675010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000564257675010001pos")
    @JsonProperty("0000000564257675010001POS")
    private String m0000000564257675010001pos;

    /**
     * DB2 DCLGEN column 0000000569807281030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000569807281030001operator")
    @JsonProperty("0000000569807281030001OPERATOR")
    private String m0000000569807281030001operator;

    /**
     * DB2 DCLGEN column 0000000570013846010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000570013846010001pos")
    @JsonProperty("0000000570013846010001POS")
    private String m0000000570013846010001pos;

    /**
     * DB2 DCLGEN column 0000000570880433010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000570880433010001pos")
    @JsonProperty("0000000570880433010001POS")
    private String m0000000570880433010001pos;

    /**
     * DB2 DCLGEN column 0000000573732499010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000573732499010001pos")
    @JsonProperty("0000000573732499010001POS")
    private String m0000000573732499010001pos;

    /**
     * DB2 DCLGEN column 0000000575834812010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000575834812010001pos")
    @JsonProperty("0000000575834812010001POS")
    private String m0000000575834812010001pos;

    /**
     * DB2 DCLGEN column 0000000576344938010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000576344938010001pos")
    @JsonProperty("0000000576344938010001POS")
    private String m0000000576344938010001pos;

    /**
     * DB2 DCLGEN column 0000000577165878010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000577165878010001pos")
    @JsonProperty("0000000577165878010001POS")
    private String m0000000577165878010001pos;

    /**
     * DB2 DCLGEN column 0000000577826814030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000577826814030001operator")
    @JsonProperty("0000000577826814030001OPERATOR")
    private String m0000000577826814030001operator;

    /**
     * DB2 DCLGEN column 0000000585883106010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000585883106010001pos")
    @JsonProperty("0000000585883106010001POS")
    private String m0000000585883106010001pos;

    /**
     * DB2 DCLGEN column 0000000588642606010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000588642606010001pos")
    @JsonProperty("0000000588642606010001POS")
    private String m0000000588642606010001pos;

    /**
     * DB2 DCLGEN column 0000000598262041010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000598262041010001pos")
    @JsonProperty("0000000598262041010001POS")
    private String m0000000598262041010001pos;

    /**
     * DB2 DCLGEN column 0000000600564499010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000600564499010001pos")
    @JsonProperty("0000000600564499010001POS")
    private String m0000000600564499010001pos;

    /**
     * DB2 DCLGEN column 0000000601274842010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000601274842010001pos")
    @JsonProperty("0000000601274842010001POS")
    private String m0000000601274842010001pos;

    /**
     * DB2 DCLGEN column 0000000601496057010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000601496057010001pos")
    @JsonProperty("0000000601496057010001POS")
    private String m0000000601496057010001pos;

    /**
     * DB2 DCLGEN column 0000000603071214010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000603071214010001pos")
    @JsonProperty("0000000603071214010001POS")
    private String m0000000603071214010001pos;

    /**
     * DB2 DCLGEN column 0000000605048564010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000605048564010001pos")
    @JsonProperty("0000000605048564010001POS")
    private String m0000000605048564010001pos;

    /**
     * DB2 DCLGEN column 0000000606140907010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000606140907010001pos")
    @JsonProperty("0000000606140907010001POS")
    private String m0000000606140907010001pos;

    /**
     * DB2 DCLGEN column 0000000606716618010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000606716618010001pos")
    @JsonProperty("0000000606716618010001POS")
    private String m0000000606716618010001pos;

    /**
     * DB2 DCLGEN column 0000000606830191030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000606830191030001operator")
    @JsonProperty("0000000606830191030001OPERATOR")
    private String m0000000606830191030001operator;

    /**
     * DB2 DCLGEN column 0000000614267358030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000614267358030001operator")
    @JsonProperty("0000000614267358030001OPERATOR")
    private String m0000000614267358030001operator;

    /**
     * DB2 DCLGEN column 0000000618712102010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000618712102010001pos")
    @JsonProperty("0000000618712102010001POS")
    private String m0000000618712102010001pos;

    /**
     * DB2 DCLGEN column 0000000621178666010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000621178666010001pos")
    @JsonProperty("0000000621178666010001POS")
    private String m0000000621178666010001pos;

    /**
     * DB2 DCLGEN column 0000000624335286010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000624335286010001pos")
    @JsonProperty("0000000624335286010001POS")
    private String m0000000624335286010001pos;

    /**
     * DB2 DCLGEN column 0000000627601011030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000627601011030001operator")
    @JsonProperty("0000000627601011030001OPERATOR")
    private String m0000000627601011030001operator;

    /**
     * DB2 DCLGEN column 0000000628524597010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000628524597010001pos")
    @JsonProperty("0000000628524597010001POS")
    private String m0000000628524597010001pos;

    /**
     * DB2 DCLGEN column 0000000634329004010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000634329004010001pos")
    @JsonProperty("0000000634329004010001POS")
    private String m0000000634329004010001pos;

    /**
     * DB2 DCLGEN column 0000000635121182010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000635121182010001pos")
    @JsonProperty("0000000635121182010001POS")
    private String m0000000635121182010001pos;

    /**
     * DB2 DCLGEN column 0000000641694180010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000641694180010001pos")
    @JsonProperty("0000000641694180010001POS")
    private String m0000000641694180010001pos;

    /**
     * DB2 DCLGEN column 0000000643758597010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000643758597010001pos")
    @JsonProperty("0000000643758597010001POS")
    private String m0000000643758597010001pos;

    /**
     * DB2 DCLGEN column 0000000647754915010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000647754915010001pos")
    @JsonProperty("0000000647754915010001POS")
    private String m0000000647754915010001pos;

    /**
     * DB2 DCLGEN column 0000000652713581010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000652713581010001pos")
    @JsonProperty("0000000652713581010001POS")
    private String m0000000652713581010001pos;

    /**
     * DB2 DCLGEN column 0000000667157384010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000667157384010001pos")
    @JsonProperty("0000000667157384010001POS")
    private String m0000000667157384010001pos;

    /**
     * DB2 DCLGEN column 0000000669905307010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000669905307010001pos")
    @JsonProperty("0000000669905307010001POS")
    private String m0000000669905307010001pos;

    /**
     * DB2 DCLGEN column 0000000672061881030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000672061881030001operator")
    @JsonProperty("0000000672061881030001OPERATOR")
    private String m0000000672061881030001operator;

    /**
     * DB2 DCLGEN column 0000000672573296030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000672573296030001operator")
    @JsonProperty("0000000672573296030001OPERATOR")
    private String m0000000672573296030001operator;

    /**
     * DB2 DCLGEN column 0000000673250360010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000673250360010001pos")
    @JsonProperty("0000000673250360010001POS")
    private String m0000000673250360010001pos;

    /**
     * DB2 DCLGEN column 0000000676149118010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000676149118010001pos")
    @JsonProperty("0000000676149118010001POS")
    private String m0000000676149118010001pos;

    /**
     * DB2 DCLGEN column 0000000685488982010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000685488982010001pos")
    @JsonProperty("0000000685488982010001POS")
    private String m0000000685488982010001pos;

    /**
     * DB2 DCLGEN column 0000000686167627010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000686167627010001pos")
    @JsonProperty("0000000686167627010001POS")
    private String m0000000686167627010001pos;

    /**
     * DB2 DCLGEN column 0000000689276136010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000689276136010001pos")
    @JsonProperty("0000000689276136010001POS")
    private String m0000000689276136010001pos;

    /**
     * DB2 DCLGEN column 0000000700096853010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000700096853010001pos")
    @JsonProperty("0000000700096853010001POS")
    private String m0000000700096853010001pos;

    /**
     * DB2 DCLGEN column 0000000703553020010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000703553020010001pos")
    @JsonProperty("0000000703553020010001POS")
    private String m0000000703553020010001pos;

    /**
     * DB2 DCLGEN column 0000000717135758030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000717135758030001operator")
    @JsonProperty("0000000717135758030001OPERATOR")
    private String m0000000717135758030001operator;

    /**
     * DB2 DCLGEN column 0000000727152111010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000727152111010001pos")
    @JsonProperty("0000000727152111010001POS")
    private String m0000000727152111010001pos;

    /**
     * DB2 DCLGEN column 0000000731515153030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000731515153030001operator")
    @JsonProperty("0000000731515153030001OPERATOR")
    private String m0000000731515153030001operator;

    /**
     * DB2 DCLGEN column 0000000734452614010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000734452614010001pos")
    @JsonProperty("0000000734452614010001POS")
    private String m0000000734452614010001pos;

    /**
     * DB2 DCLGEN column 0000000735823935010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000735823935010001pos")
    @JsonProperty("0000000735823935010001POS")
    private String m0000000735823935010001pos;

    /**
     * DB2 DCLGEN column 0000000741999667010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000741999667010001pos")
    @JsonProperty("0000000741999667010001POS")
    private String m0000000741999667010001pos;

    /**
     * DB2 DCLGEN column 0000000742447110010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000742447110010001pos")
    @JsonProperty("0000000742447110010001POS")
    private String m0000000742447110010001pos;

    /**
     * DB2 DCLGEN column 0000000747646163030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000747646163030001operator")
    @JsonProperty("0000000747646163030001OPERATOR")
    private String m0000000747646163030001operator;

    /**
     * DB2 DCLGEN column 0000000749066680010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000749066680010001pos")
    @JsonProperty("0000000749066680010001POS")
    private String m0000000749066680010001pos;

    /**
     * DB2 DCLGEN column 0000000749493129010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000749493129010001pos")
    @JsonProperty("0000000749493129010001POS")
    private String m0000000749493129010001pos;

    /**
     * DB2 DCLGEN column 0000000751145919010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000751145919010001pos")
    @JsonProperty("0000000751145919010001POS")
    private String m0000000751145919010001pos;

    /**
     * DB2 DCLGEN column 0000000751696292010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000751696292010001pos")
    @JsonProperty("0000000751696292010001POS")
    private String m0000000751696292010001pos;

    /**
     * DB2 DCLGEN column 0000000755736377010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000755736377010001pos")
    @JsonProperty("0000000755736377010001POS")
    private String m0000000755736377010001pos;

    /**
     * DB2 DCLGEN column 0000000760577632010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000760577632010001pos")
    @JsonProperty("0000000760577632010001POS")
    private String m0000000760577632010001pos;

    /**
     * DB2 DCLGEN column 0000000762269241010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000762269241010001pos")
    @JsonProperty("0000000762269241010001POS")
    private String m0000000762269241010001pos;

    /**
     * DB2 DCLGEN column 0000000767081090010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000767081090010001pos")
    @JsonProperty("0000000767081090010001POS")
    private String m0000000767081090010001pos;

    /**
     * DB2 DCLGEN column 0000000767308626010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000767308626010001pos")
    @JsonProperty("0000000767308626010001POS")
    private String m0000000767308626010001pos;

    /**
     * DB2 DCLGEN column 0000000767314476010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000767314476010001pos")
    @JsonProperty("0000000767314476010001POS")
    private String m0000000767314476010001pos;

    /**
     * DB2 DCLGEN column 0000000768119840010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000768119840010001pos")
    @JsonProperty("0000000768119840010001POS")
    private String m0000000768119840010001pos;

    /**
     * DB2 DCLGEN column 0000000770707563010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000770707563010001pos")
    @JsonProperty("0000000770707563010001POS")
    private String m0000000770707563010001pos;

    /**
     * DB2 DCLGEN column 0000000772421231010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000772421231010001pos")
    @JsonProperty("0000000772421231010001POS")
    private String m0000000772421231010001pos;

    /**
     * DB2 DCLGEN column 0000000776200014010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000776200014010001pos")
    @JsonProperty("0000000776200014010001POS")
    private String m0000000776200014010001pos;

    /**
     * DB2 DCLGEN column 0000000778829157010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000778829157010001pos")
    @JsonProperty("0000000778829157010001POS")
    private String m0000000778829157010001pos;

    /**
     * DB2 DCLGEN column 0000000781205695010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000781205695010001pos")
    @JsonProperty("0000000781205695010001POS")
    private String m0000000781205695010001pos;

    /**
     * DB2 DCLGEN column 0000000781512834010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000781512834010001pos")
    @JsonProperty("0000000781512834010001POS")
    private String m0000000781512834010001pos;

    /**
     * DB2 DCLGEN column 0000000784621975010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000784621975010001pos")
    @JsonProperty("0000000784621975010001POS")
    private String m0000000784621975010001pos;

    /**
     * DB2 DCLGEN column 0000000793409700010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000793409700010001pos")
    @JsonProperty("0000000793409700010001POS")
    private String m0000000793409700010001pos;

    /**
     * DB2 DCLGEN column 0000000796832699010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000796832699010001pos")
    @JsonProperty("0000000796832699010001POS")
    private String m0000000796832699010001pos;

    /**
     * DB2 DCLGEN column 0000000802663079010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000802663079010001pos")
    @JsonProperty("0000000802663079010001POS")
    private String m0000000802663079010001pos;

    /**
     * DB2 DCLGEN column 0000000803014982010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000803014982010001pos")
    @JsonProperty("0000000803014982010001POS")
    private String m0000000803014982010001pos;

    /**
     * DB2 DCLGEN column 0000000806255008030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000806255008030001operator")
    @JsonProperty("0000000806255008030001OPERATOR")
    private String m0000000806255008030001operator;

    /**
     * DB2 DCLGEN column 0000000812607213030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000812607213030001operator")
    @JsonProperty("0000000812607213030001OPERATOR")
    private String m0000000812607213030001operator;

    /**
     * DB2 DCLGEN column 0000000821287727010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000821287727010001pos")
    @JsonProperty("0000000821287727010001POS")
    private String m0000000821287727010001pos;

    /**
     * DB2 DCLGEN column 0000000822135100010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000822135100010001pos")
    @JsonProperty("0000000822135100010001POS")
    private String m0000000822135100010001pos;

    /**
     * DB2 DCLGEN column 0000000823157599010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000823157599010001pos")
    @JsonProperty("0000000823157599010001POS")
    private String m0000000823157599010001pos;

    /**
     * DB2 DCLGEN column 0000000824152956010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000824152956010001pos")
    @JsonProperty("0000000824152956010001POS")
    private String m0000000824152956010001pos;

    /**
     * DB2 DCLGEN column 0000000828072981030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000828072981030001operator")
    @JsonProperty("0000000828072981030001OPERATOR")
    private String m0000000828072981030001operator;

    /**
     * DB2 DCLGEN column 0000000835855923030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000835855923030001operator")
    @JsonProperty("0000000835855923030001OPERATOR")
    private String m0000000835855923030001operator;

    /**
     * DB2 DCLGEN column 0000000838587312010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000838587312010001pos")
    @JsonProperty("0000000838587312010001POS")
    private String m0000000838587312010001pos;

    /**
     * DB2 DCLGEN column 0000000838796166030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000838796166030001operator")
    @JsonProperty("0000000838796166030001OPERATOR")
    private String m0000000838796166030001operator;

    /**
     * DB2 DCLGEN column 0000000840146978010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000840146978010001pos")
    @JsonProperty("0000000840146978010001POS")
    private String m0000000840146978010001pos;

    /**
     * DB2 DCLGEN column 0000000841555701010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000841555701010001pos")
    @JsonProperty("0000000841555701010001POS")
    private String m0000000841555701010001pos;

    /**
     * DB2 DCLGEN column 0000000845039454010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000845039454010001pos")
    @JsonProperty("0000000845039454010001POS")
    private String m0000000845039454010001pos;

    /**
     * DB2 DCLGEN column 0000000855260493030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000855260493030001operator")
    @JsonProperty("0000000855260493030001OPERATOR")
    private String m0000000855260493030001operator;

    /**
     * DB2 DCLGEN column 0000000858238426010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000858238426010001pos")
    @JsonProperty("0000000858238426010001POS")
    private String m0000000858238426010001pos;

    /**
     * DB2 DCLGEN column 0000000858501945010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000858501945010001pos")
    @JsonProperty("0000000858501945010001POS")
    private String m0000000858501945010001pos;

    /**
     * DB2 DCLGEN column 0000000865987685030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000865987685030001operator")
    @JsonProperty("0000000865987685030001OPERATOR")
    private String m0000000865987685030001operator;

    /**
     * DB2 DCLGEN column 0000000869383367010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000869383367010001pos")
    @JsonProperty("0000000869383367010001POS")
    private String m0000000869383367010001pos;

    /**
     * DB2 DCLGEN column 0000000873232405010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000873232405010001pos")
    @JsonProperty("0000000873232405010001POS")
    private String m0000000873232405010001pos;

    /**
     * DB2 DCLGEN column 0000000874953803010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000874953803010001pos")
    @JsonProperty("0000000874953803010001POS")
    private String m0000000874953803010001pos;

    /**
     * DB2 DCLGEN column 0000000882360848010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000882360848010001pos")
    @JsonProperty("0000000882360848010001POS")
    private String m0000000882360848010001pos;

    /**
     * DB2 DCLGEN column 0000000884070277010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000884070277010001pos")
    @JsonProperty("0000000884070277010001POS")
    private String m0000000884070277010001pos;

    /**
     * DB2 DCLGEN column 0000000885437581010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000885437581010001pos")
    @JsonProperty("0000000885437581010001POS")
    private String m0000000885437581010001pos;

    /**
     * DB2 DCLGEN column 0000000887771179010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000887771179010001pos")
    @JsonProperty("0000000887771179010001POS")
    private String m0000000887771179010001pos;

    /**
     * DB2 DCLGEN column 0000000889986293010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000889986293010001pos")
    @JsonProperty("0000000889986293010001POS")
    private String m0000000889986293010001pos;

    /**
     * DB2 DCLGEN column 0000000898285002010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000898285002010001pos")
    @JsonProperty("0000000898285002010001POS")
    private String m0000000898285002010001pos;

    /**
     * DB2 DCLGEN column 0000000899241176010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000899241176010001pos")
    @JsonProperty("0000000899241176010001POS")
    private String m0000000899241176010001pos;

    /**
     * DB2 DCLGEN column 0000000900382063010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000900382063010001pos")
    @JsonProperty("0000000900382063010001POS")
    private String m0000000900382063010001pos;

    /**
     * DB2 DCLGEN column 0000000903281896010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000903281896010001pos")
    @JsonProperty("0000000903281896010001POS")
    private String m0000000903281896010001pos;

    /**
     * DB2 DCLGEN column 0000000909001545010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000909001545010001pos")
    @JsonProperty("0000000909001545010001POS")
    private String m0000000909001545010001pos;

    /**
     * DB2 DCLGEN column 0000000909315074010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000909315074010001pos")
    @JsonProperty("0000000909315074010001POS")
    private String m0000000909315074010001pos;

    /**
     * DB2 DCLGEN column 0000000910081354010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000910081354010001pos")
    @JsonProperty("0000000910081354010001POS")
    private String m0000000910081354010001pos;

    /**
     * DB2 DCLGEN column 0000000925687557030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000925687557030001operator")
    @JsonProperty("0000000925687557030001OPERATOR")
    private String m0000000925687557030001operator;

    /**
     * DB2 DCLGEN column 0000000926624843010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000926624843010001pos")
    @JsonProperty("0000000926624843010001POS")
    private String m0000000926624843010001pos;

    /**
     * DB2 DCLGEN column 0000000929059536010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000929059536010001pos")
    @JsonProperty("0000000929059536010001POS")
    private String m0000000929059536010001pos;

    /**
     * DB2 DCLGEN column 0000000934798061030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000934798061030001operator")
    @JsonProperty("0000000934798061030001OPERATOR")
    private String m0000000934798061030001operator;

    /**
     * DB2 DCLGEN column 0000000934945079010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000934945079010001pos")
    @JsonProperty("0000000934945079010001POS")
    private String m0000000934945079010001pos;

    /**
     * DB2 DCLGEN column 0000000942960329010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000942960329010001pos")
    @JsonProperty("0000000942960329010001POS")
    private String m0000000942960329010001pos;

    /**
     * DB2 DCLGEN column 0000000943918566010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000943918566010001pos")
    @JsonProperty("0000000943918566010001POS")
    private String m0000000943918566010001pos;

    /**
     * DB2 DCLGEN column 0000000946277676010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000946277676010001pos")
    @JsonProperty("0000000946277676010001POS")
    private String m0000000946277676010001pos;

    /**
     * DB2 DCLGEN column 0000000956474921010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000956474921010001pos")
    @JsonProperty("0000000956474921010001POS")
    private String m0000000956474921010001pos;

    /**
     * DB2 DCLGEN column 0000000957695517010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000957695517010001pos")
    @JsonProperty("0000000957695517010001POS")
    private String m0000000957695517010001pos;

    /**
     * DB2 DCLGEN column 0000000957864065010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000957864065010001pos")
    @JsonProperty("0000000957864065010001POS")
    private String m0000000957864065010001pos;

    /**
     * DB2 DCLGEN column 0000000961186055010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000961186055010001pos")
    @JsonProperty("0000000961186055010001POS")
    private String m0000000961186055010001pos;

    /**
     * DB2 DCLGEN column 0000000961714986010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000961714986010001pos")
    @JsonProperty("0000000961714986010001POS")
    private String m0000000961714986010001pos;

    /**
     * DB2 DCLGEN column 0000000971342087030001OPERATOR RETURN
     * PIC clause: X(50)
     */
    @Column(name = "0000000971342087030001operator")
    @JsonProperty("0000000971342087030001OPERATOR")
    private String m0000000971342087030001operator;

    /**
     * DB2 DCLGEN column 0000000973907278010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000973907278010001pos")
    @JsonProperty("0000000973907278010001POS")
    private String m0000000973907278010001pos;

    /**
     * DB2 DCLGEN column 0000000974167587010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000974167587010001pos")
    @JsonProperty("0000000974167587010001POS")
    private String m0000000974167587010001pos;

    /**
     * DB2 DCLGEN column 0000000976770816010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000976770816010001pos")
    @JsonProperty("0000000976770816010001POS")
    private String m0000000976770816010001pos;

    /**
     * DB2 DCLGEN column 0000000982241353010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000982241353010001pos")
    @JsonProperty("0000000982241353010001POS")
    private String m0000000982241353010001pos;

    /**
     * DB2 DCLGEN column 0000000992103545010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000992103545010001pos")
    @JsonProperty("0000000992103545010001POS")
    private String m0000000992103545010001pos;

    /**
     * DB2 DCLGEN column 0000000996722787010001POS TERM
     * PIC clause: X(50)
     */
    @Column(name = "0000000996722787010001pos")
    @JsonProperty("0000000996722787010001POS")
    private String m0000000996722787010001pos;

    /**
     * Unique Transaction Identifier
     * Note: Transaction posting attribute.
     */
    @Transient
    @JsonProperty("TRAN_ID")
    private String tranId;

    /**
     * Card PAN Used in Transaction
     * Note: Transaction posting attribute.
     */
    @Transient
    @JsonProperty("CARD_NUM")
    private String cardNum;

    /**
     * Authorized Transaction Amount
     * Note: Transaction posting attribute.
     */
    @Transient
    @JsonProperty("TRAN_AMT")
    private BigDecimal tranAmt;

    /**
     * Transaction Type Code
     * Note: Transaction posting attribute.
     */
    @Transient
    @JsonProperty("TRAN_TYPE_CD")
    private String tranTypeCd;

    /**
     * Original Transaction Timestamp
     * Note: Transaction posting attribute.
     */
    @Transient
    @JsonProperty("ORIG_TS")
    private String origTs;

}
