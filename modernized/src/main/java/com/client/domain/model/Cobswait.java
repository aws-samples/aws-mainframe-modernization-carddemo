package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: COBSWAIT
 * @citation cpy/COBSWAIT.cpy
 * 2 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "cobswait")
public class Cobswait implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * Original: MVSWAIT-TIME 9(8) (line 30)
     * PIC clause: 9(8)
     */
    @Id
    @Column(name = "mvswait_time", nullable = false)
    @JsonProperty("MVSWAIT_TIME")
    private Integer mvswaitTime;

    /**
     * Original: PARM-VALUE X(8) (line 31)
     * PIC clause: X(8)
     */
    @Column(name = "parm_value")
    @JsonProperty("PARM_VALUE")
    private String parmValue;

}
