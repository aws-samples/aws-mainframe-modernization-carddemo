package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: ASMWAIT
 * @citation cpy/ASMWAIT.cpy
 * 1 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "asmwait")
public class Asmwait implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * DB2 DCLGEN column STIMER WAIT
     * PIC clause: X(50)
     */
    @Id
    @Column(name = "stimer", nullable = false)
    @JsonProperty("STIMER")
    private String stimer;

}
