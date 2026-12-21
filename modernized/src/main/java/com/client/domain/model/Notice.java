package com.client.domain.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.persistence.*;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import java.io.Serializable;

/**
 * Modernized JPA Entity generated from Copybook: NOTICE
 * @citation cpy/NOTICE.cpy
 * 1 discrete JPA field(s) decomposed for enterprise data modeling.
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
@Entity
@Table(name = "notice")
public class Notice implements Serializable {

    private static final long serialVersionUID = 1L;

    /**
     * DB2 DCLGEN column COPYRIGHT AMAZON
     * PIC clause: X(50)
     */
    @Id
    @Column(name = "copyright", nullable = false)
    @JsonProperty("COPYRIGHT")
    private String copyright;

}
