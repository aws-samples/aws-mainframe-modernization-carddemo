package com.client.domain.repository;

import com.client.domain.model.Dcltrtyp;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: DCLTRTYP
 * @citation cpy/DCLTRTYP.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface DcltrtypRepository extends JpaRepository<Dcltrtyp, String> {
}
