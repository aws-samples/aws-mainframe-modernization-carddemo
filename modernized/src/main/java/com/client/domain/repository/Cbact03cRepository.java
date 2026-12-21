package com.client.domain.repository;

import com.client.domain.model.Cbact03c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CBACT03C
 * @citation cpy/CBACT03C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cbact03cRepository extends JpaRepository<Cbact03c, String> {
}
