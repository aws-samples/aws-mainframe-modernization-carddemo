package com.client.domain.repository;

import com.client.domain.model.Cbact01c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CBACT01C
 * @citation cpy/CBACT01C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cbact01cRepository extends JpaRepository<Cbact01c, String> {
}
