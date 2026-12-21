package com.client.domain.repository;

import com.client.domain.model.Cbact04c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CBACT04C
 * @citation cpy/CBACT04C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cbact04cRepository extends JpaRepository<Cbact04c, String> {
}
