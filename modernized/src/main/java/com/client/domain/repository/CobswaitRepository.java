package com.client.domain.repository;

import com.client.domain.model.Cobswait;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COBSWAIT
 * @citation cpy/COBSWAIT.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CobswaitRepository extends JpaRepository<Cobswait, String> {
}
