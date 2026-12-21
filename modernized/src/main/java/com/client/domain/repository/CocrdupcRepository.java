package com.client.domain.repository;

import com.client.domain.model.Cocrdupc;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COCRDUPC
 * @citation cpy/COCRDUPC.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CocrdupcRepository extends JpaRepository<Cocrdupc, String> {
}
