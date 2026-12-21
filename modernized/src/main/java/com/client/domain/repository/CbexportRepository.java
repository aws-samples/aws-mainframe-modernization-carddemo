package com.client.domain.repository;

import com.client.domain.model.Cbexport;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CBEXPORT
 * @citation cpy/CBEXPORT.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CbexportRepository extends JpaRepository<Cbexport, String> {
}
