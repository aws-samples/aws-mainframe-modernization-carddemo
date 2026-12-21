package com.client.domain.repository;

import com.client.domain.model.Cbimport;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CBIMPORT
 * @citation cpy/CBIMPORT.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CbimportRepository extends JpaRepository<Cbimport, String> {
}
