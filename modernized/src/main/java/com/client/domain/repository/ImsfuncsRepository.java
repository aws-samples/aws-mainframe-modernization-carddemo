package com.client.domain.repository;

import com.client.domain.model.Imsfuncs;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: IMSFUNCS
 * @citation cpy/IMSFUNCS.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface ImsfuncsRepository extends JpaRepository<Imsfuncs, String> {
}
