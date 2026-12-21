package com.client.domain.repository;

import com.client.domain.model.Cotrtup;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COTRTUP
 * @citation cpy/COTRTUP.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CotrtupRepository extends JpaRepository<Cotrtup, String> {
}
