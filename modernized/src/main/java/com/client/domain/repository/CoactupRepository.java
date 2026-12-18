package com.client.domain.repository;

import com.client.domain.model.Coactup;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COACTUP
 * @citation cpy/COACTUP.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CoactupRepository extends JpaRepository<Coactup, String> {
}
