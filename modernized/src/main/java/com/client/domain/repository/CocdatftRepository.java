package com.client.domain.repository;

import com.client.domain.model.Cocdatft;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COCDATFT
 * @citation cpy/COCDATFT.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CocdatftRepository extends JpaRepository<Cocdatft, String> {
}
