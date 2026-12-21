package com.client.domain.repository;

import com.client.domain.model.Cotrtlic;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COTRTLIC
 * @citation cpy/COTRTLIC.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CotrtlicRepository extends JpaRepository<Cotrtlic, String> {
}
