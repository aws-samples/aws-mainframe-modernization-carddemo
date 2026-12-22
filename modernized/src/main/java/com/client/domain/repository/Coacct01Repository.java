package com.client.domain.repository;

import com.client.domain.model.Coacct01;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COACCT01
 * @citation cpy/COACCT01.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Coacct01Repository extends JpaRepository<Coacct01, Long> {
}
