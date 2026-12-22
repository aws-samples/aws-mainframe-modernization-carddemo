package com.client.domain.repository;

import com.client.domain.model.Paudblod;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: PAUDBLOD
 * @citation cpy/PAUDBLOD.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface PaudblodRepository extends JpaRepository<Paudblod, String> {
}
