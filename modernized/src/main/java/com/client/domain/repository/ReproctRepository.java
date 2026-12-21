package com.client.domain.repository;

import com.client.domain.model.Reproct;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: REPROCT
 * @citation cpy/REPROCT.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface ReproctRepository extends JpaRepository<Reproct, String> {
}
