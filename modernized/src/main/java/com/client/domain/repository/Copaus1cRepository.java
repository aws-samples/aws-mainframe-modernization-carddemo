package com.client.domain.repository;

import com.client.domain.model.Copaus1c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COPAUS1C
 * @citation cpy/COPAUS1C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Copaus1cRepository extends JpaRepository<Copaus1c, String> {
}
