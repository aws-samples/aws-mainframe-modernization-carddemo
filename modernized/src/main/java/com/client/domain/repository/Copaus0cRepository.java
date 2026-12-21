package com.client.domain.repository;

import com.client.domain.model.Copaus0c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COPAUS0C
 * @citation cpy/COPAUS0C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Copaus0cRepository extends JpaRepository<Copaus0c, String> {
}
