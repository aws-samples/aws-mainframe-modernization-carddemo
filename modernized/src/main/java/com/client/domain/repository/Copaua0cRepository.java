package com.client.domain.repository;

import com.client.domain.model.Copaua0c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COPAUA0C
 * @citation cpy/COPAUA0C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Copaua0cRepository extends JpaRepository<Copaua0c, String> {
}
