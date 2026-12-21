package com.client.domain.repository;

import com.client.domain.model.Corpt00c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CORPT00C
 * @citation cpy/CORPT00C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Corpt00cRepository extends JpaRepository<Corpt00c, String> {
}
