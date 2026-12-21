package com.client.domain.repository;

import com.client.domain.model.Cotrn00c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COTRN00C
 * @citation cpy/COTRN00C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cotrn00cRepository extends JpaRepository<Cotrn00c, String> {
}
