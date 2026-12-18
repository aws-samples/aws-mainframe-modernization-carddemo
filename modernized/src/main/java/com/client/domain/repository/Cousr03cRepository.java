package com.client.domain.repository;

import com.client.domain.model.Cousr03c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COUSR03C
 * @citation cpy/COUSR03C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cousr03cRepository extends JpaRepository<Cousr03c, String> {
}
