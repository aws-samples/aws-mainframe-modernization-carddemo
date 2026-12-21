package com.client.domain.repository;

import com.client.domain.model.Cousr01c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COUSR01C
 * @citation cpy/COUSR01C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cousr01cRepository extends JpaRepository<Cousr01c, String> {
}
