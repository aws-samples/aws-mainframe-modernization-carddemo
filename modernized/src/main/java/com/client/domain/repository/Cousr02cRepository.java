package com.client.domain.repository;

import com.client.domain.model.Cousr02c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COUSR02C
 * @citation cpy/COUSR02C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cousr02cRepository extends JpaRepository<Cousr02c, String> {
}
