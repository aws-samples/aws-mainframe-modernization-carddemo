package com.client.domain.repository;

import com.client.domain.model.Cousr00c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COUSR00C
 * @citation cpy/COUSR00C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cousr00cRepository extends JpaRepository<Cousr00c, String> {
}
