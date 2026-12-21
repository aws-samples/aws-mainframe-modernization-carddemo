package com.client.domain.repository;

import com.client.domain.model.Cosgn00c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COSGN00C
 * @citation cpy/COSGN00C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cosgn00cRepository extends JpaRepository<Cosgn00c, String> {
}
