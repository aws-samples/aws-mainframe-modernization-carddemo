package com.client.domain.repository;

import com.client.domain.model.Cobil00c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COBIL00C
 * @citation cpy/COBIL00C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cobil00cRepository extends JpaRepository<Cobil00c, String> {
}
