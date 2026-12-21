package com.client.domain.repository;

import com.client.domain.model.Cbpaup0c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CBPAUP0C
 * @citation cpy/CBPAUP0C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cbpaup0cRepository extends JpaRepository<Cbpaup0c, String> {
}
