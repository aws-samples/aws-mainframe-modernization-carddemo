package com.client.domain.repository;

import com.client.domain.model.Cbact02c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CBACT02C
 * @citation cpy/CBACT02C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cbact02cRepository extends JpaRepository<Cbact02c, String> {
}
