package com.client.domain.repository;

import com.client.domain.model.Cbtrn03c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CBTRN03C
 * @citation cpy/CBTRN03C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cbtrn03cRepository extends JpaRepository<Cbtrn03c, String> {
}
