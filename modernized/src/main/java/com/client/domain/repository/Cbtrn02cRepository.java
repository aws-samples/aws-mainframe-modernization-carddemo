package com.client.domain.repository;

import com.client.domain.model.Cbtrn02c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CBTRN02C
 * @citation cpy/CBTRN02C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cbtrn02cRepository extends JpaRepository<Cbtrn02c, String> {
}
