package com.client.domain.repository;

import com.client.domain.model.Cotrn02c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COTRN02C
 * @citation cpy/COTRN02C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cotrn02cRepository extends JpaRepository<Cotrn02c, String> {
}
