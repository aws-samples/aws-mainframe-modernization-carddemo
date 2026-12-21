package com.client.domain.repository;

import com.client.domain.model.Cotrn01c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COTRN01C
 * @citation cpy/COTRN01C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cotrn01cRepository extends JpaRepository<Cotrn01c, String> {
}
