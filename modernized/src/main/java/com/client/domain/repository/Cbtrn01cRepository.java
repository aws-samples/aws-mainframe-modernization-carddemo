package com.client.domain.repository;

import com.client.domain.model.Cbtrn01c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CBTRN01C
 * @citation cpy/CBTRN01C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cbtrn01cRepository extends JpaRepository<Cbtrn01c, String> {
}
