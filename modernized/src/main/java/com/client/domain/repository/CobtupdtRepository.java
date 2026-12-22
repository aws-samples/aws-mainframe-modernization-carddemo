package com.client.domain.repository;

import com.client.domain.model.Cobtupdt;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COBTUPDT
 * @citation cpy/COBTUPDT.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CobtupdtRepository extends JpaRepository<Cobtupdt, String> {
}
