package com.client.domain.repository;

import com.client.domain.model.Copaus2c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COPAUS2C
 * @citation cpy/COPAUS2C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Copaus2cRepository extends JpaRepository<Copaus2c, String> {
}
