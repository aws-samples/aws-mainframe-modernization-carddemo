package com.client.domain.repository;

import com.client.domain.model.Codatecn;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CODATECN
 * @citation cpy/CODATECN.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CodatecnRepository extends JpaRepository<Codatecn, String> {
}
