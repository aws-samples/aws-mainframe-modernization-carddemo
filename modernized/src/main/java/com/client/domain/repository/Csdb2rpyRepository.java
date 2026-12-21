package com.client.domain.repository;

import com.client.domain.model.Csdb2rpy;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CSDB2RPY
 * @citation cpy/CSDB2RPY.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Csdb2rpyRepository extends JpaRepository<Csdb2rpy, String> {
}
