package com.client.domain.repository;

import com.client.domain.model.Reprtest;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: REPRTEST
 * @citation cpy/REPRTEST.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface ReprtestRepository extends JpaRepository<Reprtest, String> {
}
