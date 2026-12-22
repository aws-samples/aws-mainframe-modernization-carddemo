package com.client.domain.repository;

import com.client.domain.model.Reproc;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: REPROC
 * @citation cpy/REPROC.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface ReprocRepository extends JpaRepository<Reproc, String> {
}
