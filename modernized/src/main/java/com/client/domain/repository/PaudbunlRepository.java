package com.client.domain.repository;

import com.client.domain.model.Paudbunl;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: PAUDBUNL
 * @citation cpy/PAUDBUNL.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface PaudbunlRepository extends JpaRepository<Paudbunl, String> {
}
