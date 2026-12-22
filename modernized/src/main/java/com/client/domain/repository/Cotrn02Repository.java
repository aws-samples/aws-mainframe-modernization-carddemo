package com.client.domain.repository;

import com.client.domain.model.Cotrn02;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COTRN02
 * @citation cpy/COTRN02.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cotrn02Repository extends JpaRepository<Cotrn02, String> {
}
