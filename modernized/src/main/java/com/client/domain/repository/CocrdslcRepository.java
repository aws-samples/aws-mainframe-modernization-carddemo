package com.client.domain.repository;

import com.client.domain.model.Cocrdslc;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COCRDSLC
 * @citation cpy/COCRDSLC.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CocrdslcRepository extends JpaRepository<Cocrdslc, String> {
}
