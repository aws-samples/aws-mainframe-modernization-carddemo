package com.client.domain.repository;

import com.client.domain.model.Cocrdsl;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COCRDSL
 * @citation cpy/COCRDSL.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CocrdslRepository extends JpaRepository<Cocrdsl, String> {
}
