package com.client.domain.repository;

import com.client.domain.model.Cocrdlic;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COCRDLIC
 * @citation cpy/COCRDLIC.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CocrdlicRepository extends JpaRepository<Cocrdlic, String> {
}
