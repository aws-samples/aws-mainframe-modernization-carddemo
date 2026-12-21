package com.client.domain.repository;

import com.client.domain.model.Cipaudty;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CIPAUDTY
 * @citation cpy/CIPAUDTY.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CipaudtyRepository extends JpaRepository<Cipaudty, String> {
}
