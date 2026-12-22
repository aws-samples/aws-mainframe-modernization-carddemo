package com.client.domain.repository;

import com.client.domain.model.Cosgn00;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COSGN00
 * @citation cpy/COSGN00.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cosgn00Repository extends JpaRepository<Cosgn00, String> {
}
