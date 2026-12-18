package com.client.domain.repository;

import com.client.domain.model.Copau00;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COPAU00
 * @citation cpy/COPAU00.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Copau00Repository extends JpaRepository<Copau00, String> {
}
