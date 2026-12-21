package com.client.domain.repository;

import com.client.domain.model.Copau01;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COPAU01
 * @citation cpy/COPAU01.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Copau01Repository extends JpaRepository<Copau01, String> {
}
