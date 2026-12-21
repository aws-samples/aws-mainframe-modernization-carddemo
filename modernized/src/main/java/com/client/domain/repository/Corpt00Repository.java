package com.client.domain.repository;

import com.client.domain.model.Corpt00;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CORPT00
 * @citation cpy/CORPT00.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Corpt00Repository extends JpaRepository<Corpt00, String> {
}
