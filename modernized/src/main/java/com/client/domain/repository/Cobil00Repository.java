package com.client.domain.repository;

import com.client.domain.model.Cobil00;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COBIL00
 * @citation cpy/COBIL00.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cobil00Repository extends JpaRepository<Cobil00, String> {
}
