package com.client.domain.repository;

import com.client.domain.model.Cousr00;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COUSR00
 * @citation cpy/COUSR00.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cousr00Repository extends JpaRepository<Cousr00, String> {
}
