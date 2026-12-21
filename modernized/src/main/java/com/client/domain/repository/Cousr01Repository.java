package com.client.domain.repository;

import com.client.domain.model.Cousr01;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COUSR01
 * @citation cpy/COUSR01.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cousr01Repository extends JpaRepository<Cousr01, String> {
}
