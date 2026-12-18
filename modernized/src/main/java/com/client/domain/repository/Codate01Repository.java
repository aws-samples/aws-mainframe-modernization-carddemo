package com.client.domain.repository;

import com.client.domain.model.Codate01;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CODATE01
 * @citation cpy/CODATE01.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Codate01Repository extends JpaRepository<Codate01, String> {
}
