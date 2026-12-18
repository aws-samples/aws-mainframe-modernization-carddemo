package com.client.domain.repository;

import com.client.domain.model.Comen01;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COMEN01
 * @citation cpy/COMEN01.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Comen01Repository extends JpaRepository<Comen01, String> {
}
