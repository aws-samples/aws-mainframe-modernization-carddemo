package com.client.domain.repository;

import com.client.domain.model.Trantype;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: TRANTYPE
 * @citation cpy/TRANTYPE.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface TrantypeRepository extends JpaRepository<Trantype, String> {
}
