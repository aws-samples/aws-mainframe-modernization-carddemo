package com.client.domain.repository;

import com.client.domain.model.Readcard;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: READCARD
 * @citation cpy/READCARD.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface ReadcardRepository extends JpaRepository<Readcard, String> {
}
