package com.client.domain.repository;

import com.client.domain.model.Cardxref;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CARDXREF
 * @citation cpy/CARDXREF.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CardxrefRepository extends JpaRepository<Cardxref, String> {
}
