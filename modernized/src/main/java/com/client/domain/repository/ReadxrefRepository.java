package com.client.domain.repository;

import com.client.domain.model.Readxref;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: READXREF
 * @citation cpy/READXREF.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface ReadxrefRepository extends JpaRepository<Readxref, String> {
}
