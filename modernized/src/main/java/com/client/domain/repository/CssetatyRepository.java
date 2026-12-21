package com.client.domain.repository;

import com.client.domain.model.Cssetaty;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CSSETATY
 * @citation cpy/CSSETATY.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CssetatyRepository extends JpaRepository<Cssetaty, String> {
}
