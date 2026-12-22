package com.client.domain.repository;

import com.client.domain.model.Racfcmds;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: RACFCMDS
 * @citation cpy/RACFCMDS.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface RacfcmdsRepository extends JpaRepository<Racfcmds, String> {
}
