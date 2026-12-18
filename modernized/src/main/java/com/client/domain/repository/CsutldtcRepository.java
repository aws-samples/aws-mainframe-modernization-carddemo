package com.client.domain.repository;

import com.client.domain.model.Csutldtc;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CSUTLDTC
 * @citation cpy/CSUTLDTC.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CsutldtcRepository extends JpaRepository<Csutldtc, String> {
}
