package com.client.domain.repository;

import com.client.domain.model.Trancatg;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: TRANCATG
 * @citation cpy/TRANCATG.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface TrancatgRepository extends JpaRepository<Trancatg, String> {
}
