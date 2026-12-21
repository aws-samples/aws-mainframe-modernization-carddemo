package com.client.domain.repository;

import com.client.domain.model.Defgdgb;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: DEFGDGB
 * @citation cpy/DEFGDGB.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface DefgdgbRepository extends JpaRepository<Defgdgb, String> {
}
