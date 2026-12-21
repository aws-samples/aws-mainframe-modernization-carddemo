package com.client.domain.repository;

import com.client.domain.model.Xtrntype;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: XTRNTYPE
 * @citation cpy/XTRNTYPE.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface XtrntypeRepository extends JpaRepository<Xtrntype, String> {
}
