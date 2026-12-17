package com.client.domain.repository;

import com.client.domain.model.Xtrntycat;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: XTRNTYCAT
 * @citation cpy/XTRNTYCAT.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface XtrntycatRepository extends JpaRepository<Xtrntycat, String> {
}
