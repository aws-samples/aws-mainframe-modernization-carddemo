package com.client.domain.repository;

import com.client.domain.model.Dcltrcat;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: DCLTRCAT
 * @citation cpy/DCLTRCAT.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface DcltrcatRepository extends JpaRepository<Dcltrcat, String> {
}
