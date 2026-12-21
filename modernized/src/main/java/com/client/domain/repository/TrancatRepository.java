package com.client.domain.repository;

import com.client.domain.model.Trancat;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: TRANCAT
 * @citation cpy/TRANCAT.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface TrancatRepository extends JpaRepository<Trancat, String> {
}
