package com.client.domain.repository;

import com.client.domain.model.Dalyrejs;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: DALYREJS
 * @citation cpy/DALYREJS.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface DalyrejsRepository extends JpaRepository<Dalyrejs, String> {
}
