package com.client.domain.repository;

import com.client.domain.model.Dailytran;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: DAILYTRAN
 * @citation cpy/DAILYTRAN.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface DailytranRepository extends JpaRepository<Dailytran, String> {
}
