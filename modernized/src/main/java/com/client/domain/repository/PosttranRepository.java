package com.client.domain.repository;

import com.client.domain.model.Posttran;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: POSTTRAN
 * @citation cpy/POSTTRAN.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface PosttranRepository extends JpaRepository<Posttran, String> {
}
