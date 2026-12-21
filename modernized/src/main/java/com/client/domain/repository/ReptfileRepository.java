package com.client.domain.repository;

import com.client.domain.model.Reptfile;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: REPTFILE
 * @citation cpy/REPTFILE.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface ReptfileRepository extends JpaRepository<Reptfile, String> {
}
