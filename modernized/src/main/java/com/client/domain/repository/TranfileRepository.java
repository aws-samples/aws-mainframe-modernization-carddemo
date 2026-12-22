package com.client.domain.repository;

import com.client.domain.model.Tranfile;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: TRANFILE
 * @citation cpy/TRANFILE.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface TranfileRepository extends JpaRepository<Tranfile, String> {
}
