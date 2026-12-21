package com.client.domain.repository;

import com.client.domain.model.Custfile;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CUSTFILE
 * @citation cpy/CUSTFILE.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CustfileRepository extends JpaRepository<Custfile, Integer> {
}
