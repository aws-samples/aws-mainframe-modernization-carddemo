package com.client.domain.repository;

import com.client.domain.model.Tcatbal;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: TCATBAL
 * @citation cpy/TCATBAL.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface TcatbalRepository extends JpaRepository<Tcatbal, String> {
}
