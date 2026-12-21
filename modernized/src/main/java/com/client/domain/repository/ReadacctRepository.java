package com.client.domain.repository;

import com.client.domain.model.Readacct;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: READACCT
 * @citation cpy/READACCT.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface ReadacctRepository extends JpaRepository<Readacct, Long> {
}
