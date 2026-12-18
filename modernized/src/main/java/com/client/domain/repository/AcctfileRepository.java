package com.client.domain.repository;

import com.client.domain.model.Acctfile;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: ACCTFILE
 * @citation cpy/ACCTFILE.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface AcctfileRepository extends JpaRepository<Acctfile, Long> {
}
