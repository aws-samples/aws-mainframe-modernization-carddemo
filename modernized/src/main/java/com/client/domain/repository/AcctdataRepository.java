package com.client.domain.repository;

import com.client.domain.model.Acctdata;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: ACCTDATA
 * @citation cpy/ACCTDATA.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface AcctdataRepository extends JpaRepository<Acctdata, Long> {
}
