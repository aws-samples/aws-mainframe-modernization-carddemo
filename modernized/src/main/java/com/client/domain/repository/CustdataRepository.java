package com.client.domain.repository;

import com.client.domain.model.Custdata;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CUSTDATA
 * @citation cpy/CUSTDATA.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CustdataRepository extends JpaRepository<Custdata, Integer> {
}
