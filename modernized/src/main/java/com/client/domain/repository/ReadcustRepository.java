package com.client.domain.repository;

import com.client.domain.model.Readcust;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: READCUST
 * @citation cpy/READCUST.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface ReadcustRepository extends JpaRepository<Readcust, Integer> {
}
