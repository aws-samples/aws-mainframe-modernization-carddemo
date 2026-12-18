package com.client.domain.repository;

import com.client.domain.model.Ccpaurly;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CCPAURLY
 * @citation cpy/CCPAURLY.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CcpaurlyRepository extends JpaRepository<Ccpaurly, String> {
}
