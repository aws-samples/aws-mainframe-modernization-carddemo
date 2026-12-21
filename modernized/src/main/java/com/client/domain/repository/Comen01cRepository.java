package com.client.domain.repository;

import com.client.domain.model.Comen01c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COMEN01C
 * @citation cpy/COMEN01C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Comen01cRepository extends JpaRepository<Comen01c, String> {
}
