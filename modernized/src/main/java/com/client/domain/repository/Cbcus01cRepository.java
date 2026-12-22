package com.client.domain.repository;

import com.client.domain.model.Cbcus01c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CBCUS01C
 * @citation cpy/CBCUS01C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cbcus01cRepository extends JpaRepository<Cbcus01c, String> {
}
