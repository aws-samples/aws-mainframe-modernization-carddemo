package com.client.domain.repository;

import com.client.domain.model.Coadm01c;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COADM01C
 * @citation cpy/COADM01C.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Coadm01cRepository extends JpaRepository<Coadm01c, String> {
}
