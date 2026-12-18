package com.client.domain.repository;

import com.client.domain.model.Coadm01;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COADM01
 * @citation cpy/COADM01.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Coadm01Repository extends JpaRepository<Coadm01, String> {
}
