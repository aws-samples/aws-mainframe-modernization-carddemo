package com.client.domain.repository;

import com.client.domain.model.Carddata;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CARDDATA
 * @citation cpy/CARDDATA.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CarddataRepository extends JpaRepository<Carddata, String> {
}
