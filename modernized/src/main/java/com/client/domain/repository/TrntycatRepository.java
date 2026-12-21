package com.client.domain.repository;

import com.client.domain.model.Trntycat;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: TRNTYCAT
 * @citation cpy/TRNTYCAT.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface TrntycatRepository extends JpaRepository<Trntycat, String> {
}
