package com.client.domain.repository;

import com.client.domain.model.Trntype;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: TRNTYPE
 * @citation cpy/TRNTYPE.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface TrntypeRepository extends JpaRepository<Trntype, String> {
}
