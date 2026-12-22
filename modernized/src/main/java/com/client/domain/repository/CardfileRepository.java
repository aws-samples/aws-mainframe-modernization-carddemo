package com.client.domain.repository;

import com.client.domain.model.Cardfile;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CARDFILE
 * @citation cpy/CARDFILE.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CardfileRepository extends JpaRepository<Cardfile, String> {
}
