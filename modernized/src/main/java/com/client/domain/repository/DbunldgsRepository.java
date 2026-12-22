package com.client.domain.repository;

import com.client.domain.model.Dbunldgs;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: DBUNLDGS
 * @citation cpy/DBUNLDGS.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface DbunldgsRepository extends JpaRepository<Dbunldgs, String> {
}
