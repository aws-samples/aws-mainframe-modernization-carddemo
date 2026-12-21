package com.client.domain.repository;

import com.client.domain.model.Cotrtupc;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COTRTUPC
 * @citation cpy/COTRTUPC.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CotrtupcRepository extends JpaRepository<Cotrtupc, String> {
}
