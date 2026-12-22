package com.client.domain.repository;

import com.client.domain.model.Coactupc;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COACTUPC
 * @citation cpy/COACTUPC.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface CoactupcRepository extends JpaRepository<Coactupc, String> {
}
