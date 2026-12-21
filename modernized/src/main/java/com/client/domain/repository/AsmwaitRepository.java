package com.client.domain.repository;

import com.client.domain.model.Asmwait;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: ASMWAIT
 * @citation cpy/ASMWAIT.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface AsmwaitRepository extends JpaRepository<Asmwait, String> {
}
