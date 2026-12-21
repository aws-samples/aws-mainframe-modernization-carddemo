package com.client.domain.repository;

import com.client.domain.model.Gitkeep;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: .GITKEEP
 * @citation cpy/.GITKEEP.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface GitkeepRepository extends JpaRepository<Gitkeep, String> {
}
