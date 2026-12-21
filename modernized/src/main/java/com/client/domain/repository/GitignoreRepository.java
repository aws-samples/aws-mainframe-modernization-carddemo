package com.client.domain.repository;

import com.client.domain.model.Gitignore;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: .GITIGNORE
 * @citation cpy/.GITIGNORE.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface GitignoreRepository extends JpaRepository<Gitignore, String> {
}
