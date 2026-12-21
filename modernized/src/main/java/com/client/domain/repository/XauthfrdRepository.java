package com.client.domain.repository;

import com.client.domain.model.Xauthfrd;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: XAUTHFRD
 * @citation cpy/XAUTHFRD.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface XauthfrdRepository extends JpaRepository<Xauthfrd, String> {
}
