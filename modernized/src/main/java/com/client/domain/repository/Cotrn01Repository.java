package com.client.domain.repository;

import com.client.domain.model.Cotrn01;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: COTRN01
 * @citation cpy/COTRN01.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cotrn01Repository extends JpaRepository<Cotrn01, String> {
}
