package com.client.domain.repository;

import com.client.domain.model.Cbstm03b;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CBSTM03B
 * @citation cpy/CBSTM03B.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cbstm03bRepository extends JpaRepository<Cbstm03b, String> {
}
