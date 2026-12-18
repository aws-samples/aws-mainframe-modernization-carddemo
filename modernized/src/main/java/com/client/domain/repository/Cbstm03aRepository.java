package com.client.domain.repository;

import com.client.domain.model.Cbstm03a;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: CBSTM03A
 * @citation cpy/CBSTM03A.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface Cbstm03aRepository extends JpaRepository<Cbstm03a, String> {
}
