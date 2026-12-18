package com.client.domain.repository;

import com.client.domain.model.Tcatbalf;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: TCATBALF
 * @citation cpy/TCATBALF.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface TcatbalfRepository extends JpaRepository<Tcatbalf, String> {
}
